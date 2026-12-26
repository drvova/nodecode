// Prompts sessions on a schedule, and brings each answer back to the session that made the job.
//
// A job is a prompt, a schedule and a session of its own; tick fires what is due,
// hears how it ended and sends the answer to the session that made the job. A check,
// which may be slow, has a thread for itself.
package cron

import "core:fmt"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "core:time/datetime"
import "nodecode:cell"
import "nodecode:nc"

// How long a turn whose calls are refused has to answer, before it is stopped.
GRACE :: 60
// The clock is looked at again after this: it may be set, or the machine sleep.
LOOK_AGAIN :: 20 * time.Second

Settings :: struct {
	timeout_minutes:       int      `default:"10" minimum:"1" maximum:"1440" doc:"how long a fire's turn may work before its calls are refused; a job may have a limit of its own"`,
	pause_after_failures:  int      `default:"3" minimum:"0" doc:"failed fires in a row that pause a job and tell the session that made it; 0 never pauses"`,
	check_timeout_seconds: int      `default:"60" minimum:"1" maximum:"3600" doc:"how long a job's check may run before it is killed and counts as failed"`,
	timezone:              string   `doc:"the zone of every clock time, such as Europe/Berlin; empty is the system's"`,
	wake_tools:            []string `default:"['web_search', 'web_fetch']" doc:"the tools of other cells that a wake may call: only what reads"`,
	wake_folders:          []string `doc:"folders whose changed files are news to a wake, each without what is under it"`,
}

// The turns that nodecode's end cut off go on.
resumed: bool
// It stands on the screen that the jobs cannot be written.
troubled: bool

Say :: struct {
	text, key: string,
	level:     nc.Level,
}

@(on = "start")
begin :: proc() {
	context.allocator = context.temp_allocator
	sync.guard(&lock)
	// The first round tells what is wrong with it.
	open_book()
}

@(on = "stop")
end :: proc() {
	for _ in 0 ..< 300 {
		{
			sync.guard(&lock)
			running := false
			for check in checks {
				running ||= !check.done
			}
			if !running {
				// The code they return through goes with the cell.
				for check in checks {
					thread.join(check.thread)
				}
				return
			}
		}
		time.sleep(10 * time.Millisecond)
	}
}

@(on = "turn")
turn_ended :: proc(turn: cell.Turn) {
	sync.guard(&lock)
	for job in book.jobs {
		if job.session == turn.session && job.fire.began != 0 {
			cell.again(tick)
			break
		}
	}
}

now_of :: proc() -> i64 {
	return time.to_unix_seconds(time.now())
}

zone_now :: proc() -> ^datetime.TZ_Region {
	zone, _ := zone_named(cell.settings(Settings).timezone)
	return zone
}

tell :: proc(s: Say) {
	if s.text != "" || s.key != "" {
		nc.notice(s.text, s.level, key = s.key)
	}
}

// tick does all that the clock owes, and says when there is more to do.
@(every = "20s")
tick :: proc() {
	context.allocator = context.temp_allocator
	now, zone := now_of(), zone_now()
	problem: string
	{
		sync.guard(&lock)
		problem = open_book()
	}
	if problem == "" {
		if !resumed {
			resume()
			resumed = true
		}
		settle_checks(now)
		settle_fires(now, zone)
		send_reports()
		problem = fire_due(now, zone)
	}
	if problem != "" {
		tell({problem, "jobs", .Error})
		troubled = true
		return
	}
	if troubled {
		tell({key = "jobs"})
		troubled = false
	}
	sync.guard(&lock)
	if len(book.jobs) == 0 {
		cell.again(tick, time.Hour)
		return
	}
	wait := LOOK_AGAIN
	for job in book.jobs {
		if job.state == .Active && job.next != 0 {
			wait = min(wait, time.diff(time.now(), time.unix(job.next, 0)))
		}
	}
	cell.again(tick, max(wait, 10 * time.Millisecond))
}

// resume opens the sessions of the fires under way, which has a turn that was cut
// off taken up.
@(private)
resume :: proc() {
	sessions := make([dynamic]string)
	{
		sync.guard(&lock)
		for job in book.jobs {
			if job.fire.turn != "" {
				append(&sessions, strings.clone(job.session))
			}
		}
	}
	for session in sessions {
		cell.session(session)
	}
}

// Firing.

How :: enum {
	// Its moment came, which the schedule is moved past first.
	Due,
	// A check let it through, and the schedule has moved.
	Checked,
	// Somebody asked for it, beside the schedule.
	Asked,
}

PREAMBLE :: `[cron %q, fire %d, %s, schedule %s. This session is the job's own. Your final answer, whole, goes to the session that made the job as its next prompt; answer exactly SILENT when there is nothing to report. You have %s: past that calls are refused, so end with what is done and what is left.]`

// fire_due deals with every job whose moment came. problem is why it cannot go on.
@(private)
fire_due :: proc(now: i64, zone: ^datetime.TZ_Region) -> (problem: string) {
	for !cell.ending() {
		id: string
		say: Say
		fires, wakes: bool
		{
			sync.guard(&lock)
			for &job in book.jobs {
				if !is_due(&job, now) {
					continue
				}
				id = strings.clone(job.id)
				late := now - job.next
				switch {
				case is_wake(&job):
					// Never missed: late or not, it goes through its gates once.
					wakes = true
				case late > grace(job.schedule, job.next, zone):
					line := fmt.tprintf("due %s, seen %s late", local_text(job.next, zone), duration_text(late))
					advance(&job, now, zone)
					note(&job, now, .Missed, line)
					say = {fmt.tprintf("cron %s missed a fire: %s", id, line), id, .Warning}
				case job.check != "" && job.fire.began == 0:
					advance(&job, now, zone)
					if checking(id) {
						note(&job, now, .Overrun, "the check before still runs")
						say = {fmt.tprintf("cron %s: the check before still runs, so this fire is skipped", id), id, .Warning}
					} else {
						start_check(&job)
					}
				case:
					fires = true
				}
				break
			}
			if id == "" {
				return
			}
			if !fires && !wakes {
				if problem = store(); problem != "" {
					return
				}
			}
		}
		switch {
		case fires:
			_, _, problem = begin_fire(id, now, zone, "", .Due)
		case wakes:
			_, problem = wake_due(now, zone)
		}
		tell(say)
		sync.guard(&lock)
		if job := job_of(id); job != nil && is_due(job, now) {
			// It could not even be written down that its moment came.
			return
		}
		problem = ""
	}
	return
}

@(private)
is_due :: proc(job: ^Job, now: i64) -> bool {
	return job.state == .Active && job.next != 0 && job.next <= now
}

// advance moves a job past the moment it is due at. A wake's next is set as it ends;
// until then it stands at the longest gap.
advance :: proc(job: ^Job, now: i64, zone: ^datetime.TZ_Region) {
	if is_wake(job) {
		job.next = now + job.wake.longest
		return
	}
	found: bool
	if job.next, found = next_fire(job.schedule, now, zone, job.next); !found {
		job.next, job.state = 0, .Done
	}
}

// begin_fire gives a job's session its prompt. The schedule is moved on and the fire
// is written down before that, so a crash in between loses it and never doubles it.
begin_fire :: proc(id: string, now: i64, zone: ^datetime.TZ_Region, extra: string, how: How) -> (session, turn, problem: string) {
	context.allocator = context.temp_allocator
	job: Job
	due: i64
	say: Say
	{
		sync.guard(&lock)
		at: ^Job
		if at, problem = job_named(id); problem != "" {
			return
		}
		due = at.next
		if how == .Due {
			advance(at, now, zone)
		}
		if at.fire.began != 0 {
			problem = "the fire before still runs"
			note(at, now, .Overrun, problem)
			say = {fmt.tprintf("cron %s: %s, so this one is skipped", id, problem), id, .Warning}
			store()
		} else {
			at.fires += 1
			at.fire = {began = now}
			at.wake.made = 0
			if problem = store(); problem != "" {
				return
			}
			job = copied(job_of(id))
		}
	}
	if problem != "" {
		tell(say)
		return
	}

	about: cell.Session
	there: bool
	if job.session != "" {
		about, there = cell.session(job.session)
	}
	stands := about.turn
	session = job.session
	busy := cell.busy(about)
	if !busy && (!there || job.spoiled != "" && stands == job.spoiled) {
		// A fire that failed is left out of what the next one is told: it goes on from
		// before that, in a fork.
		from := job.session if there && job.before != "" else ""
		stands = job.before if from != "" else ""
		session, problem = nc.session_begin(fmt.tprintf("%s · %s", job.name, job.schedule.shown), job.folder, from, stands, job.provider, job.model)
	}
	if session != job.session && session != "" {
		// Before its turn begins: what a wake may call goes by its session.
		sync.guard(&lock)
		if at := job_of(id); at != nil {
			at.session = session
			problem = store()
		}
	}
	if !busy && problem == "" {
		b := strings.builder_make()
		fmt.sbprintf(&b, PREAMBLE, job.name, job.fires, local_text(now, zone), job.schedule.shown, duration_text(limit_of(&job)))
		if extra != "" {
			fmt.sbprintf(&b, "\n\n%s", extra)
		}
		fmt.sbprintf(&b, "\n\n%s", job.prompt)
		turn, problem = nc.session_prompt(session, strings.to_string(b), seconds = int(limit_of(&job)))
	}

	{
		sync.guard(&lock)
		at := job_of(id)
		if at == nil {
			return
		}
		switch {
		case busy:
			problem = "its session is at work on something else"
			at.fire, at.fires = {}, at.fires - 1
			note(at, now, .Overrun, problem)
			say = {fmt.tprintf("cron %s: %s, so this fire is skipped", id, problem), id, .Warning}
		case problem == "nodecode is stopping":
			// Nobody took it, so it is still to come.
			at.fire, at.fires = {}, at.fires - 1
			if how == .Due {
				at.next, at.state = due, .Active
			}
		case problem != "":
			at.fire = {}
			note(at, now, .Not_Fired, problem)
			say = failed(at, now, zone, problem, "fires")
		case:
			at.fire.turn = turn
			at.before, at.spoiled = stands, ""
			if is_wake(at) {
				at.wake.cursor, at.wake.fired = now, now
				at.wake.picked = false
			}
		}
		if is_wake(at) && at.fire.began == 0 && how == .Due && due != at.next {
			at.next = now + at.wake.gap
		}
		store()
	}
	tell(say)
	cell.again(tick)
	return
}

// copied outlasts the book, with what a fire needs of it.
@(private)
copied :: proc(job: ^Job) -> Job {
	c := job^
	c.outcomes, c.wake = {}, {}
	for text in ([]^string{&c.id, &c.name, &c.prompt, &c.folder, &c.schedule.shown, &c.schedule.fields, &c.provider, &c.model, &c.check, &c.origin, &c.session, &c.before, &c.spoiled, &c.report}) {
		text^ = strings.clone(text^)
	}
	return c
}

// Ending.

@(private)
settle_fires :: proc(now: i64, zone: ^datetime.TZ_Region) {
	Under_Way :: struct {
		id, session, turn: string,
		limit, since:      i64,
		stopped:           bool,
	}
	under_way := make([dynamic]Under_Way)
	{
		sync.guard(&lock)
		for &job in book.jobs {
			if job.fire.turn != "" {
				append(&under_way, Under_Way{strings.clone(job.id), strings.clone(job.session), strings.clone(job.fire.turn), limit_of(&job), job.fire.began, job.fire.stopped})
			}
		}
	}
	for each in under_way {
		turn, there := cell.turn(each.turn)
		if !there && (cell.ending() || now - each.since < GRACE) {
			// A prompt that was taken is not in the log at once.
			continue
		}
		over := !there || turn.stage == .Completed || turn.stage == .Failed || turn.stage == .Cancelled || turn.stage == .Withdrawn
		stops := false
		if !over && turn.stage == .Running && !each.stopped {
			began, _ := time.iso8601_to_time_utc(turn.began)
			stops = now - time.to_unix_seconds(began) > each.limit + GRACE
		}
		if !over && !stops {
			continue
		}
		say: Say
		{
			sync.guard(&lock)
			job := job_of(each.id)
			if job == nil || job.fire.turn != each.turn {
				continue
			}
			if stops {
				job.fire.stopped = true
			} else {
				say = settle(job, turn, now, zone)
			}
			store()
		}
		if stops {
			nc.session_stop(each.session)
		}
		if turn.stage == .Completed {
			// What stood of a failure is over.
			tell({key = each.id})
		}
		tell(say)
	}
}

// settle takes a turn that ended onto its job. The caller stores it.
settle :: proc(job: ^Job, turn: cell.Turn, now: i64, zone: ^datetime.TZ_Region) -> (say: Say) {
	id := job.fire.turn
	stopped := job.fire.stopped
	job.fire = {}
	answer := strings.trim_space(turn.answer)
	reason := first_line(turn.reason)
	silent := is_silent(answer)
	switch {
	case turn.stage == .Completed:
		job.failures, job.spoiled = 0, ""
		if silent {
			note(job, now, .Silent, turn = id)
			break
		}
		note(job, now, .Ok, answer, id)
		say = {fmt.tprintf("cron %s: %s", job.id, first_line(answer)), "", .Info}
		if job.origin != "" && job.origin != job.session {
			owe(job, fmt.tprintf("[cron %q fired %s, schedule %s; its session is %s]: %s", job.name, local_text(now, zone), job.schedule.shown, job.session, answer))
		}
	case turn.stage == .Cancelled && !stopped || turn.stage == .Withdrawn:
		job.spoiled = id
		note(job, now, .Cancelled, reason, id)
		say = {fmt.tprintf("cron %s: cancelled%s%s", job.id, ": " if reason != "" else "", reason), "", .Info}
	case:
		if stopped {
			reason = "it did not end within its time, and was stopped"
		} else if turn.stage == .Unknown {
			reason = "its turn is not in the log"
		}
		job.spoiled = id
		note(job, now, .Failed, reason, id)
		say = failed(job, now, zone, reason, "fires")
	}
	if is_wake(job) {
		wake_settled(job, turn, "" if silent || turn.stage != .Completed else answer, now)
	}
	return
}

// is_silent says whether an answer is the word for nothing to say, or none at all.
is_silent :: proc(answer: string) -> bool {
	switch strings.to_lower(strings.trim_space(answer), context.temp_allocator) {
	case "", "silent", "[silent]", "no_reply", "no reply":
		return true
	}
	return false
}

// failed counts a failure. One too many in a row pauses the job, and its origin is
// told once; so it is of one that was to come once and has no other try. A wake backs
// off by itself.
failed :: proc(job: ^Job, now: i64, zone: ^datetime.TZ_Region, reason, what: string) -> Say {
	job.failures += 1
	// Its own text ends as the book is stored.
	id := strings.clone(job.id)
	most := cell.settings(Settings).pause_after_failures
	switch {
	case is_wake(job) || job.origin == job.session && job.origin != "":
	case job.state == .Done:
		if job.origin != "" {
			owe(job, fmt.tprintf("[cron %q failed %s, and was to come once; its session is %s]: %s", job.name, local_text(now, zone), job.session, reason))
		}
	case job.state == .Active && most > 0 && job.failures >= most:
		job.state = .Paused
		if job.origin != "" {
			owe(job, fmt.tprintf("[cron %q paused %s after %d failed %s in a row, schedule %s; its session is %s]: The last one failed: %s. It fires no more until the tool cron resumes it; edit changes what it sends, remove drops it, and runs lists what happened.", job.name, local_text(now, zone), job.failures, what, job.schedule.shown, job.session, reason))
		}
		return {fmt.tprintf("cron %s paused after %d failed %s in a row: %s. /cron resume %s runs it again", id, job.failures, what, reason, id), id, .Error}
	}
	return {fmt.tprintf("cron %s failed: %s", id, reason), id, .Error}
}

// owe has something sent to the origin, behind what still waits.
@(private)
owe :: proc(job: ^Job, text: string) {
	job.report = text if job.report == "" else fmt.tprintf("%s\n\n%s", job.report, text)
}

// send_reports prompts the origins. A report is struck out once it is taken: a crash in
// between sends it twice rather than never.
@(private)
send_reports :: proc() {
	Owed :: struct {
		id, origin, report: string,
	}
	owed := make([dynamic]Owed)
	{
		sync.guard(&lock)
		for job in book.jobs {
			if job.report != "" {
				append(&owed, Owed{strings.clone(job.id), strings.clone(job.origin), strings.clone(job.report)})
			}
		}
	}
	for each in owed {
		_, problem := nc.session_prompt(each.origin, each.report)
		gone := strings.has_prefix(problem, "there is no session")
		if problem != "" && !gone {
			// Tried again as the clock is looked at.
			continue
		}
		{
			sync.guard(&lock)
			if job := job_of(each.id); job != nil && strings.has_prefix(job.report, each.report) {
				job.report = strings.trim_left_space(job.report[len(each.report):])
				store()
			}
		}
		if gone {
			tell({fmt.tprintf("cron %s: the session that made it is gone, so its answer stands in its own session alone", each.id), each.id, .Warning})
		}
	}
}
