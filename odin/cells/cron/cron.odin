// cron prompts sessions on a schedule. A job is a prompt, a schedule and a session
// of its own; run is the one thread that fires what is due, hears how it ended and
// sends the answer to the session that made the job. A check, which may be slow, has a
// thread for itself.
package cron

import own "declared:cron"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "core:time/datetime"
import "nodecode:nc"
import "nodecode:wire"

// How long a turn whose calls are refused has to answer, before it is stopped.
GRACE :: 60
// The clock is looked at again after this: it may be set, or the machine sleep.
LOOK_AGAIN :: 20 * time.Second

ended: bool
// Something is due, or ended.
news: sync.Sema
// It stands on the screen that the jobs cannot be written.
troubled: bool

Say :: struct {
	text, key: string,
	level:     nc.Level,
}

run :: proc() {
	context.allocator = context.temp_allocator
	defer free_all(context.temp_allocator)
	cut := make([dynamic]string)
	{
		sync.guard(&lock)
		if problem := open_book(); problem != "" {
			nc.notice(problem, .Error, key = "jobs")
			return
		}
		for &job in book.jobs {
			if job.fire.began == 0 {
				continue
			}
			if job.fire.turn != "" {
				append(&cut, strings.clone(job.session))
				continue
			}
			job.fire = {}
			note(&job, now_of(), .Not_Fired, "nodecode ended as it fired; it is not fired again")
		}
		store()
	}
	for session in cut {
		// Opening it has its turn taken up.
		nc.session_about(session)
	}
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		sync.sema_wait_with_timeout(&news, tick())
	}
}

stop :: proc() {
	sync.atomic_store(&ended, true)
	sync.sema_post(&news)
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

hook_turn :: proc(turn: string) -> string {
	context.allocator = context.temp_allocator
	defer free_all(context.temp_allocator)
	about, _ := wire.parse(turn)
	session := wire.str(about, "session")
	sync.guard(&lock)
	for job in book.jobs {
		if job.session == session && job.fire.began != 0 {
			sync.sema_post(&news)
			break
		}
	}
	return ""
}

now_of :: proc() -> i64 {
	return time.to_unix_seconds(time.now())
}

zone_now :: proc() -> ^datetime.TZ_Region {
	zone, _ := zone_named(own.settings().timezone)
	return zone
}

tell :: proc(s: Say) {
	if s.text != "" || s.key != "" {
		nc.notice(s.text, s.level, key = s.key)
	}
}

// tick does all that the clock owes, and answers how long there is nothing to do.
tick :: proc() -> time.Duration {
	now, zone := now_of(), zone_now()
	settle_checks(now)
	settle_fires(now, zone)
	send_reports()
	if problem := fire_due(now, zone); problem != "" {
		tell({problem, "jobs", .Error})
		troubled = true
		return LOOK_AGAIN
	}
	if troubled {
		tell({key = "jobs"})
		troubled = false
	}
	sync.guard(&lock)
	if len(book.jobs) == 0 {
		return time.Hour
	}
	wait := LOOK_AGAIN
	for job in book.jobs {
		if job.state == .Active && job.next != 0 {
			wait = min(wait, time.diff(time.now(), time.unix(job.next, 0)))
		}
	}
	return max(wait, 10 * time.Millisecond)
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
	for !sync.atomic_load(&ended) {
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

	about, _ := wire.parse(nc.session_about(job.session) if job.session != "" else "")
	stands := wire.str(about, "turn")
	session = job.session
	busy := (wire.at(about, "working").(bool) or_else false) || wire.integer(about, "waiting") > 0
	if !busy && (about == nil || job.spoiled != "" && stands == job.spoiled) {
		// A fire that failed is left out of what the next one is told: it goes on from
		// before that, in a fork.
		from := job.session if about != nil && job.before != "" else ""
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
	sync.sema_post(&news)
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
		text := nc.turn_about(each.turn)
		about, _ := wire.parse(text)
		stage := wire.str(about, "stage")
		if text == "" && (sync.atomic_load(&ended) || now - each.since < GRACE) {
			// A prompt that was taken is not in the log at once.
			continue
		}
		over := text == "" || stage == "completed" || stage == "failed" || stage == "cancelled" || stage == "withdrawn"
		stops := false
		if !over && stage == "running" && !each.stopped {
			began, _ := time.iso8601_to_time_utc(wire.str(about, "began"))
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
				say = settle(job, about, now, zone)
			}
			store()
		}
		if stops {
			nc.session_stop(each.session)
		}
		if stage == "completed" {
			// What stood of a failure is over.
			tell({key = each.id})
		}
		tell(say)
	}
}

// settle takes a turn that ended onto its job. The caller stores it.
settle :: proc(job: ^Job, turn: wire.Value, now: i64, zone: ^datetime.TZ_Region) -> (say: Say) {
	id := job.fire.turn
	stopped := job.fire.stopped
	job.fire = {}
	answer := strings.trim_space(wire.str(turn, "answer"))
	reason := first_line(wire.str(turn, "reason"))
	stage := wire.str(turn, "stage")
	silent := is_silent(answer)
	switch {
	case stage == "completed":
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
	case stage == "cancelled" && !stopped || stage == "withdrawn":
		job.spoiled = id
		note(job, now, .Cancelled, reason, id)
		say = {fmt.tprintf("cron %s: cancelled%s%s", job.id, ": " if reason != "" else "", reason), "", .Info}
	case:
		if stopped {
			reason = "it did not end within its time, and was stopped"
		} else if stage == "" {
			reason = "its turn is not in the log"
		}
		job.spoiled = id
		note(job, now, .Failed, reason, id)
		say = failed(job, now, zone, reason, "fires")
	}
	if is_wake(job) {
		wake_settled(job, turn, "" if silent || stage != "completed" else answer, now)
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
	most := own.settings().pause_after_failures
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
