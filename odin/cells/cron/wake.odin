package cron

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "core:time/datetime"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:sys"
import "nodecode:wire"

// The wake is the one job that nobody prompts: it keeps its own clock between two
// bounds, is passed over at no cost while nothing is new, and may only look (gate.odin).

WAKE :: "wake"

Wake :: struct {
	// The bounds of the time between two, in seconds. An ordinary job has none.
	shortest, longest, gap: i64,
	// How many calls one may make, and tokens those of a day may use; 0 is without end.
	calls, tokens:          int,
	// Since when there is news, and when the last one went out.
	cursor, fired:          i64,
	// How long until the next, as the running one said, and why.
	asked:                  i64,
	why:                    string,
	// The next moment was picked so, and comes with news or without.
	picked:                 bool,
	count:                  int,
	said:                   string,
	said_at, off_at:        i64,
	// The calls of the running one.
	made:                   int,
	spent:                  [dynamic]Spent,
}

Spent :: struct {
	at:     i64,
	tokens: int,
}

// What one kind of news may fill.
MOST_NEWS :: 8

WAKE_PROMPT :: `No one asked for this turn; it is yours. What changed since your last wake, what did you promise and not yet do, what is worth understanding, checking or preparing? What stands above names the news and your bounds: it is context, not a list to work off.

This wake may only look: its writes are refused, so when something should be changed, say what and why. Do not make up work. When nothing is worth a line, answer exactly SILENT. When something is worth the operator's attention, or is theirs to decide, say it in a few lines: they go to the session that turned wakes on.

Before you end you may pick when to wake next, with the tool cron: action next_wake, schedule "2h", and why in note. It is held to the operator's bounds. Without it the gap doubles after a silent wake, and is the shortest again after one that spoke.`

// wake_due passes the wake through its gates, and lets it out or over. The first always
// goes, as does one that was picked or asked for; the others wait for news, or for the longest gap.
wake_due :: proc(now: i64, zone: ^datetime.TZ_Region, asked := false) -> (turn, problem: string) {
	since: i64
	session: string
	{
		sync.guard(&lock)
		job := job_of(WAKE)
		if job == nil || !is_wake(job) || job.state != .Active {
			return "", "wakes are off; /wake on turns them on"
		}
		since, session = job.wake.cursor if job.wake.cursor != 0 else job.made, strings.clone(job.session)
	}
	news := wake_news(since, now)
	extra: string
	say: Say
	{
		sync.guard(&lock)
		job := job_of(WAKE)
		if job == nil || !asked && !is_due(job, now) {
			return "", "wakes are off"
		}
		w := &job.wake
		used := tokens_used(w, now)
		if w.tokens > 0 && used >= w.tokens {
			line := fmt.tprintf("%d of %d tokens are used in 24 hours", used, w.tokens)
			skip(job, now, w.longest, line)
			problem = fmt.tprintf("not woken: %s", line)
			say = {fmt.tprintf("the wake is passed over: %s", line), WAKE, .Warning}
		} else if len(news) == 0 && !asked && !w.picked && w.fired != 0 && now - w.fired < w.longest {
			w.gap = min(w.longest, 2 * w.gap)
			skip(job, now, w.gap, "nothing is new")
			problem = "not woken: nothing is new"
		}
		if problem != "" {
			if failed := store(); failed != "" {
				problem = failed
			}
		} else {
			extra = wake_context(w, news, used, now, zone, asked)
		}
	}
	if problem != "" {
		tell(say)
		return
	}
	_, turn, problem = begin_fire(WAKE, now, zone, extra, .Asked if asked else .Due)
	return
}

@(private)
skip :: proc(job: ^Job, now, gap: i64, why: string) {
	job.next = now + gap
	job.wake.picked, job.wake.asked = false, 0
	if last := last_of(job); last.result == .Skipped && last.line == why {
		// A quiet day is one line.
		pop(&job.outcomes)
	}
	note(job, now, .Skipped, why)
}

@(private)
tokens_used :: proc(w: ^Wake, now: i64) -> (used: int) {
	for each in w.spent {
		used += each.tokens if each.at > now - DAY else 0
	}
	return
}

@(private)
wake_context :: proc(w: ^Wake, news: []string, used: int, now: i64, zone: ^datetime.TZ_Region, asked: bool) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "Wake %d, because %s", w.count + 1, "the operator woke you" if asked else "you picked this time" if w.picked else "your clock ran out")
	if w.picked && w.why != "" {
		fmt.sbprintf(&b, ": %s", w.why)
	}
	fmt.sbprintf(&b, ". The last wake was %s", left_text(w.cursor, now) if w.cursor != 0 else "never")
	if w.said != "" {
		fmt.sbprintf(&b, "; the last that spoke, %s, said: %s", left_text(w.said_at, now), w.said)
	}
	fmt.sbprintf(&b, "\nBounds: %s to %s, the gap is %s now, %d calls", duration_text(w.shortest), duration_text(w.longest), duration_text(w.gap), w.calls)
	if w.tokens > 0 {
		fmt.sbprintf(&b, ", %d of %d tokens used in 24 hours", used, w.tokens)
	}
	if len(news) == 0 {
		strings.write_string(&b, "\nNothing is new since then.")
	} else {
		strings.write_string(&b, "\nNew since then:")
		for line in news {
			fmt.sbprintf(&b, "\n- %s", line)
		}
	}
	return strings.to_string(b)
}

// wake_settled sets a wake's next moment as it ends: what it picked, else twice the gap
// after one that had nothing to say, or the shortest after one that did.
wake_settled :: proc(job: ^Job, turn: cell.Turn, said: string, now: i64) {
	w := &job.wake
	w.count += 1
	w.gap = w.shortest if said != "" else min(w.longest, 2 * w.gap)
	if said != "" {
		w.said, w.said_at = first_line(said), now
	}
	for len(w.spent) > 0 && w.spent[0].at <= now - DAY {
		ordered_remove(&w.spent, 0)
	}
	tokens := 0
	for round in turn.rounds {
		tokens += round.input + round.output + round.cache_read + round.cache_write
	}
	if tokens > 0 {
		append(&w.spent, Spent{now, tokens})
	}
	w.picked = w.asked != 0
	if job.state == .Active {
		// The gap counts from its start, so that the pace holds, but a long one never runs
		// into the next.
		job.next = max(now + w.asked if w.picked else w.fired + w.gap, now + w.shortest)
	}
	if !w.picked {
		w.why = ""
	}
	w.asked = 0
}

// wake_news is what is new since a moment, each a line. What cannot be read is no news, but
// says so beside what is.
@(private)
wake_news :: proc(since, now: i64) -> []string {
	news := make([dynamic]string)
	blind := make([dynamic]string)
	own_sessions := make(map[string]bool)
	{
		sync.guard(&lock)
		found := 0
		zone := zone_now()
		for &job in book.jobs {
			if job.session != "" {
				own_sessions[strings.clone(job.session)] = true
			}
			#partial switch last := last_of(&job); last.result {
			case .Failed, .Cancelled, .Missed, .Overrun, .Check_Failed, .Not_Fired:
				if last.at > since && !is_wake(&job) && found < MOST_NEWS {
					append(&news, fmt.tprintf("the job %s: %s", job.id, outcome_text(last, zone)))
					found += 1
				}
			}
		}
	}
	turn_news(&news, own_sessions, since, now)
	for folder in cell.settings(Settings).wake_folders {
		folder_news(&news, &blind, folder, since)
	}
	if len(news) > 0 {
		append(&news, ..blind[:])
	}
	return news[:]
}

@(private)
turn_news :: proc(news: ^[dynamic]string, own_sessions: map[string]bool, since, now: i64) {
	sessions, _ := wire.parse(nc.sessions(50))
	found := 0
	for each in wire.array(sessions) {
		id := wire.str(each, "id")
		at, _ := time.iso8601_to_time_utc(wire.str(each, "at"))
		// A cell's sessions are its own affair, and opening one that was cut off takes it up.
		if time.to_unix_seconds(at) < since || own_sessions[id] || wire.str(each, "cell") != "" || wire.yes(each, "open") {
			continue
		}
		turn := cell.turn(cell.session(id).turn)
		over, _ := time.iso8601_to_time_utc(turn.ended)
		if turn.ended == "" || time.to_unix_seconds(over) <= since || turn.cell == "cron" {
			continue
		}
		if found == MOST_NEWS {
			append(news, "and turns ended in other sessions")
			return
		}
		found += 1
		stage := "ended" if turn.stage == .Completed else wire.word_of(turn.stage)
		reason := first_line(turn.reason)
		append(news, fmt.tprintf("a turn %s%s%s %s in %q (%s)", stage, ": " if reason != "" else "", reason, left_text(time.to_unix_seconds(over), now), wire.str(each, "title"), id))
		if promise := promise_in(turn.answer); promise != "" {
			append(news, fmt.tprintf("promised there: %s", promise))
		}
	}
}

// promise_in is the sentence in which an answer says that it will look again.
promise_in :: proc(answer: string) -> string {
	lower := strings.to_lower(answer, context.temp_allocator)
	if len(lower) != len(answer) {
		// Its places would not be the answer's.
		return ""
	}
	for will in ([]string{"i'll ", "i will ", "i'm going to ", "we'll ", "we will "}) {
		for from := 0; from < len(lower); {
			at := strings.index(lower[from:], will)
			if at < 0 {
				break
			}
			at += from
			from = at + len(will)
			words := lower[from:]
			for look in ([]string{"keep an eye", "check back", "follow up", "report back", "let you know", "circle back"}) {
				// Two words at most stand between.
				if there := strings.index(words, look); there >= 0 && len(strings.fields(words[:there], context.temp_allocator)) <= 2 {
					return first_line(answer[at:])
				}
			}
		}
	}
	return ""
}

@(private)
folder_news :: proc(news, blind: ^[dynamic]string, folder: string, since: i64) {
	files, err := os.read_directory_by_path(sys.from_home(folder), -1, context.temp_allocator)
	if err != nil {
		append(blind, fmt.tprintf("%s cannot be read", folder))
		return
	}
	found := 0
	for file in files {
		if file.type != .Regular || time.to_unix_seconds(file.modification_time) <= since {
			continue
		}
		if found += 1; found <= MOST_NEWS {
			append(news, fmt.tprintf("changed: %s/%s", folder, file.name))
		}
	}
	if found > MOST_NEWS {
		append(news, fmt.tprintf("and %d more in %s", found - MOST_NEWS, folder))
	}
}

// Picks when the next wake comes, from the wake's own session.
// schedule: how long until then, such as 2h
// note: why then
@(tool = "cron next_wake")
next_wake :: proc(schedule: string, note := "") -> cell.Answer {
	return pick_next(nc.session(), schedule, note, now_of())
}

@(private)
pick_next :: proc(session, delay, why: string, now: i64) -> string {
	sync.guard(&lock)
	job := job_of(WAKE)
	if job == nil || !is_wake(job) || job.session != session {
		return "only a wake picks its next, from its own session; the operator sets the bounds with /wake on"
	}
	asked, ok := parse_duration(strings.trim_prefix(strings.to_lower(strings.trim_space(delay), context.temp_allocator), "in "))
	if !ok {
		return fmt.tprintf("schedule: %q is no length of time such as 2h", delay)
	}
	w := &job.wake
	held := clamp(asked, w.shortest, w.longest)
	w.why = first_line(why)
	if job.fire.began != 0 {
		w.asked = held
	} else {
		job.next, w.picked = now + held, true
	}
	if problem := store(); problem != "" {
		return problem
	}
	cell.again(tick)
	return fmt.tprintf("the next wake is in %s%s", duration_text(held), fmt.tprintf(", held to the bounds from %s", duration_text(asked)) if held != asked else "")
}

// Shows whether wakes are on: turns that nobody types.
@(command = "wake")
wake :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	sync.guard(&lock)
	if problem := open_book(); problem != "" {
		return problem
	}
	return wake_text(now_of(), zone_now())
}

// Shows whether wakes are on.
@(command = "wake status")
wake_status :: proc() -> cell.Answer {
	return wake()
}

// Wakes now, if there is anything new.
@(command = "wake now")
wake_now :: proc() -> cell.Answer {
	turn, problem := wake_due(now_of(), zone_now(), asked = true)
	return problem if problem != "" else fmt.tprintf("woken, turn %s", turn)
}

// Turns wakes on, or changes their bounds.
// calls (1..): how many it may make
// tokens (0..): the most in 24 hours; 0 is without a limit
// minutes (1..1440): how long one may work
@(command = "wake on")
wake_on :: proc(min, max: Maybe(time.Duration), calls, tokens, minutes: Maybe(int), provider, model: Maybe(string)) -> cell.Answer {
	context.allocator = context.temp_allocator
	now, zone := now_of(), zone_now()
	origin := root_session(nc.session())
	about := cell.session(origin)
	sync.guard(&lock)
	if problem := open_book(); problem != "" {
		return problem
	}
	job := job_of(WAKE)
	if job != nil && !is_wake(job) {
		return "there is a job named wake that is none; /cron remove wake frees the name"
	}
	fresh := Job {
		id       = WAKE,
		name     = WAKE,
		prompt   = WAKE_PROMPT,
		folder   = about.folder,
		made     = now,
		origin   = origin,
		schedule = {kind = .Every},
		wake     = {shortest = 15 * MINUTE, longest = 4 * HOUR, calls = 40},
	}
	// On its own until all of it is right.
	set := job^ if job != nil else fresh
	w := &set.wake
	w.shortest = i64((min.? or_else time.Duration(w.shortest) * time.Second) / time.Second)
	w.longest = i64((max.? or_else time.Duration(w.longest) * time.Second) / time.Second)
	w.calls, w.tokens, set.minutes = calls.? or_else w.calls, tokens.? or_else w.tokens, minutes.? or_else set.minutes
	set.provider, set.model = provider.? or_else set.provider, model.? or_else set.model
	switch {
	case set.model != "" && set.provider == "":
		return "a model goes with its provider: name both"
	case w.shortest < MINUTE:
		return "min under a minute is refused: a wake is a turn of a model"
	case w.longest < w.shortest:
		return fmt.tprintf("max, %s, is shorter than min, %s", duration_text(w.longest), duration_text(w.shortest))
	case job == nil && len(book.jobs) >= MOST_JOBS:
		return fmt.tprintf("there are %d jobs already, the most there can be", MOST_JOBS)
	}
	if job != nil && (set.provider != job.provider || set.model != job.model) {
		// A session keeps the model it began with.
		set.session, set.before, set.spoiled = "", "", ""
	}
	w.gap = clamp(w.gap if w.gap > 0 else w.shortest, w.shortest, w.longest)
	w.off_at, w.asked, w.picked = 0, 0, false
	set.schedule.seconds, set.schedule.shown = w.shortest, fmt.tprintf("of its own, %s to %s", duration_text(w.shortest), duration_text(w.longest))
	set.state, set.origin = .Active, origin
	set.next = now + w.gap
	if job == nil {
		append(&book.jobs, set)
	} else {
		job^ = set
	}
	if problem := store(); problem != "" {
		return problem
	}
	cell.again(tick)
	return wake_text(now, zone)
}

// Turns wakes off, and stops one that runs.
@(command = "wake off")
wake_off :: proc() -> cell.Answer {
	running: string
	now := now_of()
	{
		sync.guard(&lock)
		if problem := open_book(); problem != "" {
			return problem
		}
		job := job_of(WAKE)
		if job == nil || !is_wake(job) || job.state != .Active {
			return "wakes are off"
		}
		job.state, job.next = .Paused, 0
		job.wake.off_at, job.wake.asked, job.wake.picked = now, 0, false
		if job.fire.began != 0 {
			running = strings.clone(job.session)
		}
		if problem := store(); problem != "" {
			return problem
		}
	}
	if running != "" {
		nc.session_stop(running)
	}
	return fmt.tprintf("wakes are off%s; only /wake on turns them on again", ", and the one that ran is stopped" if running != "" else "")
}

@(private)
wake_text :: proc(now: i64, zone: ^datetime.TZ_Region) -> string {
	job := job_of(WAKE)
	if job == nil || !is_wake(job) {
		return "wakes are off\n\n/wake on min=15m max=4h calls=40   lets it take turns that nobody asked for"
	}
	w := &job.wake
	b := strings.builder_make(context.temp_allocator)
	if job.state == .Active {
		fmt.sbprintf(&b, "wakes are on, %s", next_text(job, now, zone))
		if w.picked {
			fmt.sbprintf(&b, ", which it picked: %s", w.why if w.why != "" else "it did not say why")
		}
	} else {
		fmt.sbprintf(&b, "wakes are off since %s; /wake on turns them on", local_text(w.off_at, zone))
	}
	fmt.sbprintf(&b, "\nbounds %s to %s, the gap is %s now; %d calls and %s each", duration_text(w.shortest), duration_text(w.longest), duration_text(w.gap), w.calls, duration_text(limit_of(job)))
	fmt.sbprintf(&b, "\n%d tokens used in 24 hours, %s", tokens_used(w, now), fmt.tprintf("of %d", w.tokens) if w.tokens > 0 else "without a limit")
	fmt.sbprintf(&b, "\n%d so far, the last: %s", w.count, outcome_text(last_of(job), zone))
	if w.said != "" {
		fmt.sbprintf(&b, "\nlast said: %s", w.said)
	}
	if job.session != "" {
		fmt.sbprintf(&b, "\nsession %s", job.session)
	}
	return strings.to_string(b)
}
