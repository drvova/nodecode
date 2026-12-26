package gateway

import "../engine"
import "../history"
import "../http"
import "../organism"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// An errand is a session that does one task while the one it was sent from goes
// on. It is branched off at the last finished turn and is a session like any
// other: it outlives a stop, and a person may open it and go on with it. The
// session it is of hears of it once, when it is over.

@(private)
MOST_ERRANDS :: 3
// How many lines of its last answer are kept with its end.
@(private)
ERRAND_LINES :: 20
@(private)
ERRAND_NAMED :: 60
@(private)
ERRAND_STOP :: 10 * time.Second

@(private)
ERRAND_WORD :: "This session is an errand: it does one task beside the session it was sent from, which goes on at this moment in the same folder. Change only what the task needs."

@(private)
ERRAND_FOLDER :: "It works in the same folder: /undo here does not take back what it changes, nor there what is changed here, but for what changed while a turn ran in both"

// errand answers /errand: a task begins one, nothing or list lists them, stop N ends one.
@(private)
errand :: proc(live: ^Live, args: string, images: []engine.Image) -> Answer {
	listed, problem := history.errands(live.past)
	if problem != "" {
		return answered(problem)
	}
	words := strings.fields(args, context.temp_allocator)
	number, is_number := 0, false
	if len(words) == 2 {
		number, is_number = strconv.parse_int(words[1], 10)
	}
	switch {
	case (args == "" || args == "list") && len(images) == 0:
		return answered(errands_text(live.g, listed))
	case args == "stop":
		return answered("/errand stop takes the number that /errand lists")
	case is_number && words[0] == "stop":
		if number < 1 || number > len(listed) {
			return answered(fmt.tprintf("there is no errand %d; /errand lists them", number))
		}
		return answered(stop_errand(live.g, listed[number - 1]))
	}
	return answered(begin_errand(live, args, images))
}

@(private)
begin_errand :: proc(live: ^Live, task: string, images: []engine.Image) -> string {
	g := live.g
	if live.past.errand != "" {
		return "an errand cannot start another"
	}
	// Two that are begun at once are not to be both the third.
	sync.guard(&g.errands)
	listed, problem := history.errands(live.past)
	if problem != "" {
		return problem
	}
	running := 0
	for e in listed {
		running += int(errand_runs(g, e))
	}
	if running >= MOST_ERRANDS {
		return fmt.tprintf("%d errands run already; /errand stop N ends one", running)
	}
	context.allocator = runtime.heap_allocator()
	past: ^history.Session
	if past, problem = history.send_off(live.past); problem != "" {
		return problem
	}
	name := history.line_of(task, ERRAND_NAMED)
	if name == "" {
		name = "look at the picture"
	}
	child: ^Live
	if child, problem = hold(g, past); problem != "" {
		return problem
	}
	defer let_go(child)
	if problem = history.leave_word(past, ERRAND_WORD); problem == "" {
		history.name(past, history.line_of(fmt.tprintf("Errand: %s", name), ERRAND_NAMED))
		problem = history.errand_begun(live.past, past.id, name)
	}
	if problem != "" {
		return problem
	}
	// Ahead of the prompt: it may be over before this goes on.
	show_errand(g, live.past.id, past.id, name, time.now())
	// Copied: the sender may be read anew before the errand begins.
	target := wanted(live, live.past.asked)
	target = {strings.clone(target.provider), strings.clone(target.model), strings.clone(target.effort)}
	if answer := enqueue(child, task, images, target); answer.status == .rejected {
		show_row(g, {session = live.past.id, key = past.id})
		history.errand_over(live.past, past.id, {task = name, outcome = .Failed, reason = answer.message}, "")
		return answer.message
	}
	begun := fmt.tprintf("errand %d begun: %s", len(listed) + 1, name)
	return fmt.tprintf("%s\n%s", begun, ERRAND_FOLDER) if len(listed) == 0 else begun
}

@(private)
show_errand :: proc(g: ^Gateway, parent, id, name: string, since: time.Time) {
	show_row(g, {session = parent, key = id, opens = id, since = since, text = fmt.tprintf("errand · %s", name)})
}

@(private)
errand_runs :: proc(g: ^Gateway, e: history.Errand) -> bool {
	if e.outcome != .None {
		return false
	}
	sync.guard(&g.lock)
	live := g.sessions[e.id]
	return live != nil && at_work(live)
}

// at_work says whether a session has something to do still.
@(private)
at_work :: proc(live: ^Live) -> bool {
	running, _ := organism.background(live.seat)
	sync.guard(&live.lock)
	return live.working || len(live.queue) > 0 || running > 0
}

@(private)
errands_text :: proc(g: ^Gateway, listed: []history.Errand) -> string {
	if len(listed) == 0 {
		return "no errand was sent from this session: /errand TASK does one beside it"
	}
	asking := asking_sessions(g)
	b := strings.builder_make(context.temp_allocator)
	for e, i in listed {
		ended := e.ended
		state := history.ERRAND_OUTCOMES[e.outcome]
		if errand_runs(g, e) {
			state, ended = "working", time.now()
			for id in asking {
				state = "needs you" if id == e.id else state
			}
		}
		fmt.sbprintf(&b, "%s%d · %s · %s", "\n" if i > 0 else "", i + 1, e.task, state)
		if ended != {} {
			seconds := int(time.duration_seconds(time.diff(e.begun, ended)))
			fmt.sbprintf(&b, " · %s", fmt.tprintf("%dm %02ds", seconds / 60, seconds % 60) if seconds >= 60 && seconds < 3600 else duration_text(seconds))
		}
	}
	return strings.to_string(b)
}

@(private)
stop_errand :: proc(g: ^Gateway, e: history.Errand) -> string {
	if !errand_runs(g, e) {
		return fmt.tprintf("%s: it is over already", e.task)
	}
	child, problem := find(g, e.id)
	if problem != "" {
		return problem
	}
	defer let_go(child)
	{
		sync.guard(&child.lock)
		child.called_off = true
	}
	started := time.tick_now()
	for at_work(child) && !sync.atomic_load(&g.stopping) {
		if time.tick_since(started) > ERRAND_STOP {
			return fmt.tprintf("%s: it was told to stop, and has not yet", e.task)
		}
		// Each time round: one that was about to begin readies its cancel anew. What
		// it left running goes without a word, which would wake it.
		organism.join(child.seat, child.past.folder)
		{
			sync.guard(&child.lock)
			http.stop(&child.cancel)
		}
		time.sleep(20 * time.Millisecond)
	}
	// No turn may be there to end it: what ran was behind the conversation.
	end_errand(child)
	return fmt.tprintf("stopped: %s", e.task)
}

// resume_errands has the errands go on that a stop of the organism cut off: a
// session's own, and the row of one that is an errand itself.
@(private)
resume_errands :: proc(live: ^Live) {
	g, past := live.g, live.past
	listed: []history.Errand
	{
		// None is half begun then.
		sync.guard(&g.errands)
		listed, _ = history.errands(past)
	}
	for e in listed {
		if e.outcome != .None {
			continue
		}
		if child, problem := find(g, e.id); problem == "" {
			end_errand(child)
			let_go(child)
		}
	}
	if past.errand == "" || !at_work(live) {
		return
	}
	if e, known := history.errand_of(past); known && e.outcome == .None {
		show_errand(live.g, past.errand, past.id, e.task, e.begun)
	}
}

// end_errand tells the session an errand is of what came of it, once nothing of
// it is left to do. What a person asks there later is between the two of them.
@(private)
end_errand :: proc(live: ^Live) {
	context.allocator = context.temp_allocator
	g, past := live.g, live.past
	if past.errand == "" {
		return
	}
	if _, ended := organism.background(live.seat); ended > 0 || at_work(live) || sync.atomic_load(&g.stopping) {
		return
	}
	sync.guard(&g.errands)
	e, known := history.errand_of(past)
	if !known || e.outcome != .None {
		return
	}
	called_off: bool
	{
		sync.guard(&live.lock)
		called_off = live.called_off
	}
	kind, detail := history.last_end(past)
	switch {
	case called_off:
		e.outcome = .Stopped
	case kind == history.COMPLETED:
		e.outcome = .Done
	case kind == history.FAILED:
		e.outcome = .Failed
		e.reason = history.line_of(strings.join(strings.fields(detail), " "), 200)
	case:
		e.outcome = .Stopped
	}
	parent, problem := find(g, past.errand)
	if problem == "" {
		defer let_go(parent)
		p: history.Preview
		p, problem = history.preview(g.log, past.id, own = true)
		if problem == "" {
			problem = history.errand_over(parent.past, past.id, e, first_lines(p.answer, ERRAND_LINES), p.files[:])
		}
	}
	if problem != "" && !sync.atomic_load(&g.stopping) {
		fmt.eprintfln("nodecode: the end of errand %s is not told: %s", past.id, problem)
	}
	show_row(g, {session = past.errand, key = past.id})
}

@(private)
first_lines :: proc(text: string, most: int) -> string {
	rest := strings.trim_space(text)
	at := 0
	for _ in 0 ..< most {
		next := strings.index_byte(rest[at:], '\n')
		if next < 0 {
			return rest
		}
		at += next + 1
	}
	return fmt.tprintf("%s\n…", rest[:at - 1])
}
