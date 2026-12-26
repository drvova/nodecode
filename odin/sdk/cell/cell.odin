// package cell is what the parts of a cell are given, and what they answer with.
//
// What comes from here is in the temporary allocator, which is emptied when the
// call, or the round of an `every`, ends. Clone what is to stay.
package cell

import "base:runtime"
import "core:fmt"
import "core:math/rand"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// Answer is what a tool or a command says: a text, or a Problem, which the model is
// told as an error.
Answer :: union {
	string,
	Problem,
}

Problem :: struct {
	text: string,
}

// Reply is what a command may answer with that is no tool: besides an Answer, that a
// turn begins, or that its person goes to a session.
Reply :: union {
	string,
	Answer,
	Prompt,
	Go,
}

// Prompt begins a turn of the session that the command was given in, or waits for
// the one that runs.
Prompt :: struct {
	// What stands in the conversation as said by the person.
	text:  string,
	// What the model is told ahead of it. It is gathered anew when they ask again.
	facts: string,
}

// Go leads whoever gave the command to a session.
Go :: struct {
	session, said: string,
}

@(require_results)
wrong :: proc(format: string, args: ..any) -> Answer {
	return Problem{fmt.tprintf(format, ..args)}
}

// answer is what was said, unless there is a problem.
@(require_results)
answer :: proc(said, problem: string) -> Answer {
	return Problem{problem} if problem != "" else said
}

// Call is one of a tool, not yet run. arguments is the JSON the model wrote.
Call :: struct {
	tool, arguments: string,
}

// Moment is when on_news is asked: as a turn begins, or with the results of a
// round of calls.
Moment :: enum {
	Start,
	Round,
}

Stage :: enum {
	Unknown,
	Waiting,
	Withdrawn,
	Running,
	Completed,
	Failed,
	Cancelled,
}

Turn :: struct {
	id, session:    string,
	stage:          Stage,
	// The cell that asked for it, or empty.
	cell:           string,
	// It answers what ended in the background, not a prompt.
	wake:           bool,
	prompt, answer: string,
	// Why it failed.
	reason:         string,
	// As the log has them: 2026-12-25T14:02:11.000Z, or empty.
	began, ended:   string,
	rounds:         []Round,
	calls:          []Made,
}

// Round is one request to a model.
Round :: struct {
	provider, model:                        string,
	milliseconds:                           int,
	input, output, cache_read, cache_write: int,
}

// Made is a call that a turn made.
Made :: struct {
	tool:         string,
	milliseconds: int,
	failed:       bool,
}

Session :: struct {
	id, folder, title: string,
	// The one it is a fork of.
	parent:            string,
	// The cell that began it.
	cell:              string,
	// The turn it stands at.
	turn:              string,
	provider, model:   string,
	// It is a fork, or was begun for one task.
	apart:             bool,
	// It answers in a chat room.
	room:              bool,
	working:           bool,
	// The prompts behind the one that runs.
	waiting:           int,
	// The files that the running turn, or the last, wrote with nc.write_file and
	// nc.edit: each once, the newest last.
	written:           []Written,
}

// Written is a file by its whole path. `at` only grows from one write to the
// next, in any session, so that who remembers it knows what is new.
Written :: struct {
	path: string,
	at:   int,
}

// busy says that a session has something to do yet.
busy :: proc(s: Session) -> bool {
	return s.working || s.waiting > 0
}

// session is how one stands: the one the call is for, unless an id is given. It
// opens one that is not open. there is false when it cannot be.
session :: proc(id := "") -> (s: Session, there: bool) #optional_ok {
	context.allocator = context.temp_allocator
	of := id if id != "" else nc.session()
	if of == "" {
		return
	}
	v := wire.parse(nc.session_about(of)) or_return
	written := make([]Written, len(wire.array(v, "written")))
	for w, i in wire.array(v, "written") {
		written[i] = {wire.str(w, "path"), wire.integer(w, "at")}
	}
	return {
			id = wire.str(v, "id"),
			folder = wire.str(v, "folder"),
			title = wire.str(v, "title"),
			parent = wire.str(v, "parent"),
			cell = wire.str(v, "cell"),
			turn = wire.str(v, "turn"),
			provider = wire.str(v, "provider"),
			model = wire.str(v, "model"),
			apart = wire.yes(v, "apart"),
			room = wire.yes(v, "room"),
			working = wire.yes(v, "working"),
			waiting = wire.integer(v, "waiting"),
			written = written,
		},
		true
}

// Trace is what the turns of a session did to a file, the oldest first.
Trace :: []Rewrite

// Rewrite is a file before and after a turn that wrote it, as git's ids of its bytes;
// "" where it was not there.
Rewrite :: struct {
	was, left: string,
}

// traces is that of every file the session changed, by its path within root, which
// is a real path. problem says so while a turn runs.
traces :: proc(root: string) -> (found: map[string]Trace, problem: string) {
	context.allocator = context.temp_allocator
	text: string
	if text, problem = nc.session_files(nc.session(), root); problem != "" {
		return
	}
	v, _ := wire.parse(text)
	for path, turns in wire.object(v) {
		found[path] = wire.read(Trace, turns)
	}
	return
}

// turn is how one stands or ended.
turn :: proc(id: string) -> (t: Turn, there: bool) #optional_ok {
	context.allocator = context.temp_allocator
	if id == "" {
		return
	}
	return turn_of(nc.turn_about(id))
}

@(private)
turn_of :: proc(text: string) -> (t: Turn, ok: bool) {
	context.allocator = context.temp_allocator
	v := wire.parse(text) or_return
	t = {
		id      = wire.str(v, "id"),
		session = wire.str(v, "session"),
		cell    = wire.str(v, "cell"),
		wake    = wire.yes(v, "wake"),
		prompt  = wire.str(v, "prompt"),
		answer  = wire.str(v, "answer"),
		reason  = wire.str(v, "reason"),
		began   = wire.str(v, "began"),
		ended   = wire.str(v, "ended"),
		rounds  = make([]Round, len(wire.array(v, "rounds"))),
		calls   = make([]Made, len(wire.array(v, "calls"))),
	}
	switch wire.str(v, "stage") {
	case "waiting":
		t.stage = .Waiting
	case "withdrawn":
		t.stage = .Withdrawn
	case "running":
		t.stage = .Running
	case "completed":
		t.stage = .Completed
	case "failed":
		t.stage = .Failed
	case "cancelled":
		t.stage = .Cancelled
	}
	for r, i in wire.array(v, "rounds") {
		t.rounds[i] = {wire.str(r, "provider"), wire.str(r, "model"), wire.integer(r, "milliseconds"), wire.integer(r, "input"), wire.integer(r, "output"), wire.integer(r, "cache_read"), wire.integer(r, "cache_write")}
	}
	for c, i in wire.array(v, "calls") {
		t.calls[i] = {wire.str(c, "tool"), wire.integer(c, "milliseconds"), wire.yes(c, "failed")}
	}
	return t, true
}

// settings are the cell's as they are now, in its own struct: the operator may
// change one while the cell runs.
settings :: proc($T: typeid) -> T {
	context.allocator = context.temp_allocator
	value, _ := wire.parse(nc.settings())
	return wire.read(T, value)
}

// one_line is a text with every run of blanks one space.
one_line :: proc(text: string) -> string {
	return strings.join(strings.fields(text, context.temp_allocator), " ", context.temp_allocator)
}

// clip is at most so many bytes of a text, cut between characters, and the mark
// where something is cut.
clip :: proc(text: string, most: int, mark := "...") -> string {
	if len(text) <= most {
		return text
	}
	at := most
	for at > 0 && text[at] & 0xc0 == 0x80 {
		at -= 1
	}
	return fmt.tprintf("%s%s", text[:at], mark)
}

// quoted is a text as JSON.
quoted :: wire.quoted

// unquoted reads a text in quotes that others follow. In double ones \" is a quote, and
// every other backslash stays, for the shell. It is not closed either when no quote begins it.
unquoted :: proc(text: string) -> (inside, rest: string, closed: bool) {
	if text == "" || text[0] != '"' && text[0] != '\'' {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	for i := 1; i < len(text); i += 1 {
		if text[0] == '"' && strings.has_prefix(text[i:], `\"`) {
			i += 1
		} else if text[i] == text[0] {
			return strings.to_string(b), strings.trim_space(text[i + 1:]), true
		}
		strings.write_byte(&b, text[i])
	}
	return
}

// counted is a number of things: 1 file, 2 files.
counted :: proc(n: int, what: string) -> string {
	return fmt.tprintf("%d %s%s", n, what, "" if n == 1 else "s")
}

// kept is a text that outlasts the round or the call it came in, until drop.
kept :: proc(text: string) -> string {
	return strings.clone(text, runtime.heap_allocator())
}

drop :: proc(text: string) {
	delete(text, runtime.heap_allocator())
}

// clean is a text of others without what a terminal acts on or hides from the eye.
clean :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for r in strings.to_valid_utf8(text, "?", context.temp_allocator) {
		switch r {
		case '\n', '\t':
		case 0 ..< 0x20, 0x7f ..< 0xa0, 0x200b ..= 0x200f, 0x2028 ..= 0x202e, 0x2060 ..= 0x206f, 0xfeff, 0xe0000 ..= 0xe007f:
			continue
		}
		strings.write_rune(&b, r)
	}
	return strings.to_string(b)
}

// fenced puts a text of others for the model, cleaned, between two lines that it could not
// know of. what goes on from "What stands between them ...".
fenced :: proc(text, what: string) -> string {
	number := rand.uint64()
	return fmt.tprintf("What stands between the two lines with %016x %s\n<<< %016x\n%s\n>>> %016x", number, what, number, clean(text), number)
}

// shell_word is a text as one word of the shell that nc.sh runs.
shell_word :: proc(text: string) -> string {
	inside, _ := strings.replace_all(text, "'", `'\''`, context.temp_allocator)
	return fmt.tprintf("'%s'", inside)
}

// What a cell does by itself: each `every` is a Job. They take turns on the cell's one thread, so what they alone touch needs no lock.
Job :: struct {
	name:    string,
	run:     proc(),
	every:   time.Duration,
	// Or a setting, in seconds, read after each round.
	seconds: proc() -> int,
	due:     time.Tick,
	// In its own round, when again says the next one is.
	asked:   Maybe(time.Tick),
}

// Read atomically.
@(private)
leaving: bool
// Guards the rest.
@(private)
lock: sync.Mutex
@(private)
begun, over: bool
// Until when calls wait for on_start.
@(private)
patience: Maybe(time.Tick)
@(private)
moved: sync.Cond
@(private)
jobs: []Job
@(private)
running: ^Job

// ending is true once the cell is being turned off: what takes long looks now
// and then, and returns.
ending :: proc() -> bool {
	return sync.atomic_load(&leaving)
}

// off is what ending tells, for who takes a flag to stop by: programs.Options.cancel.
off :: proc() -> ^bool {
	return &leaving
}

// sleep waits, and is false when the cell is turned off meanwhile.
sleep :: proc(length: time.Duration) -> bool {
	sync.guard(&lock)
	return rest(time.tick_add(time.tick_now(), length))
}

// rest waits with the lock held. A wait that is woken for nothing goes on.
@(private)
rest :: proc(until: time.Tick) -> bool {
	for !ending() {
		left := time.tick_diff(time.tick_now(), until)
		if left <= 0 {
			return true
		}
		sync.cond_wait_with_timeout(&moved, &lock, left)
	}
	return false
}

// again brings a job forward, if it is not due sooner. In the job's own round it
// says when the next one is, later than usual too; the soonest said holds. The
// job is its procedure; a cell with a cell.json calls own.again, which has names.
again :: proc {
	again_run,
	again_named,
}

again_run :: proc(job: proc(), after: time.Duration = 0) {
	bring_forward("", job, after)
}

again_named :: proc(name: string, after: time.Duration = 0) {
	bring_forward(name, nil, after)
}

@(private)
bring_forward :: proc(name: string, run: proc(), after: time.Duration) {
	sync.guard(&lock)
	at := time.tick_add(time.tick_now(), after)
	for &j in jobs {
		if j.run != run if run != nil else j.name != name {
			continue
		}
		if &j == running {
			if before, asked := j.asked.?; !asked || time.tick_diff(at, before) > 0 {
				j.asked = at
			}
		} else if time.tick_diff(at, j.due) > 0 {
			j.due = at
		}
	}
	sync.cond_broadcast(&moved)
}

// serve is a cell's own thread, from when it is turned on: start, for which the
// calls wait, and then run, or the jobs.
serve :: proc(start, run: proc(), all: []Job) {
	{
		// start may ask for a job.
		sync.guard(&lock)
		jobs = all
		for &j in jobs {
			j.due = time.tick_now()
		}
	}
	if start != nil {
		start()
	}
	reached(&begun)
	free_all(context.temp_allocator)
	if run != nil {
		run()
	}
	for len(jobs) > 0 && round() {}
	reached(&over)
}

@(private)
reached :: proc(point: ^bool) {
	sync.guard(&lock)
	point^ = true
	sync.cond_broadcast(&moved)
}

@(private)
await :: proc(point: ^bool, until: time.Tick) -> bool {
	sync.guard(&lock)
	for !point^ {
		left := time.tick_diff(time.tick_now(), until)
		if left <= 0 {
			return false
		}
		sync.cond_wait_with_timeout(&moved, &lock, left)
	}
	return true
}

// round runs the job that is due first, at its time. It is false at the end.
@(private)
round :: proc() -> bool {
	j: ^Job
	{
		sync.guard(&lock)
		for {
			j = &jobs[0]
			for &other in jobs {
				if time.tick_diff(other.due, j.due) > 0 {
					j = &other
				}
			}
			if ending() {
				return false
			}
			left := time.tick_diff(time.tick_now(), j.due)
			if left <= 0 {
				break
			}
			sync.cond_wait_with_timeout(&moved, &lock, left)
		}
		running, j.asked = j, nil
	}
	j.run()
	every := j.every
	if j.seconds != nil {
		every = time.Duration(j.seconds()) * time.Second
	}
	free_all(context.temp_allocator)
	sync.guard(&lock)
	running = nil
	j.due = j.asked.? or_else time.tick_add(time.tick_now(), every)
	return true
}

@(private)
START_LIMIT :: 30 * time.Second
// How long what is under way has to end, of what nodecode gives a cell's stop.
@(private)
END_LIMIT :: 4 * time.Second

// started waits for on_start, which makes what the other parts use.
// The limit counts from the first call that waits: while on_start
// hangs, only the first ones are held up.
started :: proc() {
	{
		sync.guard(&lock)
		if patience == nil {
			patience = time.tick_add(time.tick_now(), START_LIMIT)
		}
	}
	if !await(&begun, patience.?) {
		fmt.panicf("the cell's on_start has not returned")
	}
}

// halt ends the thread. stop is called at once: it may be what lets a round end.
halt :: proc(stop: proc(), served: bool) {
	sync.atomic_store(&leaving, true)
	// stop's own time counts too.
	until := time.tick_add(time.tick_now(), END_LIMIT)
	{
		sync.guard(&lock)
		sync.cond_broadcast(&moved)
	}
	if stop != nil {
		stop()
	}
	if served {
		await(&over, until)
	}
}

// What follows is how the source that nodecode writes calls the parts.

// try_out takes the place of serve while a cell's examples are tried: no job and
// no loop runs.
try_out :: proc(start: proc()) {
	if start != nil {
		start()
	}
	reached(&begun)
	reached(&over)
}

// tell gives nodecode an answer, with a mark ahead for which kind it is.
tell :: proc(r: Reply) {
	context.allocator = context.temp_allocator
	text: string
	switch said in r {
	case string:
		text = said
	case Answer:
		if problem, is_problem := said.(Problem); is_problem {
			nc.result(fmt.tprintf("-%s", problem.text))
			return
		}
		text = said.(string) or_else ""
	case Prompt:
		nc.result(fmt.tprintf(`>{{"text":%s,"facts":%s}}`, quoted(said.text), quoted(said.facts)))
		return
	case Go:
		nc.result(fmt.tprintf(`@{{"text":%s,"session":%s}}`, quoted(said.said), quoted(said.session)))
		return
	}
	nc.result(fmt.tprintf("+%s", text))
}

read_call :: proc(text: string) -> Call {
	v, _ := wire.parse(text, false, context.temp_allocator)
	return {wire.str(v, "tool"), wire.str(v, "arguments")}
}

read_turn :: proc(text: string) -> Turn {
	t, _ := turn_of(text)
	return t
}

read_moment :: proc(text: string) -> Moment {
	return .Start if text == "start" else .Round
}
