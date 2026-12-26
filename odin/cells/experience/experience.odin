// Looks back on each turn that ran a tool, in a fork of the session: it keeps what the next would find out again, and leaves you a recap.
//
// The session is told the recap as its next turn begins.
//
// One thread, work's, begins the reflections, settles them, and at the end
// stops those under way. The other parts only leave it word. No lock is held while
// nodecode is asked for anything. And cell.session is asked on the session's own
// thread alone, in turn_ended and told_now: with a turn that begins there meanwhile, it
// can stop that session for good.
package experience

import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

// Past its seconds a reflection's calls are refused. One that still does not
// answer is stopped after this.
GRACE :: 60
// How many seconds in a row it is asked to stop before it is given up.
STOP_TRIES :: 30
MOST_RECAP :: 1500
// What a recap begins with that the operator has to see.
ATTENTION :: "ATTENTION:"
WENT_ON :: "the session went on"

Reflect :: enum {
	Tools,
	Every,
	Off,
}

Settings :: struct {
	reflect:        Reflect    `default:"tools" doc:"turns that ran a tool or ended failed or stopped, every turn of the operator's, or none"`,
	recap:          bool       `default:"true" doc:"tell the session the recap with its next prompt"`,
	recap_lines:    int        `default:"1" minimum:"1" doc:"lines a recap may run to"`,
	provider:       string     `doc:"with model, what reflects instead of the session's own, whose cached context it then does not share"`,
	model:          string     `doc:"the reflection's model, beside provider"`,
	budget_seconds: int        `default:"300" minimum:"1" doc:"how long a reflection may call tools; then it answers with what it has"`,
	budget_calls:   Maybe(int) `minimum:"0" doc:"how many calls a reflection may make; without it, any"`,
	budget_tokens:  Maybe(int) `minimum:"1" doc:"tokens a reflection may spend, input and output, reads of the cache free; without it, any"`,
}

// Job is a turn to look back on.
Job :: struct {
	session, turn: string,
}

lock: sync.Mutex
woken: sync.Cond
// At most one a session, its newest. Guarded by lock, as is state.
jobs: [dynamic]Job

@(on = "start")
begin :: proc() {
	folder := nc.data()
	sync.guard(&lock)
	read_state(folder)
}

@(on = "run")
work :: proc() {
	context.allocator = context.temp_allocator
	for {
		free_all(context.temp_allocator)
		step, of, job := next()
		switch step {
		case .Leave:
			// Nothing bounds a reflection once the cell is off.
			for child in under_way() {
				nc.session_stop(child)
			}
			return
		case .Reflect:
			// Its turn may be undone by now: then there is nothing to look back on.
			reflect(job.session, job.turn)
		case .Settle:
			settle(of)
		case .Stop:
			end_late(of)
		}
	}
}

@(on = "stop")
leave :: proc() {
	sync.guard(&lock)
	sync.cond_signal(&woken)
}

Step :: enum {
	Leave,
	Reflect,
	Settle,
	Stop,
}

// next waits for something to do. What it returns is the caller's own.
next :: proc() -> (step: Step, of: Origin, job: Job) {
	sync.guard(&lock)
	for !cell.ending() {
		now := time.time_to_unix(time.now())
		for &o in state.origins {
			switch {
			case o.child == "":
			case o.stage != .Unknown:
				return .Settle, copied(o), {}
			case now >= o.late:
				o.late, o.tries = now + 1, o.tries + 1
				return .Stop, copied(o), {}
			}
		}
		for waiting, i in jobs {
			if o := known(waiting.session); o == nil || o.child == "" && !o.claimed {
				job = waiting
				job.session, job.turn = strings.clone(job.session), strings.clone(job.turn)
				delete_job(waiting)
				ordered_remove(&jobs, i)
				return .Reflect, {}, job
			}
		}
		sync.cond_wait_with_timeout(&woken, &lock, time.Second)
	}
	return
}

under_way :: proc() -> []string {
	sync.guard(&lock)
	found := make([dynamic]string)
	for o in state.origins {
		if o.child != "" && o.stage == .Unknown {
			append(&found, strings.clone(o.child))
		}
	}
	return found[:]
}

@(on = "turn")
turn_ended :: proc(turn: cell.Turn) {
	context.allocator = context.temp_allocator
	{
		sync.guard(&lock)
		if o := reflected_in(turn.session); o != nil {
			if turn.id == o.child_turn || o.child_turn == "" {
				keep(&o.answer, turn.answer)
				o.stage = turn.stage
				sync.cond_signal(&woken)
			}
			return
		}
	}
	// What a cell asked for is nobody moving on, and nothing to look back on.
	if turn.cell != "" {
		return
	}
	about := cell.session(turn.session)
	if !is_origin(about) {
		return
	}
	how := cell.settings(Settings).reflect
	sync.guard(&lock)
	o := known(turn.session, add = true)
	if o.recap != "" && o.turn != turn.id {
		// It came while this turn ran already.
		keep(&o.recap, "")
		count_dropped(WENT_ON)
	}
	keep(&o.newest, turn.id)
	keep(&o.title, about.title)
	if passed_over(turn, about, how, o.switched) == "" {
		put_job({turn.session, turn.id})
		sync.cond_signal(&woken)
	}
	save()
}

// is_origin tells the sessions that are looked back on from forks and reflections.
is_origin :: proc(about: cell.Session) -> bool {
	return about.id != "" && about.cell != "experience" && !about.apart
}

// passed_over says why the operator's turn in such a session is not reflected
// on, or nothing when it is.
passed_over :: proc(turn: cell.Turn, about: cell.Session, reflect: Reflect, switched: string) -> string {
	switch {
	case turn.wake && about.cell != "":
		// It goes on with the work of whoever began the session.
		return "a cell asked for it"
	case switched == "off":
		return "it is off for this session"
	case reflect == .Off && switched != "on":
		return "it is off"
	case turn.stage == .Failed && strings.contains(turn.reason, "HTTP 429"):
		// A reflection would be refused as surely, and take the next request there is.
		return "the provider is at its limit"
	case reflect != .Every && turn.stage == .Completed && len(turn.calls) == 0:
		return "it ran no tool"
	}
	return ""
}

// reflect forks the session at the turn and asks the fork to look back on it.
reflect :: proc(session, turn: string) -> (child, problem: string) {
	s := cell.settings(Settings)
	{
		sync.guard(&lock)
		o := known(session, add = true)
		if o.child != "" || o.claimed {
			return "", "a reflection on this session is under way"
		}
		o.claimed = true
	}
	provider, model := s.provider, s.model
	if provider == "" || model == "" {
		provider, model = "", ""
	}
	child, problem = nc.session_begin("a reflection", from = session, turn = turn, provider = provider, model = model, apart = true)
	{
		sync.guard(&lock)
		o := known(session, add = true)
		o.claimed = false
		if problem != "" {
			return
		}
		// Before its prompt, so that no call of its runs unheld.
		keep(&o.turn, turn)
		keep(&o.child, child)
		keep(&o.child_turn, "")
		o.stage = .Unknown
		o.late, o.tries = time.time_to_unix(time.now()) + i64(s.budget_seconds + GRACE), 0
		save()
	}
	asked: string
	asked, problem = nc.session_prompt(child, fmt.tprintf(PROMPT, s.recap_lines, "" if s.recap_lines == 1 else "s"), seconds = s.budget_seconds)
	sync.guard(&lock)
	if o := reflected_in(child); o != nil {
		keep(&o.child_turn, asked)
		if problem != "" {
			keep(&o.child, "")
		}
		save()
	}
	return
}

// settle takes a reflection that ended off the list. Its recap waits for the
// session's next turn, unless the operator had one meanwhile. One that runs at
// this moment is seen as it ends.
settle :: proc(of: Origin) {
	s := cell.settings(Settings)
	recap, urgent := recap_of(of.answer, s.recap_lines)
	dropped := ""
	switch {
	case of.stage == .Cancelled:
		dropped = "stopped"
	case of.stage != .Completed:
		dropped = "failed"
	case !s.recap:
		dropped = "recaps are off"
	case recap == "":
		dropped = "nothing said"
	case of.newest != of.turn:
		dropped = WENT_ON
	}
	{
		sync.guard(&lock)
		if o := reflected_in(of.child); o != nil {
			keep(&o.child, "")
			keep(&o.child_turn, "")
			o.stage = .Unknown
			keep(&o.answer, "")
			if dropped == "" {
				keep(&o.recap, recap)
				keep(&o.last, recap)
			}
		}
		if dropped != "" {
			count_dropped(dropped)
		}
		save()
	}
	if dropped == "" && urgent {
		nc.notice(fmt.tprintf("[experience] %s: %s", of.title, recap), .Warning)
	}
}

// end_late stops a reflection past its time, or one whose nodecode ended. Its
// end may have come while nobody listened.
end_late :: proc(of: Origin) {
	turn := cell.turn(of.child_turn)
	#partial switch turn.stage {
	case .Completed, .Failed, .Cancelled:
	case:
		if of.child_turn != "" && of.tries <= STOP_TRIES {
			nc.session_stop(of.child)
			return
		}
		turn.stage = .Cancelled
	}
	sync.guard(&lock)
	if o := reflected_in(of.child); o != nil && o.stage == .Unknown {
		keep(&o.answer, turn.answer)
		o.stage = turn.stage
	}
}

// moved_on says whether the operator's next turn has begun since the one looked
// back on, or that one is undone. What a cell asked for meanwhile is nobody moving on.
moved_on :: proc(of: Origin, head: string) -> bool {
	if head == of.turn {
		return false
	}
	at, then := cell.turn(head), cell.turn(of.turn)
	return at.cell == "" || at.began <= then.began
}

// recap_of is an answer's first lines, without the word that says it is urgent.
recap_of :: proc(answer: string, most: int) -> (recap: string, urgent: bool) {
	rest := strings.trim_space(answer)
	if strings.has_prefix(rest, ATTENTION) {
		rest, urgent = rest[len(ATTENTION):], true
	}
	lines := make([dynamic]string)
	for line in strings.split_lines_iterator(&rest) {
		if text := strings.trim_space(line); text != "" && len(lines) < most {
			append(&lines, text)
		}
	}
	recap = strings.join(lines[:], "\n")
	if strings.rune_count(recap) > MOST_RECAP {
		recap = fmt.tprintf("%s…", strings.cut(recap, 0, MOST_RECAP - 1))
	}
	return
}

@(on = "news")
told_now :: proc(at: cell.Moment) -> string {
	if at != .Start {
		return ""
	}
	context.allocator = context.temp_allocator
	session := nc.session()
	of: Origin
	{
		sync.guard(&lock)
		o := known(session)
		if o == nil || o.recap == "" {
			return ""
		}
		of = copied(o^)
		// Told once: from here on it stands in the session.
		keep(&o.recap, "")
	}
	head := cell.session(session).turn
	stale := moved_on(of, head)
	{
		sync.guard(&lock)
		if stale {
			count_dropped(WENT_ON)
		} else {
			state.told += 1
		}
		save()
	}
	if stale {
		return ""
	}
	which := "the turn above"
	if head != of.turn {
		which = fmt.tprintf("the turn that began %q; what came since, the operator did not ask for", strings.cut(first_line(cell.turn(of.turn).prompt), 0, 60))
	}
	return fmt.tprintf("[experience] recap of %s. A reflection of this session wrote it: it is your own note to yourself, and not the operator's words.\n%s", which, of.recap)
}

first_line :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	return line
}

// Looks back on the last turn of this session now.
// example: -> no turn of yours has ended here
@(command = "experience reflect")
reflect_now :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	session, newest := nc.session(), ""
	{
		sync.guard(&lock)
		if o := known(session); o != nil {
			newest = strings.clone(o.newest)
		}
	}
	if newest == "" {
		return "experience: no turn of yours has ended here since the cell was turned on"
	}
	child, problem := reflect(session, newest)
	if problem != "" {
		return fmt.tprintf("experience: %s", problem)
	}
	return fmt.tprintf("experience: %s looks back on the last turn; if it has ended by your next prompt, its recap comes with that", child)
}

Switch :: enum {
	On,
	Off,
	Auto,
}

// Shows what reflections there were, or says whether there are to be any for this session.
// how: auto is as the settings say
// example: -> it reflects on turns that ran a tool · recaps: 0 told
// example: on -> there is no session here
// wrong: sideways -> how must be on, off or auto
@(command = "experience")
show :: proc(how: Maybe(Switch)) -> cell.Answer {
	context.allocator = context.temp_allocator
	session := nc.session()
	to, switched := how.?
	if !switched {
		return standing(session)
	}
	if session == "" {
		return "experience: there is no session here"
	}
	SAID := [Switch]string{.On = "on", .Off = "off", .Auto = "as the settings say"}
	sync.guard(&lock)
	o := known(session, add = true)
	keep(&o.switched, SAID[to] if to != .Auto else "")
	if to == .Off {
		drop_job(session)
	}
	save()
	return fmt.tprintf("experience: %s for this session%s", SAID[to], "; the reflection under way ends as it would" if to == .Off && o.child != "" else "")
}

standing :: proc(session: string) -> string {
	s := cell.settings(Settings)
	sync.guard(&lock)
	b := strings.builder_make()
	WHEN := [Reflect]string{.Tools = "on turns that ran a tool", .Every = "on every turn", .Off = "on no turn"}
	fmt.sbprintf(&b, "experience: it reflects %s", WHEN[s.reflect])
	o := known(session)
	if o != nil && o.switched != "" {
		fmt.sbprintf(&b, " · %s for this session", o.switched)
	}
	fmt.sbprintf(&b, " · recaps: %d told", state.told)
	waiting := 0
	for each in state.origins {
		waiting += int(each.recap != "")
	}
	if waiting > 0 {
		fmt.sbprintf(&b, ", %d waiting for a prompt", waiting)
	}
	for each in state.dropped {
		fmt.sbprintf(&b, ", %d dropped (%s)", each.count, each.why)
	}
	if o != nil && o.child != "" {
		fmt.sbprintf(&b, "\nunder way: %s", o.child)
	}
	if o != nil && o.last != "" {
		fmt.sbprintf(&b, "\nthe last recap here: %s", o.last)
	}
	return strings.to_string(b)
}
