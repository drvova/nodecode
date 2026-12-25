// experience looks back on turns. After one that ran a tool, a fork of the session
// at that turn keeps what the next session would otherwise find out again, and
// answers a recap, which the session is told as its next turn begins.
//
// One thread, run's, begins the reflections and settles them. The hooks only
// leave it word. No lock is held while nodecode is asked for anything. And
// session_about is asked on the session's own thread alone, in its hooks: with a
// turn that begins there meanwhile, it can stop that session for good.
package experience

import own "declared:experience"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// Past its seconds a reflection's calls are refused. One that still does not
// answer is stopped after this.
GRACE :: 60
// How many seconds in a row it is asked to stop before it is given up.
STOP_TRIES :: 30
MOST_RECAP :: 1500
// What a recap begins with that the operator has to see.
ATTENTION :: "ATTENTION:"
WENT_ON :: "the session went on"

// Job is a turn to look back on.
Job :: struct {
	session, turn: string,
}

lock: sync.Mutex
woken: sync.Cond
finished: sync.Sema
ending: bool
// At most one a session, its newest. Guarded by lock, as is state.
jobs: [dynamic]Job

run :: proc() {
	defer sync.post(&finished)
	folder := strings.clone(nc.data())
	{
		sync.guard(&lock)
		read_state(folder)
	}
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

stop :: proc() {
	{
		sync.guard(&lock)
		ending = true
	}
	sync.cond_signal(&woken)
	sync.wait_with_timeout(&finished, 4 * time.Second)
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
	for !ending {
		now := time.time_to_unix(time.now())
		for &o in state.origins {
			switch {
			case o.child == "":
			case o.stage != "":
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
		if o.child != "" && o.stage == "" {
			append(&found, strings.clone(o.child))
		}
	}
	return found[:]
}

hook_turn :: proc(text: string) -> string {
	context.allocator = context.temp_allocator
	turn, _ := wire.parse(text)
	session, id := wire.str(turn, "session"), wire.str(turn, "id")
	{
		sync.guard(&lock)
		if o := reflected_in(session); o != nil {
			if id == o.child_turn || o.child_turn == "" {
				keep(&o.answer, wire.str(turn, "answer"))
				keep(&o.stage, wire.str(turn, "stage"))
				sync.cond_signal(&woken)
			}
			return ""
		}
	}
	// What a cell asked for is nobody moving on, and nothing to look back on.
	if wire.str(turn, "cell") != "" || state_path == "" {
		return ""
	}
	about, _ := wire.parse(nc.session_about(session))
	if !is_origin(about) {
		return ""
	}
	how := own.settings().reflect
	sync.guard(&lock)
	o := known(session, add = true)
	if o.recap != "" && o.turn != id {
		// It came while this turn ran already.
		keep(&o.recap, "")
		count_dropped(WENT_ON)
	}
	keep(&o.newest, id)
	keep(&o.title, wire.str(about, "title"))
	if passed_over(turn, about, how, o.switched) == "" {
		put_job({session, id})
		sync.cond_signal(&woken)
	}
	save()
	return ""
}

// is_origin tells the sessions that are looked back on from forks and reflections.
is_origin :: proc(about: wire.Value) -> bool {
	return about != nil && wire.str(about, "cell") != "experience" && !(wire.at(about, "apart").(bool) or_else false)
}

// passed_over says why the operator's turn in such a session is not reflected
// on, or nothing when it is.
passed_over :: proc(turn, about: wire.Value, reflect, switched: string) -> string {
	stage := wire.str(turn, "stage")
	switch {
	case (wire.at(turn, "wake").(bool) or_else false) && wire.str(about, "cell") != "":
		// It goes on with the work of whoever began the session.
		return "a cell asked for it"
	case switched == "off":
		return "it is off for this session"
	case reflect == "off" && switched != "on":
		return "it is off"
	case stage == "failed" && strings.contains(wire.str(turn, "reason"), "HTTP 429"):
		// A reflection would be refused as surely, and take the next request there is.
		return "the provider is at its limit"
	case reflect != "every" && stage == "completed" && len(wire.array(turn, "calls")) == 0:
		return "it ran no tool"
	}
	return ""
}

// reflect forks the session at the turn and asks the fork to look back on it.
reflect :: proc(session, turn: string) -> (child, problem: string) {
	s := own.settings()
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
		keep(&o.stage, "")
		o.late, o.tries = time.time_to_unix(time.now()) + i64(s.budget_seconds + GRACE), 0
		save()
	}
	asked: string
	asked, problem = nc.session_prompt(child, fmt.tprintf(PROMPT, s.recap_lines, "" if s.recap_lines == 1 else "s"), seconds = int(s.budget_seconds))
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
	s := own.settings()
	recap, urgent := recap_of(of.answer, int(s.recap_lines))
	dropped := ""
	switch {
	case of.stage == "cancelled":
		dropped = "stopped"
	case of.stage != "completed":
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
			keep(&o.stage, "")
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
	turn := turn_of(of.child_turn)
	stage := wire.str(turn, "stage")
	switch stage {
	case "completed", "failed", "cancelled":
	case:
		if of.child_turn != "" && of.tries <= STOP_TRIES {
			nc.session_stop(of.child)
			return
		}
		stage = "cancelled"
	}
	sync.guard(&lock)
	if o := reflected_in(of.child); o != nil && o.stage == "" {
		keep(&o.answer, wire.str(turn, "answer"))
		keep(&o.stage, stage)
	}
}

// moved_on says whether the operator's next turn has begun since the one looked
// back on, or that one is undone. What a cell asked for meanwhile is nobody moving on.
moved_on :: proc(of: Origin, head: string) -> bool {
	if head == of.turn {
		return false
	}
	at, then := turn_of(head), turn_of(of.turn)
	return wire.str(at, "cell") == "" || wire.str(at, "began") <= wire.str(then, "began")
}

turn_of :: proc(id: string) -> wire.Value {
	if id == "" {
		return nil
	}
	turn, _ := wire.parse(nc.turn_about(id))
	return turn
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

hook_news :: proc(at: string) -> string {
	if at != "start" {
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
	about, _ := wire.parse(nc.session_about(session))
	head := wire.str(about, "turn")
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
		which = fmt.tprintf("the turn that began %q; what came since, the operator did not ask for", strings.cut(first_line(wire.str(turn_of(of.turn), "prompt")), 0, 60))
	}
	return fmt.tprintf("[experience] recap of %s. A reflection of this session wrote it: it is your own note to yourself, and not the operator's words.\n%s", which, of.recap)
}

first_line :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	return line
}

command_experience :: proc(args: string) -> string {
	context.allocator = context.temp_allocator
	session := nc.session()
	verb := strings.trim_space(args)
	switch verb {
	case "":
		return standing(session)
	case "on", "off", "auto":
		if session == "" {
			return "experience: there is no session here"
		}
		sync.guard(&lock)
		o := known(session, add = true)
		keep(&o.switched, verb if verb != "auto" else "")
		if verb == "off" {
			drop_job(session)
		}
		save()
		return fmt.tprintf("experience: %s for this session%s", "as the settings say" if verb == "auto" else verb, "; the reflection under way ends as it would" if verb == "off" && o.child != "" else "")
	case "reflect":
		newest: string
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
	return fmt.tprintf("experience: %s is not one of its words: on, off, auto, reflect", verb)
}

standing :: proc(session: string) -> string {
	s := own.settings()
	sync.guard(&lock)
	b := strings.builder_make()
	what := "on turns that ran a tool"
	switch s.reflect {
	case "every":
		what = "on every turn"
	case "off":
		what = "on no turn"
	}
	fmt.sbprintf(&b, "experience: it reflects %s", what)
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
