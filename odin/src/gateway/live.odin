package gateway

import "../../sdk/nc"
import "../engine"
import "../history"
import "../home"
import "../http"
import "../organism"
import "../store"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// A session nobody follows and nothing runs in is let out of memory after this.
IDLE_LIMIT :: 30 * time.Second
// How long an ended background evaluation waits for the others, so that one
// turn hears of all of them.
WAKE_WAIT :: 2 * time.Second

// Live is a session in memory, with a thread that runs its turns.
Live :: struct {
	g:            ^Gateway,
	past:         ^history.Session,
	conversation: engine.Session,
	seat:         ^organism.Seat,
	cancel:       http.Cancel,
	// Commands and followers that hold it. Guarded by Gateway.lock.
	users:        int,

	// One prompt is admitted at a time, so that the log has them in order.
	admission:    sync.Mutex,
	// Held while a turn runs, or while anything else reads or moves the conversation.
	work:         sync.Mutex,
	// The provider's settings are to be read again before the next turn. Guarded by work.
	stale:        bool,
	// What the provider's settings were last read for, and which catalog was
	// there. Guarded by work.
	now:          history.Target,
	catalog:      int,

	// Guards the rest.
	lock:         sync.Mutex,
	// The default model as it was when the session was first resolved.
	base:         history.Target,
	changed:      sync.Cond,
	followers:    [dynamic]Follower,
	queue:        [dynamic]Prompt,
	// Whether a prompt in the queue is to cut in. Read atomically by the turn.
	steered:      bool,
	// The turn that runs, from when its prompt is taken until its end is in the log.
	running:      string,
	// The same, until everything after the end is done too.
	working:      bool,
	// Whether its end was told.
	told:         bool,
	// The running turn is to be undone if it ends with nothing said.
	retract:      bool,
	// What the answer under way has said so far, for who comes in the middle.
	said:         strings.Builder,
	thought:      strings.Builder,
	used_at:      time.Tick,
	// Ends the request that names the session.
	naming:       http.Cancel,
	// Ends the request beside the conversation, and whether there is one.
	beside:       http.Cancel,
	asked_beside: bool,
	// What a fork's last call does, in a line.
	step:         string,
	// How the last turn ended. Guarded by work.
	ending:       engine.Ending,
	problem:      string,
	// The limits that were said to be near. The turn's thread alone has it.
	near:         bit_set[Limit],
	// Until when the turn waits for a limit to end; zero when it does not.
	resting:      time.Time,
}

@(private)
Follower :: struct {
	peer:     ^Peer,
	sequence: int,
}

@(private)
Prompt :: struct {
	using waiting: history.Waiting,
	steer:         bool,
	// How long its calls run; 0 is without end. A restart forgets it.
	seconds:       int,
}

// find is the session with that id, loaded if need be. The caller lets it go.
@(private)
find :: proc(g: ^Gateway, id: string) -> (live: ^Live, problem: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&g.lock)
	if sync.atomic_load(&g.stopping) {
		return nil, "nodecode is stopping"
	}
	if live = g.sessions[id]; live == nil {
		past: ^history.Session
		if past, problem = history.open(g.log, id); problem != "" {
			return nil, problem
		}
		if !os.is_directory(past.folder) {
			return nil, fmt.aprintf("the folder of %s, %s, is not there", id, past.folder)
		}
		if live, problem = enliven(g, past); problem != "" {
			return nil, problem
		}
	}
	live.users += 1
	return
}

// hold puts a session that history just made among the others. With `at` it
// works in that folder while it is held, and not in its own. The caller lets it go.
@(private)
hold :: proc(g: ^Gateway, past: ^history.Session, at := "") -> (live: ^Live, problem: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&g.lock)
	if sync.atomic_load(&g.stopping) {
		return nil, "nodecode is stopping"
	}
	if live, problem = enliven(g, past, at); problem == "" {
		live.users += 1
	}
	return
}

@(private)
let_go :: proc(live: ^Live) {
	{
		sync.guard(&live.lock)
		live.used_at = time.tick_now()
	}
	// Last: with no users the session may be gone at any moment.
	sync.guard(&live.g.lock)
	live.users -= 1
}

// enliven loads a session and starts its thread. The caller holds the gateway's lock.
@(private)
enliven :: proc(g: ^Gateway, past: ^history.Session, at := "") -> (live: ^Live, problem: string) {
	live = new(Live)
	live.g, live.past = g, past
	live.used_at = time.tick_now()
	s := &live.conversation
	s.folder = at if at != "" else past.folder
	s.evaluate = organism.eval
	s.cancel, s.steered = &live.cancel, &live.steered
	// A gateway outlives many edits of the config, so each session reads its own.
	h, home_problem := home.open(g.root)
	if home_problem == "" {
		// The key, and the models behind this one, are read as a turn begins.
		p: home.Provider
		p, home_problem = home.described(h)
		live.base = {provider = p.id, model = p.model}
		s.instructions = home.instructions(h, s.folder)
	}
	live.stale = true
	if at != "" {
		past.why_not = "it worked in a copy that is gone"
	} else if !home.captures(h) {
		past.why_not = "workspace.captures is off in config.jsonc"
	} else {
		history.use_copies(past, g.root, &live.cancel.stopped)
	}
	live.seat = organism.sit(g.body, s.folder, {data = live, set_state = keep_state, recall = recall, window = window, drop = drop, request = request_of_session}, &live.cancel.stopped, past.id)
	s.seat = live.seat
	if past.apart {
		organism.fork(live.seat)
	}
	if problem = remember(live); problem != "" {
		return
	}
	waiting: []history.Waiting
	if waiting, problem = history.queued(past); problem != "" {
		return
	}
	for prompt in waiting {
		append(&live.queue, Prompt{waiting = prompt})
	}
	// Already, so that nobody finds a cut turn's session at rest.
	live.running = past.turn
	live.working = past.turn != ""
	past.watch, past.watcher = on_events, live
	g.sessions[past.id] = live
	sys.apart(live, run_session)
	return
}

// remember reads the conversation and its state from the log.
@(private)
remember :: proc(live: ^Live) -> (problem: string) {
	state: map[string]string
	if state, problem = history.load(live.past, &live.conversation); problem == "" {
		organism.restore(live.seat, state)
	}
	return
}

@(private)
keep_state :: proc(data: rawptr, key, value: string) -> (problem: string) {
	return history.set_state((^Live)(data).past, key, value)
}

@(private)
recall :: proc(data: rawptr, kind: nc.Recall, text: string, seq, limit: int) -> (found, problem: string) {
	past := (^Live)(data).past
	switch kind {
	case .Session:
		return history.recall(past, text, seq, limit)
	case .Entry:
		return history.entry(past, seq)
	case .Everywhere:
		return history.search(past, text, limit)
	}
	return "", "there is no such recall"
}

@(private)
window :: proc(data: rawptr) -> string {
	return engine.listing(&(^Live)(data).conversation)
}

@(private)
drop :: proc(data: rawptr, first, last: int, keep: []int, note: string) -> (told, problem: string) {
	return engine.drop(&(^Live)(data).conversation, first, last, keep, note)
}

@(private)
quiet :: proc(live: ^Live) -> bool {
	running, _ := organism.background(live.seat)
	sync.guard(&live.lock)
	return !live.working && !live.asked_beside && running == 0
}

// run_session is a session's thread: it takes up a turn that was cut off, then
// runs what is asked, and wakes the model when background work ends.
@(private)
run_session :: proc(live: ^Live) {
	g := live.g
	resume_errands(live)
	switch {
	case live.past.turn == "":
	case history.is_fork(live.past.id) && history.prompted(live.past) == 1:
		// The call that waited for its answer went with the process.
		sync.guard(&live.work)
		history.refuse(live.past, "", "the organism stopped, and with it the call that waited for this fork")
		sync.guard(&live.lock)
		live.running, live.working = "", false
	case:
		turn := live.past.turn
		run(live, {}, false)
		tell_cells(live, turn)
		end_errand(live)
	}
	news: time.Tick
	for {
		free_all(context.temp_allocator)
		background, ended := organism.background(live.seat)
		prompt: Prompt
		wake, idle: bool
		{
			sync.guard(&live.lock)
			if sync.atomic_load(&g.stopping) {
				return
			}
			if ended == 0 {
				news = {}
			} else if news == {} {
				news = time.tick_now()
			}
			switch {
			case len(live.queue) > 0:
				prompt = live.queue[0]
				ordered_remove(&live.queue, 0)
				sync.atomic_store(&live.steered, len(live.queue) > 0 && live.queue[0].steer)
			case ended > 0 && (background == 0 || time.tick_since(news) > WAKE_WAIT):
				wake = true
				prompt.origin = {turn = history.new_turn(), wake = true}
				prompt.text = "[a background evaluation ended]"
			case len(live.followers) == 0 && background == 0 && time.tick_since(live.used_at) > IDLE_LIMIT:
				idle = true
			case:
				// An evaluation's end cannot be signalled: it may be a crash on a thread
				// that can run nothing any more.
				sync.cond_wait_with_timeout(&live.changed, &live.lock, 50 * time.Millisecond if background > 0 || ended > 0 else 10 * time.Second)
				continue
			}
			if !idle {
				live.running, live.working, live.retract = prompt.origin.turn, true, false
				http.ready(&live.cancel)
			}
		}
		if idle {
			id := strings.clone(live.past.id, context.temp_allocator)
			if unload(live) {
				take_down(g, .Session, id)
				return
			}
			continue
		}
		run(live, prompt, wake)
		tell_cells(live, prompt.origin.turn)
		end_errand(live)
	}
}

@(private)
run :: proc(live: ^Live, prompt: Prompt, wake: bool) {
	sync.guard(&live.work)
	observer := engine.Observer{data = live, part = on_part, notice = on_notice, retry = on_retry, barred = on_request, voided = on_voided, waiting = on_waiting}
	ending: engine.Ending
	hide_secrets(live.g)
	target := prompt.origin.target if prompt.origin.turn != "" else live.past.asked
	problem := resolve(live, wanted(live, target))
	live.told = false
	if prompt.origin.turn != "" && live.past.turn != "" {
		// The turn before could not be ended in the log. Nothing goes behind it until it is.
		_, why := history.refuse(live.past, "", "its end could not be saved")
		if live.past.turn != "" {
			problem = why
		}
	}
	switch {
	case prompt.origin.turn != "" && live.past.turn != "":
		ending = .Failed
	case problem != "":
		live.past.next = prompt.origin
		ending, problem = history.refuse(live.past, prompt.text, problem)
	case prompt.origin.turn == "":
		ending, problem = history.resume(live.past, observer)
	case:
		b := strings.builder_make(context.temp_allocator)
		if ended := organism.finished(live.seat); ended != "" {
			fmt.sbprintf(&b, "<harness kind=\"background\">\n%s</harness>", ended)
		}
		if standing := standing_text(live.g); standing != "" {
			fmt.sbprintf(&b, "%s<harness kind=\"notices\">\n%s</harness>", "\n" if strings.builder_len(b) > 0 else "", standing)
		}
		if words, _ := history.unheard(live.past); len(words) > 0 {
			fmt.sbprintf(&b, "%s<harness kind=\"session\">\n%s\n</harness>", "\n" if strings.builder_len(b) > 0 else "", strings.join(words, "\n", context.temp_allocator))
		}
		if news := engine.news(&live.conversation, "start", observer); news != "" {
			fmt.sbprintf(&b, "%s%s", "\n" if strings.builder_len(b) > 0 else "", news)
		}
		if prompt.facts != "" {
			fmt.sbprintf(&b, "%s%s", "\n" if strings.builder_len(b) > 0 else "", prompt.facts)
		}
		aside := strings.clone(strings.to_string(b))
		if prompt.seconds > 0 {
			live.conversation.deadline = time.tick_add(time.tick_now(), time.Duration(prompt.seconds) * time.Second)
		}
		defer if prompt.seconds > 0 {
			live.conversation.deadline = {}
		}
		live.conversation.waits = prompt.seconds == 0 && may_wait(live, prompt.origin)
		defer live.conversation.waits = false
		live.past.next = prompt.origin
		ending, problem = history.run(live.past, prompt.text, aside, prompt.images, observer)
	}
	{
		// Whoever stopped the turn did not stop what follows it: the cells' turn,
		// and an undo, which has files to put back.
		sync.guard(&live.lock)
		if !sync.atomic_load(&live.g.stopping) {
			http.ready(&live.cancel)
		}
	}
	// A key may have expired, or the settings been put right since.
	live.stale = ending == .Failed
	live.ending, live.problem = ending, problem
	messages := live.conversation.messages
	retract: bool
	{
		sync.guard(&live.lock)
		retract = live.retract && ending == .Cancelled && len(messages) > 0 && messages[len(messages) - 1].role == .User
	}
	if retract {
		if _, _, undo_problem := history.undo(live.past); undo_problem == "" {
			remember(live)
		}
	} else {
		history.find_changes(live.past, &live.g.stopping)
	}
	sync.guard(&live.lock)
	if !live.told && !sync.atomic_load(&live.g.stopping) {
		// The log would not take it, so it comes at no place in it.
		b := strings.builder_make(context.temp_allocator)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "detail", problem)
		strings.write_byte(&b, '}')
		failure := fact(live.past.id, {turn = live.running}, history.FAILED, strings.to_string(b), prompt.origin.command)
		broadcast(live, fmt.tprintf(`{{"type":"session_stream_event","frame":%s}}`, failure))
		turn_ended(live.g, live.past.id, live.running, problem)
		pop_end(live, history.FAILED, problem)
	}
	live.running, live.working = "", false
	live.used_at = time.tick_now()
}

// hide_secrets has the results of the coming turn hidden as the settings say now.
@(private)
hide_secrets :: proc(g: ^Gateway) {
	context.allocator = context.temp_allocator
	h, problem := home.open(g.root)
	organism.hide_secrets(problem != "" || home.is_on(h, true, "general", "hide_secrets"))
	home.note_secrets(h)
}

// unload lets a session out of memory unless somebody came for it meanwhile.
@(private)
unload :: proc(live: ^Live) -> bool {
	g := live.g
	sync.guard(&g.lock)
	if live.users > 0 || !organism.leave(live.seat) {
		return false
	}
	delete_key(&g.sessions, live.past.id)
	history.close(live.past)
	strings.builder_destroy(&live.said)
	strings.builder_destroy(&live.thought)
	delete(live.followers)
	delete(live.queue)
	delete(live.step)
	free(live)
	return true
}

// broadcast sends a payload to everyone who follows. The caller holds the lock.
@(private)
broadcast :: proc(live: ^Live, payload: string, cursor := 0, durable := false) {
	for &follower in live.followers {
		follower.sequence += 1
		send(follower.peer, frame(live.past.id, payload, follower.sequence, cursor, durable))
	}
}

// on_events tells of what was just stored.
@(private)
on_events :: proc(data: rawptr, events: []store.Event) {
	live := (^Live)(data)
	context.allocator = runtime.heap_allocator()
	sync.guard(&live.lock)
	for event in events {
		switch event.kind {
		case history.STARTED:
			if history.prompted(live.past) == 1 && !history.is_fork(live.past.id) && live.past.cell == "" && live.past.errand == "" {
				name_later(live.g, live.past.id, words_of(live.g, live.past.id, event.text))
			}
		case history.CALL:
			if history.is_fork(live.past.id) {
				about, _ := wire.parse(event.payload, false, context.temp_allocator)
				title, _ := call_title(wire.str(about, "name"), event.text)
				delete(live.step)
				live.step = strings.clone(history.line_of(title, 60))
			}
		case history.ANSWER:
			strings.builder_reset(&live.said)
			strings.builder_reset(&live.thought)
		case history.COMPLETED, history.FAILED, history.CANCELLED:
			strings.builder_reset(&live.said)
			strings.builder_reset(&live.thought)
			// Before it is told: who waited for the end may ask for more at once.
			live.running, live.told = "", true
			turn_ended(live.g, live.past.id, event.turn)
		case history.HEAD_MOVED:
			broadcast(live, typed("session_resync_required", live.past.id))
		case history.TITLE:
			// A name taken back leaves the first prompt's.
			broadcast(live, typed("session_titled", live.past.id, {"title", history.title(live.past)}))
		}
		told := make([dynamic]string, context.temp_allocator)
		facts(&told, live.past.id, event)
		for text in told {
			broadcast(live, fmt.tprintf(`{{"type":"session_stream_event","frame":%s}}`, text), event.seq, true)
		}
		switch event.kind {
		case history.COMPLETED, history.FAILED, history.CANCELLED:
			pop_end(live, event.kind, event.text)
		}
	}
}

@(private)
on_part :: proc(data: rawptr, kind: engine.Part_Kind, text: string) {
	live := (^Live)(data)
	sync.guard(&live.lock)
	switch kind {
	case .Text:
		strings.write_string(&live.said, text)
		broadcast(live, delta(live.running, "text", text))
	case .Thinking:
		strings.write_string(&live.thought, text)
		broadcast(live, delta(live.running, "reasoning", text))
	case .Call:
	}
}

@(private)
on_voided :: proc(data: rawptr) {
	live := (^Live)(data)
	sync.guard(&live.lock)
	strings.builder_reset(&live.said)
	strings.builder_reset(&live.thought)
	broadcast(live, delta(live.running, "stream_reset", ""))
}

// on_retry is a note that also says in numbers what its text does, for a client
// that counts down.
@(private)
on_retry :: proc(data: rawptr, r: engine.Retry) {
	live := (^Live)(data)
	sync.guard(&live.lock)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "type", "organism.note")
	wire.str_member(&b, "session_id", live.past.id)
	wire.str_member(&b, "text", fmt.tprintf("%s; trying again in %.1fs (%d of %d)", r.why, time.duration_seconds(r.wait), r.count, r.of))
	wire.member(&b, "retry")
	strings.write_byte(&b, '{')
	wire.str_member(&b, "why", r.why)
	wire.raw_member(&b, "wait_ms", fmt.tprint(i64(time.duration_milliseconds(r.wait))))
	wire.raw_member(&b, "count", fmt.tprint(r.count))
	wire.raw_member(&b, "of", fmt.tprint(r.of))
	strings.write_string(&b, "}}")
	broadcast(live, strings.to_string(b))
}

// may_wait says whether a turn may hold the session until a limit ends.
@(private)
may_wait :: proc(live: ^Live, origin: history.Origin) -> bool {
	if origin.cell != "" || live.past.cell != "" || history.is_fork(live.past.id) {
		return false
	}
	context.allocator = context.temp_allocator
	h, problem := home.open(live.g.root)
	return problem == "" && home.is_on(h, false, "limits", "wait_for_reset")
}

// on_waiting is a note that also says when it is over, for a client whose line
// shows it.
@(private)
on_waiting :: proc(data: rawptr, until: time.Time) {
	live := (^Live)(data)
	sync.guard(&live.lock)
	live.resting = until
	if until == {} {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "type", "organism.note")
	wire.str_member(&b, "session_id", live.past.id)
	wire.str_member(&b, "text", rests(until))
	wire.raw_member(&b, "until_ms", fmt.tprint(time.to_unix_nanoseconds(until) / 1_000_000))
	strings.write_byte(&b, '}')
	broadcast(live, strings.to_string(b))
}

rests :: proc(until: time.Time) -> string {
	return fmt.tprintf("limit reached; goes on at %s", engine.clock_text(until))
}

@(private)
on_notice :: proc(data: rawptr, text: string) {
	live := (^Live)(data)
	sync.guard(&live.lock)
	broadcast(live, typed("organism.note", live.past.id, {"text", text}))
}
