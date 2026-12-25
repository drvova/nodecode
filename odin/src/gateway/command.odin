package gateway

import "../commands"
import "../engine"
import "../history"
import "../home"
import "../http"
import "../organism"
import "../release"
import "../store"
import "../sys"
import "../wire"
import "core:encoding/base64"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// The commands, with the Lisp gateway's answers and codes. create_session,
// list_sessions, list_commands, list_kept, list_models, list_turns, list_prompts, export,
// select_model, previous_model, select_effort, organism, usage, overview, list_generations,
// way_back, go_back, list_settings, change_setting, reset_settings, list_cells, list_context,
// list_logins, save_login, use_login, drop_login,
// add_cell, web, link, channels, channel_form, channel_setup, slash and
// stop_beside are this port's own: the Lisp gateway has HTTP routes for what they do, or nothing.

@(private)
Status :: enum {
	accepted,
	queued,
	rejected,
}

// Answer is a command's result. response is the inside of a JSON object.
@(private)
Answer :: struct {
	status:                  Status,
	code, message, response: string,
}

// About is which command a result is of.
@(private)
About :: struct {
	command, correlation, session, kind: string,
}

@(private)
rejected :: proc(code, message: string) -> Answer {
	return {.rejected, code, message, ""}
}

@(private)
accepted :: proc(message: string, response := "") -> Answer {
	return {.accepted, "ok", message, response}
}

// refusal is the frame for a line that is no command.
refusal :: proc(message: string, code := "invalid_command", session := "") -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"type":"sync_protocol_error"`)
	if session != "" {
		wire.str_member(&b, "session_id", session)
	}
	wire.str_member(&b, "code", code)
	wire.str_member(&b, "message", message)
	wire.raw_member(&b, "permanent", "false")
	strings.write_byte(&b, '}')
	return frame("", strings.to_string(b))
}

@(private)
hello :: proc(g: ^Gateway) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"type":"gateway_connect_ack","protocol":%d,"pid":%d`, PROTOCOL, os.get_pid())
	wire.str_member(&b, "version", g.version)
	warning := g.warning
	if said := release.standing(&g.releases); said != "" {
		warning = fmt.tprintf("%s%s%s", warning, "\n" if warning != "" else "", said)
	}
	if warning != "" {
		wire.str_member(&b, "warning", warning)
	}
	strings.write_byte(&b, '}')
	return frame("", strings.to_string(b))
}

@(private)
obey :: proc(peer: ^Peer, line: string) {
	command, ok := wire.parse(line, false, context.temp_allocator)
	kind := wire.str(command, "type")
	switch {
	case !ok || !wire.is_object(command):
		send(peer, refusal("a command is one JSON object"))
		return
	case kind == "":
		send(peer, refusal("type must be a non-empty string"))
		return
	case kind == "set_session_subscriptions":
		subscribe(peer, command)
		return
	}
	id := wire.str(command, "command_id")
	correlation := wire.str(command, "correlation_id")
	if correlation == "" {
		correlation = id
	}
	session := wire.str(command, "session_id")
	if session == "" {
		session = wire.str(command, "request", "session_id")
	}
	answer: Answer
	switch kind {
	case "create_session":
		answer = create_session(peer.g, &session, wire.str(command, "cwd"))
	case "list_sessions":
		answer = list_sessions(peer.g, wire.str(command, "cwd"))
	case "preview_session":
		answer = preview_session(peer.g, session)
	case "search_sessions":
		answer = search_sessions(peer.g, wire.str(command, "words"))
	case "list_commands":
		folder: string
		if session != "" {
			live, problem := find(peer.g, session)
			if problem != "" {
				answer = rejected("unknown_session", problem)
				break
			}
			defer let_go(live)
			folder = live.past.folder
		}
		answer = list_commands(peer.g, folder)
	case "list_models":
		answer = list_models(peer.g)
	case "list_logins":
		answer = list_logins(peer.g, wire.str(command, "provider"))
	case "save_login", "use_login", "drop_login":
		answer = change_login(peer.g, kind, command)
	case "reread_logins":
		// Another program of the home's changed them, as `login` does.
		home.keys_changed()
		answer = accepted("logins", `"text":"signed in"`)
	case "list_prompts":
		answer = list_prompts(peer.g.log)
	case "organism":
		name, _, args := strings.partition(wire.str(command, "line"), " ")
		seat := organism.sit(peer.g.body, wire.str(command, "cwd"))
		defer organism.leave(seat)
		if known, there := commands.named(name); !there || SLASHES[known].keeps == nil {
			answer = rejected("unknown_command", fmt.tprintf("the organism has no %q to do", name))
		} else if said, done := SLASHES[known].keeps(seat, strings.trim_space(args)); done {
			answer = answered(said)
		} else {
			answer = rejected("not_done", said)
		}
	case "usage":
		answer = usage_page(peer.g, wire.str(command, "range"), session)
	case "overview":
		answer = facts_answer(overview(peer.g, session), "")
	case "list_generations":
		answer = list_generations(peer.g)
	case "way_back":
		answer = way_back(peer.g, wire.integer(command, "number"))
	case "go_back":
		answer = go_back(peer.g, wire.integer(command, "number"))
	case "list_settings":
		answer = list_settings(peer.g)
	case "change_setting":
		answer = change_setting(peer.g, wire.str(command, "setting"), wire.at(command, "text"))
	case "reset_settings":
		answer = reset_settings(peer.g)
	case "web":
		answer = web_page(peer.g, wire.str(command, "cwd"), wire.str(command, "line"))
	case "channels":
		answer = channels(peer.g, wire.str(command, "line"))
	case "channel_form":
		answer = channel_form(peer.g, wire.str(command, "name"))
	case "channel_setup":
		answer = channel_setup(peer.g, wire.str(command, "name"), wire.at(command, "secrets"))
	case "link":
		answer = link_page(peer.g, wire.str(command, "line"))
	case "list_cells":
		answer = list_cells(peer.g)
	case "add_cell":
		answer = add_cell(peer.g, wire.str(command, "name"), wire.str(command, "commit"))
	case "answer_question":
		answer = answer_question(peer.g, wire.str(command, "question_id"), session, wire.str(command, "answer"))
	case "start_turn", "steer_turn", "withdraw_prompt", "cancel_turn", "list_execs", "interrupt_exec", "navigate_checkpoint", "get_state", "slash", "stop_beside", "select_model", "previous_model", "select_effort", "list_turns", "list_context", "list_kept", "export":
		if session == "" {
			answer = rejected("invalid_request", "session_id is required")
			break
		}
		live, problem := find(peer.g, session)
		if problem != "" {
			answer = rejected("unknown_session", problem)
			break
		}
		defer let_go(live)
		if question, is_beside := beside_question(kind, command); is_beside {
			if answer = ask_beside(peer, {id, correlation, session, kind}, question); answer.status == .accepted {
				// Its result comes with the model's answer.
				return
			}
			break
		}
		answer = obeyed(live, kind, command, id)
	case:
		send(peer, refusal(fmt.tprintf("%s is not a command", kind)))
		return
	}
	tell_result(peer, {id, correlation, session, kind}, answer)
}

@(private)
tell_result :: proc(peer: ^Peer, about: About, answer: Answer) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"type":"gateway_turn_command_result","result":{`)
	wire.str_member(&b, "command_id", about.command)
	wire.str_member(&b, "correlation_id", about.correlation)
	wire.str_member(&b, "session_id", about.session)
	wire.str_member(&b, "command", about.kind)
	wire.str_member(&b, "status", fmt.tprint(answer.status))
	wire.str_member(&b, "code", answer.code)
	wire.str_member(&b, "message", answer.message)
	if answer.response != "" {
		fmt.sbprintf(&b, `,"response":{{%s}}`, answer.response)
	}
	strings.write_string(&b, "}}")
	send(peer, frame("", strings.to_string(b)))
}

@(private)
obeyed :: proc(live: ^Live, kind: string, command: wire.Value, id: string) -> Answer {
	switch kind {
	case "start_turn", "steer_turn":
		return submit(live, command, id, kind == "steer_turn")
	case "withdraw_prompt":
		return withdraw(live, wire.str(command, "prompt_id"))
	case "cancel_turn":
		turn := wire.str(command, "turn_id")
		if turn == "" {
			return rejected("invalid_request", "session_id and turn_id are required")
		}
		{
			sync.guard(&live.lock)
			if live.running != turn {
				return rejected("turn_mismatch", "turn_id is not the active turn")
			}
			live.retract = wire.at(command, "retract").(bool) or_else false
			http.stop(&live.cancel)
		}
		return accepted("cancellation requested", turn_member(turn))
	case "list_execs":
		return list_execs(live, wire.integer(command, "exec_id"))
	case "interrupt_exec":
		exec, found := wire.integer(command, "exec_id")
		if !found {
			return rejected("invalid_request", "session_id and exec_id are required")
		}
		if !organism.interrupt(live.seat, exec) {
			return rejected("unknown_exec", "no background exec with that id")
		}
		return accepted("interrupt requested")
	case "navigate_checkpoint":
		return navigate(live, command)
	case "get_state":
		return state(live)
	case "select_model":
		return select_model(live, wire.str(command, "provider"), wire.str(command, "model"), wire.str(command, "effort"))
	case "previous_model":
		return previous_model(live)
	case "select_effort":
		return select_effort(live, wire.str(command, "effort"))
	case "list_turns":
		return list_turns(live)
	case "list_context":
		return list_context(live, wire.str(command, "of"), wire.str(command, "entry"))
	case "list_kept":
		return list_kept(live.seat)
	case "export":
		return export_session(live)
	case "stop_beside":
		return stop_beside(live)
	case "slash":
		// Only an errand has pictures.
		_, images, problem := prompt_of(live.g, command)
		if problem != "" {
			return rejected("invalid_request", problem)
		}
		return slash(live, wire.str(command, "line"), images, id)
	}
	unreachable()
}

// list_execs tells of a session's evaluations, and of the one with the id all
// there is to see.
@(private)
list_execs :: proc(live: ^Live, id: int) -> Answer {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"execs":[`)
	for x in organism.execs(live.seat, id) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.raw_member(&b, "exec_id", fmt.tprint(x.id))
		wire.str_member(&b, "title", title_of(x.code))
		wire.str_member(&b, "state", x.state)
		wire.raw_member(&b, "running", "true" if x.running else "false")
		if x.id == id {
			wire.str_member(&b, "code", x.code)
			wire.str_member(&b, "failure", x.failure)
			wire.str_member(&b, "output", x.output)
			wire.raw_member(&b, "lines", fmt.tprint(x.lines))
			wire.raw_member(&b, "hidden", fmt.tprint(x.hidden))
		}
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("execs", strings.to_string(b))
}

// list_context tells what a part of the window holds, prompt, tools or history,
// or gives one entry of it whole.
@(private)
list_context :: proc(live: ^Live, of, entry: string) -> Answer {
	c := &live.conversation
	if !engine.is_ready(c) && at_rest(live) {
		// Nothing was asked yet since the session was opened.
		engine.ready(c)
		sync.unlock(&live.work)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "of", of)
	if entry != "" {
		text, found := engine.held_text(c, entry)
		if !found {
			return rejected("unknown_entry", "that has left the context since")
		}
		wire.str_member(&b, "entry", entry)
		wire.str_member(&b, "text", text)
		return accepted("context", strings.to_string(b))
	}
	holding: engine.Holding
	switch of {
	case "prompt":
		holding = .Prompt
	case "tools":
		holding = .Tools
	case "history":
		holding = .History
	case:
		return rejected("invalid_request", "of is prompt, tools or history")
	}
	wire.member(&b, "entries")
	strings.write_byte(&b, '[')
	for h in engine.held(c, holding) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", h.id)
		wire.str_member(&b, "label", h.label)
		wire.str_member(&b, "about", h.about)
		wire.raw_member(&b, "tokens", fmt.tprint(h.tokens))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("context", strings.to_string(b))
}

@(private)
turn_member :: proc(turn: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "turn_id", turn)
	return strings.to_string(b)
}

// prompt_of is what a turn is asked: the prompt, or the items of a content.
@(private)
prompt_of :: proc(g: ^Gateway, command: wire.Value) -> (text: string, images: []engine.Image, problem: string) {
	if text = wire.str(command, "request", "prompt"); text != "" {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	shown := make([dynamic]engine.Image)
	for item in wire.array(command, "request", "content") {
		switch kind := wire.str(item, "type"); kind {
		case "text":
		case "image":
			data, err := base64.decode(wire.str(item, "source", "data"), allocator = context.temp_allocator)
			if wire.str(item, "source", "type") != "base64" || err != nil || len(data) == 0 {
				return "", nil, "an image's source is {type: base64, media_type, data}"
			}
			image: engine.Image
			if image, problem = organism.keep_image(g.body, data); problem != "" {
				return "", nil, fmt.tprintf("an image cannot be taken: %s", problem)
			}
			append(&shown, image)
			continue
		case:
			return "", nil, fmt.tprintf("a content's items are text and image, not %q", kind)
		}
		if strings.builder_len(b) > 0 {
			strings.write_byte(&b, '\n')
		}
		strings.write_string(&b, wire.str(item, "text"))
	}
	return strings.to_string(b), shown[:], ""
}

@(private)
submit :: proc(live: ^Live, command: wire.Value, id: string, steer: bool) -> Answer {
	if !wire.is_object(command, "request") {
		return rejected("invalid_request", "request must be an object")
	}
	text, images, problem := prompt_of(live.g, command)
	expected := wire.str(command, "request", "expected_turn_id")
	switch {
	case problem != "":
		return rejected("invalid_request", problem)
	case steer && (expected == "" || strings.trim_space(text) == ""):
		return rejected("invalid_request", "session_id, expected_turn_id, and non-empty prompt are required")
	case strings.trim_space(text) == "" && len(images) == 0:
		return rejected("invalid_request", "session_id and non-empty prompt are required")
	}
	target := history.Target{wire.str(command, "request", "provider"), wire.str(command, "request", "model"), wire.str(command, "request", "effort")}
	if target != {} {
		if target.provider != "" && target.model == "" {
			return rejected("invalid_request", "a request's provider goes with its model")
		}
		if _, problem = described(live.g, wanted(live, target)); problem != "" {
			return rejected("invalid_request", problem)
		}
		target = {strings.clone(target.provider), strings.clone(target.model), strings.clone(target.effort)}
	}
	return enqueue(live, text, images, target, id, steer, expected)
}

// enqueue admits a prompt. A steering one goes ahead of those that wait, and
// only while the turn it names runs. typed is what the person typed for it, where
// that is something else.
@(private)
enqueue :: proc(live: ^Live, text: string, images: []engine.Image = nil, target: history.Target = {}, command := "", steer := false, expected := "", turn := "", cell := "", seconds := 0, facts := "", typed := "") -> Answer {
	problem: string
	sync.guard(&live.admission)
	running, waits: bool
	{
		sync.guard(&live.lock)
		if steer && live.running != expected {
			return rejected("turn_mismatch", "expected_turn_id is not the active turn")
		}
		running = live.running != ""
		// A cell that asks what became of its prompt is to find it at once.
		waits = live.working || len(live.queue) > 0 || cell != ""
	}
	origin := history.Origin{turn = strings.clone(turn) if turn != "" else history.new_turn(), command = strings.clone(command), wake = cell != "", cell = strings.clone(cell), typed = strings.clone(typed), target = target}
	waiting := history.Waiting{origin, strings.clone(text), images, strings.clone(facts)}
	if waits {
		if problem = history.queue(live.past, waiting); problem != "" {
			return rejected("admission_failed", problem)
		}
	}
	sync.guard(&live.lock)
	at := len(live.queue)
	if steer {
		for at = 0; at < len(live.queue) && live.queue[at].steer; at += 1 {
		}
		sync.atomic_store(&live.steered, true)
	}
	inject_at(&live.queue, at, Prompt{waiting = waiting, steer = steer, seconds = seconds})
	sync.cond_signal(&live.changed)
	depth := len(live.queue) if running else 0
	response := fmt.tprintf(`%s,"queue_depth":%d`, turn_member(origin.turn), depth)
	switch {
	case steer:
		return accepted("turn steered", response)
	case running:
		return {.queued, "ok", "turn queued", response}
	}
	return accepted("turn admitted", response)
}

@(private)
withdraw :: proc(live: ^Live, id: string) -> Answer {
	if id == "" {
		return rejected("invalid_request", "session_id and prompt_id are required")
	}
	sync.guard(&live.admission)
	taken: Prompt
	{
		sync.guard(&live.lock)
		for prompt, i in live.queue {
			if prompt.origin.turn == id {
				taken = prompt
				ordered_remove(&live.queue, i)
				sync.atomic_store(&live.steered, len(live.queue) > 0 && live.queue[0].steer)
				break
			}
		}
	}
	if taken.origin.turn == "" {
		return rejected("prompt_not_pending", "no queued prompt with that prompt id")
	}
	if problem := history.withdraw(live.past, id); problem != "" {
		return rejected("admission_failed", problem)
	}
	turn_ended(live.g, live.past.id, id)
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "prompt_id", id)
	wire.str_member(&b, "content", taken.origin.typed if taken.origin.typed != "" else taken.text)
	return accepted("prompt withdrawn", strings.to_string(b))
}

// at_rest takes the conversation for a command that reads or moves it. false
// when a turn runs. One that just ended is waited for: its files are being copied.
@(private)
at_rest :: proc(live: ^Live) -> bool {
	for !sync.try_lock(&live.work) {
		{
			sync.guard(&live.lock)
			if live.running != "" {
				return false
			}
		}
		time.sleep(2 * time.Millisecond)
	}
	// A turn cut off by a crash that its thread has not taken up yet.
	if live.past.turn != "" {
		sync.unlock(&live.work)
		return false
	}
	return true
}

@(private)
BUSY :: "a turn is running; let it end first"

@(private)
navigate :: proc(live: ^Live, command: wire.Value) -> Answer {
	if !at_rest(live) {
		return rejected("turn_running", BUSY)
	}
	defer sync.unlock(&live.work)
	with_files := wire.at(command, "restore_files").(bool) or_else true
	if !with_files && wire.str(command, "direction") != "" {
		return rejected("unsupported", "undo and redo take the files along; name the turn to leave them")
	}
	target := wire.str(command, "target_turn_id")
	problem: string
	switch direction := wire.str(command, "direction"); direction {
	case "undo":
		_, _, problem = history.undo(live.past)
	case "redo":
		_, problem = history.redo(live.past)
	case "":
		if target != "" && !knows(live, target) {
			return rejected("unknown_turn", "target turn is not in the session's tree")
		}
		if wire.str(command, "boundary") == "user_message" {
			return rejected("unsupported", "name the turn before instead of the user_message boundary")
		}
		_, problem = history.go_to(live.past, target, with_files)
	case:
		return rejected("invalid_request", `direction must be "undo" or "redo"`)
	}
	if problem != "" {
		return rejected("noop", problem)
	}
	if problem = remember(live); problem != "" {
		return rejected("admission_failed", problem)
	}
	return accepted("session head moved", turn_member(live.past.head))
}

@(private)
knows :: proc(live: ^Live, turn: string) -> bool {
	turns, _ := history.turns(live.past)
	for t in turns {
		if t.id == turn {
			return true
		}
	}
	return false
}

@(private)
state :: proc(live: ^Live) -> Answer {
	context.allocator = context.temp_allocator
	title := history.title(live.past)
	of := history.title_of(live.g.log, live.past.parent) if history.is_fork(live.past.id) else ""
	cursor := history.last_seq(live.past)
	// Without one that can run, the session is still there to be read.
	target := wanted(live, {})
	p, problem := described(live.g, target)
	if problem != "" && p.id == "" {
		p.id, p.model, p.reasons = target.provider, target.model, .No
	}
	occupied, tools, past, tool_count, old_results: int
	{
		c := &live.conversation
		sync.guard(&c.lock)
		occupied = engine.occupancy(c, c.system)
		tools, past = engine.weights(c)
		_, old_results = engine.old_results(c)
		// The one that evaluates is always there.
		tool_count = len(c.tools) + 1
		if c.provider.id == p.id && c.provider.model == p.model && c.provider.window > 0 {
			// It may have been learned from a refusal since.
			p.window = c.provider.window
		}
	}
	spent, _ := history.spent(live.past)
	asked, _ := history.calls(live.g.log, "", live.past.id)
	bill := priced(asked)
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `"elsewhere":%d`, running_beside(live))
	if title == "" {
		// The first screen tells what this home has.
		installed := 0
		rows, _ := organism.cells(live.g.body)
		for c in rows {
			installed += 1 if c.state == "on" else 0
		}
		fmt.sbprintf(&b, `,"cells":%d,"generations":%d`, installed, len(organism.generation_numbers(live.g.body)))
	}
	sync.guard(&live.lock)
	if live.running != "" {
		wire.str_member(&b, "turn_id", live.running)
	}
	if live.resting != {} {
		wire.raw_member(&b, "resting_until_ms", fmt.tprint(time.to_unix_nanoseconds(live.resting) / 1_000_000))
	}
	wire.member(&b, "queue_depth")
	fmt.sbprintf(&b, `%d,"session":{{`, len(live.queue))
	wire.str_member(&b, "session_id", live.past.id)
	wire.str_member(&b, "cwd", live.past.folder)
	if live.past.parent != "" {
		wire.str_member(&b, "parent", live.past.parent)
	}
	if of != "" {
		wire.str_member(&b, "fork_of", of)
	}
	strings.write_byte(&b, '}')
	wire.str_member(&b, "title", title)
	wire.str_member(&b, "admission_state", "active" if live.running != "" else "ready")
	wire.member(&b, "cursor")
	fmt.sbprintf(&b, `%d,%s,"context":{{"tokens":%d,"window":%d,"tools":%d,"tool_count":%d,"history":%d,"old_results":%d}}`, cursor, target_member(p), occupied, p.window, tools, tool_count, past, old_results)
	fmt.sbprintf(&b, `,"usage":{{"input":%d,"output":%d,"cache_read":%d,"cache_write":%d,"dollars":%.6f,"calls":%d,"unpriced":%d}}`, spent.input, spent.output, spent.cache_read, spent.cache_write, bill.cost, bill.calls, bill.unpriced)
	strings.write_string(&b, `,"pending_prompts":[`)
	for prompt in live.queue {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "prompt_id", prompt.origin.turn)
		wire.str_member(&b, "content", prompt.origin.typed if prompt.origin.typed != "" else prompt.text)
		wire.str_member(&b, "disposition", "steer" if prompt.steer else "follow_up")
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("session state", strings.to_string(b))
}

// running_beside is how many sessions other than this one run a turn.
@(private)
running_beside :: proc(live: ^Live) -> (count: int) {
	g := live.g
	sync.guard(&g.lock)
	for _, other in g.sessions {
		if other != nil && other != live {
			sync.guard(&other.lock)
			count += 1 if other.running != "" else 0
		}
	}
	return
}

@(private)
create_session :: proc(g: ^Gateway, id: ^string, folder: string) -> Answer {
	if id^ != "" {
		if !history.is_id(id^) {
			return rejected("invalid_request", "a session's id is s- and up to 62 letters, digits, - or _")
		}
		// A client that lost its gateway asks again for the one it had.
		if live, problem := find(g, id^); problem == "" {
			let_go(live)
			return accepted("session is there")
		} else if known, _ := history.known(g.log, id^); known {
			return rejected("unknown_session", problem)
		}
	}
	if !sys.is_absolute(folder) || !os.is_directory(folder) {
		return rejected("invalid_request", "cwd must be the absolute path of a folder that is there")
	}
	live, problem := hold(g, history.begin(g.log, folder, id^))
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	defer let_go(live)
	id^ = live.past.id
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "session_id", id^)
	return accepted("session created", strings.to_string(b))
}

@(private)
list_sessions :: proc(g: ^Gateway, folder: string) -> Answer {
	context.allocator = context.temp_allocator
	entries, problem := history.list(g.log, folder, 10_000)
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	asking := asking_sessions(g)
	sync.guard(&g.lock)
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"sessions":[`)
	for entry in entries {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", entry.id)
		wire.str_member(&b, "working_directory", entry.folder)
		wire.str_member(&b, "title", entry.title)
		wire.str_member(&b, "updated_at", entry.at)
		wire.raw_member(&b, "turns", entry.turns)
		running := false
		if live := g.sessions[entry.id]; live != nil {
			sync.guard(&live.lock)
			running = live.running != ""
		}
		if running {
			wire.raw_member(&b, "running", "true")
		}
		state := ""
		switch {
		case slice.contains(asking, entry.id):
			state = "asking"
		case running:
			state = "working"
		case entry.open, entry.ended == history.CANCELLED:
			state = "stopped"
		case entry.ended == history.FAILED:
			state = "failed"
		case entry.ended == history.COMPLETED:
			state = "done"
		}
		wire.str_member(&b, "state", state)
		if entry.pinned {
			wire.raw_member(&b, "pinned", "true")
		}
		if entry.parent != "" {
			wire.str_member(&b, "parent", entry.parent)
		}
		if entry.cell != "" {
			wire.str_member(&b, "cell", entry.cell)
		}
		if entry.apart {
			wire.raw_member(&b, "apart", "true")
		}
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("sessions", strings.to_string(b))
}

// search_sessions is the sessions in which all the words were said at once. The
// words come back with it: a person goes on typing.
@(private)
search_sessions :: proc(g: ^Gateway, words: string) -> Answer {
	found, problem := history.mentions(g.log, words)
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "words", words)
	wire.member(&b, "sessions")
	strings.write_byte(&b, '[')
	for m in found {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", m.session)
		wire.raw_member(&b, "count", fmt.tprint(m.count))
		wire.str_member(&b, "text", m.text)
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("mentions", strings.to_string(b))
}

// preview_session is what a list of sessions says of the one it stands on. It
// is read from the log, so a session that sleeps goes on sleeping.
@(private)
preview_session :: proc(g: ^Gateway, id: string) -> Answer {
	LENGTH :: 2000
	context.allocator = context.temp_allocator
	seen, problem := history.preview(g.log, id)
	if problem != "" {
		return rejected("unknown_session", problem)
	}
	b := strings.builder_make()
	wire.str_member(&b, "id", id)
	wire.str_member(&b, "folder", seen.folder)
	wire.raw_member(&b, "turns", fmt.tprint(seen.turns))
	wire.str_member(&b, "prompt", strings.cut(seen.prompt, 0, LENGTH))
	wire.str_member(&b, "answer", strings.cut(seen.answer, 0, LENGTH))
	wire.str_member(&b, "problem", strings.cut(seen.problem, 0, LENGTH))
	wire.member(&b, "files")
	strings.write_byte(&b, '[')
	for file in seen.files {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "path", file.path)
		wire.raw_member(&b, "added", fmt.tprint(file.added))
		wire.raw_member(&b, "removed", fmt.tprint(file.removed))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("preview", strings.to_string(b))
}

// subscribe makes a client follow the sessions it names and no others.
@(private)
subscribe :: proc(peer: ^Peer, command: wire.Value) {
	unfollow(peer)
	show_board(peer, wire.at(command, "answers").(bool) or_else false)
	for item in wire.array(command, "subscriptions") {
		id, bare := item.(string)
		cursor := 0
		quietly := false
		if !bare {
			id = wire.str(item, "session_id")
			cursor = wire.integer(item, "cursor")
			quietly = wire.at(item, "live_only").(bool) or_else false
		}
		live, problem := find(peer.g, id)
		if problem == "" {
			append(&peer.follows, live)
			problem = follow(peer, live, cursor, quietly)
		}
		if problem != "" {
			send(peer, refusal(problem, "unknown_session", id))
		}
	}
}

@(private)
unfollow :: proc(peer: ^Peer) {
	for live in peer.follows {
		{
			sync.guard(&live.lock)
			for i := len(live.followers) - 1; i >= 0; i -= 1 {
				if live.followers[i].peer == peer {
					ordered_remove(&live.followers, i)
				}
			}
		}
		let_go(live)
	}
	clear(&peer.follows)
}

// follow sends what the session shows, then has every later event sent too,
// with nothing missed or told twice in between.
@(private)
follow :: proc(peer: ^Peer, live: ^Live, cursor: int, quietly: bool) -> (problem: string) {
	past := live.past
	sync.guard(&past.lock)
	b := strings.builder_make(context.temp_allocator)
	last := history.last_seq(past)
	if !quietly {
		resumed := history.can_resume(past, cursor)
		events: []store.Event
		{
			context.allocator = context.temp_allocator
			if events, problem = history.shown(past, cursor if resumed else 0); problem != "" {
				return
			}
		}
		told := make([dynamic]string, context.temp_allocator)
		for event in events {
			facts(&told, past.id, event)
		}
		strings.write_string(&b, `{"type":"session_stream_resumed"`)
		wire.str_member(&b, "session_id", past.id)
		if title := history.title(past); title != "" {
			wire.str_member(&b, "title", title)
		}
		strings.write_string(&b, `,"replay_chunk_index":0,"replay_chunk_final":true`)
		if resumed {
			fmt.sbprintf(&b, `,"resumed_after":%d`, cursor)
		}
		wire.member(&b, "accumulated_frames")
		strings.write_byte(&b, '[')
		for text in told {
			wire.comma(&b)
			strings.write_string(&b, text)
		}
		strings.write_byte(&b, ']')
	}
	sync.guard(&live.lock)
	follower := Follower{peer = peer}
	if !quietly {
		wire.str_member(&b, "admission_state", "active" if live.running != "" || len(live.queue) > 0 else "ready")
		strings.write_byte(&b, '}')
		follower.sequence = 1
		send(peer, frame(past.id, strings.to_string(b), 1, last))
	}
	if strings.builder_len(live.said) + strings.builder_len(live.thought) > 0 {
		for part in ([][2]string{{"stream_reset", ""}, {"reasoning", strings.to_string(live.thought)}, {"text", strings.to_string(live.said)}}) {
			if part[0] == "stream_reset" || part[1] != "" {
				follower.sequence += 1
				send(peer, frame(past.id, delta(live.running, part[0], part[1]), follower.sequence))
			}
		}
	}
	append(&live.followers, follower)
	return ""
}
