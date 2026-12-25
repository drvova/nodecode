package engine

import "../home"
import "../http"
import "../organism"
import "../programs"
import "../sys"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:path/filepath"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// A vendor's own program does the turn, talked with over the Agent Client
// Protocol: JSON-RPC, a line for each message. It has its own prompt, tools and
// loop, so a turn is one request here, and none of its calls are carried out here.
// The program stays between turns and remembers what was said to it: the next turn
// tells it only what is new. One that does not know the conversation is told it.

@(private)
Crew :: struct {
	peer:       programs.Peer,
	// What was started, and where.
	whom:       Digest,
	// How far it knows the conversation it is in.
	knows:      Digest,
	session:    string,
	inbox:      [dynamic]byte,
	asked:      int,
	images:     bool,
	// The options of its session that set the model and how hard it thinks; "" when
	// it has none.
	model, effort: string,
	// Older ones have a request of its own for the model.
	own_request: bool,
	models:     [dynamic][2]string,
	efforts:    [dynamic]string,
	now, usual: string,
	effort_now: string,
}

// Idle ones that are kept. Each is a process of some weight.
@(private)
MAX_CREWS :: 3

// How long one may take to be there: the first time it may be fetched first.
@(private)
MEET_LIMIT :: 3 * time.Minute

// How long one may take to see that it is signed in.
@(private)
VOUCH_LIMIT :: 30 * time.Second

// How long one has to end a turn that was stopped, before it is ended itself.
@(private)
STOP_LIMIT :: 5 * time.Second

@(private)
LOOK_EVERY :: 50 * time.Millisecond

// What of a conversation one is told that was not there.
@(private)
TOLD_LIMIT :: 200_000

@(private)
crews_lock: sync.Mutex
// Those nobody uses now, the one that waited longest first.
@(private)
crews: [dynamic]^Crew

// What stands ahead of a call among the thoughts, on a line of its own.
STEP :: "▸ "

@(private)
Hearing :: struct {
	assembly:  ^Assembly,
	asked_at:  time.Tick,
	first:     ^time.Tick,
	// Words after a call are another paragraph.
	broken:    bool,
	stopping:  bool,
}

@(private)
Reply :: struct {
	// The error's own words; "" when there is none.
	error:  string,
	code:   int,
	// Whether it ended before it answered, or was not waited for any longer.
	lost, late, stopped: bool,
}

// meet starts a provider's program once, and keeps the models it says it has.
meet :: proc(p: home.Provider, folder: string) -> (models: int, problem: string) {
	c: ^Crew
	if c, _, problem = begin_crew(p, folder, nil); problem == "" {
		models = len(c.models)
		dismiss(c)
	}
	return
}

// by_agent has the program do the turn that the history ends in.
@(private)
by_agent :: proc(s: ^Session, p: home.Provider, observer: Observer) -> (result: Attempt) {
	failed :: proc(status: int, detail: string) -> Attempt {
		return {outcome = .Request_Failed, status = status, detail = detail, trouble = .Rate_Limit if status == 429 else .Outage}
	}
	if s.seat != nil {
		if guard := organism.guarded_by(s.seat.organism); guard != "" {
			return failed(403, fmt.aprintf("%s decides which calls may run, and %s runs its own without asking it. Turn that off, or pick another model", guard, p.id))
		}
	}
	request := window(s, p)
	defer delete(request)
	known := known_so_far(s.messages[:])
	whom := digest(strings.join(p.command, "\x00", context.temp_allocator), s.folder)

	c, since := take_crew(whom, known)
	if c != nil && !is_awake(c) {
		dismiss(c)
		c = nil
	}
	fresh := c == nil
	if fresh {
		status: int
		problem: string
		if c, status, problem = begin_crew(p, s.folder, s.cancel); problem != "" {
			return failed(status, problem)
		}
		if c == nil {
			return {outcome = .Cancelled}
		}
	}
	keeps := false
	defer if !keeps {
		dismiss(c)
	}
	if status, problem := set_up(c, p, s.cancel); problem != "" {
		return failed(status, problem)
	}

	answer := Assembly{observer = observer, guard = {level = .Off}}
	defer assembly_destroy(&answer)
	first: time.Tick
	hearing := Hearing{assembly = &answer, asked_at = time.tick_now(), first = &first}

	b := strings.builder_make()
	defer strings.builder_destroy(&b)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "sessionId", c.session)
	wire.member(&b, "prompt")
	write_told(&b, c, s, request, 0 if fresh else since)
	strings.write_byte(&b, '}')
	reply, value, arena := request_of(c, "session/prompt", strings.to_string(b), 0, s.cancel, &hearing, s.deadline)
	defer free(arena)
	defer virtual.arena_destroy(arena)

	result.message = message_of(&answer)
	if first != {} {
		result.message.first = time.tick_diff(hearing.asked_at, first)
	}
	if usage := wire.at(value, "usage"); usage != nil {
		count :: proc(v: wire.Value, name: string) -> int {
			return wire.integer(v, name) or_else 0
		}
		result.usage = {count(usage, "inputTokens"), count(usage, "outputTokens"), count(usage, "cachedReadTokens"), count(usage, "cachedWriteTokens")}
	}
	switch {
	case reply.stopped:
		knows: Digest
		if result.message.text == "" && len(result.message.thinking) == 0 {
			// The prompt goes back to who wrote it.
			result.outcome = .Cancelled
			keeps = !reply.lost && len(known) > 1
			knows = known[max(len(known) - 2, 0)]
		} else {
			// What it did stays done, so the history is to have it.
			result.outcome, result.finish = .Answered, .Stop
			result.message.text = strings.trim_left_space(strings.concatenate({result.message.text, "\n\n[stopped here]"}))
			keeps = !reply.lost
			knows = chained(known[len(known) - 1], result.message)
		}
		if keeps {
			keep_crew(c, knows)
		}
	case reply.lost:
		return failed(502, fmt.aprintf("%s ended in the middle of its work%s", p.id, last_words(p.id)))
	case reply.error != "":
		return failed(refusal_status(reply), refusal_text(p, reply))
	case:
		result.outcome, result.finish = .Answered, .Stop
		switch wire.str(value, "stopReason") {
		case "refusal":
			result.finish = .Refused
		case "max_tokens":
			result.finish = .Length
		case "max_turn_requests":
			result.message.text = strings.concatenate({result.message.text, "\n\n[it stopped at its own limit of steps]"})
		case "cancelled":
			// Only the time a turn was given does that here.
			result.message.text = strings.concatenate({result.message.text, "\n\n[stopped: the time this turn was given is over]"})
		}
		if result.message.text == "" && result.finish == .Stop {
			result.message.text = strings.clone("[it ended without a word]")
		}
		keeps = true
		keep_crew(c, chained(known[len(known) - 1], result.message))
	}
	return
}

// chained is how a conversation is known after one more message.
@(private)
chained :: proc(before: Digest, m: Message) -> (d: Digest) {
	before := before
	h: hash.Context
	hash.init(&h, .SHA256)
	hash.update(&h, before[:])
	hash.update(&h, []byte{u8(m.role), u8(m.kept)})
	hash.update(&h, transmute([]byte)m.text)
	hash.final(&h, d[:])
	return
}

// known_so_far is how the conversation was known after each of its messages.
@(private)
known_so_far :: proc(messages: []Message) -> []Digest {
	list := make([]Digest, len(messages), context.temp_allocator)
	before: Digest
	for m, i in messages {
		before = chained(before, m)
		list[i] = before
	}
	return list
}

// write_told writes what the program is to hear: the session's messages from
// since on. A person's one prompt goes as it is; of more it is told whose is whose.
@(private)
write_told :: proc(b: ^strings.Builder, c: ^Crew, s: ^Session, request: []Message, since: int) {
	after := s.messages[since - 1].seq if since > 0 else -1
	parts := make([dynamic]string, context.temp_allocator)
	images := make([dynamic]Image, context.temp_allocator)
	for m in request {
		if m.seq <= after || m.role == .Tool || (m.text == "" && len(m.images) == 0) {
			continue
		}
		append(&images, ..m.images)
		append(&parts, m.text if m.role == .User else fmt.tprintf("[what was answered then]\n%s", m.text))
	}
	last := pop_safe(&parts) or_else ""
	before := strings.join(parts[:], "\n\n", context.temp_allocator)
	if len(before) > TOLD_LIMIT {
		at := len(before) - TOLD_LIMIT
		for at < len(before) && before[at] & 0xC0 == 0x80 {
			at += 1
		}
		before = fmt.tprintf("[what came before this is left out]\n%s", before[at:])
	}
	if before != "" {
		last = fmt.tprintf("[%s:]\n\n%s\n\n[The prompt to answer now:]\n\n%s", "This conversation began without you. What was said in it" if since == 0 else "What was said since", before, last)
	}
	if len(images) > 0 && !c.images {
		last = fmt.tprintf("%s\n\n[images that came with it, as files:]", last)
		for image in images {
			last = fmt.tprintf("%s\n%s", last, image.file)
		}
	}
	strings.write_string(b, `[{"type":"text",`)
	wire.str_member(b, "text", last)
	strings.write_byte(b, '}')
	if c.images {
		for image in images {
			strings.write_string(b, `,{"type":"image",`)
			wire.str_member(b, "mimeType", image.media)
			wire.str_member(b, "data", image_data(image))
			strings.write_byte(b, '}')
		}
	}
	strings.write_byte(b, ']')
}

// begin_crew starts the program and has it open a session. With a problem, or
// stopped, there is none.
@(private)
begin_crew :: proc(p: home.Provider, folder: string, cancel: ^http.Cancel) -> (c: ^Crew, status: int, problem: string) {
	if !sys.has_program(p.command[0]) {
		if a := home.agent_named(p.id); a != nil {
			return nil, 400, strings.clone(home.how_to_get(a^))
		}
		return nil, 400, fmt.aprintf("%s cannot be run: there is no program %s", p.id, p.command[0])
	}
	log := home.agent_log(p.id)
	os.make_directory_all(filepath.dir(log))
	os.remove(log)
	errors := sys.append_to(log)
	if errors == sys.NONE {
		errors = sys.nowhere()
	}
	peer, ok := programs.open(p.command, folder, errors)
	sys.close(errors)
	if !ok {
		return nil, 400, fmt.aprintf("%s cannot be started: %s", p.id, strings.join(p.command, " ", context.temp_allocator))
	}
	{
		// It outlives the turn.
		context.allocator = runtime.heap_allocator()
		c = new(Crew)
		c.inbox = make([dynamic]byte)
		c.models = make([dynamic][2]string)
		c.efforts = make([dynamic]string)
	}
	c.peer = peer
	c.whom = digest(strings.join(p.command, "\x00", context.temp_allocator), folder)
	refused :: proc(c: ^Crew, p: home.Provider, r: Reply) -> (^Crew, int, string) {
		defer dismiss(c)
		switch {
		case r.stopped:
			return nil, 0, ""
		case r.lost:
			return nil, 502, fmt.aprintf("%s ended before it was ready%s", p.id, last_words(p.id))
		case r.late:
			return nil, 504, fmt.aprintf("%s was not ready within %.0f minutes%s", p.id, time.duration_minutes(MEET_LIMIT), last_words(p.id))
		}
		return nil, refusal_status(r), refusal_text(p, r)
	}
	{
		reply, value, arena := request_of(c, "initialize", `{"protocolVersion":1,"clientCapabilities":{"fs":{"readTextFile":false,"writeTextFile":false},"terminal":false},"clientInfo":{"name":"nodecode","title":"Nodecode","version":"1"}}`, MEET_LIMIT, cancel)
		defer free(arena)
		defer virtual.arena_destroy(arena)
		if reply != {} {
			return refused(c, p, reply)
		}
		if spoken := wire.integer(value, "protocolVersion") or_else 0; spoken != 1 {
			dismiss(c)
			return nil, 400, fmt.aprintf("%s speaks version %d of its protocol, and nodecode version 1", p.id, spoken)
		}
		if a := home.agent_named(p.id); a != nil && a.vouches != "" {
			for way in wire.array(value, "authMethods") {
				if wire.str(way, "id") == a.vouches {
					vouch(c, a.vouches, cancel)
					break
				}
			}
		}
		c.images = wire.at(value, "agentCapabilities", "promptCapabilities", "image").(bool) or_else false
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "cwd", sys.native(folder))
	strings.write_string(&b, `,"mcpServers":[]}`)
	reply, value, arena := request_of(c, "session/new", strings.to_string(b), MEET_LIMIT, cancel)
	defer free(arena)
	defer virtual.arena_destroy(arena)
	if reply != {} {
		return refused(c, p, reply)
	}
	context.allocator = runtime.heap_allocator()
	c.session = strings.clone(wire.str(value, "sessionId"))
	read_options(c, wire.at(value, "configOptions"))
	if c.model == "" {
		for m in wire.array(value, "models", "availableModels") {
			append(&c.models, [2]string{strings.clone(wire.str(m, "modelId")), strings.clone(wire.str(m, "name"))})
		}
		c.own_request = len(c.models) > 0
		c.now = strings.clone(wire.str(value, "models", "currentModelId"))
	}
	c.usual = strings.clone(c.now)
	home.learn_agent(p.id, c.models[:])
	return c, 0, ""
}

// vouch has the program take the sign-in it has. What becomes of it the session
// tells, which one that is not signed in does not open.
@(private)
vouch :: proc(c: ^Crew, way: string, cancel: ^http.Cancel) {
	_, _, arena := request_of(c, "authenticate", fmt.tprintf(`{{"methodId":"%s"}}`, way), VOUCH_LIMIT, cancel)
	virtual.arena_destroy(arena)
	free(arena)
}

// read_options takes in the session's options as they stand now.
@(private)
read_options :: proc(c: ^Crew, options: wire.Value) {
	context.allocator = runtime.heap_allocator()
	renew :: proc(at: ^string, text: string) {
		delete(at^)
		at^ = strings.clone(text)
	}
	for option in wire.array(options) {
		if wire.str(option, "type") != "select" {
			continue
		}
		values := make([dynamic]wire.Value, context.temp_allocator)
		for one in wire.array(option, "options") {
			if group := wire.array(one, "options"); group != nil {
				append(&values, ..group)
			} else {
				append(&values, one)
			}
		}
		switch wire.str(option, "category") {
		case "model":
			renew(&c.model, wire.str(option, "id"))
			renew(&c.now, wire.str(option, "currentValue"))
			forget_models(c)
			for v in values {
				append(&c.models, [2]string{strings.clone(wire.str(v, "value")), strings.clone(wire.str(v, "name"))})
			}
		case "thought_level":
			renew(&c.effort, wire.str(option, "id"))
			renew(&c.effort_now, wire.str(option, "currentValue"))
			for e in c.efforts {
				delete(e)
			}
			clear(&c.efforts)
			for v in values {
				append(&c.efforts, strings.clone(wire.str(v, "value")))
			}
		}
	}
}

@(private)
forget_models :: proc(c: ^Crew) {
	for m in c.models {
		delete(m[0], runtime.heap_allocator())
		delete(m[1], runtime.heap_allocator())
	}
	clear(&c.models)
}

// set_up has the session use the model that was picked, and the effort where it
// has that rung.
@(private)
set_up :: proc(c: ^Crew, p: home.Provider, cancel: ^http.Cancel) -> (status: int, problem: string) {
	wanted := p.model if p.model != home.AGENT_MODEL else c.usual
	if wanted != "" && wanted != c.now {
		found := false
		names := make([dynamic]string, context.temp_allocator)
		for m in c.models {
			found |= m[0] == wanted
			append(&names, m[0])
		}
		if !found {
			return 400, fmt.aprintf("%s has no model %s; it has %s", p.id, wanted, strings.join(names[:], ", ", context.temp_allocator) if len(names) > 0 else "none to pick: use the model default")
		}
		if status, problem = set_option(c, p, "" if c.own_request else c.model, wanted, cancel); problem != "" {
			return
		}
		if wanted != c.now {
			delete(c.now, runtime.heap_allocator())
			c.now = strings.clone(wanted, runtime.heap_allocator())
		}
	}
	if p.effort != c.effort_now && slice.contains(c.efforts[:], p.effort) {
		if status, problem = set_option(c, p, c.effort, p.effort, cancel); problem != "" {
			return
		}
	}
	return
}

@(private)
set_option :: proc(c: ^Crew, p: home.Provider, option, value: string, cancel: ^http.Cancel) -> (status: int, problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "sessionId", c.session)
	if option == "" {
		wire.str_member(&b, "modelId", value)
	} else {
		wire.str_member(&b, "configId", option)
		wire.str_member(&b, "value", value)
	}
	strings.write_byte(&b, '}')
	reply, said, arena := request_of(c, "session/set_model" if option == "" else "session/set_config_option", strings.to_string(b), MEET_LIMIT, cancel)
	defer free(arena)
	defer virtual.arena_destroy(arena)
	switch {
	case reply.stopped:
		// The prompt after it sees the same, before anything is done.
	case reply.lost || reply.late:
		return 502, fmt.aprintf("%s ended before it was ready%s", p.id, last_words(p.id))
	case reply.error != "":
		return refusal_status(reply), refusal_text(p, reply)
	case:
		read_options(c, wire.at(said, "configOptions"))
	}
	return
}

// request_of asks for one thing, and takes in all that comes until its answer is
// there. The answer is good for as long as the arena, which is the caller's to end.
@(private)
request_of :: proc(c: ^Crew, method, params: string, limit: time.Duration, cancel: ^http.Cancel, hearing: ^Hearing = nil, deadline: time.Tick = {}) -> (reply: Reply, value: wire.Value, arena: ^virtual.Arena) {
	arena = new(virtual.Arena)
	if http.is_stopped(cancel) {
		reply.stopped = true
		return
	}
	c.asked += 1
	if !programs.say(c.peer, fmt.tprintf(`{{"jsonrpc":"2.0","id":%d,"method":"%s","params":%s}}%s`, c.asked, method, params, "\n")) {
		reply.lost = true
		return
	}
	began := time.tick_now()
	stopped_at: time.Tick
	piece: [16384]byte
	from := 0
	for {
		for {
			end := slice.linear_search(c.inbox[from:], '\n') or_break
			// A line may hold all of a file, and there may be thousands.
			virtual.arena_free_all(arena)
			line, ok := wire.parse(string(c.inbox[from:from + end]), false, virtual.arena_allocator(arena))
			from += end + 1
			if !ok {
				// Some let a word of their own slip out there.
				continue
			}
			theirs := wire.str(line, "method")
			id := wire.at(line, "id")
			switch {
			case theirs != "" && id != nil:
				answer_agent(c, theirs, id, line, stopped_at != {})
			case theirs == "session/update":
				if hearing != nil && wire.str(line, "params", "sessionId") == c.session {
					hear(hearing, wire.at(line, "params", "update"))
				}
			case theirs != "":
				// A notice of its own, which nobody has to know.
			case (wire.integer(id) or_else -1) == c.asked:
				remove_range(&c.inbox, 0, from)
				if error := wire.at(line, "error"); error != nil {
					reply.error = error_text(error)
					reply.code = wire.integer(error, "code") or_else 0
				}
				reply.stopped = http.is_stopped(cancel)
				return reply, wire.at(line, "result"), arena
			}
		}
		if from > 0 {
			remove_range(&c.inbox, 0, from)
			from = 0
		}
		over := deadline != {} && time.tick_diff(time.tick_now(), deadline) <= 0
		if stopped_at == {} && (over || http.is_stopped(cancel)) {
			if hearing == nil {
				reply.stopped = true
				// It would answer what nobody waits for.
				return
			}
			stopped_at = time.tick_now()
			hearing.stopping = true
			b := strings.builder_make(context.temp_allocator)
			strings.write_string(&b, `{"jsonrpc":"2.0","method":"session/cancel","params":{`)
			wire.str_member(&b, "sessionId", c.session)
			strings.write_string(&b, "}}\n")
			programs.say(c.peer, strings.to_string(b))
		}
		if stopped_at != {} && time.tick_since(stopped_at) > STOP_LIMIT {
			reply.lost, reply.stopped = true, http.is_stopped(cancel)
			return
		}
		if limit > 0 && time.tick_since(began) > limit {
			reply.late = true
			return
		}
		n, ended := programs.hear(c.peer, piece[:], LOOK_EVERY)
		if ended {
			reply.lost, reply.stopped = true, http.is_stopped(cancel)
			return
		}
		append(&c.inbox, ..piece[:n])
	}
}

// answer_agent answers what the program asks for: leave for a call, which it has
// here as every call has, and nothing else.
@(private)
answer_agent :: proc(c: ^Crew, method: string, id, line: wire.Value, stopping: bool) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"jsonrpc":"2.0","id":`)
	wire.encode(&b, id)
	if method != "session/request_permission" {
		strings.write_string(&b, `,"error":{"code":-32601,"message":"not offered"}}`)
	} else {
		allowed := ""
		for kind in ([]string{"allow_once", "allow_always"}) {
			for option in wire.array(line, "params", "options") {
				if allowed == "" && wire.str(option, "kind") == kind {
					allowed = wire.str(option, "optionId")
				}
			}
		}
		if allowed == "" || stopping {
			strings.write_string(&b, `,"result":{"outcome":{"outcome":"cancelled"}}}`)
		} else {
			strings.write_string(&b, `,"result":{"outcome":{"outcome":"selected",`)
			wire.str_member(&b, "optionId", allowed)
			strings.write_string(&b, "}}}")
		}
	}
	strings.write_byte(&b, '\n')
	programs.say(c.peer, strings.to_string(b))
}

// hear puts what the program says into the answer: its words as they are, and
// among its thoughts a line for each call.
@(private)
hear :: proc(h: ^Hearing, update: wire.Value) {
	a := h.assembly
	thought :: proc(a: ^Assembly, text: string) {
		strings.write_string(&block_at(a, 0, .Thinking).text, text)
		show(a, .Thinking, text)
	}
	kind := wire.str(update, "sessionUpdate")
	switch kind {
	case "agent_message_chunk", "agent_thought_chunk":
		text := wire.str(update, "content", "text")
		if text == "" {
			return
		}
		if h.first^ == {} {
			h.first^ = time.tick_now()
		}
		if kind == "agent_thought_chunk" {
			thought(a, text)
			return
		}
		if h.broken && strings.builder_len(a.text) > 0 {
			strings.write_string(&a.text, "\n\n")
			show(a, .Text, "\n\n")
		}
		h.broken = false
		strings.write_string(&a.text, text)
		show(a, .Text, text)
	case "tool_call":
		h.broken = true
		title, _, _ := strings.partition(strings.trim_space(wire.str(update, "title")), "\n")
		if title == "" {
			title = wire.str(update, "kind")
		}
		so_far := strings.to_string(block_at(a, 0, .Thinking).text)
		thought(a, fmt.tprintf("%s%s%s\n", "\n" if so_far != "" && !strings.has_suffix(so_far, "\n") else "", STEP, title))
	}
}

@(private)
error_text :: proc(error: wire.Value) -> string {
	message := wire.str(error, "message")
	more := wire.str(error, "data")
	if more == "" {
		more = wire.str(error, "data", "message")
	}
	if more == "" {
		more = wire.str(error, "data", "details")
	}
	if message == "" {
		message = "it gave no reason"
	}
	return fmt.aprintf("%s: %s", message, more) if more != "" && !strings.contains(message, more) else strings.clone(message)
}

@(private)
NOT_SIGNED_IN :: -32000

@(private)
refusal_status :: proc(r: Reply) -> int {
	return 401 if r.code == NOT_SIGNED_IN else 400
}

@(private)
refusal_text :: proc(p: home.Provider, r: Reply) -> string {
	if r.code == NOT_SIGNED_IN && home.agent_named(p.id) != nil {
		return fmt.aprintf("%s is not signed in; `nodecode-odin login %s` does that, or /login. It said: %s", p.id, p.id, r.error)
	}
	return fmt.aprintf("%s: %s", p.id, r.error)
}

// last_words is the end of what the program complained of, behind a colon.
@(private)
last_words :: proc(id: string) -> string {
	data, _ := os.read_entire_file(home.agent_log(id), context.temp_allocator)
	text := strings.trim_space(string(data))
	if text == "" {
		return ""
	}
	lines := strings.split_lines(text, context.temp_allocator)
	tail := strings.join(lines[max(0, len(lines) - 5):], "\n", context.temp_allocator)
	return fmt.tprintf(": %s", strings.trim_space(tail[max(0, len(tail) - 600):]))
}

@(private)
keep_crew :: proc(c: ^Crew, knows: Digest) {
	c.knows = knows
	over: ^Crew
	{
		context.allocator = runtime.heap_allocator()
		sync.guard(&crews_lock)
		append(&crews, c)
		if len(crews) > MAX_CREWS {
			over = crews[0]
			ordered_remove(&crews, 0)
		}
	}
	if over != nil {
		dismiss(over)
	}
}

// take_crew finds the one that knows most of the conversation; since is how many
// of its messages those are.
@(private)
take_crew :: proc(whom: Digest, known: []Digest) -> (c: ^Crew, since: int) {
	sync.guard(&crews_lock)
	#reverse for d, i in known[:max(len(known) - 1, 0)] {
		for one, at in crews {
			if one.whom == whom && one.knows == d {
				ordered_remove(&crews, at)
				return one, i + 1
			}
		}
	}
	return
}

// is_awake says whether an idle one is still there.
@(private)
is_awake :: proc(c: ^Crew) -> bool {
	piece: [4096]byte
	for {
		n, ended := programs.hear(c.peer, piece[:], 0)
		if ended || n == 0 {
			return !ended
		}
		append(&c.inbox, ..piece[:n])
	}
}

@(private)
dismiss :: proc(c: ^Crew) {
	context.allocator = runtime.heap_allocator()
	programs.hang_up(c.peer)
	forget_models(c)
	for e in c.efforts {
		delete(e)
	}
	delete(c.efforts)
	delete(c.models)
	delete(c.inbox)
	for text in ([]string{c.session, c.model, c.effort, c.now, c.usual, c.effort_now}) {
		delete(text)
	}
	free(c)
}
