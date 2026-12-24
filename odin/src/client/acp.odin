package client

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"

// acp is an Agent Client Protocol agent on stdio, for editors. Each of the
// editor's sessions has a link of its own to the gateway; one more carries what
// belongs to no session, and keeps the organism there.

ACP_PROTOCOL :: 1
ACP_PAGE :: 100
ACP_OUTPUT_LIMIT :: 100_000

@(private = "file")
Acp :: struct {
	options:  Options,
	link:     ^Link,
	// Guards the sessions and all that is in them.
	lock:     sync.Mutex,
	sessions: map[string]^Editor_Session,
}

@(private = "file")
Editor_Session :: struct {
	a:              ^Acp,
	link:           ^Link,
	id:             string,
	// The session/load or session/resume to answer once the replay is over.
	opening:        string,
	// Whether that replay is to be shown.
	show_history:   bool,
	// The session/prompt in flight, and the command and turn that answer it.
	prompt:         string,
	command, turn:  string,
	cancelled:      bool,
	text, thought:  Shown,
	closed:         bool,
}

acp :: proc(options: Options) -> int {
	a := Acp{options = options}
	problem: string
	if a.link, problem = open(options); problem != "" {
		fmt.eprintfln("nodecode: %s", problem)
		return 1
	}
	listen(a.link, &a, proc(data: rawptr, event: Event) {
		if event.kind == .Gone {
			give_up((^Acp)(data), event.text)
		}
	})
	read_messages(&a, message_in)
	sync.guard(&a.lock)
	for _, s in a.sessions {
		close(s.link)
	}
	close(a.link)
	return 0
}

// give_up fails what is still asked, and leaves.
@(private = "file")
give_up :: proc(a: ^Acp, why: string) {
	sync.guard(&a.lock)
	for _, s in a.sessions {
		if s.prompt != "" {
			respond_error(s.prompt, INTERNAL_ERROR, why)
		}
	}
	fmt.eprintfln("nodecode: %s", why)
	os.exit(1)
}

@(private = "file")
message_in :: proc(data: rawptr, id, method: string, message: wire.Value) {
	a := (^Acp)(data)
	params := wire.at(message, "params")
	if id == "" {
		if method == "session/cancel" {
			sync.guard(&a.lock)
			if s := a.sessions[wire.str(params, "sessionId")]; s != nil {
				cancel_prompt(s)
			}
		}
		return
	}
	switch method {
	case "":
		// An answer, and this agent asks nothing.
	case "initialize":
		b := strings.builder_make(context.temp_allocator)
		fmt.sbprintf(&b, `{{"protocolVersion":%d,"agentCapabilities":{{"loadSession":true,"promptCapabilities":{{"image":true,"audio":false,"embeddedContext":true}},"mcpCapabilities":{{"http":false,"sse":false}},"sessionCapabilities":{{"list":{{}},"resume":{{}},"close":{{}}}}}},"authMethods":[],"agentInfo":{{"name":"nodecode","title":"Nodecode"`, ACP_PROTOCOL)
		wire.str_member(&b, "version", a.options.version)
		strings.write_string(&b, "}}")
		respond(id, strings.to_string(b))
	case "authenticate":
		respond(id, "{}")
	case "session/new":
		new_session(a, id, params)
	case "session/load":
		load_session(a, id, params, true)
	case "session/resume":
		load_session(a, id, params, false)
	case "session/list":
		list_sessions(a, id, params)
	case "session/close":
		close_session(a, id, params)
	case "session/prompt":
		prompt(a, id, params)
	case "session/set_config_option":
		set_option(a, id, params)
	case:
		respond_error(id, NO_METHOD, fmt.tprintf("%s is not a method this agent has", method))
	}
}

// opened links to a session, which takes the place of one of that id. The
// caller answers the editor.
@(private = "file")
opened :: proc(a: ^Acp, session, folder, opening: string, history: bool) -> (s: ^Editor_Session, problem: string) {
	s = new(Editor_Session)
	s.a, s.opening, s.show_history = a, strings.clone(opening), history
	if s.link, problem = connect(a.options); problem != "" {
		return
	}
	listen(s.link, s, session_event)
	if session != "" {
		s.id = strings.clone(session)
		if problem = put(s); problem != "" {
			drop(s)
			return
		}
	}
	if _, problem = choose(s.link, session, folder); problem != "" {
		drop(s)
		return
	}
	if session == "" {
		s.id = strings.clone(s.link.session)
		problem = put(s)
	}
	follow(s.link, 0)
	return
}

@(private = "file")
put :: proc(s: ^Editor_Session) -> (problem: string) {
	sync.guard(&s.a.lock)
	if old := s.a.sessions[s.id]; old != nil {
		if old.opening != "" {
			return "the session is being opened already"
		}
		end_prompt(old, "cancelled")
		old.closed = true
		close(old.link)
	}
	s.a.sessions[s.id] = s
	return ""
}

@(private = "file")
drop :: proc(s: ^Editor_Session) {
	sync.guard(&s.a.lock)
	if s.a.sessions[s.id] == s {
		delete_key(&s.a.sessions, s.id)
	}
	s.closed = true
	close(s.link)
}

@(private = "file")
folder_of :: proc(id: string, params: wire.Value) -> (folder: string, ok: bool) {
	folder = wire.str(params, "cwd")
	if !strings.has_prefix(folder, "/") {
		respond_error(id, INVALID_PARAMS, "cwd must be an absolute path")
		return "", false
	}
	return folder, true
}

@(private = "file")
new_session :: proc(a: ^Acp, id: string, params: wire.Value) {
	folder, ok := folder_of(id, params)
	if !ok {
		return
	}
	s, problem := opened(a, "", folder, "", false)
	if problem != "" {
		respond_error(id, INTERNAL_ERROR, problem)
		return
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "sessionId", s.id)
	state, _ := ask(a.link, "get_state", s.id)
	wire.raw_member(&b, "configOptions", config_options(a, wire.at(state, "target")))
	strings.write_byte(&b, '}')
	respond(id, strings.to_string(b))
	offer_commands(s)
}

@(private = "file")
load_session :: proc(a: ^Acp, id: string, params: wire.Value, history: bool) {
	if _, ok := folder_of(id, params); !ok {
		return
	}
	session := wire.str(params, "sessionId")
	if session == "" {
		respond_error(id, INVALID_PARAMS, "sessionId is required")
		return
	}
	// Answered once the replay is over, by session_event.
	if _, problem := opened(a, session, "", id, history); problem != "" {
		respond_error(id, NOT_READY, problem)
	}
}

@(private = "file")
list_sessions :: proc(a: ^Acp, id: string, params: wire.Value) {
	found, problem := ask(a.link, "list_sessions", "", {"cwd", wire.str(params, "cwd")})
	if problem != "" {
		respond_error(id, INTERNAL_ERROR, problem)
		return
	}
	all := wire.array(found, "sessions")
	start, _ := strconv.parse_int(wire.str(params, "cursor"))
	start = clamp(start, 0, len(all))
	end := min(start + ACP_PAGE, len(all))
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"sessions":[`)
	for entry in all[start:end] {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "sessionId", wire.str(entry, "id"))
		wire.str_member(&b, "cwd", wire.str(entry, "working_directory"))
		if title := wire.str(entry, "title"); title != "" {
			wire.str_member(&b, "title", title)
		}
		wire.str_member(&b, "updatedAt", wire.str(entry, "updated_at"))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	if end < len(all) {
		wire.str_member(&b, "nextCursor", fmt.tprint(end))
	}
	strings.write_byte(&b, '}')
	respond(id, strings.to_string(b))
}

@(private = "file")
close_session :: proc(a: ^Acp, id: string, params: wire.Value) {
	s: ^Editor_Session
	{
		sync.guard(&a.lock)
		if s = a.sessions[wire.str(params, "sessionId")]; s != nil {
			cancel_prompt(s)
			end_prompt(s, "cancelled")
		}
	}
	if s != nil {
		drop(s)
	}
	respond(id, "{}")
}

// config_options is what the editor may choose of a session, given the target
// the gateway says it has: the model, and the effort if the model has any.
@(private = "file")
config_options :: proc(a: ^Acp, target: wire.Value) -> string {
	provider, model, effort := wire.str(target, "provider"), wire.str(target, "model"), wire.str(target, "effort")
	found, _ := ask(a.link, "list_models", "")
	models := wire.array(found, "models")
	b := strings.builder_make(context.temp_allocator)
	option :: proc(b: ^strings.Builder, value, name: string) {
		wire.comma(b)
		strings.write_byte(b, '{')
		wire.str_member(b, "value", value)
		wire.str_member(b, "name", name)
		strings.write_byte(b, '}')
	}
	strings.write_string(&b, `[{"id":"model","name":"Model","category":"model","type":"select"`)
	wire.str_member(&b, "currentValue", fmt.tprintf("%s/%s", provider, model))
	wire.member(&b, "options")
	strings.write_byte(&b, '[')
	is_listed := false
	for m in models {
		is_listed |= wire.str(m, "provider") == provider && wire.str(m, "model") == model
	}
	// The list goes by provider. One that is not in it comes first.
	group := ""
	open_group :: proc(b: ^strings.Builder, group: ^string, id: string) {
		if group^ == id {
			return
		}
		if group^ != "" {
			strings.write_string(b, "]}")
		}
		group^ = id
		wire.comma(b)
		strings.write_byte(b, '{')
		wire.str_member(b, "group", id)
		wire.str_member(b, "name", id)
		wire.member(b, "options")
		strings.write_byte(b, '[')
	}
	has_group := false
	for m in models {
		has_group |= wire.str(m, "provider") == provider
	}
	if !is_listed && !has_group {
		open_group(&b, &group, provider)
		option(&b, fmt.tprintf("%s/%s", provider, model), model)
	}
	for m in models {
		id := wire.str(m, "provider")
		fresh := id != group
		open_group(&b, &group, id)
		if fresh && !is_listed && id == provider {
			option(&b, fmt.tprintf("%s/%s", provider, model), model)
		}
		option(&b, fmt.tprintf("%s/%s", id, wire.str(m, "model")), wire.str(m, "name"))
	}
	if group != "" {
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}")
	if rungs := wire.array(target, "efforts"); len(rungs) > 0 {
		wire.comma(&b)
		strings.write_string(&b, `{"id":"effort","name":"Reasoning","category":"thought_level","type":"select"`)
		wire.str_member(&b, "currentValue", effort if effort != "" else "default")
		wire.member(&b, "options")
		strings.write_byte(&b, '[')
		if effort == "" {
			option(&b, "default", "Model default")
		}
		for rung in rungs {
			option(&b, wire.str(rung), wire.str(rung))
		}
		strings.write_string(&b, "]}")
	}
	strings.write_byte(&b, ']')
	return strings.to_string(b)
}

@(private = "file")
set_option :: proc(a: ^Acp, id: string, params: wire.Value) {
	session, value := wire.str(params, "sessionId"), wire.str(params, "value")
	{
		sync.guard(&a.lock)
		if a.sessions[session] == nil {
			respond_error(id, NOT_READY, fmt.tprintf("session %s is not open here: session/load or session/resume it first", session))
			return
		}
	}
	chosen: wire.Value
	problem: string
	option := wire.str(params, "configId")
	switch {
	case option != "model" && option != "effort":
		problem = fmt.tprintf("no config option %q: model and effort are", option)
	case value == "":
		problem = "value is required"
	case option == "effort":
		chosen, problem = ask(a.link, "select_effort", session, {"effort", "" if value == "default" else value})
	case:
		provider, _, model := strings.partition(value, "/")
		if provider == "" || model == "" {
			problem = fmt.tprintf("%q names no model: the value is PROVIDER/MODEL", value)
			break
		}
		chosen, problem = ask(a.link, "select_model", session, {"provider", provider}, {"model", model})
	}
	if problem != "" {
		respond_error(id, INVALID_PARAMS, problem)
		return
	}
	respond(id, fmt.tprintf(`{{"configOptions":%s}}`, config_options(a, wire.at(chosen, "target"))))
}

// content is a prompt's blocks: one text, in which files the editor attached
// are written out under their path or named by it, and the images.
@(private = "file")
content :: proc(blocks: []wire.Value) -> (text: string, pictures: []Picture, problem: string) {
	path_of :: proc(uri: string) -> string {
		if !strings.has_prefix(uri, "file://") {
			return uri
		}
		path, ok := net.percent_decode(uri[len("file://"):], context.temp_allocator)
		return path if ok else uri
	}
	parts := make([dynamic]string, context.temp_allocator)
	shown := make([dynamic]Picture, context.temp_allocator)
	for block in blocks {
		switch kind := wire.str(block, "type"); kind {
		case "text":
			append(&parts, wire.str(block, "text"))
		case "image":
			append(&shown, Picture{wire.str(block, "mimeType"), wire.str(block, "data")})
		case "resource_link":
			name := wire.str(block, "name")
			append(&parts, fmt.tprintf("%s: %s", name if name != "" else "file", path_of(wire.str(block, "uri"))))
		case "resource":
			where_ := path_of(wire.str(block, "resource", "uri"))
			if body, whole := wire.at(block, "resource", "text").(json.String); whole {
				append(&parts, fmt.tprintf("%s:\n```\n%s\n```", where_, body))
			} else {
				append(&parts, fmt.tprintf("attached: %s", where_))
			}
		case:
			return "", nil, fmt.tprintf("a prompt's %s cannot be taken", kind)
		}
	}
	return strings.join(parts[:], "\n\n", context.temp_allocator), shown[:], ""
}

@(private = "file")
prompt :: proc(a: ^Acp, id: string, params: wire.Value) {
	session := wire.str(params, "sessionId")
	text, pictures, problem := content(wire.array(params, "prompt"))
	slash := problem == "" && strings.has_prefix(text, "/") && is_command(a, text)
	s: ^Editor_Session
	command: string
	{
		sync.guard(&a.lock)
		s = a.sessions[session]
		switch {
		case s == nil:
			respond_error(id, NOT_READY, fmt.tprintf("session %s is not open here: session/load or session/resume it first", session))
			return
		case problem != "":
			respond_error(id, INVALID_PARAMS, problem)
			return
		case strings.trim_space(text) == "" && len(pictures) == 0:
			respond_error(id, INVALID_PARAMS, "the prompt is empty")
			return
		case s.prompt != "":
			respond_error(id, INVALID_PARAMS, fmt.tprintf("a prompt is already running in session %s", session))
			return
		}
		command = new_command()
		s.prompt, s.command, s.turn, s.cancelled = strings.clone(id), command, "", false
	}
	if slash {
		line := new(Slash_Line)
		line^ = {s, strings.clone(text)}
		in_background(line, run_slash)
		return
	}
	if _, refused := ask(s.link, "start_turn", s.id, id = command, raw = prompt_member(text, pictures)); refused != "" && refused != WENT {
		sync.guard(&a.lock)
		if s.command == command {
			respond_error(s.prompt, INTERNAL_ERROR, refused)
			s.prompt, s.command = "", ""
		}
	}
}

@(private = "file")
is_command :: proc(a: ^Acp, text: string) -> bool {
	name := strings.fields(text, context.temp_allocator)[0][1:]
	found, _ := ask(a.link, "list_commands", "")
	for c in wire.array(found, "commands") {
		if wire.str(c, "name") == name {
			return true
		}
	}
	return false
}

@(private = "file")
Slash_Line :: struct {
	s:    ^Editor_Session,
	text: string,
}

@(private = "file")
run_slash :: proc(data: rawptr) {
	line := (^Slash_Line)(data)
	s := line.s
	response, refused := ask(s.link, "slash", s.id, {"line", line.text})
	said := refused if refused != "" else wire.str(response, "text")
	if wire.str(response, "session_id") != "" {
		said = fmt.tprintf("%s. Open it from the editor's list of threads", said)
	}
	sync.guard(&s.a.lock)
	chunk(s, "agent_message_chunk", said)
	end_prompt(s, "end_turn")
	delete(line.text)
	free(line)
}

// cancel_prompt stops the prompt in flight, or has it stopped as its turn
// begins. The caller holds the lock, as for the procedures below.
@(private = "file")
cancel_prompt :: proc(s: ^Editor_Session) {
	if s.prompt == "" {
		return
	}
	s.cancelled = true
	if s.turn != "" {
		send(s.link, command("cancel_turn", s.id, {"turn_id", s.turn}))
	}
}

@(private = "file")
end_prompt :: proc(s: ^Editor_Session, reason: string) {
	if s.prompt != "" {
		respond(s.prompt, fmt.tprintf(`{{"stopReason":"%s"}}`, "cancelled" if s.cancelled else reason))
	}
	s.prompt, s.command, s.turn = "", "", ""
}

@(private = "file")
update :: proc(s: ^Editor_Session, inside: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"jsonrpc":"2.0","method":"session/update","params":{`)
	wire.str_member(&b, "sessionId", s.id)
	wire.member(&b, "update")
	fmt.sbprintf(&b, "{{%s}}}}}}", inside)
	print_line(strings.to_string(b))
}

@(private = "file")
chunk :: proc(s: ^Editor_Session, kind, text: string) {
	if text == "" {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "sessionUpdate", kind)
	strings.write_string(&b, `,"content":{"type":"text"`)
	wire.str_member(&b, "text", text)
	strings.write_byte(&b, '}')
	update(s, strings.to_string(b))
}

@(private = "file")
offer_commands :: proc(s: ^Editor_Session) {
	found, _ := ask(s.a.link, "list_commands", "")
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"sessionUpdate":"available_commands_update","availableCommands":[`)
	for c in wire.array(found, "commands") {
		// The editor cannot be told to draw its transcript again.
		if wire.at(c, "moves").(json.Boolean) or_else false {
			continue
		}
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", wire.str(c, "name"))
		wire.str_member(&b, "description", wire.str(c, "description"))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	sync.guard(&s.a.lock)
	update(s, strings.to_string(b))
}

@(private = "file")
session_event :: proc(data: rawptr, event: Event) {
	s := (^Editor_Session)(data)
	opening: string
	{
		sync.guard(&s.a.lock)
		if s.closed {
			return
		}
		opening = session_told(s, event)
	}
	if opening != "" {
		state, _ := ask(s.a.link, "get_state", s.id)
		respond(opening, fmt.tprintf(`{{"configOptions":%s}}`, config_options(s.a, wire.at(state, "target"))))
		offer_commands(s)
	}
}

// session_told passes an event on. opening is the request to answer when it
// ended the replay that one asked for.
@(private = "file")
session_told :: proc(s: ^Editor_Session, event: Event) -> (opening: string) {
	if event.past && !s.show_history && event.kind != .Ready && event.kind != .Busy && event.kind != .Replay {
		return
	}
	if event.kind == .Started && event.command != "" && event.command == s.command {
		s.turn = strings.clone(event.turn)
		if s.cancelled {
			cancel_prompt(s)
		}
	}
	mine := s.turn != "" && event.turn == s.turn
	switch event.kind {
	case .Replay, .Title:
		if event.text != "" && s.id != "" {
			b := strings.builder_make(context.temp_allocator)
			strings.write_string(&b, `"sessionUpdate":"session_info_update"`)
			wire.str_member(&b, "title", event.text)
			update(s, strings.to_string(b))
		}
	case .Ready, .Busy:
		s.show_history = false
		if event.kind == .Ready && event.again && s.command != "" && s.turn == "" {
			respond_error(s.prompt, INTERNAL_ERROR, "the organism went before it took the prompt")
			s.prompt, s.command = "", ""
		}
		opening = s.opening
		s.opening = ""
	case .Asked:
		if event.past || !mine {
			chunk(s, "user_message_chunk", event.text)
		}
	case .Text:
		chunk(s, "agent_message_chunk", unsent(&s.text, event.text))
	case .Thinking:
		chunk(s, "agent_thought_chunk", unsent(&s.thought, event.text))
	case .Voided:
		voided(&s.text)
		voided(&s.thought)
	case .Answer:
		chunk(s, "agent_thought_chunk", unsent_of(&s.thought, event.thinking))
		chunk(s, "agent_message_chunk", unsent_of(&s.text, event.text))
	case .Call:
		update(s, call_update(event))
	case .Result:
		update(s, result_update(event))
	case .Completed, .Failed, .Cancelled:
		reset(&s.text)
		reset(&s.thought)
		switch {
		case !mine:
		case event.kind == .Failed && !s.cancelled:
			respond_error(s.prompt, INTERNAL_ERROR, event.text)
			s.prompt, s.command, s.turn = "", "", ""
		case:
			end_prompt(s, "cancelled" if event.kind == .Cancelled else "end_turn")
		}
	case .Gone:
		if s.prompt != "" {
			respond_error(s.prompt, INTERNAL_ERROR, event.text)
			s.prompt = ""
		}
	case .Started, .Note, .Lost, .Back:
	}
	return
}

@(private = "file")
call_update :: proc(event: Event) -> string {
	arguments, _ := wire.parse(event.text, false, context.temp_allocator)
	title, kind := event.name, "other"
	if source := strings.trim_space(wire.str(arguments, "run")); source != "" {
		title, kind = title_of(source), kind_of(source)
	} else if source = strings.trim_space(wire.str(arguments, "define")); source != "" {
		title, kind = title_of(source), "edit"
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "sessionUpdate", "tool_call")
	wire.str_member(&b, "toolCallId", unique_call(event))
	wire.str_member(&b, "title", title)
	wire.str_member(&b, "kind", kind)
	wire.str_member(&b, "status", "in_progress")
	wire.member(&b, "rawInput")
	if wire.is_object(arguments) {
		wire.encode(&b, arguments)
	} else {
		wire.quote(&b, event.text)
	}
	return strings.to_string(b)
}

// unique_call: some providers count their calls from zero in every answer, and
// an editor knows a call by its id for the whole session.
@(private = "file")
unique_call :: proc(event: Event) -> string {
	return fmt.tprintf("%s/%s", event.turn, event.call)
}

// title_of is code's leading note, else its first line.
@(private = "file")
title_of :: proc(source: string) -> string {
	line, _, _ := strings.partition(source, "\n")
	return strings.trim_space(strings.trim_left(line, "/") if strings.has_prefix(line, "//") else line)
}

@(private = "file")
kind_of :: proc(source: string) -> string {
	at := strings.index(source, "nc.")
	for at >= 0 {
		rest := source[at + 3:]
		for known in ([][2]string{{"sh(", "execute"}, {"edit(", "edit"}, {"write_file(", "edit"}, {"read_file(", "read"}, {"recall", "search"}}) {
			if strings.has_prefix(rest, known[0]) {
				return known[1]
			}
		}
		next := strings.index(rest, "nc.")
		at = at + 3 + next if next >= 0 else -1
	}
	return "other"
}

@(private = "file")
result_update :: proc(event: Event) -> string {
	shown := event.text
	if len(shown) > ACP_OUTPUT_LIMIT {
		shown = fmt.tprintf("%s\n... (%d more bytes)", shown[:ACP_OUTPUT_LIMIT], len(shown) - ACP_OUTPUT_LIMIT)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "sessionUpdate", "tool_call_update")
	wire.str_member(&b, "toolCallId", unique_call(event))
	wire.str_member(&b, "status", "failed" if event.failed else "completed")
	strings.write_string(&b, `,"content":[{"type":"content","content":{"type":"text"`)
	wire.str_member(&b, "text", shown)
	strings.write_string(&b, "}}]")
	return strings.to_string(b)
}
