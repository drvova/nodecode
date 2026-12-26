// client is the other end of the gateway's socket: it finds the organism that
// serves a home, or starts one, and follows one session of it. The line shell,
// a piped prompt, rpc, mcp and acp are each built on a Link.
package client

import "../gateway"
import "../home"
import "../messages"
import "../programs"
import "../service"
import "../sys"
import "../wire"
import "core:fmt"
import "core:math/rand"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

ATTACH_LIMIT :: 30 * time.Second
REATTACH_LIMIT :: 60 * time.Second
// A gateway that is well says hello at once.
HELLO_LIMIT :: 10 * time.Second

// Set for the process before the first attach.
Options :: struct {
	home:             home.Home,
	version:          string,
	// The gateway keeps its log in memory and has this one client.
	ephemeral:        bool,
}

Kind :: enum {
	// A replay begins; text is the session's title. past says it is the whole session.
	Replay,
	// Facts of the log.
	Started,
	Asked,
	Answer,
	Call,
	Result,
	Completed,
	Failed,
	Cancelled,
	// Files the turn before it changed by no step that says so.
	Changed,
	// An errand is over: name says it in a line, text is its last answer, steps the
	// files it changed, a JSON list of their paths.
	Errand,
	// The replay is over, and nothing runs or something does.
	Ready,
	Busy,
	// Live only.
	Text,
	Thinking,
	Voided,
	Note,
	Title,
	// What stands on the screen for this session, whole at each change: the line
	// of rows, and the questions, as questions_of reads them.
	Rows,
	Questions,
	// The plan, or how far it has come.
	Plan,
	// The commands there are changed.
	Commands,
	// What a command that was sent and not asked came to: text is its result.
	Reply,
	// The gateway went, came back, or did not.
	Lost,
	Back,
	Gone,
}

Event :: struct {
	kind:          Kind,
	// The session it is of; empty for what is of none.
	session:       string,
	turn, command: string,
	// When the log took it, as RFC 3339.
	at:            string,
	text:          string,
	// Asked: what a written command made of the text.
	sent:          string,
	thinking:      string,
	// Asked: what nodecode gathered for the prompt.
	facts:         string,
	// Call and Result: the call's id. Call: the tool's name, text its arguments.
	call, name:    string,
	failed:        bool,
	// Result, Changed: what was done, a JSON list or empty. Plan: that as it is made.
	// See organism.stepped. Rows: those that lead to a session, as they came; text
	// has the others.
	steps:         string,
	// Answer: the output limit cut it, and the next one is the rest of it.
	goes_on:       bool,
	// Answer: how many tokens it took, in and out, but for those a cache had;
	// 0 where that was not told.
	tokens:        int,
	// What it cost at API prices, where the model has one.
	dollars:       Maybe(f64),
	wake:          bool,
	// Note: a try to come, if of is not 0.
	retry:         Retry,
	// Note: the turn waits until then for a limit to end.
	until:         time.Time,
	// From a replay of the whole session, so it was there before.
	past:          bool,
	// Ready, Busy: the link was lost before this, and which connection it is of.
	again:         bool,
	connection:    int,
}

// Retry is an engine.Retry as the gateway tells it.
Retry :: struct {
	why:       string,
	wait:      time.Duration,
	count, of: int,
}

Link :: struct {
	options:         Options,
	session, folder: string,
	// Everything up to here was handed on.
	cursor:          int,
	// Whether attach had to start the organism.
	started:         bool,
	// The gateway's build and process.
	version, warning: string,
	pid:             int,
	again:           bool,
	// The session of the line that is being heard.
	about:           string,

	// Called on the link's thread, one at a time. An event's texts last for the call.
	data:            rawptr,
	on_event:        proc(data: rawptr, event: Event),
	// Set to be given the gateway's lines as they are, in place of events.
	on_line:         proc(data: rawptr, line: string),
	// Set by a client that puts the organism's questions to a person.
	answering:       bool,
	// Set to let the link go for good when the gateway does.
	once:            bool,

	lines:           sys.Lines,
	// Guards the rest.
	lock:            sync.Mutex,
	answered:        sync.Cond,
	fd:              sys.FD,
	lost, closed:    bool,
	answers:         map[string]string,
	// Counts the gateways this was attached to, and which of them each command
	// was written to, 0 for none.
	connection:      int,
	sent:            map[string]int,
}

// open attaches to the organism that serves the home, starting one when none
// does. Nothing is read from it until follow.
open :: proc(options: Options) -> (link: ^Link, problem: string) {
	if link, problem = connect(options); problem == "" {
		advise(link)
	}
	return
}

@(private)
connect :: proc(options: Options) -> (link: ^Link, problem: string) {
	link = new(Link)
	link.options = options
	link.fd = sys.NONE
	if problem = attach(link, ATTACH_LIMIT); problem != "" {
		return nil, problem
	}
	return
}

// advise says on stderr what the person should know of the organism.
@(private)
advise :: proc(link: ^Link) {
	if link.warning != "" {
		fmt.eprintfln("nodecode: %s", link.warning)
	}
	if link.started {
		return
	}
	if link.version != link.options.version {
		fmt.eprintfln("nodecode: the organism that runs, process %d, is another build: %s, and this is %s", link.pid, link.version, link.options.version)
	}
	for name in SETTINGS {
		if os.get_env(name, context.temp_allocator) != "" {
			fmt.eprintfln("nodecode: %s is set here, but the organism that runs, process %d, keeps the settings it started with", name, link.pid)
		}
	}
}

@(private)
SETTINGS := []string{"NODECODE_PROVIDER", "NODECODE_MODEL", "NODECODE_ENDPOINT", "NODECODE_API_KEY", "NODECODE_CONTEXT_TOKENS", "NODECODE_REASONING_EFFORT"}

@(private)
attach :: proc(link: ^Link, limit: time.Duration, again := false) -> (problem: string) {
	path := gateway.socket_path(link.options.home.root)
	if len(path) > sys.SOCKET_PATH && !link.options.ephemeral {
		return fmt.aprintf("%s is too long a path for a socket: use a home with a shorter one", path)
	}
	started := time.tick_now()
	link.started = false
	// One that the system keeps running comes back by itself, and another
	// started here would keep it out.
	kept := again && service.installed(link.options.home.root)
	why := "no organism answers"
	for time.tick_since(started) < limit {
		fd := sys.NONE
		if !link.options.ephemeral {
			fd = sys.dial(path)
		}
		if fd == sys.NONE && kept {
			time.sleep(100 * time.Millisecond)
			// Turned off, it does not come back.
			kept = service.installed(link.options.home.root) && time.tick_since(started) < limit / 2
			continue
		}
		if fd == sys.NONE {
			said: string
			said, fd = start_organism(link.options, aloud = !again)
			switch {
			case said == "ready":
				link.started = true
			case strings.has_prefix(said, "busy "):
				// One is on its way in, or out.
				why = fmt.tprintf("another nodecode-odin, process %s, holds %s/odin and does not answer", said[5:], link.options.home.root)
				time.sleep(100 * time.Millisecond)
				continue
			case:
				return strings.clone(said)
			}
		}
		if problem = greet(link, fd); problem != "" {
			sys.close(fd)
			return
		}
		if link.version != "" {
			sync.guard(&link.lock)
			link.fd, link.lost = fd, false
			link.connection += 1
			return ""
		}
		sys.close(fd)
		if link.options.ephemeral {
			return "the organism ended as it started"
		}
		// It was on its way out. The next look finds none.
		time.sleep(20 * time.Millisecond)
	}
	return strings.clone(why)
}

// greet reads the gateway's hello. No version and no problem is one that closed.
@(private)
greet :: proc(link: ^Link, fd: sys.FD) -> (problem: string) {
	link.lines.fd, link.lines.start, link.lines.end = fd, 0, 0
	link.version = ""
	if sys.wait({fd}, HELLO_LIMIT) == {} {
		return fmt.aprintf("the organism that serves %s does not answer. Stop it, and try again", link.options.home.root)
	}
	line, ok := sys.next_line(&link.lines)
	if !ok {
		return ""
	}
	hello, _ := wire.parse(line, false, context.temp_allocator)
	link.pid = wire.integer(hello, "payload", "pid")
	link.version = strings.clone(wire.str(hello, "payload", "version"))
	link.warning = strings.clone(wire.str(hello, "payload", "warning"))
	if protocol := wire.integer(hello, "payload", "protocol"); protocol != gateway.PROTOCOL {
		return fmt.aprintf("the organism that runs, process %d, is another build (%s) that this one (%s) cannot talk to. Stop it, and try again", link.pid, link.version, link.options.version)
	}
	return ""
}

// BUILDING begins a line that a gateway writes ahead of what it says of its start:
// a cell's name follows.
BUILDING :: "building "

// show_building puts what is waited for on the person's terminal, over the last one;
// nothing takes it away. Plain characters, as the terminal is not set up yet.
@(private)
show_building :: proc(cell: string) {
	text := fmt.tprintf("nodecode: building the cell %s", cell) if cell != "" else ""
	fmt.eprintf("\r%s\r%s", strings.repeat(" ", 72, context.temp_allocator), text)
}

// start_organism runs this binary as a gateway that lasts while it is used. It
// answers what that said of its start: ready, busy PID, or why it cannot. It is
// handed its client, whose end comes back as fd: one that had yet to connect
// would find it gone when another came and left before. aloud says on a terminal
// which cell it builds.
@(private)
start_organism :: proc(options: Options, aloud: bool) -> (said: string, fd: sys.FD) {
	fd = sys.NONE
	self, known := sys.own_program()
	if !known || !os.exists(self) {
		self = os.args[0]
	}
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, self)
	// Another home is NODECODE_HOME's, which it inherits.
	if name := home.name_of(options.home.root); name != "" {
		append(&argv, "-p", name)
	}
	append(&argv, "serve", "--while-used")

	folder := home.path(options.home, "odin", context.temp_allocator)
	if make_err := sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User}); make_err != nil {
		return fmt.aprintf("%s cannot be made: %v", folder, make_err), sys.NONE
	}
	// What it has to say past its start, a crash included.
	log := sys.append_to(fmt.tprintf("%s/gateway.log", folder))
	if log == sys.NONE {
		return fmt.aprintf("%s/gateway.log cannot be opened: %s", folder, sys.failure()), sys.NONE
	}
	defer sys.close(log)
	from, to, piped := sys.pipe()
	if !piped {
		return "the system has no pipe to give", sys.NONE
	}
	defer sys.close(from)
	if options.ephemeral {
		append(&argv, "--ephemeral")
	}
	input: sys.FD
	paired: bool
	if fd, input, paired = sys.pair(); !paired {
		sys.close(to)
		return "the system has no socket to give", sys.NONE
	}
	ok := programs.detach(argv[:], options.home.root, input, to, log)
	sys.close(to)
	sys.close(input)
	b := strings.builder_make(context.temp_allocator)
	chunk: [1024]byte
	seen := 0
	shown := false
	for ok {
		n := sys.read(from, chunk[:])
		if n <= 0 {
			break
		}
		strings.write_bytes(&b, chunk[:n])
		for strings.has_prefix(strings.to_string(b)[seen:], BUILDING) {
			line, end, _ := strings.partition(strings.to_string(b)[seen:], "\n")
			if end == "" {
				break
			}
			seen += len(line) + len(end)
			if aloud && os.is_tty(os.stderr) {
				show_building(line[len(BUILDING):])
				shown = true
			}
		}
	}
	if shown {
		show_building("")
	}
	said = strings.trim_space(strings.to_string(b)[seen:])
	if said == "" {
		said = fmt.tprintf("the organism did not start: %s/gateway.log may say why", folder)
	}
	if said != "ready" && fd != sys.NONE {
		sys.close(fd)
		fd = sys.NONE
	}
	return
}

// listen begins to hand on what the gateway says, on a thread of the link's own.
listen :: proc(link: ^Link, data: rawptr, on_event: proc(data: rawptr, event: Event)) {
	link.data, link.on_event = data, on_event
	sys.apart(link, pump)
}

// close lets the gateway go. An organism started for this client alone then stops.
close :: proc(link: ^Link) {
	sync.guard(&link.lock)
	link.closed = true
	sys.hang_up(link.fd)
}

@(private)
pump :: proc(link: ^Link) {
	for {
		for {
			free_all(context.temp_allocator)
			line, ok := sys.next_line(&link.lines)
			if !ok {
				break
			}
			hear(link, line)
		}
		{
			sync.guard(&link.lock)
			link.lost = true
			sys.close(link.fd)
			link.fd = sys.NONE
			sync.cond_broadcast(&link.answered)
			if link.closed {
				return
			}
		}
		if link.once || link.options.ephemeral {
			tell(link, {kind = .Gone, text = "the organism ended"})
			return
		}
		tell(link, {kind = .Lost})
		if problem := attach(link, REATTACH_LIMIT, again = true); problem != "" {
			tell(link, {kind = .Gone, text = problem})
			return
		}
		link.again = true
		tell(link, {kind = .Back})
		// Under its own id again, should nothing have been stored in it yet.
		if link.session != "" {
			send(link, command(.create_session, link.session, {"cwd", link.folder}))
			follow(link, link.cursor)
		}
	}
}

@(private)
tell :: proc(link: ^Link, event: Event) {
	if link.on_event != nil {
		event := event
		event.session = link.about
		link.on_event(link.data, event)
	}
}

// hear takes one of the gateway's lines apart.
@(private)
hear :: proc(link: ^Link, line: string) {
	frame, _ := wire.parse(line, false, context.temp_allocator)
	payload := wire.at(frame, "payload")
	kind, known := messages.named(&messages.TOLD, wire.str(payload, "type"))
	if known && kind == .Result {
		id := wire.str(payload, "result", "command_id")
		sync.guard(&link.lock)
		if id in link.answers {
			link.answers[id] = strings.clone(line)
			sync.cond_broadcast(&link.answered)
			return
		}
	}
	if link.on_line != nil {
		link.on_line(link.data, line)
		return
	}
	link.about = wire.str(frame, "session_id")
	defer link.about = ""
	// A frame of the session before a switch.
	{
		sync.guard(&link.lock)
		if link.about != "" && link.about != link.session {
			return
		}
	}
	if !known {
		return
	}
	switch kind {
	case .Hello:
		// greet took it.
	case .Resumed:
		_, resumed := wire.integer(payload, "resumed_after")
		tell(link, {kind = .Replay, text = wire.str(payload, "title"), past = !resumed})
		for fact in wire.array(payload, "accumulated_frames") {
			told(link, fact, !resumed)
		}
		link.cursor = max(link.cursor, wire.integer(frame, "cursor"))
		tell(link, {kind = .Busy if wire.str(payload, "admission_state") == "active" else .Ready, past = !resumed, again = link.again, connection = link.connection})
		link.again = false
	case .Event:
		told(link, wire.at(payload, "frame"), false)
	case .Resync:
		follow(link, 0)
	case .Delta:
		event := Event{turn = wire.str(payload, "turn_id"), text = wire.str(payload, "delta", "text")}
		piece, is_ours := messages.named(&messages.PIECES, wire.str(payload, "delta", "type"))
		if !is_ours {
			return
		}
		switch piece {
		case .Text:
			event.kind = .Text
		case .Thought:
			event.kind = .Thinking
		case .Reset:
			event.kind = .Voided
		}
		tell(link, event)
	case .Result:
		b := strings.builder_make(context.temp_allocator)
		wire.encode(&b, wire.at(payload, "result"))
		tell(link, {kind = .Reply, command = wire.str(payload, "result", "command_id"), text = strings.to_string(b)})
	case .Note:
		retry := Retry {
			why   = wire.str(payload, "retry", "why"),
			wait  = time.Duration(wire.integer(payload, "retry", "wait_ms")) * time.Millisecond,
			count = wire.integer(payload, "retry", "count"),
			of    = wire.integer(payload, "retry", "of"),
		}
		tell(link, {kind = .Note, text = wire.str(payload, "text"), retry = retry, until = moment_of(payload, "until_ms")})
	case .Notice:
		text := wire.str(payload, "text")
		if cell := wire.str(payload, "cell"); cell != "" {
			text = fmt.tprintf("%s: %s", cell, text)
		}
		if level := wire.str(payload, "level"); level != "info" {
			text = fmt.tprintf("%s: %s", level, text)
		}
		tell(link, {kind = .Note, text = text})
	case .Plan:
		b := strings.builder_make(context.temp_allocator)
		wire.encode(&b, wire.at(payload, "steps"))
		tell(link, {kind = .Plan, steps = strings.to_string(b)})
	case .Rows:
		texts := make([dynamic]string, context.temp_allocator)
		leads := strings.builder_make(context.temp_allocator)
		strings.write_byte(&leads, '[')
		for row in wire.array(payload, "rows") {
			if of := wire.str(row, "session_id"); of != "" && of != link.session {
				continue
			}
			if wire.str(row, "opens") == "" {
				append(&texts, wire.str(row, "text"))
			} else {
				wire.comma(&leads)
				wire.encode(&leads, row)
			}
		}
		strings.write_byte(&leads, ']')
		tell(link, {kind = .Rows, text = strings.join(texts[:], " · ", context.temp_allocator), steps = strings.to_string(leads)})
	case .Questions:
		b := strings.builder_make(context.temp_allocator)
		wire.encode(&b, payload)
		tell(link, {kind = .Questions, text = strings.to_string(b)})
	case .Commands_Changed:
		tell(link, {kind = .Commands})
	case .Titled:
		tell(link, {kind = .Title, text = wire.str(payload, "title")})
	case .Refusal:
		tell(link, {kind = .Note, text = wire.str(payload, "message")})
	}
}

@(private)
told :: proc(link: ^Link, fact: wire.Value, past: bool) {
	seq := wire.integer(fact, "seq")
	link.cursor = max(link.cursor, seq)
	payload := wire.at(fact, "event", "payload")
	event := Event{
		turn = wire.str(fact, "turn_id"), command = wire.str(fact, "event", "metadata", "command_id"),
		at = wire.str(fact, "event", "metadata", "occurred_at"),
		past = past, wake = wire.yes(payload, "wake"),
	}
	which, known := messages.named(&messages.FACTS, wire.str(fact, "event", "type"))
	if !known {
		return
	}
	switch which {
	case .Started:
		event.kind = .Started
	case .Asked:
		event.kind, event.text = .Asked, wire.str(payload, "message", "content")
		event.facts = wire.str(payload, "facts")
		if typed := wire.str(payload, "typed"); typed != "" {
			event.text, event.sent = typed, event.text
		}
	case .Answer:
		event.kind, event.text = .Answer, wire.str(payload, "message", "content")
		event.thinking = wire.str(payload, "message", "reasoning_content")
		event.goes_on = wire.yes(payload, "goes-on")
		event.tokens = wire.integer(payload, "tokens")
		if said, there := wire.given(payload, "dollars"); there {
			event.dollars = wire.number(said)
		}
	case .Call:
		event.kind, event.text = .Call, wire.str(payload, "arguments")
		event.call, event.name = wire.str(payload, "call-id"), wire.str(payload, "tool-name")
	case .Result:
		event.kind, event.text = .Result, wire.str(payload, "result")
		event.call = wire.str(payload, "call-id")
		event.failed = wire.yes(payload, "failed")
		event.steps = steps_of(payload)
	case .Changed:
		event.kind, event.steps = .Changed, steps_of(payload)
	case .Completed:
		event.kind = .Completed
	case .Failed:
		if seq == 0 {
			// It could not even be stored, nor may its start have been.
			event.kind = .Started
			tell(link, event)
		}
		event.kind, event.text = .Failed, wire.str(payload, "detail")
	case .Cancelled:
		event.kind = .Cancelled
	case .Errand_Ended:
		event.kind, event.text = .Errand, wire.str(payload, "answer")
		files := wire.at(payload, "files")
		b := strings.builder_make(context.temp_allocator)
		wire.encode(&b, files)
		event.steps = strings.to_string(b)
		event.failed = wire.str(payload, "outcome") == "failed"
		event.name = fmt.tprintf("Errand %s · %s", wire.str(payload, "outcome"), wire.str(payload, "task"))
		if reason := wire.str(payload, "reason"); reason != "" {
			event.name = fmt.tprintf("%s · %s", event.name, reason)
		}
		if count := len(wire.array(files)); count > 0 {
			event.name = fmt.tprintf("%s · %d file%s", event.name, count, "" if count == 1 else "s")
		}
	}
	tell(link, event)
}

@(private)
steps_of :: proc(payload: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	if steps := wire.at(payload, "steps"); steps != nil {
		wire.encode(&b, steps)
	}
	return strings.to_string(b)
}

Question :: struct {
	id, session, title, detail: string,
	choices:                    []string,
	// Counted from the moment it was told.
	left:                       time.Duration,
}

// questions_of reads a Questions event's text. All of it is the temp allocator's.
questions_of :: proc(text: string) -> []Question {
	context.allocator = context.temp_allocator
	payload, _ := wire.parse(text)
	now, _ := time.rfc3339_to_time_utc(wire.str(payload, "now"))
	listed := wire.array(payload, "questions")
	questions := make([]Question, len(listed))
	for q, i in listed {
		expires, _ := time.rfc3339_to_time_utc(wire.str(q, "expires_at"))
		choices := make([dynamic]string)
		for choice in wire.array(q, "choices") {
			append(&choices, choice.(string) or_else "")
		}
		questions[i] = {wire.str(q, "question_id"), wire.str(q, "session_id"), wire.str(q, "title"), wire.str(q, "detail"), choices[:], time.diff(now, expires)}
	}
	return questions
}

send :: proc(link: ^Link, line: string, id := "") -> bool {
	sync.guard(&link.lock)
	written := !link.lost && sys.write_all(link.fd, line)
	if id != "" {
		link.sent[strings.clone(id)] = link.connection if written else 0
	}
	return written
}

// untaken says that a prompt, sent as the command id and begun by no turn, was
// lost with an earlier gateway. One may be sent to the next before its Ready is
// heard, and that one was not.
untaken :: proc(link: ^Link, event: Event, id: string) -> bool {
	sync.guard(&link.lock)
	connection, known := link.sent[id]
	return event.kind == .Ready && event.again && known && connection < event.connection
}

new_command :: proc() -> string {
	return fmt.aprintf("command-%016x", rand.uint64())
}

// command is a line for the gateway. An id is only for a client that looks for the answer.
command :: proc(kind: messages.Ask, session: string, members: ..[2]string, id := "", raw := "") -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "type", messages.name_of(kind))
	wire.str_member(&b, "command_id", id if id != "" else new_command())
	if session != "" {
		wire.str_member(&b, "session_id", session)
	}
	for member in members {
		wire.str_member(&b, member[0], member[1])
	}
	if raw != "" {
		wire.comma(&b)
		strings.write_string(&b, raw)
	}
	strings.write_string(&b, "}\n")
	return strings.to_string(b)
}

// Picture is an image a program sent: its media type, and its bytes in base64.
Picture :: struct {
	media, data: string,
}

// prompt_member is a start_turn's request.
prompt_member :: proc(text: string, pictures: []Picture = nil) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"request":{`)
	if len(pictures) == 0 {
		wire.str_member(&b, "prompt", text)
	} else {
		wire.member(&b, "content")
		strings.write_string(&b, `[{"type":"text"`)
		wire.str_member(&b, "text", text)
		strings.write_byte(&b, '}')
		for picture in pictures {
			wire.comma(&b)
			strings.write_string(&b, `{"type":"image","source":{"type":"base64"`)
			wire.str_member(&b, "media_type", picture.media)
			wire.str_member(&b, "data", picture.data)
			strings.write_string(&b, "}}")
		}
		strings.write_byte(&b, ']')
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

// The command may have been carried out all the same.
WENT :: "the organism went before it answered"

// ask sends a command and waits for its result, which is the temp allocator's.
// problem is the gateway's refusal, or that it went before it answered. The
// link's own thread must not ask: it is the one that hears the answer.
ask :: proc(link: ^Link, kind: messages.Ask, session: string, members: ..[2]string, id := "", raw := "") -> (response: wire.Value, problem: string) {
	id := id if id != "" else new_command()
	{
		sync.guard(&link.lock)
		link.answers[id] = ""
	}
	sent := send(link, command(kind, session, ..members, id = id, raw = raw), id)
	sync.guard(&link.lock)
	for sent && link.answers[id] == "" && !link.lost {
		sync.cond_wait(&link.answered, &link.lock)
	}
	line := link.answers[id]
	delete_key(&link.answers, id)
	if line == "" {
		return nil, WENT
	}
	frame, _ := wire.parse(line, false, context.temp_allocator)
	delete(line)
	result := wire.at(frame, "payload", "result")
	if wire.str(result, "status") == "rejected" {
		return nil, wire.str(result, "message")
	}
	return wire.at(result, "response"), ""
}

// choose moves the link to a session: a stored one, or with a folder and no id a
// new one. Nothing of it is told until follow. state is get_state's response.
choose :: proc(link: ^Link, id, folder: string) -> (state: wire.Value, problem: string) {
	id := id
	if id == "" {
		made: wire.Value
		if made, problem = ask(link, .create_session, "", {"cwd", folder}); problem != "" {
			return
		}
		id = wire.str(made, "session_id")
	}
	if state, problem = ask(link, .get_state, id); problem != "" {
		return
	}
	sync.guard(&link.lock)
	link.session, link.cursor = strings.clone(id), 0
	link.folder = strings.clone(wire.str(state, "session", "cwd"))
	return
}

// follow subscribes to the link's session, past a cursor.
follow :: proc(link: ^Link, cursor: int) -> bool {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "type", messages.name_of(.set_session_subscriptions))
	strings.write_string(&b, `,"subscriptions":[{`)
	wire.str_member(&b, "session_id", link.session)
	if cursor > 0 {
		wire.member(&b, "cursor")
		fmt.sbprint(&b, cursor)
	}
	strings.write_string(&b, "}]")
	if link.answering {
		wire.raw_member(&b, "answers", "true")
	}
	strings.write_string(&b, "}\n")
	return send(link, strings.to_string(b))
}

// moment_of is a member that counts milliseconds as Unix does; zero without it.
moment_of :: proc(value: wire.Value, name: string) -> time.Time {
	at := i64(wire.integer(value, name))
	return time.unix(at / 1000, at % 1000 * 1_000_000) if at > 0 else {}
}
