package client

import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// mcp is a Model Context Protocol server on stdio with one tool: a prompt for
// the organism, answered by its last message. The session is the pipe's own.

MCP_PROTOCOL :: "2024-11-05"
MCP_TOOL :: "evaluate-in-nodecode"
MCP_LIMIT :: 30 * time.Minute

@(private = "file")
TOOLS :: `{"tools":[{"name":"` + MCP_TOOL + `","description":"Ask the running nodecode organism a prompt. Its model receives the prompt, may evaluate Odin in the running program, run tools, or write definitions to its layer, and the final assistant message answers this call. Use it for work that draws on what the organism has kept, not to evaluate one line of code.","inputSchema":{"type":"object","properties":{"prompt":{"type":"string","description":"The prompt nodecode's organism runs."}},"required":["prompt"]}}]}`

@(private = "file")
Mcp :: struct {
	link:       ^Link,
	version:    string,
	// Guards the rest.
	lock:       sync.Mutex,
	ready:      bool,
	// The request in flight, and the command and turn that answer it.
	id:         string,
	command:    string,
	turn:       string,
	said:       string,
	// The next answer is the rest of what was said.
	goes_on:    bool,
	began:      time.Tick,
}

mcp :: proc(options: Options, folder: string) -> int {
	link, problem := open(options)
	if problem != "" {
		fmt.eprintfln("nodecode: %s", problem)
		return 1
	}
	// Not this frame's: the link's thread reads it until the process is gone.
	m := new(Mcp)
	m.link, m.version = link, options.version
	listen(link, m, mcp_event)
	if _, problem = choose(link, "", folder); problem != "" {
		fmt.eprintfln("nodecode: %s", problem)
		return 1
	}
	follow(link, 0)
	watch_calls(m)
	read_messages(m, mcp_message)
	close(link)
	return 0
}

@(private = "file")
mcp_message :: proc(data: rawptr, id, method: string, message: wire.Value) {
	m := (^Mcp)(data)
	switch {
	case method == "":
		// An answer, and this server asks nothing.
	case method == "notifications/initialized":
		sync.guard(&m.lock)
		m.ready = true
	case method == "notifications/cancelled":
		b := strings.builder_make(context.temp_allocator)
		wire.encode(&b, wire.at(message, "params", "requestId"))
		sync.guard(&m.lock)
		if m.id != "" && m.id == strings.to_string(b) {
			// The client wants no answer any more.
			m.id = "-"
			cancel(m)
		}
	case id == "":
		// Any other notification is one to ignore.
	case method == "initialize":
		b := strings.builder_make(context.temp_allocator)
		strings.write_string(&b, `{"protocolVersion":"` + MCP_PROTOCOL + `","capabilities":{"tools":{"listChanged":false}},"serverInfo":{"name":"nodecode"`)
		wire.str_member(&b, "version", m.version)
		strings.write_string(&b, "}}")
		respond(id, strings.to_string(b))
	case method == "ping":
		respond(id, "{}")
	case method == "tools/list":
		respond(id, TOOLS)
	case method == "tools/call":
		mcp_call(m, id, message)
	case:
		respond_error(id, NO_METHOD, fmt.tprintf("method not found: %s", method))
	}
}

@(private = "file")
mcp_call :: proc(m: ^Mcp, id: string, message: wire.Value) {
	prompt := wire.str(message, "params", "arguments", "prompt")
	name := wire.str(message, "params", "name")
	command: string
	{
		sync.guard(&m.lock)
		switch {
		case !m.ready:
			respond_error(id, NOT_READY, "notifications/initialized has not been received; initialize first")
			return
		case name != MCP_TOOL:
			respond_error(id, INVALID_PARAMS, fmt.tprintf("no tool is named %q", name))
			return
		case strings.trim_space(prompt) == "":
			respond_error(id, INVALID_PARAMS, "arguments.prompt must be a non-empty string")
			return
		case m.id != "":
			respond_error(id, NOT_READY, "a previous tools/call is still running; wait for it to complete")
			return
		}
		command = new_command()
		m.id, m.command, m.turn, m.said, m.goes_on = strings.clone(id), command, "", "", false
		m.began = time.tick_now()
	}
	// The turn may be over before this returns, so the events find the call by its command.
	if _, problem := ask(m.link, "start_turn", m.link.session, id = command, raw = prompt_member(prompt)); problem != "" && problem != WENT {
		sync.guard(&m.lock)
		if m.command == command {
			mcp_answer(m, problem, true)
		}
	}
}

// mcp_answer ends the call in flight. The caller holds the lock.
@(private = "file")
mcp_answer :: proc(m: ^Mcp, text: string, failed := false) {
	if m.id != "" && m.id != "-" {
		b := strings.builder_make(context.temp_allocator)
		strings.write_string(&b, `{"content":[{"type":"text"`)
		wire.str_member(&b, "text", text)
		strings.write_string(&b, "}]")
		if failed {
			wire.raw_member(&b, "isError", "true")
		}
		strings.write_byte(&b, '}')
		respond(m.id, strings.to_string(b))
	}
	m.id, m.command, m.turn, m.said = "", "", "", ""
}

@(private = "file")
cancel :: proc(m: ^Mcp) {
	if m.turn != "" {
		send(m.link, command("cancel_turn", m.link.session, {"turn_id", m.turn}))
	}
}

@(private = "file")
mcp_event :: proc(data: rawptr, event: Event) {
	m := (^Mcp)(data)
	if event.kind == .Gone {
		fmt.eprintfln("nodecode: %s", event.text)
		os.exit(1)
	}
	sync.guard(&m.lock)
	if event.kind == .Started && event.command != "" && event.command == m.command {
		m.turn = strings.clone(event.turn)
		if m.id == "-" {
			cancel(m)
		}
	}
	if m.turn == "" && untaken(m.link, event, m.command) {
		mcp_answer(m, "the organism went before it took the prompt", true)
	}
	if m.turn == "" || event.turn != m.turn {
		return
	}
	with_said :: proc(m: ^Mcp, why: string) -> string {
		return fmt.tprintf("%s\n\n[%s]", m.said, why) if m.said != "" else why
	}
	#partial switch event.kind {
	case .Answer:
		// Between two calls the model says what it is doing; the last message is the answer.
		if event.text != "" {
			m.said = strings.concatenate({m.said, event.text}) if m.goes_on else strings.clone(event.text)
		}
		m.goes_on = event.goes_on
	case .Completed:
		mcp_answer(m, m.said)
	case .Cancelled:
		mcp_answer(m, with_said(m, "the turn was cancelled before it completed"), true)
	case .Failed:
		mcp_answer(m, with_said(m, fmt.tprintf("the turn failed: %s", event.text)), true)
	}
}

// watch_calls cancels a call that runs past MCP_LIMIT, whose client may long be gone.
@(private = "file")
watch_calls :: proc(m: ^Mcp) {
	sys.apart(m, proc(m: ^Mcp) {
		for {
			time.sleep(10 * time.Second)
			free_all(context.temp_allocator)
			sync.guard(&m.lock)
			if m.id != "" && time.tick_since(m.began) > MCP_LIMIT {
				cancel(m)
			}
		}
	})
}
