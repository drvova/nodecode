// The mcp cell uses the tools of MCP servers: programs on this machine, spoken
// to over their input and output, and addresses, over streamable HTTP. A cell's
// tools are fixed by its cell.json, so there is one here that calls any of
// theirs, and the system prompt names what there is.
package mcp

import own "declared:mcp"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

run :: proc() {
	settings := own.settings()
	folder = strings.clone(nc.data(), runtime.heap_allocator())
	sync.atomic_store(&begun, true)
	_ = aside(Job{verb = "start", settings = settings})
}

// stop ends every server, all at the same time, and waits for the threads that
// see to that. What is asked of an address then may never come back, so it does
// not wait for all of them.
stop :: proc() {
	deadline := time.tick_add(time.tick_now(), 3500 * time.Millisecond)
	{
		sync.guard(&lock)
		ending = true
		for s in servers {
			put_away(end(s))
			s.state = .Off
		}
		sync.cond_broadcast(&changed)
	}
	for sync.atomic_load(&threads) > 0 && left_until(deadline) > 0 {
		time.sleep(10 * time.Millisecond)
	}
}

@(private = "file")
begun: bool

// Job is a call from the host, worked off on a thread of the cell's own. The
// host may park the calling thread at any moment for good, when a person
// interrupts, and it must not have the lock then. What is parked keeps its
// memory, so a job may point into it.
Job :: struct {
	verb:      string,
	settings:  own.Settings,
	call:      own.Mcp_Call,
	name, rest: string,
	// On the heap.
	result:    string,
	over:      sync.Sema,
}

@(private = "file")
aside :: proc(job: Job) -> string {
	if !sync.atomic_load(&begun) {
		return "ERROR: the cell is only starting; try again in a moment"
	}
	job := job
	spawn(&job, proc(data: rawptr) {
		job := (^Job)(data)
		context.allocator = context.temp_allocator
		read_config(job.settings)
		result: string
		switch job.verb {
		case "call":
			result = answer_call(job.call)
		case "list":
			result = clipped(listing(job.call.server.? or_else "", job.call.tool.? or_else ""), job.call.limit)
		case "restart":
			result = restart(job.name)
		case "on", "off":
			result = turn(job.name, job.verb == "on")
		case "tools":
			result = listing(job.name, "", schemas = false)
		case "login":
			result = login(job.name, job.rest)
		case "logout":
			result = logout(job.name)
		case "status":
			result = status()
		}
		job.result = strings.clone(result, runtime.heap_allocator())
		sync.sema_post(&job.over)
	})
	sync.sema_wait(&job.over)
	defer delete(job.result, runtime.heap_allocator())
	return strings.clone(job.result, context.temp_allocator)
}

tool_mcp :: proc(call: own.Mcp_Call) -> string {
	server := call.server.? or_else ""
	switch {
	case server == "" && call.action != "list":
		return fmt.tprintf("ERROR: %s needs a server; list shows them", call.action)
	case call.action == "call" && call.tool == nil:
		return "ERROR: call needs a tool; list shows those of a server"
	}
	return aside(Job{verb = call.action, settings = own.settings(), call = call, name = server})
}

command_mcp :: proc(args: string) -> string {
	USAGE :: "/mcp tells how the servers stand; /mcp on, off, restart, tools, login or logout NAME"
	words := strings.fields(args, context.temp_allocator)
	if len(words) == 0 {
		return aside(Job{verb = "status", settings = own.settings()})
	}
	switch words[0] {
	case "on", "off", "restart", "tools", "login", "logout":
	case:
		return USAGE
	}
	if len(words) != 2 && !(words[0] == "login" && len(words) == 3) {
		return USAGE
	}
	return aside(Job{verb = words[0], settings = own.settings(), name = words[1], rest = words[2] if len(words) == 3 else ""})
}

// What hook_prompt adds has the names only, and at most so much of them: it is
// in every prompt. It says nothing of how a server stands, so that it stays the
// same from turn to turn and what a provider has cached goes on being of use.
MOST_NAMES :: 2400

hook_prompt :: proc(prompt: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, prompt)
	list := roll()
	if list != "" {
		strings.write_string(&b, "\n\n# MCP servers\nTheir tools are called with the mcp tool. Before the first call to a server read its schemas and instructions with the action list.\n")
		strings.write_string(&b, list)
	}
	return strings.to_string(b)
}

roll :: proc() -> string {
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	room := MOST_NAMES
	for s in servers {
		if s.state == .Off || s.state == .Refused {
			continue
		}
		line := strings.builder_make(context.temp_allocator)
		fmt.sbprintf(&line, "- %s:", s.spec.name)
		for tool, i in s.tools {
			if strings.builder_len(line) + len(tool.name) > room - 40 {
				fmt.sbprintf(&line, " and %d more", len(s.tools) - i)
				break
			}
			fmt.sbprintf(&line, "%s %s", "," if i > 0 else "", tool.name)
		}
		if len(s.tools) == 0 {
			strings.write_string(&line, " its tools are not known yet")
		}
		room = max(room - strings.builder_len(line), 0)
		fmt.sbprintf(&b, "%s\n", strings.to_string(line))
	}
	return strings.to_string(b)
}

answer_call :: proc(call_: own.Mcp_Call) -> string {
	result, problem := call(call_.server.? or_else "", call_.tool.? or_else "", call_.arguments, call_.timeout.? or_else 0)
	if problem != nil {
		return fmt.tprintf("ERROR: %s", problem)
	}
	text := clipped(rendered(result), call_.limit)
	if wire.at(result, "isError").(bool) or_else false {
		return fmt.tprintf("ERROR from the tool: %s", text)
	}
	return text
}

// rendered is what a tool answered, as text. What is no text is only named.
rendered :: proc(result: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	for block in wire.array(result, "content") {
		if strings.builder_len(b) > 0 {
			strings.write_byte(&b, '\n')
		}
		switch type := wire.str(block, "type"); type {
		case "text":
			strings.write_string(&b, wire.str(block, "text"))
		case "image", "audio":
			fmt.sbprintf(&b, "[%s of the type %s, %d bytes in base64]", type, wire.str(block, "mimeType"), len(wire.str(block, "data")))
		case "resource_link":
			fmt.sbprintf(&b, "[resource %s]", wire.str(block, "uri"))
		case "resource":
			fmt.sbprintf(&b, "[resource %s]", wire.str(block, "resource", "uri"))
			if text := wire.str(block, "resource", "text"); text != "" {
				fmt.sbprintf(&b, "\n%s", text)
			} else if blob := wire.str(block, "resource", "blob"); blob != "" {
				fmt.sbprintf(&b, " %d bytes in base64", len(blob))
			}
		case:
			wire.encode(&b, block)
		}
	}
	if strings.builder_len(b) > 0 {
		return strings.to_string(b)
	}
	structured := wire.at(result, "structuredContent")
	if structured == nil && len(wire.array(result, "content")) > 0 {
		return "(an empty text)"
	}
	wire.encode(&b, structured if structured != nil else result)
	return strings.to_string(b)
}

clipped :: proc(text: string, limit: int) -> string {
	if len(text) <= limit {
		return text
	}
	end := limit
	for end > 0 && text[end] & 0xC0 == 0x80 {
		end -= 1
	}
	return fmt.tprintf("%s\n[%d of %d bytes; a higher limit shows more]", text[:end], end, len(text))
}

restart :: proc(name: string) -> string {
	{
		sync.guard(&lock)
		s, problem := find_server(name)
		if problem != nil {
			return fmt.tprintf("ERROR: %s", problem)
		}
		if s.state == .Off || s.state == .Refused {
			return fmt.tprintf("ERROR: %s", line_of(s))
		}
		begin(s)
	}
	return settled(name)
}

// settled waits, not longer than a command may take, for a server that connects.
settled :: proc(name: string) -> string {
	until := time.tick_add(time.tick_now(), 20 * time.Second)
	sync.guard(&lock)
	for {
		s, problem := find_server(name)
		if problem != nil {
			return fmt.tprintf("ERROR: %s", problem)
		}
		if s.state != .Connecting || left_until(until) <= 0 || ending {
			return line_of(s)
		}
		pause(left_until(until))
	}
}

// line_of tells how a server stands. The caller holds the lock.
line_of :: proc(s: ^Server) -> string {
	count := fmt.tprintf("%d %s", len(s.tools), "tool" if len(s.tools) == 1 else "tools")
	how: string
	switch s.state {
	case .Off:
		how = "off"
	case .Refused:
		how = fmt.tprintf("its entry in config.jsonc is wrong: %s", s.problem)
	case .Idle:
		how = fmt.tprintf("%s; its first call starts it", count)
	case .Connecting:
		how = "connecting"
	case .Signing_In:
		how = sign_in_text(s.connection)
	case .Ready:
		how = fmt.tprintf("ready, %s%s", count, fmt.tprintf(", %s", s.software) if s.software != "" else "")
	case .Failed:
		how = fmt.tprintf("down: %s", s.problem)
	}
	reach := shown(s.spec.url) if s.spec.is_http else s.spec.command
	return fmt.tprintf("%s%s: %s", s.spec.name, fmt.tprintf(" (%s)", reach) if s.state != .Refused else "", how)
}

status :: proc() -> string {
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	for s in servers {
		fmt.sbprintf(&b, "%s\n", line_of(s))
	}
	if len(servers) == 0 {
		return "no MCP server is configured. In config.jsonc, under \"cells\": {\"mcp\": {\"servers\": {\"NAME\": {\"command\": \"npx\", \"args\": [\"-y\", \"PACKAGE\"]}, \"OTHER\": {\"url\": \"https://...\"}}}}"
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// listing tells of all servers, of one with what its tools take, or of one tool.
listing :: proc(name, tool: string, schemas := true) -> string {
	if name == "" {
		return status()
	}
	{
		// Without its tools there is nothing to tell, so it is started for them.
		sync.lock(&lock)
		s, problem := find_server(name)
		wakes := problem == nil && len(s.tools) == 0 && (s.state == .Idle || s.state == .Failed)
		if wakes {
			begin(s)
		}
		sync.unlock(&lock)
		if problem != nil {
			return fmt.tprintf("ERROR: %s", problem)
		}
		settled(name)
	}
	sync.guard(&lock)
	s, problem := find_server(name)
	if problem != nil {
		return fmt.tprintf("ERROR: %s", problem)
	}
	known: string
	if tool != "" {
		if known, problem = find_tool(s, tool); problem != nil {
			return fmt.tprintf("ERROR: %s", problem)
		}
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n", line_of(s))
	if s.instructions != "" && tool == "" && schemas {
		fmt.sbprintf(&b, "\n%s\n", s.instructions)
	}
	for each in s.tools {
		if tool != "" && each.name != known {
			continue
		}
		if schemas {
			fmt.sbprintf(&b, "\n## %s\n%s\n%s\n", each.name, each.about, each.schema)
		} else {
			first, _, _ := strings.partition(strings.trim_space(each.about), "\n")
			fmt.sbprintf(&b, "%s(%s) %s\n", each.name, takes(each.schema), clipped_line(first))
		}
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

@(private = "file")
clipped_line :: proc(text: string) -> string {
	return text if len(text) <= 120 else strings.to_valid_utf8(fmt.tprintf("%s...", text[:117]), "", context.temp_allocator)
}

// takes names what a schema has a tool take, with a star where it must be given.
takes :: proc(schema: string) -> string {
	value, _ := wire.parse(schema, allocator = context.temp_allocator)
	names := make([dynamic]string, context.temp_allocator)
	for name in names_of(wire.at(value, "properties")) {
		star := ""
		for each in wire.array(value, "required") {
			if (each.(string) or_else "") == name {
				star = "*"
			}
		}
		append(&names, fmt.tprintf("%s%s", name, star))
	}
	return strings.join(names[:], ", ", context.temp_allocator)
}
