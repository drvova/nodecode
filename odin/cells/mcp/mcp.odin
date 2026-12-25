// Uses the tools of MCP servers: programs on this machine, or addresses.
//
// A program is spoken to over its input and output, an address over streamable
// HTTP. A cell's tools are fixed when it is built, so there is one here that calls
// any of theirs, and the system prompt names what there is.
package mcp

import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

Settings :: struct {
	servers:               json.Object `doc:"by name: {\"command\", \"args\", \"env\"} or {\"url\", \"headers\", \"oauth\"}, and \"timeout_ms\", \"enabled\", \"lazy\", \"transport\". A value of env or headers may name its secret: ${file:~/key} or ${env:NAME}"`,
	inherit_env_allowlist: []string `doc:"the variables a program gets from nodecode, in place of PATH, HOME and their like"`,
	lazy:                  bool `default:"true" doc:"start a server at its first call once its tools are known, not with nodecode"`,
}

@(on = "start")
begin_all :: proc() {
	folder = strings.clone(nc.data(), runtime.heap_allocator())
	read_config(cell.settings(Settings))
}

// close ends every server, all at the same time, and waits for the threads
// that see to that. What is asked of an address then may never come back, so it
// does not wait for all of them.
@(on = "stop")
close :: proc() {
	deadline := time.tick_add(time.tick_now(), 3500 * time.Millisecond)
	{
		sync.guard(&lock)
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

// Job is a call from the host, worked off on a thread of the cell's own. The
// host may park the calling thread at any moment for good, when a person
// interrupts, and it must not have the lock then. What is parked keeps its
// memory, the temporary too, so a job may point into it.
Job :: struct($T: typeid) {
	asking:   Asking,
	given:    T,
	work:     proc(given: T) -> cell.Answer,
	// Its text is on the heap, and what there is to tell beside it.
	answer:   cell.Answer,
	news:     []string,
	over:     sync.Sema,
}

// aside has the servers be those there are for the session that asks, and does a
// job.
@(private = "file")
aside :: proc(given: $T, work: proc(given: T) -> cell.Answer) -> cell.Answer {
	from := cell.session()
	job := Job(T) {
		asking = {project = project_of(from.folder), attended = from.cell == "" && !from.apart && !from.room, settings = cell.settings(Settings)},
		given = given,
		work = work,
	}
	spawn(&job, proc(data: rawptr) {
		job := (^Job(T))(data)
		context.allocator = context.temp_allocator
		asking = job.asking
		read_config(asking.settings)
		job.answer = moved(job.work(job.given), runtime.heap_allocator())
		job.news = make([]string, len(asking.news), runtime.heap_allocator())
		for each, i in asking.news {
			job.news[i] = strings.clone(each.text, runtime.heap_allocator())
		}
		sync.sema_post(&job.over)
	})
	sync.sema_wait(&job.over)
	for text in job.news {
		nc.notice(text)
		delete(text, runtime.heap_allocator())
	}
	delete(job.news, runtime.heap_allocator())
	defer switch said in job.answer {
	case string:
		delete(said, runtime.heap_allocator())
	case cell.Problem:
		delete(said.text, runtime.heap_allocator())
	}
	return moved(job.answer, context.temp_allocator)
}

@(private = "file")
moved :: proc(answer: cell.Answer, to: runtime.Allocator) -> cell.Answer {
	switch said in answer {
	case string:
		return strings.clone(said, to)
	case cell.Problem:
		return cell.Problem{strings.clone(said.text, to)}
	}
	return nil
}

@(tool = "mcp")
ABOUT :: "Uses the operator's MCP servers, which the system prompt names with their tools. After an ERROR that says a server is down or needs a sign-in, tell the operator instead of trying again."

// Runs a tool.
// arguments: what the tool takes, by its schema
// timeout (1..580): seconds to wait, for a tool known to be slow
// limit (1..30000): bytes of the answer to show
@(tool = "mcp call")
call :: proc(server, tool: string, arguments: json.Object = nil, timeout: Maybe(int) = nil, limit := 16000) -> cell.Answer {
	Asked :: struct {
		server, tool:   string,
		arguments:      json.Object,
		seconds, limit: int,
	}
	return aside(Asked{server, tool, arguments, timeout.? or_else 0, limit}, proc(a: Asked) -> cell.Answer {
		result, problem := run(a.server, a.tool, a.arguments, a.seconds)
		if problem != nil {
			return cell.Problem{problem.?}
		}
		text := clipped(rendered(result), a.limit)
		if wire.at(result, "isError").(bool) or_else false {
			return fmt.tprintf("ERROR from the tool: %s", text)
		}
		return text
	})
}

// Gives a server's own instructions and its tools' schemas: read it before the first call to a server. Without a server it tells how all stand.
// tool: only this one
// limit (1..30000): bytes of the answer to show
@(tool = "mcp list")
list :: proc(server := "", tool := "", limit := 16000) -> cell.Answer {
	Asked :: struct {
		server, tool: string,
		limit:        int,
	}
	return aside(Asked{server, tool, limit}, proc(a: Asked) -> cell.Answer {
		switch said in listing(a.server, a.tool) {
		case string:
			return clipped(said, a.limit)
		case cell.Problem:
			return cell.Problem{clipped(said.text, a.limit)}
		}
		return nil
	})
}

// Connects one anew.
@(tool = "mcp restart", command = "mcp restart")
again :: proc(server: string) -> cell.Answer {
	return aside(server, restart)
}

// Says how the MCP servers stand.
@(command = "mcp")
standing :: proc() -> cell.Answer {
	return aside(0, proc(_: int) -> cell.Answer {return status()})
}

// Adds one: NAME [--env KEY]... COMMAND WORDS, or NAME https://...
@(command = "mcp add")
add_one :: proc(words: string) -> cell.Answer {
	whole, ok := words_of(words)
	if !ok {
		return "a quote in that is not closed"
	}
	if len(whole) < 2 {
		return ADD_USAGE
	}
	return aside(whole, proc(words: []string) -> cell.Answer {return add(words[0], words[1:])})
}

// Takes out one that was added.
@(command = "mcp remove")
remove_one :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return remove(name)})
}

// Turns one on.
@(command = "mcp on")
turn_on :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return turn(name, true)})
}

// Turns one off.
@(command = "mcp off")
turn_off :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return turn(name, false)})
}

// Says what the tools of one are and take.
@(command = "mcp tools")
tools_of :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return listing(name, "", schemas = false)})
}

// Signs in to one.
// address: the address a browser on another machine landed on
@(command = "mcp login")
sign_in :: proc(server: string, address := "") -> cell.Answer {
	return aside([2]string{server, address}, proc(given: [2]string) -> cell.Answer {return login(given[0], given[1])})
}

// Signs out of one.
@(command = "mcp logout")
sign_out :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return logout(name)})
}

// Lets one that a project brings be started.
@(command = "mcp allow")
allow :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return permit(name, true)})
}

// Silences one that a project brings.
@(command = "mcp deny")
deny :: proc(server: string) -> cell.Answer {
	return aside(server, proc(name: string) -> cell.Answer {return permit(name, false)})
}

// What name_servers adds has the names only, and at most so much of them: it is
// in every prompt. It says nothing of how a server stands, so that it stays the
// same from turn to turn and what a provider has cached goes on being of use.
MOST_NAMES :: 2400

@(on = "prompt")
name_servers :: proc(prompt: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, prompt)
	named, _ := aside(0, proc(_: int) -> cell.Answer {return roll()}).(string)
	if named != "" {
		strings.write_string(&b, "\n\n# MCP servers\nTheir tools are called with the mcp tool. Before the first call to a server read its schemas and instructions with the action list.\n")
		strings.write_string(&b, named)
	}
	return strings.to_string(b)
}

roll :: proc() -> string {
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	room := MOST_NAMES
	for s in servers {
		if is_held(s) || !serves_here(s) {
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
	part := cell.clip(text, limit, "")
	return fmt.tprintf("%s\n[%d of %d bytes; a higher limit shows more]", part, len(part), len(text))
}

restart :: proc(name: string) -> cell.Answer {
	{
		sync.guard(&lock)
		s, problem := find_server(name)
		if problem != nil {
			return cell.Problem{problem.?}
		}
		if is_held(s) {
			return cell.Problem{line_of(s)}
		}
		begin(s)
	}
	text, found := settled(name)
	if !found {
		return cell.Problem{text}
	}
	return text
}

// settled waits, not longer than a command may take, for a server that connects,
// and tells how it stands. found is false when it was taken out meanwhile, as
// text says then.
settled :: proc(name: string) -> (text: string, found: bool) #optional_ok {
	until := time.tick_add(time.tick_now(), 20 * time.Second)
	sync.guard(&lock)
	for {
		s, problem := find_server(name)
		if problem != nil {
			return problem.?, false
		}
		if s.state != .Connecting || left_until(until) <= 0 || cell.ending() {
			return line_of(s), true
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
		how = fmt.tprintf("its entry in %s is wrong: %s", WRITTEN_IN[s.spec.origin], s.problem)
	case .Not_Allowed:
		return fmt.tprintf("%s: not allowed yet. It %s. /mcp allow %s starts it", s.spec.name, s.spec.asks, s.spec.name)
	case .Denied:
		return fmt.tprintf("%s: silenced in this project; /mcp allow %s starts it after all", s.spec.name, s.spec.name)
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
	return fmt.tprintf("%s%s: %s", s.spec.name, fmt.tprintf(" (%s%s)", reach, ", of this project" if s.spec.origin == .Project else "") if s.state != .Refused else "", how)
}

status :: proc() -> string {
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	for s in servers {
		if serves_here(s) {
			fmt.sbprintf(&b, "%s\n", line_of(s))
		}
	}
	if strings.builder_len(b) == 0 {
		return "no MCP server is configured. " + ADD_USAGE + ". Or in config.jsonc, under \"cells\": {\"mcp\": {\"servers\": {\"NAME\": {\"command\": \"npx\", \"args\": [\"-y\", \"PACKAGE\"]}, \"OTHER\": {\"url\": \"https://...\"}}}}"
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// listing tells of all servers, of one with what its tools take, or of one tool.
listing :: proc(name, tool: string, schemas := true) -> cell.Answer {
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
			return cell.Problem{problem.?}
		}
		settled(name)
	}
	sync.guard(&lock)
	s, problem := find_server(name)
	if problem != nil {
		return cell.Problem{problem.?}
	}
	known: string
	if tool != "" {
		if known, problem = find_tool(s, tool); problem != nil {
			return cell.Problem{problem.?}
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
			fmt.sbprintf(&b, "%s(%s) %s\n", each.name, takes(each.schema), first if len(first) <= 120 else cell.clip(first, 117))
		}
	}
	return strings.trim_right(strings.to_string(b), "\n")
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
