package mcp

import own "declared:mcp"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:files"
import "nodecode:wire"

State :: enum {
	// Turned off in its entry, or by the operator here.
	Off,
	// Its entry is wrong; problem says how.
	Refused,
	// A project brings it, and the person did not allow it yet, or never will.
	Not_Allowed,
	Denied,
	// Its tools are known from an earlier time. The first call starts it.
	Idle,
	Connecting,
	// Its program waits for a person to sign in to it.
	Signing_In,
	Ready,
	// Not connected; problem says why. The next call tries once.
	Failed,
}

Server :: struct {
	// Fixed: another entry makes another Server.
	spec:                   Spec,
	source:                 string,

	// The rest is guarded by lock.
	state:                  State,
	problem:                string,
	connection:             ^Connection,
	// Counts the times it was begun or ended, by which who connects it knows that
	// it was overtaken. taken is the last that a thread took on.
	attempt, taken:         int,
	tools:                  []Tool,
	instructions, software: string,
	// It said that its tools changed, and somebody lists them again.
	stale, renewing:        bool,
	// What it asked for when it last refused a request.
	challenge:              Challenge,
	// The sign-in that waits for a person.
	sign_in:                ^Sign_In,
}

Tool :: struct {
	name, about: string,
	// JSON.
	schema:      string,
}

// In the config's order of names. A server that was taken out is not freed,
// since a call may still hold it; that takes an operator who edits the config.
// Whoever writes it holds reading as well.
servers: [dynamic]^Server
reading: sync.Mutex
// A folder of the cell's own.
folder: string

names_of :: proc(value: wire.Value) -> []string {
	names := make([dynamic]string, context.temp_allocator)
	for name in wire.object(value) {
		append(&names, name)
	}
	slice.sort(names[:])
	return names[:]
}

// read_config has the servers be those of the settings, of what was added and of
// the project that asks, as they are now. One whose entry did not change goes on,
// and so do those of other projects.
read_config :: proc(settings: own.Settings) {
	context.allocator = context.temp_allocator
	sync.guard(&reading)
	found := entries(settings.servers)
	sources := make([]string, len(found))
	wanted := make([]^Server, len(found))
	for e, i in found {
		said := e.said if e.said != "told" else ""
		sources[i] = fmt.tprint(text_of(e.value), settings.lazy, settings.inherit_env_allowlist, e.origin, e.digest, said)
		// Who else writes servers holds reading too.
		for s in servers {
			if s.spec.name == e.name && s.source == sources[i] {
				wanted[i] = s
			}
		}
	}
	switches := read_kept(SWITCHES)
	for &s, i in wanted {
		if s != nil {
			continue
		}
		context.allocator = runtime.heap_allocator()
		s = new(Server)
		s.source = strings.clone(sources[i])
		s.spec = read_entry(found[i], settings.lazy)
		inherited := make([]string, len(settings.inherit_env_allowlist))
		for name, at in settings.inherit_env_allowlist {
			inherited[at] = strings.clone(name)
		}
		s.spec.inherited = inherited
		on, switched := wire.at(switches, s.spec.file).(bool)
		switch {
		case s.spec.origin == .Project && found[i].said != "allowed":
			s.state = .Denied if found[i].said == "denied" else .Not_Allowed
		case s.spec.problem != "":
			s.state, s.problem = .Refused, strings.clone(s.spec.problem)
		case !(on if switched else s.spec.enabled):
			s.state = .Off
		case:
			s.state = .Idle
			s.tools, s.instructions = kept_catalog(s.spec)
		}
	}

	sync.guard(&lock)
	all := make([dynamic]^Server)
	append(&all, ..wanted)
	for s in servers {
		if s.spec.origin == .Project && s.spec.project != asking.project {
			append(&all, s)
		} else if !slice.contains(wanted, s) {
			put_away(end(s))
			s.state = .Off
		}
	}
	servers.allocator = runtime.heap_allocator()
	clear(&servers)
	for s in all {
		append(&servers, s)
		if s.state == .Idle && (len(s.tools) == 0 || !s.spec.lazy) {
			begin(s)
		}
	}
}

// read_entry is an entry on the heap. Nothing is filled into one that a person
// did not allow: it only says what it asks for.
@(private = "file")
read_entry :: proc(e: Entry, lazy: bool) -> (s: Spec) {
	name := strings.clone(e.name)
	value := e.value
	problem: Maybe(string)
	switch {
	case e.origin != .Project:
	case e.said != "allowed":
		s.name = name
	case:
		context.allocator = context.temp_allocator
		value, problem = filled(value)
	}
	if problem != nil {
		s.name, s.problem = name, strings.clone(problem.?)
	} else if s.name == "" {
		entry, _ := wire.parse(strings.clone(text_of(value)))
		s = spec_of(name, entry, lazy)
	}
	s.origin, s.file = e.origin, name
	if e.origin == .Project {
		s.project = strings.clone(asking.project)
		s.digest, s.asks = strings.clone(e.digest), strings.clone(asks(e.value))
		// No name has a dot.
		s.file = fmt.aprintf("%s.%s", name, digest_of(asking.project, "", "")[:12])
	}
	return
}

// serves_here says whether a server is one for who asks: that of a project serves in
// its folder alone.
serves_here :: proc(s: ^Server) -> bool {
	return s.spec.origin != .Project || s.spec.project == asking.project
}

// is_held says that a server cannot be called whatever is tried.
is_held :: proc(s: ^Server) -> bool {
	#partial switch s.state {
	case .Off, .Refused, .Not_Allowed, .Denied:
		return true
	}
	return false
}

// find_server is the one of a name. The caller holds the lock.
find_server :: proc(name: string) -> (s: ^Server, problem: Maybe(string)) {
	names := make([dynamic]string, context.temp_allocator)
	for each in servers {
		if !serves_here(each) {
			continue
		}
		if each.spec.name == name {
			return each, nil
		}
		append(&names, each.spec.name)
	}
	if len(names) == 0 {
		return nil, "no MCP server is configured; the operator adds one with /mcp add"
	}
	return nil, fmt.tprintf("there is no MCP server %q; there is %s", name, strings.join(names[:], ", ", context.temp_allocator))
}

set_problem :: proc(s: ^Server, problem: string) {
	delete(s.problem, runtime.heap_allocator())
	s.problem = strings.clone(problem, runtime.heap_allocator())
}

// begin has a thread connect a server anew. The caller holds the lock.
begin :: proc(s: ^Server) {
	put_away(end(s))
	s.state = .Connecting
	spawn(s, connect)
}

// end takes a server's connection from it, which the caller puts away. The
// caller holds the lock.
end :: proc(s: ^Server) -> (c: ^Connection) {
	s.attempt += 1
	c, s.connection = s.connection, nil
	set_problem(s, "")
	sync.cond_broadcast(&changed)
	return
}

put_away :: proc(c: ^Connection) {
	if c != nil {
		spawn(c, proc(data: rawptr) {
			c := (^Connection)(data)
			shut(c)
			sync.guard(&lock)
			let_go(c)
		})
	}
}

// fail is for a connection that is of no use any more. The caller holds the lock.
fail :: proc(s: ^Server, problem: string) {
	why := strings.clone(problem, context.temp_allocator)
	put_away(end(s))
	set_problem(s, why)
	s.state = .Failed
}

@(private = "file")
connect :: proc(data: rawptr) {
	context.allocator = context.temp_allocator
	s := (^Server)(data)
	attempt: int
	{
		sync.guard(&lock)
		if attempt = s.attempt; s.taken == attempt || s.state != .Connecting {
			return
		}
		s.taken = attempt
	}
	c: ^Connection
	problem: Maybe(string)
	if s.spec.is_http {
		c, problem = connect_http(s)
	} else {
		c, problem = connect_program(s)
	}
	{
		sync.guard(&lock)
		if s.attempt != attempt || cell.ending() {
			put_away(c)
			return
		}
		if problem != nil {
			fail(s, problem.?)
			return
		}
		s.connection = c
		c.holders += 1
	}
	until := time.tick_add(time.tick_now(), s.spec.timeout)
	hello := fmt.tprintf(`{{"protocolVersion":"%s","capabilities":{{}},"clientInfo":{{"name":"nodecode","version":"1"}}}}`, PROTOCOL)
	result, trouble := request(c, "initialize", hello, until, patient = true)
	tools: []Tool
	if trouble.kind == .None {
		// A person may have taken their time over a sign-in.
		until = time.tick_add(time.tick_now(), s.spec.timeout)
		if version := wire.str(result, "protocolVersion"); version != "" && !strings.contains_any(version, "\r\n") {
			sync.guard(&lock)
			c.http.protocol = strings.clone(version, runtime.heap_allocator())
		}
		trouble = notify(c, "notifications/initialized", until)
	}
	if trouble.kind == .None {
		tools, trouble = list_tools(c, until, patient = true)
	}
	if trouble.kind == .Late && !c.is_http {
		trouble.text = with_log(c, trouble.text)
	}
	instructions := strings.trim_space(wire.str(result, "instructions"))
	{
		sync.guard(&lock)
		let_go(c)
		if s.attempt != attempt {
			return
		}
		if trouble.kind != .None {
			fail(s, trouble.text)
			return
		}
		publish(s, tools, instructions)
		delete(s.software, runtime.heap_allocator())
		s.software = strings.clone(strings.trim_space(fmt.tprintf("%s %s", wire.str(result, "serverInfo", "name"), wire.str(result, "serverInfo", "version"))), runtime.heap_allocator())
		s.state = .Ready
		if s.stale {
			renew(s)
		}
		sync.cond_broadcast(&changed)
	}
	keep_catalog(s.spec, tools, instructions)
}

// publish has a server offer the tools it listed. The caller holds the lock.
@(private = "file")
publish :: proc(s: ^Server, tools: []Tool, instructions: string) {
	context.allocator = runtime.heap_allocator()
	for tool in s.tools {
		delete(tool.name)
		delete(tool.about)
		delete(tool.schema)
	}
	delete(s.tools)
	s.tools = make([]Tool, len(tools))
	for tool, i in tools {
		s.tools[i] = {strings.clone(tool.name), strings.clone(tool.about), strings.clone(tool.schema)}
	}
	if s.instructions != instructions {
		delete(s.instructions)
		s.instructions = strings.clone(instructions)
	}
}

list_tools :: proc(c: ^Connection, until: time.Tick, patient := false) -> (tools: []Tool, problem: Problem) {
	context.allocator = context.temp_allocator
	found := make([dynamic]Tool)
	params := ""
	for _ in 0 ..< MOST_PAGES {
		result: wire.Value
		result, problem = request(c, "tools/list", params, until, patient)
		if problem.kind != .None {
			return
		}
		read_tools(&found, result)
		next := wire.str(result, "nextCursor")
		if next == "" || len(found) == MOST_TOOLS {
			break
		}
		b := strings.builder_make()
		strings.write_byte(&b, '{')
		wire.str_member(&b, "cursor", next)
		strings.write_byte(&b, '}')
		params = strings.to_string(b)
	}
	return found[:], {}
}

@(private = "file")
read_tools :: proc(found: ^[dynamic]Tool, from: wire.Value) {
	for each in wire.array(from, "tools") {
		if name := wire.str(each, "name"); name != "" && len(found) < MOST_TOOLS {
			b := strings.builder_make()
			wire.encode(&b, wire.at(each, "inputSchema"))
			append(found, Tool{name, wire.str(each, "description"), strings.to_string(b)})
		}
	}
}

// renew lists a server's tools again. The caller holds the lock.
renew :: proc(s: ^Server) {
	if s.renewing || s.state != .Ready {
		return
	}
	s.renewing = true
	spawn(s, proc(data: rawptr) {
		context.allocator = context.temp_allocator
		s := (^Server)(data)
		sync.guard(&lock)
		defer s.renewing = false
		for s.stale && s.state == .Ready {
			s.stale = false
			c := s.connection
			c.holders += 1
			sync.unlock(&lock)
			tools, problem := list_tools(c, time.tick_add(time.tick_now(), s.spec.timeout))
			sync.lock(&lock)
			if problem.kind == .None && s.connection == c {
				publish(s, tools, s.instructions)
				instructions := strings.clone(s.instructions)
				sync.unlock(&lock)
				keep_catalog(s.spec, tools, instructions)
				sync.lock(&lock)
			}
			let_go(c)
		}
	})
}

// reached waits until a server can be called, for which it is connected once if
// it is not. The caller lets go of the connection.
@(private = "file")
reached :: proc(name: string, until: time.Tick) -> (s: ^Server, c: ^Connection, problem: Maybe(string)) {
	sync.guard(&lock)
	s = find_server(name) or_return
	tried := false
	patience := time.tick_add(time.tick_now(), SETTLED)
	for !cell.ending() {
		switch s.state {
		case .Off:
			return nil, nil, fmt.tprintf("%s is turned off; the operator turns it on with /mcp on %s", name, name)
		case .Refused:
			return nil, nil, fmt.tprintf("the entry of %s in %s is wrong: %s", name, WRITTEN_IN[s.spec.origin], s.problem)
		case .Not_Allowed, .Denied:
			return nil, nil, fmt.tprintf("%s comes with this project and is not allowed; the operator allows it with /mcp allow %s", name, name)
		case .Ready:
			c = s.connection
			if sign_in_stands(c) {
				// It may just have been signed in to.
				if left_until(patience) <= 0 {
					return nil, nil, sign_in_text(c)
				}
				pause(left_until(patience))
				continue
			}
			c.holders += 1
			return
		case .Idle, .Failed:
			if tried {
				return nil, nil, fmt.tprintf("%s cannot be reached: %s", name, s.problem)
			}
			tried = true
			begin(s)
		case .Signing_In:
			if left_until(patience) <= 0 {
				return nil, nil, sign_in_text(s.connection)
			}
			pause(left_until(patience))
		case .Connecting:
			if left_until(until) <= 0 {
				return nil, nil, fmt.tprintf("%s is still connecting; try again in a moment", name)
			}
			pause(left_until(until))
		}
	}
	return nil, nil, "the cell is being turned off"
}

// call runs a tool. seconds is 0 for the server's own limit. The result is in
// temporary memory.
call :: proc(name, tool: string, arguments: wire.Value, seconds: int) -> (result: wire.Value, problem: Maybe(string)) {
	context.allocator = context.temp_allocator
	limit := time.Duration(seconds) * time.Second
	if seconds == 0 {
		sync.guard(&lock)
		s := find_server(name) or_return
		limit = min(s.spec.timeout, 580 * time.Second)
	}
	until := time.tick_add(time.tick_now(), limit)
	for again in ([2]bool{false, true}) {
		s, c := reached(name, until) or_return
		known: string
		{
			sync.guard(&lock)
			known, problem = find_tool(s, tool)
		}
		trouble: Problem
		if problem == nil {
			b := strings.builder_make()
			strings.write_byte(&b, '{')
			wire.str_member(&b, "name", known)
			wire.member(&b, "arguments")
			if wire.is_object(arguments) {
				wire.encode(&b, arguments)
			} else {
				strings.write_string(&b, "{}")
			}
			strings.write_byte(&b, '}')
			result, trouble = request(c, "tools/call", strings.to_string(b), until)
		}
		{
			sync.guard(&lock)
			if (trouble.kind == .Gone || trouble.kind == .Expired) && s.connection == c && !cell.ending() {
				fail(s, trouble.text)
			}
			let_go(c)
		}
		switch trouble.kind {
		case .None:
			return
		case .Expired:
			// Nothing ran, so once more does no harm.
			if !again {
				continue
			}
			return nil, fmt.tprintf("%s cannot be reached: %s", name, trouble.text)
		case .Late:
			return nil, fmt.tprintf("%s: %s. The connection stays up, and the tool may have run", name, trouble.text)
		case .Gone:
			return nil, fmt.tprintf("%s was lost during the call, which may have run: %s", name, trouble.text)
		case .Refused:
			return nil, fmt.tprintf("%s refused %s: %s", name, known, trouble.text)
		case .Sign_In:
			return nil, trouble.text
		}
	}
	return
}

// find_tool is a tool's own name for one that may be spelt in another way. The
// caller holds the lock.
find_tool :: proc(s: ^Server, name: string) -> (known: string, problem: Maybe(string)) {
	folded :: proc(name: string) -> string {
		plain, _ := strings.replace_all(strings.to_lower(name, context.temp_allocator), "-", "", context.temp_allocator)
		plain, _ = strings.replace_all(plain, "_", "", context.temp_allocator)
		return plain
	}
	alike := 0
	names := make([dynamic]string, context.temp_allocator)
	for tool in s.tools {
		if tool.name == name {
			return strings.clone(name, context.temp_allocator), nil
		}
		if folded(tool.name) == folded(name) {
			known = strings.clone(tool.name, context.temp_allocator)
			alike += 1
		}
		append(&names, tool.name)
	}
	if alike == 1 {
		return known, nil
	}
	return "", fmt.tprintf("%s has no tool %q; it has %s", s.spec.name, name, strings.join(names[:], ", ", context.temp_allocator) if len(names) > 0 else "none")
}

// The tools a server listed last are kept with how it was reached, so that the
// next start knows them without a start of the server.

CATALOG_VERSION :: 1

// reach_of tells one way to reach a server from another. A digest, since an
// argument or an address may have a secret in it.
@(private = "file")
reach_of :: proc(s: Spec) -> string {
	words := make([dynamic]string, context.temp_allocator)
	append(&words, "http" if s.is_http else "stdio", s.url if s.is_http else s.command)
	append(&words, ..s.args)
	return hex_of(digest(strings.join(words[:], "\x00", context.temp_allocator)))
}

@(private = "file")
keep_catalog :: proc(s: Spec, tools: []Tool, instructions: string) {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"version":%d`, CATALOG_VERSION)
	wire.str_member(&b, "reached", reach_of(s))
	wire.str_member(&b, "instructions", instructions)
	wire.raw_member(&b, "tools", "[")
	for tool in tools {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", tool.name)
		wire.str_member(&b, "description", tool.about)
		wire.raw_member(&b, "inputSchema", tool.schema)
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	// Without it the next start connects the server, which is no harm.
	_ = write_private(fmt.tprintf("%s/%s.tools.json", folder, s.file), strings.to_string(b))
}

@(private = "file")
kept_catalog :: proc(s: Spec) -> (tools: []Tool, instructions: string) {
	data, err := os.read_entire_file(fmt.tprintf("%s/%s.tools.json", folder, s.file), context.allocator)
	if err != nil {
		return
	}
	value, ok := wire.parse(string(data))
	if !ok || wire.integer(value, "version") != CATALOG_VERSION || wire.str(value, "reached") != reach_of(s) {
		return
	}
	found := make([dynamic]Tool)
	read_tools(&found, value)
	for &tool in found {
		tool.name, tool.about = strings.clone(tool.name), strings.clone(tool.about)
	}
	return found[:], strings.clone(wire.str(value, "instructions"))
}

// write_private puts a file in the place of another at once, for the account's
// own eyes.
write_private :: proc(path, text: string) -> os.Error {
	@(static)
	count: int
	beside := fmt.tprintf("%s.%d-%d.tmp", path, os.get_pid(), sync.atomic_add(&count, 1))
	err := os.write_entire_file(beside, text, {.Read_User, .Write_User})
	if err == nil {
		err = files.replace(beside, path)
	}
	if err != nil {
		os.remove(beside)
	}
	return err
}

turn :: proc(name: string, on: bool) -> string {
	sync.guard(&reading)
	s: ^Server
	problem: Maybe(string)
	{
		sync.guard(&lock)
		if s, problem = find_server(name); problem != nil {
			return problem.?
		}
		if is_held(s) && s.state != .Off {
			return line_of(s)
		}
	}
	if problem = write_kept(SWITCHES, with(read_kept(SWITCHES), s.spec.file, on)); problem != nil {
		return problem.?
	}
	sync.guard(&lock)
	if !on {
		put_away(end(s))
		s.state = .Off
		return fmt.tprintf("%s is off", name)
	}
	if s.state == .Off {
		begin(s)
	}
	return fmt.tprintf("%s is on, and connects now", name)
}
