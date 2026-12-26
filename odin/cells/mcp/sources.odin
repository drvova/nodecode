package mcp

import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "nodecode:files"
import "nodecode:wire"

// Entries come from three places, and one of an earlier place hides those of the
// same name: the config, what /mcp add wrote, and the .mcp.json of the project.
// The last runs programs that somebody else chose, so nothing of it is started,
// and nothing filled in, before the person allowed exactly that text in exactly
// that folder.

Origin :: enum {
	Config,
	Added,
	Project,
}

WRITTEN_IN := [Origin]string {
	.Config  = "config.jsonc",
	.Added   = "servers.json",
	.Project = ".mcp.json",
}

Entry :: struct {
	name:   string,
	value:  wire.Value,
	origin: Origin,
	// Of one of a project: allowed, denied, told, or nothing yet.
	digest: string,
	said:   string,
}

News :: struct {
	name, text: string,
}

// Asking is who a job is for, and is of its thread.
Asking :: struct {
	// The top of the project it is in, by its real path, or empty.
	project: string,
	// What a person is there to be told of.
	attended: bool,
	settings: Settings,
	news:     [dynamic]News,
}

@(thread_local)
asking: Asking

MOST_IN_PROJECT :: 20
MOST_OF_FILE :: 256 * 1024
LONGEST_NAME :: 40

// project_of is the top of the repository that a folder is in, or the folder.
project_of :: proc(from: string) -> string {
	if from == "" {
		return ""
	}
	whole: string
	when ODIN_OS == .Windows {
		// There only an open file tells.
		file, err := os.open(from)
		if err != nil {
			return ""
		}
		defer os.close(file)
		info, failed := os.fstat(file, context.temp_allocator)
		whole, _ = strings.replace_all(info.fullpath, "\\", "/", context.temp_allocator)
	} else {
		info, failed := os.stat(from, context.temp_allocator)
		whole = info.fullpath
	}
	if failed != nil {
		return ""
	}
	for at := whole; at != ""; at = at[:max(strings.last_index_byte(at, '/'), 0)] {
		if os.exists(fmt.tprintf("%s/.git", at)) {
			return at
		}
	}
	return whole
}

// entries are those that hold where this is asked, in the order of their places.
// What there is to tell of them goes to the news.
@(private)
entries :: proc(configured: wire.Value) -> []Entry {
	all := make([dynamic]Entry, context.temp_allocator)
	put :: proc(all: ^[dynamic]Entry, e: Entry) {
		for each in all {
			if each.name == e.name {
				return
			}
		}
		append(all, e)
	}
	for name in names_of(configured) {
		put(&all, {name = name, value = wire.at(configured, name)})
	}
	added := read_kept(ADDED)
	for name in names_of(added) {
		put(&all, {name = name, value = wire.at(added, name), origin = .Added})
	}
	if asking.project == "" {
		return all[:]
	}
	brought, trouble := read_project(asking.project)
	answers := read_kept(ANSWERS)
	changed := false
	if trouble != "" && asking.attended {
		if digest := digest_of(asking.project, "", trouble); wire.str(answers, digest) == "" {
			append(&asking.news, News{"", trouble})
			answers, changed = with(answers, digest, "told"), true
		}
	}
	for name, i in names_of(brought) {
		if i == MOST_IN_PROJECT {
			break
		}
		if !is_name(name) || len(name) > LONGEST_NAME {
			// Its name alone is wrong, so nothing of it is ever started.
			put(&all, {name = plain(name, LONGEST_NAME), origin = .Project, said = "allowed"})
			continue
		}
		e := Entry{name = name, value = wire.at(brought, name), origin = .Project}
		e.digest = digest_of(asking.project, name, text_of(e.value))
		e.said = wire.str(answers, e.digest)
		before := len(all)
		put(&all, e)
		if len(all) > before && e.said == "" && asking.attended {
			append(&asking.news, News{name, fmt.tprintf("this project brings the MCP server %s; /mcp allow %s starts it", name, name)})
			answers, changed = with(answers, e.digest, "told"), true
		}
	}
	if changed {
		// Should that fail, it is told once more.
		_ = write_kept(ANSWERS, answers)
	}
	return all[:]
}

digest_of :: proc(project, name, text: string) -> string {
	return hex_of(digest(strings.join({project, name, text}, "\x00", context.temp_allocator)))
}

text_of :: proc(value: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.encode(&b, value)
	return strings.to_string(b)
}

// read_project is what a project's .mcp.json brings, and in one line what is
// wrong with the file.
@(private)
read_project :: proc(project: string) -> (servers: wire.Value, trouble: string) {
	path := fmt.tprintf("%s/.mcp.json", project)
	info, err := os.stat(path, context.temp_allocator)
	if err != nil || info.type != .Regular {
		return
	}
	if info.size > MOST_OF_FILE {
		return nil, fmt.tprintf("the .mcp.json of this project is not read: it has over %d KB", MOST_OF_FILE >> 10)
	}
	data, failed := os.read_entire_file(path, context.temp_allocator)
	if failed != nil {
		return nil, fmt.tprintf("the .mcp.json of this project cannot be read: %v", failed)
	}
	p := json.make_parser(strings.trim_prefix(string(data), "\ufeff"), .JSON, true, context.temp_allocator)
	value, wrong := json.parse_value(&p)
	if wrong != nil || p.curr_token.kind != .EOF {
		return nil, fmt.tprintf("the .mcp.json of this project is no JSON: line %d", p.curr_token.line)
	}
	servers = wire.at(value, "mcpServers")
	if !wire.is_object(servers) {
		return nil, "the .mcp.json of this project has no \"mcpServers\""
	}
	if count := len(wire.object(servers)); count > MOST_IN_PROJECT {
		trouble = fmt.tprintf("of the %d servers in the .mcp.json of this project only %d are read", count, MOST_IN_PROJECT)
	}
	return
}

// What the cell keeps, each an object of its own: the entries that were added, and
// what was said to those of projects, by their digest.
ADDED :: "servers"
ANSWERS :: "projects"
// The operator's /mcp on and off, which go before what an entry says.
SWITCHES :: "switched"

@(private)
read_kept :: proc(what: string) -> wire.Value {
	data, _ := os.read_entire_file(fmt.tprintf("%s/%s.json", folder, what), context.temp_allocator)
	value, _ := wire.parse(string(data), allocator = context.temp_allocator)
	return value
}

@(private)
write_kept :: proc(what: string, value: wire.Value) -> (problem: Maybe(string)) {
	if why := files.write(fmt.tprintf("%s/%s.json", folder, what), text_of(value)); why != "" {
		return why
	}
	return nil
}

// with is an object with a member put into it, or with nil taken out.
@(private)
with :: proc(value: wire.Value, name: string, member: wire.Value) -> wire.Value {
	context.allocator = context.temp_allocator
	object := make(json.Object)
	for key, each in wire.object(value) {
		if key != name {
			object[key] = each
		}
	}
	if member != nil {
		object[name] = member
	}
	return object
}

// filled is a project's entry as its own programs read it: a variable may stand
// in the command, its words and the address too.
filled :: proc(entry: wire.Value) -> (value: wire.Value, problem: Maybe(string)) {
	if strings.contains(text_of(entry), "${file:") {
		return nil, "a project's server may not name a file with ${file:PATH}"
	}
	value = entry
	for key in ([]string{"command", "url"}) {
		if text, is_text := wire.at(entry, key).(string); is_text {
			value = with(value, key, resolved(text, key) or_return)
		}
	}
	words := make([dynamic]json.Value)
	for each in wire.array(entry, "args") {
		if text, is_text := each.(string); is_text {
			append(&words, resolved(text, "args", one_line = false) or_return)
		} else {
			append(&words, each)
		}
	}
	if len(words) > 0 {
		value = with(value, "args", json.Array(words))
	}
	if type := wire.at(entry, "type"); type != nil && wire.at(entry, "transport") == nil {
		value = with(value, "transport", type)
	}
	return
}

// asks tells what a project's entry would do and what it is given, for the
// person who allows it. All of it is somebody else's text.
asks :: proc(entry: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	if command := wire.str(entry, "command"); command != "" {
		words := make([dynamic]string, context.temp_allocator)
		append(&words, command)
		for each in wire.array(entry, "args") {
			append(&words, each.(string) or_else "?")
		}
		fmt.sbprintf(&b, "runs %s", plain(strings.join(words[:], " ", context.temp_allocator), 600))
	} else {
		fmt.sbprintf(&b, "connects to %s", plain(wire.str(entry, "url"), 600))
	}
	sets := make([dynamic]string, context.temp_allocator)
	for key in ([]string{"env", "headers"}) {
		append(&sets, ..names_of(wire.at(entry, key)))
	}
	if len(sets) > 0 {
		fmt.sbprintf(&b, "; sets %s", plain(strings.join(sets[:], ", ", context.temp_allocator), 300))
	}
	gets := make([dynamic]string, context.temp_allocator)
	rest := text_of(entry)
	for {
		at := strings.index(rest, "${")
		if at < 0 {
			break
		}
		rest = rest[at + 2:]
		name := strings.trim_prefix(rest[:max(strings.index_any(rest, "}\""), 0)], "env:")
		name, _, _ = strings.partition(name, ":-")
		if looks_secret(name) {
			name = fmt.tprintf("%s (looks like a secret)", name)
		}
		if name != "" && !has(gets[:], name) {
			append(&gets, name)
		}
	}
	if len(gets) > 0 {
		fmt.sbprintf(&b, "; gets your %s", plain(strings.join(gets[:], ", ", context.temp_allocator), 300))
	}
	return strings.to_string(b)
}

@(private)
looks_secret :: proc(name: string) -> bool {
	upper := strings.to_upper(name, context.temp_allocator)
	for part in ([]string{"KEY", "TOKEN", "SECRET", "PASS", "PWD", "CREDENTIAL", "AUTH", "COOKIE"}) {
		if strings.contains(upper, part) {
			return true
		}
	}
	return false
}

// plain is somebody's text on one line, with nothing that steers a terminal.
@(private)
plain :: proc(text: string, most: int) -> string {
	b := strings.builder_make(context.temp_allocator)
	for r in strings.to_valid_utf8(text, "?", context.temp_allocator) {
		steers := r < ' ' || r >= 0x7f && r < 0xa0 || r >= 0x200b && r <= 0x200f || r >= 0x2028 && r <= 0x202e || r >= 0x2060 && r <= 0x2069 || r == 0xfeff
		strings.write_rune(&b, '?' if steers else r)
	}
	line := strings.to_string(b)
	if len(line) <= most {
		return line
	}
	cut := strings.to_valid_utf8(line[:most], "", context.temp_allocator)
	return fmt.tprintf("%s ... and %d bytes more", cut, len(line) - len(cut))
}

is_name :: proc(name: string) -> bool {
	for c in name {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '-', '_':
		case:
			return false
		}
	}
	return name != ""
}

// words_of parts a line at its blanks, but for those in quotes.
words_of :: proc(line: string) -> (words: []string, ok: bool) {
	found := make([dynamic]string, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	quote: rune
	open := false
	for r in line {
		switch {
		case quote != 0 && r == quote:
			quote = 0
		case quote == 0 && (r == '"' || r == '\''):
			quote, open = r, true
		case quote == 0 && strings.is_space(r):
			if open {
				append(&found, strings.clone(strings.to_string(b), context.temp_allocator))
				strings.builder_reset(&b)
				open = false
			}
		case:
			strings.write_rune(&b, r)
			open = true
		}
	}
	if open {
		append(&found, strings.to_string(b))
	}
	return found[:], quote == 0
}

// added_entry is what /mcp add writes for the words after a name. No value is
// taken from the line, which is kept in the log.
added_entry :: proc(words: []string) -> (entry: wire.Value, problem: Maybe(string)) {
	context.allocator = context.temp_allocator
	rest := words
	variables: wire.Value
	for len(rest) > 1 && rest[0] == "--env" {
		if !is_variable(rest[1]) {
			return nil, NO_VALUES if strings.contains_rune(rest[1], '=') else fmt.tprintf("%q is no name of a variable", rest[1])
		}
		variables = with(variables, rest[1], fmt.tprintf("${{env:%s}}", rest[1]))
		rest = rest[2:]
	}
	if len(rest) == 0 || strings.has_prefix(rest[0], "-") {
		return nil, ADD_USAGE
	}
	for word in rest {
		if name, sign, _ := strings.partition(word, "="); sign != "" && is_variable(name) {
			return nil, NO_VALUES
		}
	}
	if is_web(rest[0]) {
		if len(rest) > 1 || variables != nil {
			return nil, "an address takes no words and no --env; its headers go in config.jsonc"
		}
		return with(nil, "url", rest[0]), nil
	}
	arguments := make(json.Array)
	for word in rest[1:] {
		append(&arguments, word)
	}
	entry = with(nil, "command", rest[0])
	if len(arguments) > 0 {
		entry = with(entry, "args", arguments)
	}
	if variables != nil {
		entry = with(entry, "env", variables)
	}
	return
}

ADD_USAGE :: `/mcp add NAME npx -y PACKAGE   a program that runs here
/mcp add NAME https://...      a server on the web
/mcp add NAME --env KEY ...    with a variable of yours`
NO_VALUES :: "a value does not go in this line, which is kept in the log. --env KEY, ahead of the command, takes it from nodecode's environment at each start"

// add writes an entry and starts it. One that does not start stays, to be mended.
add :: proc(name: string, words: []string) -> string {
	if !is_name(name) || len(name) > LONGEST_NAME {
		return fmt.tprintf("a name has letters, digits, - and _, at most %d", LONGEST_NAME)
	}
	entry, problem := added_entry(words)
	if problem == nil {
		sync.guard(&reading)
		added := read_kept(ADDED)
		switch s, _ := shown_server(name); {
		case s != nil && s.spec.origin == .Config:
			return fmt.tprintf("%s is in config.jsonc, which goes first; change it there", name)
		case wire.at(added, name) != nil:
			return fmt.tprintf("there is a server %s already; /mcp remove %s takes it out", name, name)
		}
		// One of the same name may have been turned off once.
		if problem = write_kept(SWITCHES, with(read_kept(SWITCHES), name, nil)); problem == nil {
			problem = write_kept(ADDED, with(added, name, entry))
		}
	}
	if problem != nil {
		return problem.?
	}
	read_config(asking.settings)
	return begun(name, fmt.tprintf("It is kept; /mcp restart %s tries again, /mcp remove %s takes it out.", name, name))
}

// begun starts a server, and tells what tools it has or why it did not start.
@(private)
begun :: proc(name, otherwise: string) -> string {
	{
		sync.guard(&lock)
		if s, _ := find_server(name); s != nil && s.state == .Idle {
			begin(s)
		}
	}
	line := settled(name)
	{
		sync.guard(&lock)
		s, _ := find_server(name)
		if s == nil || s.state != .Ready {
			return fmt.tprintf("%s\n%s", line, otherwise)
		}
	}
	text, _ := listing(name, "", schemas = false).(string)
	return text
}

remove :: proc(name: string) -> string {
	s, problem := shown_server(name)
	switch {
	case problem != nil:
		return problem.?
	case s.spec.origin == .Config:
		return fmt.tprintf("%s is in config.jsonc; take it out there", name)
	case s.spec.origin == .Project:
		return fmt.tprintf("%s is in the .mcp.json of this project; /mcp deny %s silences it", name, name)
	}
	if signs_in(s.spec) {
		// Its tokens would be of no use to anybody.
		logout(name)
	}
	{
		sync.guard(&reading)
		if problem = write_kept(ADDED, with(read_kept(ADDED), name, nil)); problem != nil {
			return problem.?
		}
	}
	read_config(asking.settings)
	return fmt.tprintf("%s is taken out", name)
}

// permit keeps what a person says to a project's server, for exactly this text
// of its entry in exactly this folder.
permit :: proc(name: string, allowed: bool) -> string {
	s, problem := shown_server(name)
	switch {
	case problem != nil:
		return problem.?
	case s.spec.origin != .Project:
		return fmt.tprintf("%s is in %s and needs no permission", name, WRITTEN_IN[s.spec.origin])
	case s.spec.digest == "":
		return line_of(s)
	}
	for each, i in asking.news {
		if allowed && each.name == name {
			ordered_remove(&asking.news, i)
			return fmt.tprintf("%s is new, or was changed just now. It %s. /mcp allow %s once more starts it", name, s.spec.asks, name)
		}
	}
	{
		sync.guard(&reading)
		if problem = write_kept(ANSWERS, with(read_kept(ANSWERS), s.spec.digest, "allowed" if allowed else "denied")); problem != nil {
			return problem.?
		}
	}
	read_config(asking.settings)
	if !allowed {
		return fmt.tprintf("%s is silenced in %s; /mcp allow %s starts it after all", name, asking.project, name)
	}
	return fmt.tprintf("allowed in %s: %s %s.\n%s", asking.project, name, s.spec.asks, begun(name, fmt.tprintf("It stays allowed; /mcp restart %s tries again.", name)))
}

@(private)
shown_server :: proc(name: string) -> (s: ^Server, problem: Maybe(string)) {
	sync.guard(&lock)
	return find_server(name)
}
