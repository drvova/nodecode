package adopt

import "../knowledge"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:hash"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

// Which of a home's files are worth opening, by what they are called.

@(private)
DEEPEST :: 5
@(private)
MOST_FILES :: 6000
@(private)
MOST_SETTINGS :: 2 * 1024 * 1024
@(private)
MOST_TEXT :: 512 * 1024

// Folders nobody keeps settings in.
@(private)
SKIPPED := []string {
	"node_modules", "venv", "__pycache__", "cache", "caches", "tmp", "temp", "logs", "log", "bin", "dist", "build", "backups", "backup",
	"snapshot", "snapshots", "tool-output", "trash", "debug", "coverage", "target", "vendor", "fixtures", "testdata", "extensions", "site-packages",
}

// Folders of conversations: gone through for the memories some keep in there.
@(private)
TALKS := []string{"sessions", "projects", "chats", "history", "storage", "conversations", "threads", "rollouts"}

@(private)
MEMORY_FOLDERS := []string{"memory", "memories"}

// What a home gives as rules for every session, and as the agent's voice.
@(private)
RULES := []string{"AGENTS", "AGENT", "CLAUDE", "GEMINI", "QWEN", "SYSTEM-PROMPT", "SYSTEM_PROMPT", "GLOBAL_RULES", "GLOBAL-RULES", "RULES", "INSTRUCTIONS"}
@(private)
VOICES := []string{"SOUL", "IDENTITY", "PERSONA"}

// Folders whose rules are somebody else's: a skill's template, a plugin's readme.
@(private)
NOT_ITS_OWN := []string{"skills", "plugins", "marketplaces", "agents", "subagents", "templates", "commands", "hooks", "examples", "docs", "extensions", "powers", "recipes"}

@(private)
LOCKFILES := []string {
	"package.json", "package-lock.json", "bun.lock", "bun.lockb", "yarn.lock", "tsconfig.json", "jsconfig.json", "composer.lock", "pnpm-lock.yaml",
}

@(private)
Rules :: struct {
	using origin: Origin,
	path, text:   string,
	voice:        bool,
}

@(private)
Remembered :: struct {
	using origin: Origin,
	using entry:  knowledge.Entry,
	// It has a name because it was given one, not for what it says.
	named:        bool,
}

@(private)
Skill :: struct {
	using origin: Origin,
	name, folder: string,
	// It has the frontmatter that a skill is read by.
	readable:     bool,
}

@(private)
Walk :: struct {
	source: ^Source,
	left:   int,
	// Claude Code's projects by the name of their folder, once one is asked for.
	projects: map[string]string,
	asked:    bool,
}

// read_source reads the settings and, when prose is wanted, the rules,
// memories and skills. The conversations are read apart.
@(private)
read_source :: proc(source: ^Source, prose: bool) {
	walk := Walk {
		source = source,
		left   = MOST_FILES,
	}
	for root in source.roots {
		if !os.is_directory(root) {
			read_file(&walk, root, {}, prose)
			continue
		}
		// A root named for what it holds is read as a folder of that name is.
		trail := make([dynamic]string)
		if name := strings.to_lower(base_of(root)); name == "skills" || slice.contains(MEMORY_FOLDERS, name) {
			append(&trail, name)
		}
		walk_folder(&walk, root, &trail, 0, false, prose)
	}
}

@(private)
base_of :: proc(path: string) -> string {
	return path[strings.last_index_byte(path, '/') + 1:]
}

@(private)
any_of :: proc(trail, names: []string) -> bool {
	for name in names {
		if slice.contains(trail, name) {
			return true
		}
	}
	return false
}

// entries is a folder's by name, files and folders apart, a link as what it leads to.
@(private)
entries :: proc(folder: string) -> (files, folders: []string) {
	all, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
	one := make([dynamic]string)
	two := make([dynamic]string)
	for entry in all {
		path := fmt.tprintf("%s/%s", folder, entry.name)
		if entry.type == .Directory || (entry.type != .Regular && os.is_directory(path)) {
			append(&two, strings.clone(entry.name))
		} else if entry.type == .Regular || os.is_file(path) {
			append(&one, strings.clone(entry.name))
		}
	}
	slice.sort(one[:])
	slice.sort(two[:])
	return one[:], two[:]
}

@(private)
is_skipped :: proc(source: ^Source, name: string) -> bool {
	return name[0] == '.' || slice.contains(SKIPPED, strings.to_lower(name, context.temp_allocator)) || (source.world != nil && slice.contains(source.world.skip, name))
}

@(private)
walk_folder :: proc(walk: ^Walk, folder: string, trail: ^[dynamic]string, depth: int, crossing, prose: bool) {
	if walk.left <= 0 || depth > DEEPEST {
		return
	}
	files, folders := entries(folder)
	if !crossing {
		for name in files {
			if walk.left -= 1; walk.left <= 0 {
				return
			}
			read_file(walk, fmt.aprintf("%s/%s", folder, name), trail[:], prose)
		}
	}
	for name in folders {
		if is_skipped(walk.source, name) {
			continue
		}
		low := strings.to_lower(name)
		// What a memory folder has under projects is memories.
		into := !slice.contains(MEMORY_FOLDERS, low) && (crossing || (slice.contains(TALKS, low) && !any_of(trail[:], MEMORY_FOLDERS)))
		if into && !prose {
			continue
		}
		append(trail, low)
		walk_folder(walk, fmt.aprintf("%s/%s", folder, name), trail, depth + 1, into, prose)
		pop(trail)
	}
}

// is_environment says whether a file is .env or x.env, and not a model for one,
// whose keys are not keys.
@(private)
is_environment :: proc(name: string) -> bool {
	if !strings.has_prefix(name, ".env.") && !strings.has_suffix(name, ".env") || strings.has_suffix(name, ".dist") {
		return false
	}
	low := strings.to_lower(name, context.temp_allocator)
	return !strings.contains(low, "example") && !strings.contains(low, "sample") && !strings.contains(low, "template")
}

// is_aside says whether a file is a copy put aside, or what was fetched and
// kept: nothing in it is what the person set last.
@(private)
is_aside :: proc(name: string) -> bool {
	low := strings.to_lower(name, context.temp_allocator)
	if strings.contains(low, "cache") {
		return true
	}
	for word in strings.fields_proc(low, proc(r: rune) -> bool {return strings.contains_rune(".-_~ ", r)}, context.temp_allocator) {
		if slice.contains([]string{"bak", "backup", "backups", "old", "orig", "save", "saved"}, word) || (word == "pre" && is_environment(name)) {
			return true
		}
	}
	return false
}

@(private)
from_root :: proc(source: ^Source, path: string) -> string {
	root := source.roots[0]
	if strings.has_prefix(path, fmt.tprintf("%s/", root)) {
		return path[len(root) + 1:]
	}
	return shown(path)
}

@(private)
read_file :: proc(walk: ^Walk, path: string, trail: []string, prose: bool) {
	name := base_of(path)
	low := strings.to_lower(name)
	kind := low[strings.last_index_byte(low, '.') + 1:]
	at := from_root(walk.source, path)
	switch {
	case name == "SKILL.md":
		in_library := len(trail) == 0
		for part in trail {
			in_library ||= strings.has_prefix(part, "skills")
		}
		if in_library && prose {
			read_skill(walk.source, path, at)
		}
	case slice.contains(LOCKFILES, low) || is_aside(name):
	case is_environment(name) || slice.contains([]string{"json", "jsonc", "json5", "yaml", "yml", "toml"}, kind):
		if !walk.source.repository {
			read_settings(walk.source, path, at, kind)
		}
	case prose && !walk.source.repository && slice.contains([]string{"md", "markdown", "txt"}, kind):
		read_prose(walk, path, at, trail)
	}
}

@(private)
read_settings :: proc(source: ^Source, path, at, kind: string) {
	info, _ := os.stat(path, context.temp_allocator)
	if info.size > MOST_SETTINGS {
		append(&source.notes, fmt.aprintf("%s is not read: %d bytes is no settings file", at, info.size))
		return
	}
	data, err := os.read_entire_file(path, context.allocator)
	if err != nil {
		append(&source.notes, fmt.aprintf("%s cannot be read: %v", at, err))
		return
	}
	value: wire.Value
	problem: string
	switch {
	case is_environment(base_of(path)):
		value = read_environment(string(data))
	case kind == "toml":
		value, problem = read_toml(string(data))
	case kind == "yaml" || kind == "yml":
		refused: []string
		value, refused, problem = read_yaml(string(data))
		for line in refused {
			append(&source.notes, fmt.aprintf("%s: %s", at, line))
		}
	case strings.trim_space(string(data)) != "":
		ok: bool
		if value, ok = wire.parse(string(data), true); !ok {
			problem = "it is not JSON"
		}
	}
	if problem != "" {
		append(&source.notes, fmt.aprintf("%s was not read: %s", at, problem))
		return
	}
	classify(&source.facts, value, source.name, at)
}

// read_environment is the NAME=value lines of an environment file. The last of
// a name counts.
@(private)
read_environment :: proc(text: string) -> wire.Value {
	values := make(json.Object)
	rest := text
	for raw in strings.split_lines_iterator(&rest) {
		line := strings.trim_space(strings.trim_prefix(strings.trim_space(raw), "export "))
		name, equals, value := strings.partition(line, "=")
		if equals == "" || line[0] == '#' {
			continue
		}
		value = strings.trim_space(value)
		if len(value) > 1 && (value[0] == '"' || value[0] == '\'') && value[len(value) - 1] == value[0] {
			value = value[1:len(value) - 1]
		}
		values[strings.clone(strings.trim_space(name))] = json.String(value)
	}
	return values
}

@(private)
read_skill :: proc(source: ^Source, path, at: string) {
	folder := path[:strings.last_index_byte(path, '/')]
	data, _ := os.read_entire_file(path, context.allocator)
	entry, ok := knowledge.parse(string(data), base_of(folder))
	append(&source.skills, Skill{{source.name, at}, entry.name if ok else base_of(folder), folder, ok})
}

@(private)
read_prose :: proc(walk: ^Walk, path, at: string, trail: []string) {
	source := walk.source
	name := base_of(path)
	stem := strings.to_upper(name[:strings.last_index_byte(name, '.')])
	voice := slice.contains(VOICES, stem)
	// The home's own are at its top, or a folder in.
	rules := (voice || slice.contains(RULES, stem)) && len(trail) <= 1 && !any_of(trail, NOT_ITS_OWN)
	loose := len(trail) <= 1 && slice.contains([]string{"MEMORY", "MEMORIES", "USER"}, stem)
	if !rules && !loose && !any_of(trail, MEMORY_FOLDERS) {
		return
	}
	info, _ := os.stat(path, context.temp_allocator)
	if info.size > MOST_TEXT {
		append(&source.notes, fmt.aprintf("%s is not read: it is %d bytes", at, info.size))
		return
	}
	data, err := os.read_entire_file(path, context.allocator)
	if err != nil {
		append(&source.notes, fmt.aprintf("%s cannot be read: %v", at, err))
		return
	}
	text, _ := strings.replace_all(string(data), "\r\n", "\n")
	if !says_something(text) {
		return
	}
	origin := Origin{source.name, at}
	if rules {
		append(&source.rules, Rules{origin, path, strings.trim_space(text), voice})
		return
	}
	if stem == "MEMORY" && read_hot(source, text) {
		return
	}
	entry := knowledge.Entry {
		kind    = .Memory,
		type    = "user" if stem == "USER" else "project",
		label   = source.name if source.world != nil else "imported",
		written = info.modification_time,
	}
	if fields, body, ok := frontmatter(text); ok {
		if said := field(fields, "name"); said != "" {
			entry.name = slug(said)
			entry.about = field(fields, "description")
			if said = strings.to_lower(field(fields, "type")); slice.contains(knowledge.KINDS, said) {
				entry.type = said
			} else {
				entry.type = "reference"
			}
			if scope := field(fields, "scope"); strings.has_prefix(scope, "project ") {
				entry.project = strings.trim_space(scope[8:])
			} else {
				entry.project = project_in(walk, trail)
			}
			entry.body = dated(fields, body)
			for key in ([]string{"created", "updated"}) {
				if said_at, dated := day(field(fields, key)); dated {
					entry.written = said_at
				}
			}
			append(&source.memories, Remembered{origin, summed(entry), true})
			return
		}
	}
	// One for each piece between lines that are a lone section sign.
	b := strings.builder_make()
	rest := text
	for {
		line, more := strings.split_lines_iterator(&rest)
		if more && strings.trim_space(line) != "§" {
			strings.write_string(&b, line)
			strings.write_byte(&b, '\n')
			continue
		}
		if piece := strings.trim_space(strings.to_string(b)); piece != "" {
			one := entry
			one.body = piece
			one.name = fmt.aprintf("%s-%010x", entry.label, hash.fnv64a(transmute([]byte)piece) >> 24)
			append(&source.memories, Remembered{origin, summed(one), false})
		}
		b = strings.builder_make()
		if !more {
			return
		}
	}
}

// says_something is false of a file with only headings and comments: a form
// that nobody filled in.
@(private)
says_something :: proc(text: string) -> bool {
	rest := text
	for {
		open := strings.index(rest, "<!--")
		lines := rest[:open] if open >= 0 else rest
		for line in strings.split_lines_iterator(&lines) {
			if trimmed := strings.trim_space(line); trimmed != "" && trimmed[0] != '#' {
				return true
			}
		}
		if open < 0 {
			return false
		}
		shut := strings.index(rest[open:], "-->")
		if shut < 0 {
			return false
		}
		rest = rest[open + shut + 3:]
	}
}

// read_hot reads a MEMORY.md that is an index of links to the memories.
@(private)
read_hot :: proc(source: ^Source, text: string) -> bool {
	listed := false
	rest := text
	for line in strings.split_lines_iterator(&rest) {
		item := strings.trim_space(line)
		if !strings.has_prefix(item, "- [") && !strings.has_prefix(item, "* [") {
			continue
		}
		name, link, target := strings.partition(item[3:], "](")
		if path, _, _ := strings.partition(target, ")"); link != "" && strings.has_suffix(path, ".md") {
			// Under its title or its file's name: whichever the memory has.
			append(&source.hot, slug(name), slug(strings.trim_suffix(base_of(path), ".md")))
			listed = true
		}
	}
	return listed
}

@(private)
frontmatter :: proc(text: string) -> (fields: wire.Value, body: string, ok: bool) {
	rest := strings.trim_prefix(text, "\ufeff")
	if !strings.has_prefix(rest, "---\n") {
		return nil, text, false
	}
	rest = rest[4:]
	end := strings.index(rest, "\n---\n")
	if end < 0 {
		return nil, text, false
	}
	problem: string
	fields, _, problem = read_yaml(rest[:end])
	return fields, strings.trim_space(rest[end + 5:]), problem == ""
}

// field is one of a frontmatter's, there or under its metadata.
@(private)
field :: proc(fields: wire.Value, name: string) -> string {
	text := wire.str(fields, name)
	return strings.trim_space(text if text != "" else wire.str(fields, "metadata", name))
}

// dated is a memory's text with what its frontmatter said that no field here holds.
@(private)
dated :: proc(fields: wire.Value, body: string) -> string {
	said := make([dynamic]string)
	for key in ([]string{"created", "updated"}) {
		if value := field(fields, key); value != "" {
			append(&said, fmt.aprintf("%s %s", key, value))
		}
	}
	sources := make([dynamic]string)
	for item in wire.array(fields, "sources") {
		append(&sources, wire.str(item))
	}
	if len(sources) > 0 {
		append(&said, fmt.aprintf("from %s", strings.join(sources[:], ", ")))
	}
	if len(said) == 0 {
		return body
	}
	return fmt.aprintf("%s\n\n(%s)", body, strings.join(said[:], ", "))
}

// summed is a memory with the sentence it is found by.
@(private)
summed :: proc(entry: knowledge.Entry) -> knowledge.Entry {
	entry := entry
	if strings.trim_space(entry.about) == "" {
		rest := entry.body
		for line in strings.split_lines_iterator(&rest) {
			if text := strings.trim_space(strings.trim_left(line, "#-*> \t")); text != "" {
				entry.about = clipped(text, 100)
				break
			}
		}
	}
	return entry
}

@(private)
clipped :: proc(text: string, most: int) -> string {
	line := strings.join(strings.fields(text), " ")
	if strings.rune_count(line) <= most {
		return line
	}
	return fmt.aprintf("%s…", strings.cut(line, 0, most - 1))
}

// slug is a name as a memory here can have it, empty when nothing of it is left.
@(private)
slug :: proc(name: string) -> string {
	b := strings.builder_make()
	for c in strings.to_lower(strings.trim_space(name)) {
		switch c {
		case 'a' ..= 'z', '0' ..= '9', '_':
			strings.write_rune(&b, c)
		case:
			if text := strings.to_string(b); text != "" && text[len(text) - 1] != '-' {
				strings.write_byte(&b, '-')
			}
		}
	}
	text := strings.trim_left(strings.to_string(b), "-_")
	return strings.trim_right(text[:min(len(text), 64)], "-")
}

// day reads a date, or a time that begins with one.
@(private)
day :: proc(text: string) -> (at: time.Time, ok: bool) {
	if len(text) == 10 {
		return day(fmt.tprintf("%sT12:00:00Z", text))
	}
	read: int
	at, read = time.rfc3339_to_time_utc(text)
	return at, read > 0
}

// project_in is the folder that a memory under Claude Code's projects/NAME is
// about: NAME is that folder's path with every other sign a dash.
@(private)
project_in :: proc(walk: ^Walk, trail: []string) -> string {
	at, found := slice.linear_search(trail, "projects")
	if !found || at + 1 == len(trail) {
		return ""
	}
	if !walk.asked {
		walk.asked = true
		data, _ := os.read_entire_file(under(".claude.json"), context.allocator)
		config, _ := wire.parse(string(data))
		for member in members(wire.at(config, "projects")) {
			walk.projects[folder_name(member.key)] = member.key
		}
	}
	return walk.projects[trail[at + 1]]
}

@(private)
folder_name :: proc(path: string) -> string {
	b := strings.builder_make()
	for c in strings.to_lower(path) {
		switch c {
		case 'a' ..= 'z', '0' ..= '9':
			strings.write_rune(&b, c)
		case:
			strings.write_byte(&b, '-')
		}
	}
	return strings.to_string(b)
}
