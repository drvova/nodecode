// knowledge is what the agent keeps and does not run: memories and skills, a
// Markdown file each, the index over them and the definitions, and the record
// of what is used, which the index is ranked by.
//
// A file is prose under a frontmatter of name and description, the form other
// agents give a SKILL.md, so a folder of theirs, or a link to one, reads the same.
package knowledge

import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

Kind :: enum {
	Memory,
	Skill,
	Definition,
}

KINDS := []string{"feedback", "user", "project", "reference", "lesson"}

Entry :: struct {
	name, about: string,
	kind:        Kind,
	// Memory: one of KINDS.
	type:        string,
	// The only project it shows in; empty is every one.
	project:     string,
	body, path:  string,
	// The folder it is kept in, as the index names it.
	label:       string,
	written:     time.Time,
	// Of a skill that a fork goes by: the model it is for, PROVIDER/MODEL, and
	// how hard that is to think. Empty is as the session has it.
	model:       string,
	effort:      string,
}

SCOUT :: "scout"

// scout is the skill that comes with nodecode. One of that name in the memory
// stands in its place.
scout :: proc() -> Entry {
	entry, _ := parse(#load("scout.md", string), SCOUT)
	entry.path = "nodecode itself"
	return entry
}

DEFAULT_TOPIC :: "memory"
// The topic whose folders are links to other agents' skills. What is kept here
// under the same name stands ahead of them.
LINKED_TOPIC :: "linked-skills"

// is_name says whether a memory, a skill, a topic or a cell may have it.
is_name :: proc(text: string) -> bool {
	if len(text) == 0 || len(text) > 64 {
		return false
	}
	for c, i in text {
		switch c {
		case 'a' ..= 'z', '0' ..= '9':
		case '-', '_', '.':
			if i == 0 {
				return false
			}
		case:
			return false
		}
	}
	return true
}

// read is every entry under root: each file of each topic, and each SKILL.md in
// a folder of a topic, or one further down.
read :: proc(root: string) -> []Entry {
	found := make([dynamic]Entry)
	for topic in listed(root) {
		if topic.type == .Directory && topic.name != LINKED_TOPIC {
			read_topic(&found, topic.fullpath, topic.name)
		}
	}
	read_topic(&found, fmt.tprintf("%s/%s", root, LINKED_TOPIC), LINKED_TOPIC)
	return found[:]
}

// read_topic adds a folder's entries. A name that is there already is passed over.
read_topic :: proc(found: ^[dynamic]Entry, folder, label: string) {
	for file in listed(folder) {
		if file.type == .Regular && strings.has_suffix(file.name, ".md") {
			add(found, file.fullpath, strings.trim_suffix(file.name, ".md"), label)
		}
	}
	for file in listed(folder) {
		if file.type != .Directory {
			continue
		}
		add(found, fmt.tprintf("%s/SKILL.md", file.fullpath), file.name, label)
		for deeper in listed(file.fullpath) {
			if deeper.type == .Directory {
				add(found, fmt.tprintf("%s/SKILL.md", deeper.fullpath), deeper.name, label)
			}
		}
	}
}

// listed is a folder's visible entries by name, links read as what they lead to.
@(private)
listed :: proc(folder: string) -> []os.File_Info {
	entries, err := os.read_all_directory_by_path(folder, context.temp_allocator)
	if err != nil {
		return nil
	}
	kept := make([dynamic]os.File_Info, context.temp_allocator)
	for entry in entries {
		entry := entry
		if entry.name[0] == '.' {
			continue
		}
		if entry.type == .Symlink {
			path := fmt.tprintf("%s/%s", folder, entry.name)
			entry.fullpath = path
			entry.type = .Directory if os.is_directory(path) else .Regular if os.is_file(path) else .Undetermined
		}
		append(&kept, entry)
	}
	slice.sort_by(kept[:], proc(a, b: os.File_Info) -> bool {return a.name < b.name})
	return kept[:]
}

@(private)
add :: proc(found: ^[dynamic]Entry, path, name, label: string) {
	info, err := os.stat(path, context.temp_allocator)
	if err != nil || info.type != .Regular {
		return
	}
	data, read_err := os.read_entire_file(path, context.temp_allocator)
	if read_err != nil {
		return
	}
	entry, ok := parse(string(data), name)
	if !ok {
		return
	}
	for other in found {
		if other.name == entry.name {
			return
		}
	}
	entry.path, entry.label, entry.written = strings.clone(sys.slashes(path)), strings.clone(label), info.modification_time
	append(found, entry)
}

// parse reads a file's text. false when it has no frontmatter that names it.
// fallback is the name when the one it declares cannot be one.
parse :: proc(text, fallback: string) -> (entry: Entry, ok: bool) {
	members, rest, closed := frontmatter(text)
	if !closed || members["name"] == "" {
		return
	}
	slug, _ := strings.replace_all(strings.to_lower(members["name"], context.temp_allocator), " ", "-", context.temp_allocator)
	entry.name = strings.clone(slug if is_name(slug) else fallback)
	entry.about = strings.clone(members["description"])
	entry.kind = .Memory if members["kind"] == "memory" else .Skill
	entry.type, entry.project = strings.clone(members["type"]), strings.clone(members["project"])
	entry.model, entry.effort = strings.clone(members["model"]), strings.clone(members["effort"])
	entry.body = strings.clone(strings.trim_space(rest))
	return entry, true
}

// frontmatter reads the members a file begins with, and gives what follows
// them. A list is its items with a comma between. false when there is none, and
// rest is then the whole text. The members are the temp allocator's.
frontmatter :: proc(text: string) -> (members: map[string]string, rest: string, ok: bool) {
	whole := strings.trim_prefix(text, "\ufeff")
	rest = whole
	members = make(map[string]string, context.temp_allocator)
	first, _ := strings.split_lines_iterator(&rest)
	if strings.trim_space(first) != "---" {
		return members, whole, false
	}
	// A value that began as text goes on as text, whatever its lines begin with.
	key, prose := "", false
	for line in strings.split_lines_iterator(&rest) {
		if strings.trim_space(line) == "---" {
			return members, rest, true
		}
		item := strings.trim_prefix(strings.trim_space(line), "- ")
		if key != "" && !prose && len(item) < len(strings.trim_space(line)) {
			before := members[key]
			members[key] = fmt.tprintf("%s, %s", before, unquoted(item)) if before != "" else unquoted(item)
			continue
		}
		if key != "" && len(line) > 0 && (line[0] == ' ' || line[0] == '\t') {
			// A long value goes on, indented.
			members[key] = strings.trim_space(fmt.tprintf("%s %s", members[key], strings.trim_space(line)))
			continue
		}
		name, colon, value := strings.partition(line, ":")
		if colon == "" {
			continue
		}
		key = strings.clone(strings.trim_space(name), context.temp_allocator)
		value = strings.trim_space(value)
		prose = value != ""
		switch value {
		case "|", "|-", ">", ">-":
			value = ""
		}
		members[key] = unquoted(value)
	}
	return members, whole, false
}

@(private)
unquoted :: proc(text: string) -> string {
	value := strings.trim_space(text)
	if len(value) > 1 && (value[0] == '"' || value[0] == '\'') && value[len(value) - 1] == value[0] {
		if value[0] == '"' {
			said, _ := wire.parse(value, false, context.temp_allocator)
			return said.(string) or_else value[1:len(value) - 1]
		}
		value, _ = strings.replace_all(value[1:len(value) - 1], "''", "'", context.temp_allocator)
	}
	return value
}

// text is an entry as its file has it.
text :: proc(entry: Entry) -> string {
	b := strings.builder_make()
	strings.write_string(&b, "---\n")
	fmt.sbprintfln(&b, "name: %s", entry.name)
	strings.write_string(&b, "description: ")
	wire.quote(&b, strings.join(strings.fields(entry.about, context.temp_allocator), " ", context.temp_allocator))
	strings.write_byte(&b, '\n')
	if entry.kind == .Memory {
		fmt.sbprintfln(&b, "kind: memory\ntype: %s", entry.type)
	}
	if entry.project != "" {
		strings.write_string(&b, "project: ")
		wire.quote(&b, entry.project)
		strings.write_byte(&b, '\n')
	}
	for member in ([][2]string{{"model", entry.model}, {"effort", entry.effort}}) {
		if member[1] != "" {
			fmt.sbprintf(&b, "%s: ", member[0])
			wire.quote(&b, member[1])
			strings.write_byte(&b, '\n')
		}
	}
	strings.write_string(&b, "---\n")
	if body := strings.trim_space(entry.body); body != "" {
		fmt.sbprintf(&b, "\n%s\n", body)
	}
	return strings.to_string(b)
}

// whole is an entry as help shows it.
whole :: proc(entry: Entry) -> string {
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s: %s", entry.name, "a memory" if entry.kind == .Memory else "a skill")
	if entry.type != "" {
		fmt.sbprintf(&b, ", %s", entry.type)
	}
	if entry.project != "" {
		fmt.sbprintf(&b, ", for %s", entry.project)
	}
	if entry.model != "" {
		fmt.sbprintf(&b, ", on %s", entry.model)
	}
	fmt.sbprintf(&b, ", in %s\n%s", entry.path, entry.about)
	if entry.body != "" {
		fmt.sbprintf(&b, "\n%s", entry.body)
	}
	return strings.to_string(b)
}
