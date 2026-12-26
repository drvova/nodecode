package gateway

import "../history"
import "../home"
import "../knowledge"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:unicode/utf8"

// Commands a person wrote as Markdown files: `review-api.md` is /review-api, and
// its text the prompt. They are read when they are listed and when one is run.

@(private)
LARGEST_WRITTEN :: 64 * 1024
@(private)
MOST_WRITTEN :: 200

@(private)
Written :: struct {
	name, file:  string,
	about, hint: string,
	// The prompt, before its marks are filled in.
	text:        string,
	from_home:   bool,
	// Why it cannot be run.
	problem:     string,
}

// written is every command that a file has for a session in `folder`, by name.
// An empty folder has the home's alone. It is the temp allocator's.
@(private)
written :: proc(root, folder: string) -> []Written {
	context.allocator = context.temp_allocator
	found := make([dynamic]Written)
	own := fmt.tprintf("%s/commands", root)
	if folder != "" {
		top := home.repository_of(folder)
		for at in ([]string{".nodecode/commands", ".claude/commands"}) {
			if project := fmt.tprintf("%s/%s", "" if top == "/" else top, at); project != own {
				read_written(&found, project, top)
			}
		}
	}
	read_written(&found, own, "")
	slice.stable_sort_by(found[:], proc(a, b: Written) -> bool {return a.name < b.name})
	return found[:]
}

// read_written adds a folder's commands, those of a folder in it as FOLDER:NAME.
// Nothing outside of `within` is read; the home's may be anywhere.
@(private)
read_written :: proc(found: ^[dynamic]Written, folder, within: string) {
	before := len(found)
	add :: proc(found: ^[dynamic]Written, folder, within, prefix: string, before: int) {
		entries, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
		slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
		next: for entry in entries {
			file := fmt.tprintf("%s/%s", folder, entry.name)
			if prefix == "" && is_command_name(entry.name) && os.is_directory(file) {
				add(found, file, within, fmt.tprintf("%s:", entry.name), before)
				continue
			}
			name := fmt.tprintf("%s%s", prefix, strings.trim_suffix(entry.name, ".md"))
			if !strings.has_suffix(entry.name, ".md") || !is_command_name(name[len(prefix):]) || !os.is_file(file) || within != "" && !home.led_inside(file, within) {
				continue
			}
			for known in found {
				if known.name == name {
					continue next
				}
			}
			if len(found) - before > MOST_WRITTEN {
				return
			}
			w := Written{name = name, file = entry.name, from_home = within == ""}
			if len(found) - before == MOST_WRITTEN {
				w.problem = fmt.tprintf("%s is past the %d commands that a folder may have", w.file, MOST_WRITTEN)
			} else {
				read_command(&w, file)
			}
			append(found, w)
		}
	}
	add(found, folder, within, "", before)
}

@(private)
read_command :: proc(w: ^Written, file: string) {
	if info, err := os.stat(file, context.temp_allocator); err == nil && info.size > LARGEST_WRITTEN {
		w.problem = fmt.tprintf("%s is larger than %d KB", w.file, LARGEST_WRITTEN / 1024)
		return
	}
	data, err := os.read_entire_file(file, context.temp_allocator)
	switch {
	case err != nil:
		w.problem = fmt.tprintf("%s cannot be read", w.file)
		return
	case !utf8.valid_string(string(data)) || slice.contains(data, 0):
		w.problem = fmt.tprintf("%s is not text", w.file)
		return
	}
	members, rest, _ := knowledge.frontmatter(string(data))
	w.text, _ = strings.replace_all(rest, "\r\n", "\n")
	w.text = strings.trim_space(w.text)
	if w.text == "" {
		w.problem = fmt.tprintf("%s is empty", w.file)
		return
	}
	w.about, w.hint = strings.trim_space(members["description"]), strings.trim_space(members["argument-hint"])
	if w.about == "" {
		w.about = strings.trim_left(w.text, "# ")
	}
	w.about, w.hint = history.line_of(w.about, 100), history.line_of(w.hint, 60)
}

@(private)
is_command_name :: proc(name: string) -> bool {
	for i in 0 ..< len(name) {
		switch name[i] {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '-', '_':
		case:
			return false
		}
	}
	return name != ""
}

// filled is the prompt with the words typed behind the command in their places,
// or after it where it has none. A dollar among the words means nothing.
@(private)
filled :: proc(text, words: string) -> string {
	ALL :: "ARGUMENTS"
	split := split_words(words)
	b := strings.builder_make(context.temp_allocator)
	marked := false
	for i := 0; i < len(text); i += 1 {
		if text[i] != '$' || i + 1 == len(text) {
			strings.write_byte(&b, text[i])
			continue
		}
		switch next := text[i + 1]; {
		case next == '$':
			strings.write_byte(&b, '$')
			i += 1
		case next >= '1' && next <= '9':
			marked = true
			if n := int(next - '1'); n < len(split) {
				strings.write_string(&b, split[n])
			}
			i += 1
		case next == '@':
			marked = true
			strings.write_string(&b, words)
			i += 1
		case strings.has_prefix(text[i + 1:], ALL):
			marked = true
			strings.write_string(&b, words)
			i += len(ALL)
		case:
			strings.write_byte(&b, '$')
		}
	}
	if !marked && words != "" {
		fmt.sbprintf(&b, "\n\n%s", words)
	}
	return strings.to_string(b)
}

// split_words takes a line apart at its blanks; quotes hold words together. A
// quote with no other, as in "don't", is a letter, and so is a backslash, which
// parts the folders of a path.
@(private)
split_words :: proc(line: string) -> []string {
	words := make([dynamic]string, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	open := false
	for i := 0; i < len(line); i += 1 {
		switch c := line[i]; c {
		case ' ', '\t', '\n':
			if open {
				append(&words, strings.clone(strings.to_string(b), context.temp_allocator))
				strings.builder_reset(&b)
			}
			open = false
		case '"', '\'':
			open = true
			if end := strings.index_byte(line[i + 1:], c); end >= 0 {
				strings.write_string(&b, line[i + 1:][:end])
				i += end + 1
			} else {
				strings.write_byte(&b, c)
			}
		case:
			open = true
			strings.write_byte(&b, c)
		}
	}
	if open {
		append(&words, strings.to_string(b))
	}
	return words[:]
}
