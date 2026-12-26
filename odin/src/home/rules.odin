package home

import "../knowledge"
import "../sys"
import "core:fmt"
import "core:os"
import "core:path/filepath"
import "core:slice"
import "core:strings"
import "core:unicode/utf8"

// The rules a session runs under: the home's own first, then the project's from
// the farthest folder to the nearest, so the nearest has the last word. What
// they name with @ is read into its place.

MOST_RULES :: 64 * 1024
@(private = "file")
MOST_TAKEN :: 32
@(private = "file")
DEEPEST :: 5

// The first that a folder has is its own.
@(private = "file")
RULE_NAMES := []string{"AGENTS.md", "CLAUDE.md", ".cursorrules"}

@(private = "file")
Reading :: struct {
	b:       strings.Builder,
	// The block that is open.
	block:   string,
	// Of MOST_RULES.
	used:    int,
	// Every file read so far, by the path its links lead to.
	read:    [dynamic]string,
	taken:   int,
	// Named by a file and not taken in, with why.
	refused: [dynamic]string,
	// Past MOST_RULES: nothing more is read.
	left:    [dynamic]string,
}

// instructions is the text of the rules a session in `folder` runs under.
// warning names what of them it could not take in.
instructions :: proc(home: Home, folder: string) -> (text, warning: string) {
	r: Reading
	r.b = strings.builder_make()
	r.read = make([dynamic]string, context.temp_allocator)
	r.refused = make([dynamic]string, context.temp_allocator)
	r.left = make([dynamic]string, context.temp_allocator)

	own := path(home, "AGENTS.md", context.temp_allocator)
	// The home's may name any file.
	add_rules(&r, "operator-rules", own, "")
	add_local(&r, "operator-rules", own, "")
	close_block(&r)

	top := repository_of(folder)
	folders := make([dynamic]string, context.temp_allocator)
	here := folder
	for _ in 0 ..< 64 {
		inject_at(&folders, 0, here)
		slash := strings.last_index_byte(here, '/')
		if here == "/" || slash < 0 {
			break
		}
		here = "/" if slash == 0 else here[:slash]
	}
	inside := false
	for at in folders {
		inside ||= at == top
		// Above the repository a folder answers for itself alone.
		within := top if inside else at
		found := false
		for name in RULE_NAMES {
			file := under(at, name)
			if !os.is_file(file) {
				continue
			}
			found = true
			if file != own {
				add_rules(&r, "instructions", file, within)
				add_local(&r, "instructions", file, within)
			}
			break
		}
		if at == top && !found {
			if file := under(at, ".github/copilot-instructions.md"); led_inside(file, top) {
				add_rules(&r, "instructions", file, top)
			}
		}
		if inside {
			add_patterned(&r, at, folder, top)
		}
	}
	close_block(&r)

	said := make([dynamic]string, context.temp_allocator)
	if len(r.refused) > 0 {
		append(&said, fmt.tprintf("the rules name files that are not taken in: %s", strings.join(r.refused[:], "; ", context.temp_allocator)))
	}
	if len(r.left) > 0 {
		append(&said, fmt.tprintf("the rules are over %d KB, so these are left out: %s", MOST_RULES / 1024, strings.join(r.left[:], ", ", context.temp_allocator)))
	}
	return strings.to_string(r.b), strings.join(said[:], "\n")
}

// repository_of is the top of the repository a folder is in, or without one the
// folder itself.
repository_of :: proc(folder: string) -> string {
	for at := folder; at != ""; at = at[:max(strings.last_index_byte(at, '/'), 0)] {
		if os.exists(under(at, ".git")) {
			return at
		}
	}
	return folder
}

@(private = "file")
under :: proc(folder, name: string) -> string {
	return fmt.tprintf("%s/%s", "" if folder == "/" else folder, name)
}

// led_inside says that a file is there and that its links do not lead out of a folder.
led_inside :: proc(file, folder: string) -> bool {
	whole := sys.real_path(file) or_return
	within := sys.real_path(folder) or_return
	return os.is_file(whole) && (within == "/" || strings.has_prefix(whole, fmt.tprintf("%s/", within)))
}

// text_of reads a file of rules. problem is why one is not to take it in.
@(private = "file")
text_of :: proc(file: string) -> (text, problem: string) {
	data, err := os.read_entire_file(file, context.temp_allocator)
	text = strings.trim_space(strings.trim_prefix(string(data), "\ufeff"))
	switch {
	case err != nil:
		problem = "it cannot be read"
	case !utf8.valid_string(text) || strings.index_byte(text, 0) >= 0:
		problem = "it is not text"
	}
	return
}

@(private = "file")
is_read :: proc(r: ^Reading, file: string) -> bool {
	whole := sys.real_path(file) or_else file
	if slice.contains(r.read[:], whole) {
		return true
	}
	append(&r.read, whole)
	return false
}

@(private = "file")
add_local :: proc(r: ^Reading, block, file, within: string) {
	stem := strings.trim_suffix(file, ".md")
	if stem == file {
		return
	}
	if local := fmt.tprintf("%s.local.md", stem); os.is_file(local) && (within == "" || led_inside(local, within)) {
		add_rules(r, block, local, within)
	}
}

@(private = "file")
add_rules :: proc(r: ^Reading, block, file, within: string) {
	if !os.is_file(file) || is_read(r, file) {
		return
	}
	if text, _ := text_of(file); text != "" {
		add_text(r, block, file, text, within)
	}
}

// add_text puts one file's rules behind the others, unless there is no room:
// then it and all after it are left out. names says that an @ in it names a file.
@(private = "file")
add_text :: proc(r: ^Reading, block, file, text, within: string, names := true) {
	if len(r.left) > 0 || r.used + len(text) > MOST_RULES {
		append(&r.left, file)
		return
	}
	r.used += len(text)
	open_block(r, block)
	fmt.sbprintfln(&r.b, "%s%s:", FROM, file)
	if names {
		write_rules(r, file, text, within, 0)
	} else {
		strings.write_string(&r.b, text)
	}
	strings.write_byte(&r.b, '\n')
}

@(private = "file")
open_block :: proc(r: ^Reading, block: string) {
	if r.block == "" {
		fmt.sbprintfln(&r.b, "<harness kind=\"%s\">", block)
		r.block = block
	}
}

@(private = "file")
close_block :: proc(r: ^Reading) {
	if r.block != "" {
		strings.write_string(&r.b, "</harness>\n")
		r.block = ""
	}
}

// write_rules writes a file's text, and in the place of each @path that stands
// outside of code the file it names. within is the folder such a file has to be
// in; the home's own, which may name any, has none.
@(private = "file")
write_rules :: proc(r: ^Reading, file, text, within: string, deep: int) {
	rest := text
	fence := ""
	for first := true; rest != "" || first; first = false {
		line, newline, after := strings.partition(rest, "\n")
		rest = after
		bare := strings.trim_space(line)
		if mark := fence_of(bare); fence == "" && mark != "" {
			fence = mark
		} else if fence != "" {
			if strings.has_prefix(mark, fence) && len(mark) == len(bare) {
				fence = ""
			}
		} else if strings.contains_rune(line, '@') {
			write_line(r, file, line, within, deep)
			strings.write_string(&r.b, newline)
			continue
		}
		strings.write_string(&r.b, line)
		strings.write_string(&r.b, newline)
	}
}

// fence_of is the run of three or more marks that opens or ends a block of code.
@(private = "file")
fence_of :: proc(line: string) -> string {
	if !strings.has_prefix(line, "```") && !strings.has_prefix(line, "~~~") {
		return ""
	}
	run := strings.trim_left(line, line[:1])
	return line[:len(line) - len(run)]
}

@(private = "file")
write_line :: proc(r: ^Reading, file, line, within: string, deep: int) {
	BLANKS :: " \t\r"
	written := 0
	for i := 0; i < len(line); {
		if line[i] == '`' {
			run := i
			for run < len(line) && line[run] == '`' {
				run += 1
			}
			// Code goes to the next run as long; without one the marks are only marks.
			end := run
			for end < len(line) {
				from := strings.index_byte(line[end:], '`')
				if from < 0 {
					end = len(line)
					break
				}
				from += end
				end = from
				for end < len(line) && line[end] == '`' {
					end += 1
				}
				if end - from == run - i {
					run = end
					break
				}
			}
			i = run
			continue
		}
		if line[i] != '@' || i > 0 && !strings.contains_rune(BLANKS, rune(line[i - 1])) {
			i += 1
			continue
		}
		end := i + 1
		for end < len(line) && !strings.contains_rune(BLANKS, rune(line[end])) {
			end += 1
		}
		name := line[i + 1:end]
		named, there := named_file(name, file, within)
		if !there {
			// It may end a sentence.
			name = strings.trim_right(name, ".,;:!?)")
			named, there = named_file(name, file, within)
		}
		if there {
			if text, taken := take_in(r, name, named, within, deep + 1); taken {
				if before := line[written:i]; strings.trim_space(before) != "" {
					fmt.sbprintln(&r.b, before)
				}
				fmt.sbprintfln(&r.b, "%s%s%s", TAKEN, named, TAKEN_END)
				write_rules(r, named, text, within, deep + 1)
				fmt.sbprintf(&r.b, "\n%s", TAKEN_CLOSE)
				written = i + 1 + len(name)
				if strings.trim_space(line[written:]) == "" {
					written = len(line)
				} else {
					strings.write_byte(&r.b, '\n')
				}
			}
		}
		i = end
	}
	strings.write_string(&r.b, line[written:])
}

// named_file is the file that a word behind an @ means, if there is one.
@(private = "file")
named_file :: proc(name, file, within: string) -> (named: string, there: bool) {
	if name == "" {
		return
	}
	asked := sys.slashes(name)
	switch {
	case strings.has_prefix(asked, "~/"):
		asked = sys.from_home(asked)
	case !sys.is_absolute(asked):
		asked = fmt.tprintf("%s/%s", file[:max(strings.last_index_byte(file, '/'), 0)], asked)
	}
	clean, _ := filepath.clean(asked, context.temp_allocator)
	named = sys.slashes(clean)
	return named, os.is_file(named)
}

// take_in is the text of a file that rules name. What may not be taken in stays
// the word it is.
@(private = "file")
take_in :: proc(r: ^Reading, name, file, within: string, deep: int) -> (text: string, taken: bool) {
	if whole := sys.real_path(file) or_else file; slice.contains(r.read[:], whole) {
		return
	}
	why: string
	info, err := os.stat(file, context.temp_allocator)
	switch {
	case within != "" && (strings.has_prefix(name, "~") || !led_inside(file, within)):
		why = "it is outside of the project"
	case deep > DEEPEST:
		why = fmt.tprintf("it is more than %d files deep", DEEPEST)
	case r.taken == MOST_TAKEN:
		why = fmt.tprintf("%d are taken in already", MOST_TAKEN)
	case err != nil || r.used + int(info.size) > MOST_RULES:
		why = fmt.tprintf("with it the rules are over %d KB", MOST_RULES / 1024)
	case:
		text, why = text_of(file)
	}
	if why != "" {
		if said := fmt.tprintf("@%s, as %s", name, why); !slice.contains(r.refused[:], said) {
			append(&r.refused, said)
		}
		return "", false
	}
	is_read(r, file)
	r.taken += 1
	r.used += len(text)
	return text, true
}

// add_patterned takes in what .cursor/rules and .claude/rules of a folder have:
// whole what always applies, and of the rest a line that says when to read it.
@(private = "file")
add_patterned :: proc(r: ^Reading, at, folder, top: string) {
	for place in ([][2]string{{".cursor/rules", ".mdc"}, {".claude/rules", ".md"}}) {
		entries, _ := os.read_all_directory_by_path(under(at, place[0]), context.temp_allocator)
		slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
		lines := make([dynamic]string, context.temp_allocator)
		for entry in entries {
			name := fmt.tprintf("%s/%s", place[0], entry.name)
			file := under(at, name)
			if !strings.has_suffix(entry.name, place[1]) || !led_inside(file, top) || is_read(r, file) {
				continue
			}
			text, _ := text_of(file)
			members, body, _ := knowledge.frontmatter(text)
			about := one_line(members["description"])
			patterns := members["globs"]
			if patterns == "" {
				patterns = members["paths"]
			}
			patterns = one_line(strings.trim(patterns, "[]"))
			body = strings.trim_space(body)
			shown := name if at == folder else file
			reason := fmt.tprintf(" (%s)", about) if about != "" else ""
			switch {
			case body == "":
			case members["alwaysApply"] == "true" || patterns == "" && about == "":
				add_text(r, "instructions", file, body, top)
			case patterns != "":
				append(&lines, fmt.tprintf("for %s: read %s first%s", patterns, shown, reason))
			case:
				append(&lines, fmt.tprintf("read %s where it fits%s", shown, reason))
			}
		}
		if len(lines) > 0 {
			add_text(r, "instructions", under(at, place[0]), strings.join(lines[:], "\n", context.temp_allocator), top, names = false)
		}
	}
}

@(private = "file")
one_line :: proc(text: string) -> string {
	return strings.join(strings.fields(text, context.temp_allocator), " ", context.temp_allocator)
}

@(private = "file")
FROM :: "From "
@(private = "file")
TAKEN :: "<file path=\""
@(private = "file")
TAKEN_END :: "\">"
@(private = "file")
TAKEN_CLOSE :: "</file>"

// Rule_File is a file that rules were read from: its text without that of the
// files it took in, which come after it.
Rule_File :: struct {
	path, text: string,
}

// rule_files takes the text of instructions apart again, for a session that
// began before this process has only that. They are the temp allocator's.
rule_files :: proc(text: string) -> []Rule_File {
	context.allocator = context.temp_allocator
	names := make([dynamic]string)
	texts := make([dynamic]strings.Builder)
	// The files that the line stands in, the innermost last.
	open := make([dynamic]int)
	begin :: proc(names: ^[dynamic]string, texts: ^[dynamic]strings.Builder, open: ^[dynamic]int, name: string) {
		append(open, len(names))
		append(names, name)
		append(texts, strings.builder_make())
	}
	rest := text
	for line in strings.split_lines_iterator(&rest) {
		switch {
		case strings.has_prefix(line, "<harness kind=\""), line == "</harness>":
			clear(&open)
		case strings.has_prefix(line, FROM) && strings.has_suffix(line, ":") && sys.is_absolute(line[len(FROM):len(line) - 1]):
			clear(&open)
			begin(&names, &texts, &open, line[len(FROM):len(line) - 1])
		case strings.has_prefix(line, TAKEN) && strings.has_suffix(line, TAKEN_END):
			begin(&names, &texts, &open, line[len(TAKEN):len(line) - len(TAKEN_END)])
		case line == TAKEN_CLOSE && len(open) > 1:
			pop(&open)
		case len(open) > 0:
			fmt.sbprintln(&texts[open[len(open) - 1]], line)
		}
	}
	found := make([]Rule_File, len(names))
	for name, i in names {
		found[i] = {name, strings.trim_space(strings.to_string(texts[i]))}
	}
	return found
}
