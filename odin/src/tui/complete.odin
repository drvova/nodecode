package tui

import "../client"
import "../gateway"
import "../profiles"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// What the composer suggests: commands behind a slash that begins the draft,
// what such a command takes, and files behind an @.

Suggestion :: struct {
	// What takes the word's place.
	text:   string,
	about:  string,
	// A command's other name.
	alias:  string,
	// A command: what its words are, and that a file has it.
	hint:    string,
	written: bool,
	// Of a cell's, what may stand first behind it.
	words:   []Suggestion,
	// Taken, it is not whole yet: a folder.
	opens:  bool,
}

Suggestions :: struct {
	// The word being written: where it begins in the draft.
	from:    int,
	list:    []Suggestion,
	command: bool,
	// How many commands a bare slash leaves out.
	others:  int,
	// Found by what they say they do, not by a name. Taken, such a command goes
	// into the composer and does not run.
	guessed:  bool,
	// What a command takes. Enter sends the line as it is typed unless the person
	// went to one with the arrows.
	argument: bool,
	// What to put behind one that is taken.
	behind:   string,
}

// Source is where the words that a command takes come from.
@(private)
Source :: enum {
	Fixed,
	Models,
	Efforts,
	Cells,
	Profiles,
	Kept,
	Generations,
	Branches,
	Paths,
	Themes,
}

@(private)
Argument :: struct {
	command: string,
	from:    Source,
	// What it takes, or takes behind the first word.
	words:   []Suggestion,
}

// ARGUMENTS are the commands whose words can be known. What takes free text is
// not here, and a command that is not there offers nothing.
@(private)
ARGUMENTS := []Argument{
	{"/models", .Models, {{text = "here", about = "for this session alone"}}},
	{"/think", .Efforts, {}},
	{"/cells", .Cells, {{text = "on", about = "turn it on"}, {text = "off", about = "turn it off"}, {text = "remove", about = "take its folder out"}}},
	{"/profile", .Profiles, {}},
	{"/forget", .Kept, {}},
	{"/generations", .Generations, {}},
	{"/rollback", .Generations, {}},
	{"/review", .Branches, {}},
	{"/annotate", .Paths, {}},
	{"/export", .Paths, {}},
	{"/themes", .Themes, {}},
	{"/worktree", .Fixed, {{text = "list", about = "those made for this repository"}, {text = "remove", about = "take one out"}}},
	{"/errand", .Fixed, {{text = "stop", about = "end one, by its number"}}},
	{"/evict", .Fixed, {{text = "results", about = "old results alone"}}},
}

// Words are what the command being written takes, asked for once as its first
// word begins.
@(private)
Words :: struct {
	// Which of ARGUMENTS it is for; empty when none is being written.
	command: string,
	// Counts the openings: an answer to an earlier one comes too late.
	opening: int,
	list:    [dynamic]Suggestion,
}

// written_command is the command a draft begins with, once a blank follows it,
// and what is behind that.
@(private)
written_command :: proc(text: string, commands: []Suggestion) -> (command: Suggestion, args: string, ok: bool) {
	blank := strings.index_byte(text, ' ')
	if blank < 2 || text[0] != '/' || strings.contains(text, "\n") {
		return
	}
	name := "/profile" if text[:blank] == "/profiles" else text[:blank]
	for known in commands {
		if name == known.text || name == known.alias {
			return known, text[blank + 1:], true
		}
	}
	return
}

@(private)
argument_of :: proc(text: string, commands: []Suggestion) -> (a: Argument, args: string, ok: bool) {
	command: Suggestion
	command, args = written_command(text, commands) or_return
	for known in ARGUMENTS {
		if known.command == command.text && !command.written {
			return known, args, true
		}
	}
	return {command = command.text, words = command.words}, args, len(command.words) > 0
}

// hint_of is what stands in quiet ink behind a command of a cell's or a file's
// that has no words yet.
@(private)
hint_of :: proc(text: string, commands: []Suggestion) -> string {
	command, args, ok := written_command(text, commands)
	if _, known := place_of(command.text); !ok || known || args != "" {
		return ""
	}
	return command.hint if command.hint != "" || command.written else command.about
}

@(private)
suggest_words :: proc(e: ^Editor, commands: []Suggestion, words: ^Words, folder: string) -> (s: Suggestions) {
	text := said(e)
	a, args, ok := argument_of(text, commands)
	if !ok || e.at != len(text) {
		return
	}
	s.argument = true
	s.from = len(text) - len(strings.trim_left(args, " "))
	look := text[s.from:]
	if a.from == .Paths {
		s.list = paths_like(look, folder)
		return
	}
	from := a.words if a.from == .Fixed else words.list[:]
	if blank := strings.index_byte(look, ' '); blank >= 0 && a.from != .Profiles {
		if a.from == .Fixed {
			return
		}
		from = a.words
		s.from = len(text) - len(strings.trim_left(look[blank:], " "))
		look = text[s.from:]
	} else if len(a.words) > 0 && a.from == .Cells {
		s.behind = " "
	}
	found := make([dynamic]Suggestion, context.temp_allocator)
	for rank in 0 ..< 4 {
		for word in from {
			if likeness(word.text, look) == rank {
				append(&found, word)
			}
		}
	}
	if len(found) > 1 || len(found) == 1 && found[0].text != look {
		s.list = found[:]
	}
	return
}

// likeness ranks a word for what was typed: it begins so, its last part does,
// it has it, or it has the letters in their order. 4 is not at all.
@(private)
likeness :: proc(word, look: string) -> int {
	in_, sought := strings.to_lower(word, context.temp_allocator), strings.to_lower(look, context.temp_allocator)
	switch {
	case strings.has_prefix(in_, sought):
		return 0
	case strings.has_prefix(in_[strings.last_index_byte(in_, '/') + 1:], sought):
		return 1
	case strings.contains(in_, sought):
		return 2
	}
	at := 0
	for i in 0 ..< len(in_) {
		if in_[i] == sought[at] {
			if at += 1; at == len(sought) {
				return 3
			}
		}
	}
	return 4
}

// paths_like is what a folder has that begins as was typed. A name with a blank
// stands in quotes, which a folder leaves open.
@(private)
paths_like :: proc(look, folder: string) -> []Suggestion {
	typed := strings.trim_prefix(look, "\"")
	found := make([dynamic]Suggestion, context.temp_allocator)
	for entry in entries_like(typed, folder) {
		text := entry.text
		if strings.contains(text, " ") {
			text = strings.concatenate({"\"", text, "" if entry.opens else "\""}, context.temp_allocator)
		}
		if text != look {
			append(&found, Suggestion{text = text, opens = entry.opens})
		}
	}
	return found[:]
}

// entries_like is one folder, as a shell completes it.
@(private)
entries_like :: proc(look, folder: string) -> []Suggestion {
	found := make([dynamic]Suggestion, context.temp_allocator)
	at := strings.last_index_byte(look, '/') + 1
	entries, _ := os.read_all_directory_by_path(client.resolve_path(look[:at], folder), context.temp_allocator)
	for entry in entries {
		if strings.has_prefix(entry.name, look[at:]) && (entry.name[0] != '.' || strings.has_prefix(look[at:], ".")) {
			is_folder := os.is_directory(entry.fullpath)
			append(&found, Suggestion{text = strings.concatenate({look[:at], entry.name, "/" if is_folder else ""}, context.temp_allocator), opens = is_folder})
		}
	}
	slice.sort_by(found[:], proc(a, b: Suggestion) -> bool {return a.text < b.text})
	return found[:]
}

// open_words is told that the draft is another: it has the words of the command
// that now begins it ready, or asks for them.
@(private)
open_words :: proc(app: ^App) {
	w := &app.words
	a, _, ok := argument_of(said(&app.editor), app.commands[:])
	if a.command == w.command {
		return
	}
	forget_words(w)
	w.command = a.command
	w.opening += 1
	if !ok {
		return
	}
	opening := fmt.tprint(w.opening)
	switch a.from {
	case .Fixed, .Paths:
	case .Efforts:
		add_word(w, "default", "what the provider does")
		for level in app.efforts {
			add_word(w, level, "")
		}
	case .Themes:
		for name in theme_names(app.home) {
			add_word(w, name, "")
		}
	case .Profiles:
		for name in profiles.names() {
			add_word(w, fmt.tprintf("switch %s", name), "")
		}
	case .Branches:
		add_word(w, ".", "what is not committed")
		for branch in branches_of(app.where_) {
			add_word(w, branch, "")
		}
	case .Models:
		send(app, .Words, "list_models", text = opening)
	case .Cells:
		send(app, .Words, "list_cells", text = opening)
	case .Kept:
		send(app, .Words, "list_kept", text = opening)
	case .Generations:
		send(app, .Words, "list_generations", text = opening)
	}
}

@(private)
add_word :: proc(w: ^Words, text, about: string) {
	append(&w.list, Suggestion{text = strings.clone(text), about = strings.clone(about)})
}

@(private)
forget_words :: proc(w: ^Words) {
	for word in w.list {
		delete(word.text)
		delete(word.about)
	}
	clear(&w.list)
	w.command = ""
}

// take_words is the answer to an opening.
@(private)
take_words :: proc(w: ^Words, opening: string, response: wire.Value) {
	if opening != fmt.tprint(w.opening) || w.command == "" {
		return
	}
	for m in wire.array(response, "models") {
		add_word(w, fmt.tprintf("%s/%s", wire.str(m, "provider"), wire.str(m, "model")), wire.str(m, "name"))
	}
	for c in wire.array(response, "cells") {
		add_word(w, wire.str(c, "name"), fmt.tprintf("%s · %s", wire.str(c, "state"), wire.str(c, "description")))
	}
	for k in wire.array(response, "kept") {
		add_word(w, wire.str(k, "name"), wire.str(k, "description"))
	}
	for g in wire.array(response, "generations") {
		add_word(w, fmt.tprint(wire.integer(g, "number")), fmt.tprintf("%s · %s", gateway.local_time(wire.str(g, "at")), wire.str(g, "title")))
	}
}

// EVERYDAY are the commands shown before anything is typed. The others are
// found by typing, or in /help.
@(private)
EVERYDAY := []string{"/help", "/clear", "/sessions", "/review", "/commit", "/undo", "/models", "/context", "/usage", "/settings"}

@(private)
MAX_FILES :: 512
@(private)
MAX_DEPTH :: 10

// suggest is the suggestions for a draft. They are the temp allocator's.
suggest :: proc(e: ^Editor, commands: []Suggestion, files: ^Files, words: ^Words, folder: string) -> (s: Suggestions) {
	text := said(e)
	if strings.has_prefix(text, "/") {
		if strings.contains_any(text[:e.at], " \n") || strings.contains(text[1:e.at], "/") {
			return suggest_words(e, commands, words, folder)
		}
		look := text[1:e.at]
		found := make([dynamic]Suggestion, context.temp_allocator)
		if look == "" {
			for command in commands {
				if slice.contains(EVERYDAY, command.text) {
					append(&found, command)
				}
			}
			return {list = found[:], command = true, others = len(commands) - len(found)}
		}
		for within in ([]bool{false, true}) {
			for command in commands {
				begins := strings.has_prefix(command.text[1:], look) || command.alias != "" && strings.has_prefix(command.alias[1:], look)
				if !within && begins || within && !begins && (strings.contains(command.text, look) || strings.contains(command.alias, look)) {
					append(&found, command)
				}
			}
		}
		if len(found) > 0 {
			return {list = found[:], command = true}
		}
		lower := strings.to_lower(look, context.temp_allocator)
		for command in commands {
			if strings.contains(strings.to_lower(command.about, context.temp_allocator), lower) {
				append(&found, command)
			}
		}
		return {list = found[:], command = true, guessed = true}
	}
	from := strings.last_index_byte(text[:e.at], '@')
	if from < 0 || strings.contains_any(text[from:e.at], " \n") {
		return
	}
	return {from = from, list = files_like(files, text[from + 1:e.at], folder)}
}

// Files is a folder's, read once for as long as one word is being completed.
Files :: struct {
	folder: string,
	read:   bool,
	paths:  [dynamic]string,
}

forget_files :: proc(f: ^Files) {
	for path in f.paths {
		delete(path)
	}
	clear(&f.paths)
	delete(f.folder)
	f^ = {paths = f.paths}
}

@(private)
files_like :: proc(f: ^Files, look, folder: string) -> []Suggestion {
	found := make([dynamic]Suggestion, context.temp_allocator)
	for start in ([]string{"~/", "../", "./", "/"}) {
		if !strings.has_prefix(look, start) {
			continue
		}
		for entry in entries_like(look, folder) {
			append(&found, Suggestion{text = strings.concatenate({"@", entry.text}, context.temp_allocator), opens = entry.opens})
		}
		return found[:]
	}
	if !f.read || f.folder != folder {
		forget_files(f)
		f.folder, f.read = strings.clone(folder), true
		walk(f)
	}
	lower := strings.to_lower(look, context.temp_allocator)
	for rank in 0 ..< 3 {
		for path in f.paths {
			name := strings.to_lower(path, context.temp_allocator)
			base := name[strings.last_index_byte(strings.trim_suffix(name, "/"), '/') + 1:]
			this := 0 if strings.has_prefix(base, lower) else 1 if strings.contains(base, lower) else 2 if strings.contains(name, lower) else 3
			if this == rank {
				append(&found, Suggestion{text = strings.concatenate({"@", path}, context.temp_allocator)})
			}
		}
	}
	return found[:]
}

// walk lists the workspace, the folders nearest first.
@(private)
walk :: proc(f: ^Files) {
	SKIPPED :: []string{"node_modules", "target", "zig-cache", "zig-out", "bazel-bin", "bazel-out", "bazel-testlogs"}
	Folder :: struct {
		path:  string,
		depth: int,
	}
	waiting := make([dynamic]Folder, context.temp_allocator)
	append(&waiting, Folder{"", 1})
	for i := 0; i < len(waiting); i += 1 {
		here := waiting[i]
		entries, _ := os.read_all_directory_by_path(strings.concatenate({f.folder, "/", here.path}, context.temp_allocator), context.temp_allocator)
		slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
		for entry in entries {
			if entry.name[0] == '.' || slice.contains(SKIPPED, entry.name) {
				continue
			}
			if len(f.paths) == MAX_FILES {
				return
			}
			path := strings.concatenate({here.path, entry.name, "/" if entry.type == .Directory else ""})
			append(&f.paths, path)
			if entry.type == .Directory && here.depth < MAX_DEPTH {
				append(&waiting, Folder{path, here.depth + 1})
			}
		}
	}
}
