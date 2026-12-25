package tui

import "../client"
import "core:os"
import "core:slice"
import "core:strings"

// What the composer suggests: commands behind a slash that begins the draft,
// and files behind an @.

Suggestion :: struct {
	// What takes the word's place.
	text:   string,
	about:  string,
	// A command's other name.
	alias:  string,
	// A command: what its words are, and that a file has it.
	hint:    string,
	written: bool,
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
	guessed: bool,
}

// EVERYDAY are the commands shown before anything is typed. The others are
// found by typing, or in /help.
@(private)
EVERYDAY := []string{"/help", "/clear", "/sessions", "/review", "/undo", "/models", "/context", "/usage", "/settings"}

@(private)
MAX_FILES :: 512
@(private)
MAX_DEPTH :: 10

// suggest is the suggestions for a draft. They are the temp allocator's.
suggest :: proc(e: ^Editor, commands: []Suggestion, files: ^Files, folder: string) -> (s: Suggestions) {
	text := said(e)
	if strings.has_prefix(text, "/") {
		if strings.contains_any(text[:e.at], " \n") || strings.contains(text[1:e.at], "/") {
			return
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
		// One folder, as a shell completes it.
		at := strings.last_index_byte(look, '/') + 1
		entries, _ := os.read_all_directory_by_path(client.resolve_path(look[:at], folder), context.temp_allocator)
		for entry in entries {
			if strings.has_prefix(entry.name, look[at:]) && (entry.name[0] != '.' || strings.has_prefix(look[at:], ".")) {
				is_folder := os.is_directory(entry.fullpath)
				append(&found, Suggestion{text = strings.concatenate({"@", look[:at], entry.name, "/" if is_folder else ""}, context.temp_allocator), opens = is_folder})
			}
		}
		slice.sort_by(found[:], proc(a, b: Suggestion) -> bool {return a.text < b.text})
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
