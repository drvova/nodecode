package check

import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:path/slashpath"
import "core:slice"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:files"
import "nodecode:nc"

// The rules: those of the config, for every folder, and those that a person gave
// for one with /check on, which are in folders.json of the cell's own folder.

FILES :: "{files}"

Rule :: struct {
	files:  string `required:"yes" doc:"a pattern such as *.go, for the files whose change it is run for; with a / in it, for their path in the folder"`,
	check:  string `required:"yes" doc:"a command that prints what is wrong and does not exit 0 then. {files} stands for the files written, each quoted; without it the command is for the whole folder"`,
	format: string `doc:"a command that is run first, and may rewrite the files"`,
}

Folder :: struct {
	folder: string,
	// None runs there.
	off:    bool,
	rules:  [dynamic]Rule,
	// Those whose command could not be started, by their name.
	broken: [dynamic]string,
}

// Guards the folders, and what check.odin keeps.
lock: sync.Mutex
folders: [dynamic]Folder
kept_in: string

open :: proc(data: string) {
	kept_in = strings.concatenate({data, "/folders.json"})
	if text, err := os.read_entire_file(kept_in, context.temp_allocator); err == nil {
		_ = json.unmarshal(text, &folders)
	}
}

// save writes the folders to their file. The caller holds the lock.
save :: proc() -> (problem: string) {
	data, refused := json.marshal(folders[:], {}, context.temp_allocator)
	if refused != nil {
		return fmt.tprintf("the rules cannot be written: %v", refused)
	}
	return files.write(kept_in, string(data))
}

// folder_of is what is kept of a folder, or nil. The caller holds the lock.
folder_of :: proc(folder: string) -> ^Folder {
	for &f in folders {
		if f.folder == folder {
			return &f
		}
	}
	return nil
}

kept_folder :: proc(folder: string) -> ^Folder {
	if f := folder_of(folder); f != nil {
		return f
	}
	append(&folders, Folder{folder = strings.clone(folder)})
	return &folders[len(folders) - 1]
}

name_of :: proc(r: Rule) -> string {
	return fmt.tprintf("%s · %s", r.files, r.check)
}

// Rules is what runs in a folder, in temporary memory: `broken` of them do not.
Rules :: struct {
	rules:  []Rule,
	broken: []bool,
	off:    bool,
}

rules_for :: proc(folder: string) -> (found: Rules) {
	context.allocator = context.temp_allocator
	all := make([dynamic]Rule)
	append(&all, ..cell.settings(Settings).rules)
	sync.guard(&lock)
	f := folder_of(folder)
	if f != nil {
		for r in f.rules {
			append(&all, Rule{strings.clone(r.files), strings.clone(r.check), strings.clone(r.format)})
		}
	}
	found = {all[:], make([]bool, len(all)), f != nil && f.off}
	for r, i in all {
		found.broken[i] = f != nil && slice.contains(f.broken[:], name_of(r))
	}
	return
}

// matching is those of the files, by their path in the folder, that a rule is for.
matching :: proc(r: Rule, written: []string) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	for path in written {
		name := path if strings.contains(r.files, "/") else path[strings.last_index_byte(path, '/') + 1:]
		if same, _ := slashpath.match(r.files, name); same {
			append(&found, path)
		}
	}
	return found[:]
}

// inside is a file's path in a folder.
inside :: proc(folder, path: string) -> (rest: string, ok: bool) {
	at := strings.trim_right(folder, "/")
	if strings.has_prefix(path, at) && len(path) > len(at) + 1 && path[len(at)] == '/' {
		return path[len(at) + 1:], true
	}
	return
}

// filled is a command with the files in it, each one word of the shell.
filled :: proc(command: string, paths: []string) -> string {
	words := make([dynamic]string, context.temp_allocator)
	for path in paths {
		append(&words, cell.shell_word(fmt.tprintf("./%s", path) if strings.has_prefix(path, "-") else path))
	}
	text, _ := strings.replace_all(command, FILES, strings.join(words[:], " ", context.temp_allocator), context.temp_allocator)
	return text
}

End :: enum {
	Passed,
	Failed,
	// Stopped as its time was over.
	Late,
	// The shell knows no such program.
	Missing,
}

// Run is what came of one rule.
Run :: struct {
	end:       End,
	said:      string,
	// What the format command changed.
	rewritten: []string,
}

run :: proc(r: Rule, folder: string, paths: []string, seconds: proc() -> int) -> (made: Run) {
	how :: proc(command, folder: string, seconds: int) -> (end: End, said: string) {
		if seconds < 1 {
			return .Late, ""
		}
		code: int
		said, code = nc.sh_status(command, folder, seconds)
		switch code {
		case 0:
			end = .Passed
		case 124:
			end = .Late
		case 126, 127:
			end = .Missing
		case:
			end = .Failed
		}
		return
	}
	if r.format != "" {
		before := make([]string, len(paths), context.temp_allocator)
		for path, i in paths {
			before[i] = text_of(folder, path)
		}
		// What it finds wrong the check says too.
		made.end, made.said = how(filled(r.format, paths), folder, seconds())
		rewritten := make([dynamic]string, context.temp_allocator)
		for path, i in paths {
			if text_of(folder, path) != before[i] {
				append(&rewritten, path)
			}
		}
		made.rewritten = rewritten[:]
		if made.end == .Late || made.end == .Missing {
			return
		}
	}
	made.end, made.said = how(filled(r.check, paths), folder, seconds())
	return
}

text_of :: proc(folder, path: string) -> string {
	data, _ := os.read_entire_file(fmt.tprintf("%s/%s", folder, path), context.temp_allocator)
	return string(data)
}
