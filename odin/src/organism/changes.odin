package organism

import "../channel"
import "../vcs"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"

// Change_Kind is what made a generation another than the one before it.
Change_Kind :: enum {
	First,
	// The agent kept a definition, or one was forgotten.
	Agent,
	Install,
	Remove,
	// A cell was turned on or off.
	Cell,
	// Files that a hand edited.
	Edits,
	Restore,
}

// Change is a generation as a list of them tells it.
Change :: struct {
	number:         int,
	at, title:      string,
	kind:           Change_Kind,
	session:        string,
	// What of the files it moved, and by how many lines.
	paths:          []string,
	added, removed: int,
}

// kind_of_change reads the words a generation was sealed with.
@(private)
kind_of_change :: proc(g: Generation) -> (kind: Change_Kind, title: string) {
	switch by := g.by; {
	case g.number == 1:
		return .First, "First generation"
	case strings.has_prefix(by, "kept "):
		return .Agent, fmt.tprintf("Kept %s", by[len("kept "):])
	case strings.has_prefix(by, "forgot "):
		return .Agent, fmt.tprintf("Forgot %s", by[len("forgot "):])
	case strings.has_prefix(by, "back to "):
		return .Restore, fmt.tprintf("Back to generation %s", by[len("back to "):])
	case strings.has_suffix(by, " added"):
		return .Install, by
	case strings.has_suffix(by, " removed"):
		return .Remove, by
	case strings.has_suffix(by, " turned on"), strings.has_suffix(by, " turned off"):
		return .Cell, by
	}
	return .Edits, "Edited by hand"
}

@(private)
Commit :: struct {
	revision:       string,
	paths:          [dynamic]string,
	added, removed: int,
}

// commits is a folder's, the newest first, with what each moved.
@(private)
commits :: proc(folder: string) -> []Commit {
	found := make([dynamic]Commit)
	if !vcs.has_history(folder) {
		return nil
	}
	said, _ := vcs.git(folder, "log", "--format=@%H", "--numstat")
	for line in strings.split_lines_iterator(&said) {
		if strings.has_prefix(line, "@") {
			append(&found, Commit{revision = line[1:]})
			continue
		}
		fields := strings.split(line, "\t")
		if len(fields) != 3 || len(found) == 0 {
			continue
		}
		c := &found[len(found) - 1]
		// A dash stands for a file that has no lines.
		c.added += strconv.parse_int(fields[0], 10) or_else 0
		c.removed += strconv.parse_int(fields[1], 10) or_else 0
		append(&c.paths, fields[2])
	}
	return found[:]
}

@(private)
folder_of_row :: proc(o: ^Organism, name: string) -> string {
	return o.layer if name == LAYER else fmt.tprintf("%s/%s", o.cells_folder, name[len(CELL_ROW):])
}

@(private)
row_named :: proc(rows: []Row, name: string) -> (row: Row, found: bool) {
	for each in rows {
		if each.name == name {
			return each, true
		}
	}
	return
}

// changes is every generation, the newest first. All of it is the temp allocator's.
changes :: proc(o: ^Organism) -> []Change {
	context.allocator = context.temp_allocator
	sync.guard(&o.lock)
	found := make([dynamic]Change)
	histories := make(map[string][]Commit)
	before: Generation
	for number in generation_numbers(o) {
		g, problem := read_generation(o, number)
		if problem != "" {
			append(&found, Change{number = number, title = problem, kind = .Edits})
			continue
		}
		c := Change{number = number, at = g.at, session = g.session}
		c.kind, c.title = kind_of_change(g)
		paths := make([dynamic]string)
		for row in g.rows {
			had, _ := row_named(before.rows, row.name)
			// The hub's files are not of anybody's making here.
			if row.revision == "" || row.revision == had.revision || row.git != "" {
				continue
			}
			if row.name not_in histories {
				histories[row.name] = commits(folder_of_row(o, row.name))
			}
			within := false
			for commit in histories[row.name] {
				within |= commit.revision == row.revision
				if commit.revision == had.revision {
					break
				}
				if !within {
					continue
				}
				c.added += commit.added
				c.removed += commit.removed
				for path in commit.paths {
					whole := path if row.name == LAYER else fmt.tprintf("%s/%s", row.name[len(CELL_ROW):], path)
					if !slice.contains(paths[:], whole) {
						append(&paths, whole)
					}
				}
			}
		}
		c.paths = paths[:]
		append(&found, c)
		before = g
	}
	slice.reverse(found[:])
	return found[:]
}

// way_back tells what a rollback to a generation would move, a line each. It
// changes nothing. The lines are the temp allocator's.
way_back :: proc(o: ^Organism, number: int) -> (moves: []string, problem: string) {
	context.allocator = context.temp_allocator
	sync.guard(&o.lock)
	g: Generation
	if g, problem = read_generation(o, number); problem != "" {
		return
	}
	lines := make([dynamic]string)
	if _, there := row_named(g.rows, LAYER); !there && vcs.has_history(o.layer) {
		append(&lines, "Every definition goes: none was kept then")
	}
	off := off_names(o)
	for row in g.rows {
		folder := folder_of_row(o, row.name)
		if row.name == LAYER {
			said, _ := vcs.git(folder, "diff", "--name-status", "--no-renames", row.revision, "--", "*.odin")
			gone, back, other := make([dynamic]string), make([dynamic]string), make([dynamic]string)
			for line in strings.split_lines_iterator(&said) {
				state, _, path := strings.partition(line, "\t")
				name := strings.trim_suffix(path, ".odin")
				switch state {
				case "A":
					append(&gone, name)
				case "D":
					append(&back, name)
				case:
					append(&other, name)
				}
			}
			for part in ([?]struct {
				names: []string,
				says:  string,
			}{{gone[:], "Goes"}, {back[:], "Comes back"}, {other[:], "As it was then"}}) {
				if len(part.names) > 0 {
					append(&lines, fmt.tprintf("%s: %s", part.says, strings.join(part.names, ", ")))
				}
			}
			continue
		}
		name := row.name[len(CELL_ROW):]
		had, _, from_hub := mark_of(folder)
		switch {
		case row.git != "":
			if !from_hub || had.git != row.git || had.commit != row.revision || had.path != row.path {
				append(&lines, fmt.tprintf("The cell %s: the hub's of then, fetched again", name))
			}
		case !os.is_directory(folder):
			append(&lines, fmt.tprintf("The cell %s was deleted since, and nodecode has no copy", name))
			continue
		case row.revision == "" || !made(o, name):
			append(&lines, fmt.tprintf("The cell %s is a folder of yours, and stays as it is", name))
		case:
			if said, _ := vcs.git(folder, "diff", "--name-only", row.revision); said != "" {
				append(&lines, fmt.tprintf("The cell %s: %s as then", name, strings.join(strings.split_lines(said), ", ")))
			}
		}
		if is_off := slice.contains(off, name); is_off != row.off {
			append(&lines, fmt.tprintf("The cell %s is turned %s", name, "off" if row.off else "on"))
		}
	}
	for name in cell_names(o) {
		if _, there := row_named(g.rows, fmt.tprintf("%s%s", CELL_ROW, name)); !there && !slice.contains(off, name) {
			append(&lines, fmt.tprintf("The cell %s came later, and is turned off", name))
		}
	}
	return lines[:], ""
}

// Declared is a cell and the settings its cell.json describes.
Declared :: struct {
	name, about: string,
	channel, on: bool,
	settings:    wire.Value,
}

// declared is every cell that has settings, by name. All of it is the temp allocator's.
declared :: proc(o: ^Organism) -> []Declared {
	context.allocator = context.temp_allocator
	sync.guard(&o.lock)
	found := make([dynamic]Declared)
	off := off_names(o)
	for name in cell_names(o) {
		c := read_cell(o, name)
		defer drop_cell(c)
		settings := wire.at(c.manifest, "settings")
		if len(wire.object(settings)) == 0 && !is_channel(c) {
			continue
		}
		b := strings.builder_make()
		wire.encode(&b, settings)
		kept, _ := wire.parse(strings.to_string(b))
		append(&found, Declared{strings.clone(name), strings.clone(wire.str(c.manifest, "description")), is_channel(c), !slice.contains(off, name), kept})
	}
	return found[:]
}

// CHANNEL_SETTINGS describes the settings every channel has, by
// channel.KEYS, as a cell.json does its own.
CHANNEL_SETTINGS :: `{
	"owner": {"type": "string", "doc": "you, by the id the chat has for you: may use commands such as !models and !undo, in private"},
	"allowed_users": {"type": "array", "items": {"type": "string"}, "doc": "the ids of who may talk to it; * is everyone who can reach the bot"},
	"allowed_chats": {"type": "array", "items": {"type": "string"}, "doc": "groups it answers in; without allowed users, all who are in them may talk"},
	"allowed_roles": {"type": "array", "items": {"type": "string"}, "doc": "roles whose holders may talk to it"},
	"ignored_chats": {"type": "array", "items": {"type": "string"}, "doc": "groups it never answers in"},
	"pairing": {"type": "boolean", "default": true, "doc": "a stranger who writes in private gets a code, which you can let them in by"},
	"allow_private_chats": {"type": "boolean", "default": true, "doc": "whether it answers in private at all"},
	"allow_group_chats": {"type": "boolean", "default": true, "doc": "whether it answers in groups at all"},
	"require_mention": {"type": "boolean", "default": true, "doc": "in a group it answers only what mentions it or replies to it"},
	"require_mention_chats": {"type": "array", "items": {"type": "string"}, "doc": "groups where it is to be mentioned even so"},
	"free_response_chats": {"type": "array", "items": {"type": "string"}, "doc": "groups where it answers everything"},
	"catch_up_minutes": {"type": "integer", "minimum": 1, "default": 60, "doc": "how old a message may be that it still answers"},
	"folder": {"type": "string", "doc": "the folder it works in; else one of the channel's own"}
}`

// misread says why a channel would let nobody in with this section of the config.
misread :: proc(section: wire.Value) -> string {
	_, problem := channel.access(section)
	return problem
}
