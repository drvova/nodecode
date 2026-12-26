package organism

import "../hub"
import "../sys"
import "../git"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// A generation is what the organism was made of at one time: the commit of the
// layer and of each cell, and which cells were off. One is written after each
// change that was built and loaded, as <home>/odin/generations/N.json. Numbers
// only grow. Memories are no part of it: going back is not to forget.

@(private)
LAYER :: "layer"

@(private)
Generation :: struct {
	number: int,
	at, by: string,
	// The session whose code changed it; empty for a person's doing.
	session: string,
	rows:   []Row,
}

@(private)
Row :: struct {
	// LAYER, or a cell's name behind "cell:".
	name:     string,
	// Its commit. Empty for a folder nodecode cannot put back.
	revision: string,
	// Where the hub had it from; empty for what was made here.
	git, path: string,
	off:      bool,
}

@(private)
CELL_ROW :: "cell:"

generation_numbers :: proc(o: ^Organism) -> []int {
	entries, _ := os.read_all_directory_by_path(fmt.tprintf("%s/odin/generations", o.root), context.temp_allocator)
	numbers := make([dynamic]int, context.temp_allocator)
	for entry in entries {
		if number, ok := strconv.parse_int(strings.trim_suffix(entry.name, ".json"), 10); ok && strings.has_suffix(entry.name, ".json") {
			append(&numbers, number)
		}
	}
	slice.sort(numbers[:])
	return numbers[:]
}

@(private)
read_generation :: proc(o: ^Organism, number: int) -> (g: Generation, problem: string) {
	path := fmt.tprintf("%s/odin/generations/%d.json", o.root, number)
	data, err := os.read_entire_file(path, context.temp_allocator)
	if err != nil {
		return {}, fmt.aprintf("there is no generation %d", number)
	}
	said, ok := wire.parse(string(data))
	if !ok || len(wire.array(said, "rows")) == 0 {
		return {}, fmt.aprintf("%s cannot be read", path)
	}
	g = {number, wire.str(said, "at"), wire.str(said, "by"), wire.str(said, "session"), make([]Row, len(wire.array(said, "rows")))}
	for each, i in wire.array(said, "rows") {
		g.rows[i] = {wire.str(each, "name"), wire.str(each, "revision"), wire.str(each, "git"), wire.str(each, "path"), wire.yes(each, "off")}
	}
	return g, ""
}

// rows_now is what there is. Folders that are nodecode's own to commit in are
// committed first, so that a hand's edit has a place to go back to.
@(private)
rows_now :: proc(o: ^Organism) -> (rows: []Row, warning: string) {
	found := make([dynamic]Row)
	off := off_names(o)
	files, _ := read_layer(o)
	if len(files) > 0 || git.has_history(o.layer) {
		warning = git.commit(o.layer, "edited by hand")
		append(&found, Row{name = LAYER, revision = git.head(o.layer)})
	}
	for name in cell_names(o) {
		folder := fmt.tprintf("%s/%s", o.cells_folder, name)
		row := Row{name = fmt.aprintf("%s%s", CELL_ROW, name), off = slice.contains(off, name)}
		if entry, _, from_hub := mark_of(folder); from_hub {
			row.revision, row.git, row.path = entry.commit, entry.git, entry.path
		} else if made(o, name) {
			if said := git.commit(folder, "edited by hand"); said != "" {
				warning = said
			}
			row.revision = revision_of(o, name)
		}
		append(&found, row)
	}
	return found[:], warning
}

// seal writes a generation unless the last one was the same. A failure costs
// the way back and nothing else, so it is a warning. The caller holds the lock.
@(private)
seal :: proc(o: ^Organism, by: string, session := "") -> (warning: string) {
	rows: []Row
	if rows, warning = rows_now(o); len(rows) == 0 {
		return
	}
	numbers := generation_numbers(o)
	next := 1
	if len(numbers) > 0 {
		next = numbers[len(numbers) - 1] + 1
		if last, problem := read_generation(o, next - 1); problem == "" && slice.equal(last.rows, rows) {
			return
		}
	}
	b := strings.builder_make(context.temp_allocator)
	at, _ := time.time_to_rfc3339(time.now(), 0, false, context.temp_allocator)
	fmt.sbprintf(&b, `{{"number":%d`, next)
	wire.str_member(&b, "at", at)
	wire.str_member(&b, "by", by)
	if session != "" {
		wire.str_member(&b, "session", session)
	}
	wire.str_member(&b, "compiler", o.compiler_version)
	wire.member(&b, "rows")
	strings.write_byte(&b, '[')
	for row in rows {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", row.name)
		wire.str_member(&b, "revision", row.revision)
		if row.git != "" {
			wire.str_member(&b, "git", row.git)
			wire.str_member(&b, "path", row.path)
		}
		if row.off {
			wire.raw_member(&b, "off", "true")
		}
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}\n")
	folder := fmt.tprintf("%s/odin/generations", o.root)
	sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User})
	if problem := write_atomically(fmt.tprintf("%s/%d.json", folder, next), strings.to_string(b)); problem != "" {
		return problem
	}
	return
}

// generations_text lists them, the newest first.
generations_text :: proc(o: ^Organism) -> string {
	sync.guard(&o.lock)
	numbers := generation_numbers(o)
	if len(numbers) == 0 {
		return strings.clone("no generations yet: the first comes with the first definition kept, or cell")
	}
	MOST :: 30
	b := strings.builder_make()
	#reverse for number, i in numbers {
		if len(numbers) - i > MOST {
			fmt.sbprintf(&b, "and %d older\n", i + 1)
			break
		}
		g, problem := read_generation(o, number)
		if problem != "" {
			fmt.sbprintfln(&b, "%4d  %s", number, problem)
			continue
		}
		cells_on, cells_off := 0, 0
		for row in g.rows {
			if strings.has_prefix(row.name, CELL_ROW) {
				if row.off {
					cells_off += 1
				} else {
					cells_on += 1
				}
			}
		}
		fmt.sbprintf(&b, "%4d  %s  %s", number, g.at[:min(len(g.at), 16)], g.by)
		if cells_on + cells_off > 0 {
			fmt.sbprintf(&b, "; cells: %d on, %d off", cells_on, cells_off)
		}
		strings.write_byte(&b, '\n')
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// rollback makes the layer and the cells what they were in a generation, in new
// commits, and loads them. Cells made since are turned off and stay where they are.
rollback :: proc(o: ^Organism, number: int) -> (said, problem: string) {
	{
		sync.guard(&o.lock)
		said, problem = rolled_back(o, number)
		sync.atomic_add(&o.gone, 1)
	}
	tell(o)
	return
}

@(private)
rolled_back :: proc(o: ^Organism, number: int) -> (said, problem: string) {
	g: Generation
	if g, problem = read_generation(o, number); problem != "" {
		return
	}
	// So that what is now is in a generation too.
	if warning := seal(o, "before a rollback"); warning != "" {
		return "", fmt.aprintf("nothing was changed: %s", warning)
	}
	notes := make([dynamic]string, context.temp_allocator)
	// What needs the network goes first: it is the likeliest to fail.
	for row in g.rows {
		if row.git == "" {
			continue
		}
		name := row.name[len(CELL_ROW):]
		if had, _, found := mark_of(fmt.tprintf("%s/%s", o.cells_folder, name)); found && had.git == row.git && had.commit == row.revision && had.path == row.path {
			continue
		}
		if problem = install(o, hub.Entry{name = name, git = row.git, commit = row.revision, path = row.path}, false); problem != "" {
			return "", fmt.aprintf("nothing was changed here, though a cell of the hub before %s may have been: %s", name, problem)
		}
	}
	layer_there := false
	named := make([dynamic]string, context.temp_allocator)
	for row in g.rows {
		if row.name == LAYER {
			layer_there = true
			if problem = git.put_back(o.layer, row.revision, fmt.tprintf("back to generation %d", number)); problem != "" {
				return
			}
			continue
		}
		name := row.name[len(CELL_ROW):]
		append(&named, name)
		folder := fmt.tprintf("%s/%s", o.cells_folder, name)
		switch {
		case row.git != "":
		case !os.is_directory(folder):
			append(&notes, fmt.tprintf("the cell %s was deleted since, and nodecode has no copy", name))
			continue
		case row.revision == "" || !made(o, name):
			append(&notes, fmt.tprintf("the cell %s is a folder of yours, and stays as it is", name))
		case:
			if problem = git.put_back(folder, row.revision, fmt.tprintf("back to generation %d", number)); problem != "" {
				return
			}
		}
		if problem = set_off(o, name, row.off); problem != "" {
			return
		}
	}
	if !layer_there && git.has_history(o.layer) {
		// It was empty then.
		files, _ := read_layer(o)
		for file in files {
			os.remove(fmt.tprintf("%s/%s.odin", o.layer, file.name))
		}
		git.commit(o.layer, fmt.tprintf("back to generation %d", number))
	}
	for name in cell_names(o) {
		if slice.contains(named[:], name) {
			continue
		}
		if b := bundled_named(name); b != nil && b.starts_on && os.exists(fmt.tprintf("%s/%s/%s", o.cells_folder, name, BUNDLED_MARK)) {
			// It was on then too, before anything of it was here (waits).
			if problem = set_off(o, name, false); problem != "" {
				return
			}
			continue
		}
		if !slice.contains(off_names(o), name) {
			set_off(o, name, true)
			append(&notes, fmt.tprintf("the cell %s came later, and is off", name))
		}
	}

	// Taken down in the reverse of how they stand on each other.
	for {
		again := false
		for c in o.cells {
			needed := false
			for other in o.cells {
				needed |= other.state == .On && slice.contains(other.depends, c.name)
			}
			if c.state == .On && !needed {
				halt(o, c)
				again = true
			}
		}
		if !again {
			break
		}
	}
	clear(&o.cells)
	o.pristine = false
	if problem = reload(o); problem != "" {
		return "", fmt.aprintf("the files are those of generation %d, but the layer does not load: %s", number, problem)
	}
	if warning := start_all(o); warning != "" {
		append(&notes, warning)
	}
	if warning := seal(o, fmt.tprintf("back to %d", number)); warning != "" {
		append(&notes, warning)
	}
	return fmt.aprintf("back to generation %d%s", number, with_line(strings.join(notes[:], "\n", context.temp_allocator))), ""
}

// A start that dies before it settled is counted, and after two in a row the
// next loads nothing that was kept: what kills it may be in there.
@(private)
EARLY_DEATHS :: 2

// begin_launch counts this start. pristine says that it is to load nothing.
begin_launch :: proc(root: string) -> (pristine: bool) {
	path := fmt.tprintf("%s/odin/starting", root)
	data, _ := os.read_entire_file(path, context.temp_allocator)
	died, _ := strconv.parse_int(strings.trim_space(string(data)), 10)
	write_atomically(path, fmt.tprint(died + 1))
	return died >= EARLY_DEATHS
}

// settled says that the start went well, or that nothing kept had a part in its end.
settled :: proc(root: string) {
	os.remove(fmt.tprintf("%s/odin/starting", root))
}
