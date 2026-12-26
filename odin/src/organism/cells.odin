package organism

import "../home"
import "../port"
import "../sys"
import "../git"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// A cell is a folder, <home>/odin/cells/NAME, that adds to the organism while
// it is on: a cell.json that says what it is and lists its parts, and an Odin
// package with a procedure for each (parts.odin).
//
// Each cell is a library by itself, so one that does not build, or that crashes,
// takes nothing else with it. A folder without Odin files is one of skills.

Cell_State :: enum {
	Off,
	On,
	// It was to be on; problem says why it is not.
	Failed,
}

Cell :: struct {
	name, about, folder: string,
	depends:             []string,
	state:               Cell_State,
	problem:             string,
	// cell.json.
	manifest:            wire.Value,
	parts:               []Part,
	// It has no cell.json: its declarations say it all, and these are its procedures
	// that a command or a tool leads to.
	typed:               bool,
	acts:                []Act,
	// Those of them that no file has, and those whose body is still to be written.
	missing:             []Part,
	unwritten:           []string,
	examples:            []Example,
	// The data folder of a copy that is only there to try the examples.
	tried_in:            string,
	// What the host calls it by: a tool of actions is one name here.
	names:               []string,
	// Everything its library was built from.
	key:                 string,
	// The source generated from cell.json, for a cell that has one.
	declared:            string,
	module:              Module,
	seat:                ^Seat,
	runner:              ^Eval,
	// Holds all of the above that was read off the disk.
	memory:              virtual.Arena,

	// Guards the rest.
	socket_lock:         sync.Mutex,
	sockets:             [dynamic]^Socket,
	last_socket:         int,
	// It is being turned off.
	no_sockets:          bool,
}

@(private)
STOP_LIMIT :: 5 * time.Second
// A run that fails at once is told of as the cell is turned on.
@(private)
FIRST_LOOK :: 300 * time.Millisecond

// Which cells are off is one file beside them, so that turning one off changes
// nothing in a folder that has a history.
@(private)
off_file :: proc(o: ^Organism) -> string {
	return fmt.tprintf("%s/odin/cells.off", o.root)
}

@(private)
off_names :: proc(o: ^Organism) -> []string {
	data, _ := os.read_entire_file(off_file(o), context.temp_allocator)
	return strings.fields(string(data), context.temp_allocator)
}

@(private)
set_off :: proc(o: ^Organism, name: string, off: bool) -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	for other in off_names(o) {
		if other != name {
			fmt.sbprintln(&b, other)
		}
	}
	if off {
		fmt.sbprintln(&b, name)
	}
	return write_atomically(off_file(o), strings.to_string(b))
}

// What the compiler looks for in a cell besides: a value that is worked out and
// never used, and a name that hides another, are most often mistakes.
@(private, rodata)
CELL_CHECKS := []string{"-vet-unused-variables", "-vet-shadowing"}

// ready builds a cell's library, unless that was done before, and loads a copy:
// a library that comes round under its own name would keep its variables.
@(private)
ready :: proc(o: ^Organism, c: ^Cell) -> (problem: string) {
	if len(c.names) == 0 {
		// Nothing for the host to call. Others may still import it.
		return ""
	}
	library := fmt.tprintf("%s/layers/%s%s", o.cache, c.key, LIBRARY)
	copied := library_path(o)
	defer os.remove(copied)
	if !os.exists(library) {
		if o.service.building != nil {
			o.service.building(o.service.data, c.name)
		}
		work, err := os.make_directory_temp(o.cache, "build-*", context.temp_allocator)
		if err != nil {
			return fmt.aprintf("no folder to build in: %v", err)
		}
		work = sys.slashes(work)
		defer os.remove_all(work)
		if err = os.write_entire_file(fmt.tprintf("%s/nc_glue.odin", work), cell_glue(c)); err != nil {
			return fmt.aprintf("%s cannot be written: %v", work, err)
		}
		building := library_path(o)
		defer os.remove(building)
		if problem = build(o, work, building, forms(c), CELL_CHECKS); problem != "" {
			return
		}
		if problem = trial(building); problem != "" {
			return
		}
		if err = place(building, library); err != nil {
			return fmt.aprintf("%s cannot be written: %v", library, err)
		}
	}
	if err := os.copy_file(copied, library); err != nil {
		return fmt.aprintf("%s cannot be copied: %v", library, err)
	}
	c.module, problem = load(copied)
	return
}

@(private)
cell_named :: proc(o: ^Organism, name: string) -> ^Cell {
	for c in o.cells {
		if c.name == name {
			return c
		}
	}
	return nil
}

// put_cell has a cell stand for its name.
@(private)
put_cell :: proc(o: ^Organism, c: ^Cell) {
	for &other in o.cells {
		if other.name == c.name {
			other = c
			return
		}
	}
	append(&o.cells, c)
	slice.sort_by(o.cells[:], proc(a, b: ^Cell) -> bool {return a.name < b.name})
}

// offering is the cell that is on and has the name.
@(private)
offering :: proc(o: ^Organism, name: string) -> ^Cell {
	for c in o.cells {
		if c.state == .On && slice.contains(c.names, name) {
			return c
		}
	}
	return nil
}

// turn_on builds the cell as its files are now and puts it in the place of the
// one that ran, which goes on when the new one cannot. The caller holds the lock.
@(private)
turn_on :: proc(o: ^Organism, name: string, trying := false) -> (problem: string) {
	c := read_cell(o, name)
	old := cell_named(o, name)
	problem = c.problem
	for other in c.depends {
		if at := cell_named(o, other); problem == "" && (at == nil || at.state != .On) {
			problem = fmt.aprintf("it needs %s, which is %s", other, "not here" if at == nil else "not on")
		}
	}
	for each in c.names {
		if strings.has_prefix(each, COMMAND_PREFIX) || strings.has_prefix(each, TOOL_PREFIX) {
			if at := offering(o, each); problem == "" && at != nil && at.name != name {
				problem = fmt.aprintf("%s has a %s already", at.name, each)
			}
		}
	}
	if problem == "" {
		_, problem = resolved_settings(o, c)
	}
	if problem == "" && is_channel(c) {
		if o.service.no_channels {
			problem = strings.clone("an --ephemeral organism answers no chat")
		} else {
			_, problem = access_text(o, c)
		}
	}
	if problem == "" {
		problem = put_declared(o, c)
	}
	if problem == "" && len(c.unwritten) > 0 {
		problem = fmt.aprintf("still to be written, where unimplemented() stands: %s%s", strings.join(c.unwritten, ", ", context.temp_allocator), fmt.tprintf(". The types they take are in %s", declared_file(o, name)) if !c.typed else "")
	}
	if problem == "" {
		problem = ready(o, c)
	}
	if problem == "" && trying {
		problem = tried(o, c)
	}
	if problem != "" {
		if old == nil || old.state != .On {
			c.state, c.problem = .Failed, problem
			put_cell(o, c)
			return problem
		}
		return fmt.aprintf("%s\nThe one that ran goes on", problem)
	}
	if old != nil && old.state == .On {
		halt(o, old)
	}
	folder := data_of(o, name)
	if err := sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User}); err != nil {
		return fmt.aprintf("%s cannot be made: %v", folder, err)
	}
	c.seat = sit(o, folder, {data = o.service.data, request = o.service.request})
	c.state = .On
	if serves(c.names) {
		c.runner = new(Eval)
		c.runner.seat, c.runner.module, c.runner.cell = c.seat, c.module, c
		start(c.runner)
		if state := wait(c.runner, FIRST_LOOK); state != .Running && state != .Returned {
			problem = tail(c.runner)
			halt(o, c)
			c.state, c.problem = .Failed, problem
		}
	}
	put_cell(o, c)
	if problem != "" {
		return
	}
	// Those built on it are built again.
	above := make([dynamic]string, context.temp_allocator)
	for other in o.cells {
		if other.state == .On && slice.contains(other.depends, name) {
			append(&above, other.name)
		}
	}
	for other in above {
		if why := turn_on(o, other, trying); why != "" {
			problem = fmt.aprintf("%s is on, but %s, which is built on it, is not renewed: %s", name, other, why)
		}
	}
	return
}

@(private)
data_of :: proc(o: ^Organism, name: string) -> string {
	return fmt.aprintf("%s/odin/data/%s", o.root, name)
}

// halt stops a cell that is on.
@(private)
halt :: proc(o: ^Organism, c: ^Cell) {
	let_down(c)
	c.state = .Off
	if o.service.stopped != nil {
		o.service.stopped(o.service.data, c.name)
	}
}

// let_down stops a cell's code. Its library stays: a thread may still lead into it.
@(private)
let_down :: proc(c: ^Cell) {
	if serves(c.names) || slice.contains(c.names, ON_STOP) {
		if said, ok := called(c.seat, c.module, c, "stop", "", STOP_LIMIT); !ok {
			fmt.eprintfln("nodecode: the cell %s did not stop well: %s", c.name, said)
		}
	}
	end_sockets(c)
	if c.runner != nil && stop(c.runner) == .Returned {
		thread_join(c.runner)
	}
	// What its threads ask from here on is refused.
	for _ in 0 ..< 100 {
		if leave(c.seat) {
			break
		}
		time.sleep(10 * time.Millisecond)
	}
}

// start_cells turns on every cell that is to be on, those others need first.
// warning names the ones that are not.
start_cells :: proc(o: ^Organism, service: Service) -> (warning: string) {
	o.service = service
	sync.guard(&o.lock)
	if o.pristine {
		return ""
	}
	defer o.service.building = nil
	renewed := renew_bundled(o)
	if warning = start_all(o); renewed != "" {
		warning = fmt.aprintf("%s%s", renewed, with_line(warning))
	}
	if warning == "" {
		warning = seal(o, "found so at the start")
	}
	return
}

@(private)
start_all :: proc(o: ^Organism) -> (warning: string) {
	off := off_names(o)
	left := make([dynamic]string, context.temp_allocator)
	for name in cell_names(o) {
		if !slice.contains(off, name) {
			append(&left, name)
			continue
		}
		c := read_cell(o, name)
		c.state = .Off
		put_cell(o, c)
	}
	if o.service.no_channels {
		for i := len(left) - 1; i >= 0; i -= 1 {
			c := read_cell(o, left[i])
			if !is_channel(c) {
				drop_cell(c)
				continue
			}
			c.state = .Off
			put_cell(o, c)
			ordered_remove(&left, i)
		}
	}
	troubles := make([dynamic]string, context.temp_allocator)
	for len(left) > 0 {
		next := 0
		look: for name, i in left {
			c := read_cell(o, name)
			defer drop_cell(c)
			for other in c.depends {
				if slice.contains(left[:], other) && other != name {
					continue look
				}
			}
			next = i
			break
		}
		// In a circle of needs no first one is found, and the first says what it lacks.
		name := left[next]
		ordered_remove(&left, next)
		if problem := turn_on(o, name); problem != "" {
			append(&troubles, fmt.tprintf("the cell %s is not on: %s", name, problem))
		}
	}
	return strings.join(troubles[:], "\n")
}

// stop_cells is for the process's end.
stop_cells :: proc(o: ^Organism) {
	sync.guard(&o.lock)
	for c in o.cells {
		if c.state == .On {
			halt(o, c)
		}
	}
}

cell_on :: proc(o: ^Organism, name: string) -> (said, problem: string) {
	{
		sync.guard(&o.lock)
		if problem = bring(o, name); problem != "" {
			return
		}
		if !slice.contains(cell_names(o), name) {
			return "", fmt.aprintf("there is no cell %s in %s", name, o.cells_folder)
		}
		wrote: string
		mine := made(o, name)
		if mine {
			c := read_cell(o, name)
			defer drop_cell(c)
			if wrote, problem = write_missing(c); problem != "" {
				return
			}
		}
		if problem = turn_on(o, name, trying = true); problem == "" {
			problem = set_off(o, name, false)
		}
		if problem != "" {
			return "", fmt.aprintf("%s: %s%s%s", name, wrote, "\n" if wrote != "" else "", problem)
		}
		unsaid: string
		if mine {
			git.commit(cell_named(o, name).folder, "turned on")
			if parts := without_example(cell_named(o, name)); parts != "" && bundled_named(name) == nil {
				unsaid = fmt.tprintf("What it does was not checked for %s: no example%s says what they are to answer", parts, " in cell.json" if !cell_named(o, name).typed else "")
			}
		}
		said = fmt.aprintf("%s is on%s%s", name, with_line(unsaid), with_line(seal(o, fmt.tprintf("%s turned on", name))))
		sync.atomic_add(&o.gone, 1)
	}
	tell(o)
	return
}

cell_off :: proc(o: ^Organism, name: string) -> (said, problem: string) {
	{
		sync.guard(&o.lock)
		if waits(o, bundled_named(name)) {
			if problem = bring(o, name); problem != "" {
				return
			}
		}
		c := cell_named(o, name)
		if c == nil {
			return "", fmt.aprintf("there is no cell %s in %s", name, o.cells_folder)
		}
		for other in o.cells {
			if other.state == .On && slice.contains(other.depends, name) {
				return "", fmt.aprintf("%s needs %s; turn that off first", other.name, name)
			}
		}
		if problem = set_off(o, name, true); problem != "" {
			return
		}
		if c.state == .On {
			halt(o, c)
		}
		c.state, c.problem = .Off, ""
		said = fmt.aprintf("%s is off%s", name, with_line(seal(o, fmt.tprintf("%s turned off", name))))
		sync.atomic_add(&o.gone, 1)
	}
	tell(o)
	return
}

// cell_remove takes the folder of a cell from the hub out, which the hub has.
// One made here is a person's to delete.
cell_remove :: proc(o: ^Organism, name: string) -> (said, problem: string) {
	if _, _, from_hub := mark_of(fmt.tprintf("%s/%s", o.cells_folder, name)); !from_hub {
		return "", fmt.aprintf("%s did not come from the hub; turn it off, or delete its folder yourself: %s/%s", name, o.cells_folder, name)
	}
	if said, problem = cell_off(o, name); problem != "" {
		return
	}
	{
		sync.guard(&o.lock)
		folder := fmt.tprintf("%s/%s", o.cells_folder, name)
		if problem = unchanged(folder, name); problem != "" {
			return "", problem
		}
		files, _ := read_layer(o)
		for file in files {
			if strings.contains(file.text, fmt.tprintf(`"cells:%s"`, name)) {
				return "", fmt.aprintf("%s is off and stays: the kept %s is built on it", name, file.name)
			}
		}
		if err := os.remove_all(folder); err != nil {
			return "", fmt.aprintf("%s cannot be removed: %v", folder, err)
		}
		for c, i in o.cells {
			if c.name == name {
				ordered_remove(&o.cells, i)
				break
			}
		}
		set_off(o, name, false)
		said = fmt.aprintf("%s is removed; what it stored stays in %s%s", name, data_of(o, name), with_line(seal(o, fmt.tprintf("%s removed", name))))
	}
	tell(o)
	return
}

@(private)
tell :: proc(o: ^Organism) {
	if o.service.changed != nil {
		o.service.changed(o.service.data)
	}
}

@(private)
with_line :: proc(text: string) -> string {
	return fmt.tprintf("\n%s", text) if text != "" else ""
}

// made says whether the cell's folder is nodecode's to commit in: neither the
// hub's, nor a link, nor a repository that goes somewhere.
@(private)
made :: proc(o: ^Organism, name: string) -> bool {
	folder := fmt.tprintf("%s/%s", o.cells_folder, name)
	_, _, from_hub := mark_of(folder)
	info, err := os.lstat(folder, context.temp_allocator)
	is_link := err == nil && info.type == .Symlink
	return !from_hub && !is_link && !git.is_shared(folder)
}

// cell_make begins one, off until its author turns it on.
cell_make :: proc(o: ^Organism, name, about: string) -> (said, problem: string) {
	sync.guard(&o.lock)
	folder := fmt.aprintf("%s/%s", o.cells_folder, name)
	switch {
	case !is_cell_name(name):
		return "", fmt.aprintf("%q cannot name a cell: a letter, then letters, digits, - and _, all small", name)
	case strings.trim_space(about) == "":
		return "", "a cell needs a sentence that says what it does"
	case os.exists(folder):
		return "", fmt.aprintf("%s is there already", folder)
	}
	if err := os.make_directory(folder); err != nil {
		return "", fmt.aprintf("%s cannot be made: %v", folder, err)
	}
	word := strings.trim_suffix(main_file(name), ".odin")
	source := fmt.tprintf("// %s\npackage %s\n\nimport \"nodecode:cell\"\nimport \"nodecode:nc\"\n\n// Says where it keeps its files.\n@(command = \"%s\")\nkeeps_at :: proc() -> cell.Answer {{\n\treturn nc.data()\n}}\n", plain_line(strings.trim_space(about)), word, word)
	problem = write_atomically(fmt.tprintf("%s/%s.odin", folder, word), source)
	if problem == "" {
		problem = set_off(o, name, true)
	}
	if problem == "" {
		// One of this name that is gone may have been agreed on.
		problem = keep_agreement(o, name, "")
	}
	if problem != "" {
		return
	}
	warning := git.commit(folder, "made")
	c := read_cell(o, name)
	c.state = .Off
	put_cell(o, c)
	return fmt.aprintf("%s has %s.odin. Write what the cell is to do there as procedures, and nc.cell_on(\"%s\") turns it on. nc.help(\"cells\") says how.%s", folder, word, name, with_line(warning)), ""
}

// cell_port begins one from the folder of a cell of the Lisp build: what it
// declares is written, and PORT.md has what is left to translate.
cell_port :: proc(o: ^Organism, folder, name: string) -> (said, problem: string) {
	called := name if name != "" else port.cell_name(folder)
	if !is_cell_name(called) {
		return "", fmt.aprintf("%q cannot name a cell: a letter, then letters, digits, - and _, all small", called)
	}
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	made: port.Result
	{
		context.allocator = virtual.arena_allocator(&arena)
		if made, problem = port.port(folder, called); problem != "" {
			context.allocator = runtime.heap_allocator()
			return "", strings.clone(problem)
		}
	}
	sync.guard(&o.lock)
	target := fmt.tprintf("%s/%s", o.cells_folder, called)
	if os.exists(target) {
		return "", fmt.aprintf("%s is there already", target)
	}
	if err := os.make_directory(target); err != nil {
		return "", fmt.aprintf("%s cannot be made: %v", target, err)
	}
	for file in made.files {
		if problem = write_atomically(fmt.tprintf("%s/%s", target, file[0]), file[1]); problem != "" {
			return
		}
	}
	if problem = set_off(o, called, true); problem != "" {
		return
	}
	warning := git.commit(target, fmt.tprintf("ported from %s", folder[strings.last_index_byte(strings.trim_right(folder, "/"), '/') + 1:]))
	c := read_cell(o, called)
	c.state = .Off
	put_cell(o, c)
	if c.declared != "" {
		problem = put_declared(o, c)
	}
	return fmt.aprintf("%s has the cell's declarations: %d settings, %d tools, %d commands, and %d constants.\n%d definitions, %d lines of Lisp, are left to translate: %s/PORT.md has them in order, and what is different here.%s", target, made.settings, made.tools, made.commands, made.constants, made.left, made.lines, target, with_line(warning)), problem
}

@(private)
is_cell_name :: proc(name: string) -> bool {
	for c, i in name {
		switch c {
		case 'a' ..= 'z':
		case '0' ..= '9', '-', '_':
			if i == 0 {
				return false
			}
		case:
			return false
		}
	}
	return len(name) > 0 && len(name) <= 64
}

Tool :: struct {
	name, about, schema: string,
}

// tools is what the cells give the model beside eval.
tools :: proc(o: ^Organism) -> []Tool {
	sync.guard(&o.lock)
	found := make([dynamic]Tool)
	for c in o.cells {
		for name in c.names {
			if c.state != .On || !strings.has_prefix(name, TOOL_PREFIX) {
				continue
			}
			tool := wire.at(c.manifest, "tools", name[len(TOOL_PREFIX):])
			b := strings.builder_make()
			wire.encode(&b, tool_schema(tool, context.temp_allocator))
			append(&found, Tool{strings.clone(name[len(TOOL_PREFIX):]), strings.clone(wire.str(tool, "description")), strings.to_string(b)})
		}
	}
	return found[:]
}

// use runs a cell's tool. known is false when none has the name.
use :: proc(seat: ^Seat, tool, arguments: string) -> (text: string, known: bool) {
	name := fmt.tprintf("%s%s", TOOL_PREFIX, tool)
	c: ^Cell
	{
		sync.guard(&seat.organism.lock)
		if c = offering(seat.organism, name); c == nil {
			return
		}
	}
	given, why := fitted(c, tool, arguments)
	if why != "" {
		return fmt.aprintf("ERROR, not run: %s", why), true
	}
	if act := act_of_tool(c, tool, given); act != nil {
		name = fmt.tprintf("%s%s", ACT_PREFIX, act.name)
		given = whole_call(act, wire.object(wire.parse(given) or_else nil))
	}
	ok: bool
	if text, ok = called(seat, c.module, c, name, given, TOOL_LIMIT); !ok {
		return fmt.aprintf("ERROR: %s", text), true
	}
	said := read_outcome(text)
	if said.wrong {
		return fmt.aprintf("ERROR: %s", hidden(said.text)), true
	}
	return clipped(hidden(said.text)), true
}

@(private)
act_of_tool :: proc(c: ^Cell, tool, arguments: string) -> ^Act {
	given, _ := wire.parse(arguments, false, context.temp_allocator)
	for &a in c.acts {
		if a.tool == tool && (a.action == "" || a.action == wire.str(given, "action")) {
			return &a
		}
	}
	return nil
}

// Outcome is what a cell's command came to.
Outcome :: struct {
	// What its person reads.
	text:    string,
	wrong:   bool,
	// A turn it wants begun, and what the model is told ahead of that.
	prompt:  string,
	facts:   string,
	// The session it leads to.
	session: string,
}

// read_outcome reads the mark that `cell.tell` puts ahead of an answer.
@(private)
read_outcome :: proc(said: string) -> (o: Outcome) {
	if said == "" {
		return
	}
	switch said[0] {
	case '-':
		return {text = said[1:], wrong = true}
	case '>', '@':
		v, _ := wire.parse(said[1:])
		if said[0] == '@' {
			return {text = wire.str(v, "text"), session = wire.str(v, "session")}
		}
		return {prompt = wire.str(v, "text"), facts = wire.str(v, "facts")}
	}
	return {text = said[1:]}
}

// command runs a slash command that the layer or a cell has.
command :: proc(seat: ^Seat, name, line: string) -> Outcome {
	o := seat.organism
	whole := fmt.tprintf("%s%s", COMMAND_PREFIX, name)
	c: ^Cell
	waiting: bool
	{
		sync.guard(&o.lock)
		if !has(o, whole) {
			c = offering(o, whole)
		}
		waiting = c == nil && !has(o, whole) && waits(o, bundled_named(name))
	}
	if waiting {
		if _, problem := cell_on(o, name); problem != "" {
			return {text = problem, wrong = true}
		}
		return command(seat, name, line)
	}
	if c == nil {
		text, _ := call(seat, whole, line)
		return {text = text}
	}
	part, argument := whole, line
	if c.typed {
		act: ^Act
		problem: string
		if act, argument, problem = spoken_to(c, name, line); problem != "" {
			return {text = problem, wrong = true}
		}
		part = fmt.tprintf("%s%s", ACT_PREFIX, act.name)
	}
	said, ok := called(seat, c.module, c, part, argument, CALL_LIMIT)
	return read_outcome(said) if ok else {text = said, wrong = true}
}

@(private)
Hook :: struct {
	module: Module,
	cell:   ^Cell,
	name:   string,
}

// The layer's by its name there, then the cells' by theirs.
@(private)
hooks :: proc(o: ^Organism, name, event: string) -> []Hook {
	sync.guard(&o.lock)
	found := make([dynamic]Hook, context.temp_allocator)
	if has(o, name) {
		append(&found, Hook{o.active, nil, name})
	}
	for c in o.cells {
		if c.state == .On && slice.contains(c.names, event) {
			append(&found, Hook{c.module, c, event})
		}
	}
	return found[:]
}

@(private)
owner :: proc(h: Hook) -> string {
	return fmt.tprintf("%s %s", fmt.tprintf("the cell %s's", h.cell.name) if h.cell != nil else "the kept", h.name)
}

// guarded_by names what decides which calls may run; "" when nothing does.
guarded_by :: proc(o: ^Organism) -> string {
	found := hooks(o, HOOK_TOOL, ON_CALL)
	return owner(found[0]) if len(found) > 0 else ""
}

// refused asks every hook_tool about a call, and answers why it must not run.
// One that fails refuses too: a guard that is broken guards nothing.
refused :: proc(seat: ^Seat, tool, arguments: string) -> (why: string) {
	found := hooks(seat.organism, HOOK_TOOL, ON_CALL)
	if len(found) == 0 {
		return ""
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "tool", tool)
	wire.str_member(&b, "arguments", arguments)
	strings.write_byte(&b, '}')
	for h in found {
		said, ok := called(seat, h.module, h.cell, h.name, strings.to_string(b), TOOL_LIMIT)
		if !ok {
			return fmt.aprintf("not run: %s failed, so nothing passes it. The operator can take it out with %s. %s", owner(h), fmt.tprintf("/cells %s off", h.cell.name) if h.cell != nil else "/forget hook_tool", said)
		}
		if strings.trim_space(said) != "" {
			return fmt.aprintf("not run: %s", said)
		}
	}
	return ""
}

// hooked passes the system prompt through every hook_prompt. One that fails, or
// answers nothing, is passed over: the model must not be left without a prompt.
hooked :: proc(seat: ^Seat, prompt: string) -> (text: string, warnings: []string) {
	text = prompt
	troubles := make([dynamic]string)
	for h in hooks(seat.organism, HOOK_PROMPT, ON_PROMPT) {
		said, ok := called(seat, h.module, h.cell, h.name, text, CALL_LIMIT)
		if ok && strings.trim_space(said) != "" {
			text = said
			continue
		}
		append(&troubles, fmt.aprintf("%s is passed over: %s", owner(h), said if !ok else "it returned nothing"))
	}
	return text, troubles[:]
}

// news asks every hook_news what the model is to be told: "start" as a turn
// begins, "round" with the results of its calls.
news :: proc(seat: ^Seat, at: string) -> (text: string, warnings: []string) {
	if at == "start" {
		forget_written(seat)
	}
	b := strings.builder_make()
	troubles := make([dynamic]string)
	for h in hooks(seat.organism, HOOK_NEWS, ON_NEWS) {
		said, ok := called(seat, h.module, h.cell, h.name, at, CALL_LIMIT)
		if !ok && seat.stopped != nil && sync.atomic_load(seat.stopped) {
			// It went with the turn, by the person's own word.
			break
		}
		if !ok {
			append(&troubles, fmt.aprintf("%s is passed over: %s", owner(h), said))
			continue
		}
		if said = hidden(strings.trim_space(said)); said != "" {
			fmt.sbprintf(&b, "%s<harness kind=\"%s\">\n%s\n</harness>", "\n" if strings.builder_len(b) > 0 else "", h.cell.name if h.cell != nil else "news", said)
		}
	}
	return strings.to_string(b), troubles[:]
}

// hears says whether anything wants to know of a turn's end.
hears :: proc(o: ^Organism) -> bool {
	return len(hooks(o, HOOK_TURN, ON_TURN)) > 0
}

// turn_ended tells every hook_turn of a turn, as JSON.
turn_ended :: proc(seat: ^Seat, turn: string) -> (warnings: []string) {
	troubles := make([dynamic]string)
	for h in hooks(seat.organism, HOOK_TURN, ON_TURN) {
		if said, ok := called(seat, h.module, h.cell, h.name, turn, CALL_LIMIT); !ok {
			append(&troubles, fmt.aprintf("%s failed: %s", owner(h), said))
		}
	}
	return troubles[:]
}

Command :: struct {
	name, about: string,
	// What may stand behind it, and the first words among that, each with what it does.
	hint:        string,
	words:       [][2]string,
}

// commands is what the layer and the cells add to a person's, without its slash.
commands :: proc(o: ^Organism) -> []Command {
	sync.guard(&o.lock)
	found := make([dynamic]Command)
	for name in o.names {
		if strings.has_prefix(name, COMMAND_PREFIX) {
			append(&found, Command{name = strings.clone(name[len(COMMAND_PREFIX):]), about = "a command the agent keeps"})
		}
	}
	for &b in BUNDLED {
		if waits(o, &b) && !has(o, fmt.tprintf("%s%s", COMMAND_PREFIX, b.name)) {
			about, _ := offered(o, b)
			append(&found, Command{name = b.name, about = about})
		}
	}
	for c in o.cells {
		for name in c.names {
			if c.state != .On || !strings.has_prefix(name, COMMAND_PREFIX) || has(o, name) {
				continue
			}
			word := name[len(COMMAND_PREFIX):]
			made := Command{name = strings.clone(word), about = strings.clone(wire.str(c.manifest, "commands", word))}
			made.hint, made.words = words_of(c, word)
			append(&found, made)
		}
	}
	return found[:]
}

// settings_file is the config as it is now. For a cell that is running, one that
// is there and does not read is as it last did: whoever saves it may be halfway,
// and what the cell carries would end with it.
@(private)
settings_file :: proc(o: ^Organism, running := false) -> (config: wire.Value, problem: string) {
	file := fmt.tprintf("%s/config.jsonc", o.root)
	data, err := os.read_entire_file(file, context.temp_allocator)
	if err == nil {
		if value, ok := wire.parse(string(data), true); ok && wire.is_object(value) {
			sync.guard(&o.settings_lock)
			if o.settings != string(data) {
				delete(o.settings, runtime.heap_allocator())
				o.settings = strings.clone(string(data), runtime.heap_allocator())
			}
			return value, ""
		}
	}
	if running && os.exists(file) {
		sync.guard(&o.settings_lock)
		if o.settings != "" {
			config, _ = wire.parse(o.settings, true)
			return
		}
	}
	return home.read_settings({root = o.root}, "config.jsonc", true)
}

// Cell_Row is a cell as it is listed.
Cell_Row :: struct {
	name, about, state, origin, problem: string,
	changed:                             bool,
}

cells :: proc(o: ^Organism) -> (found: []Cell_Row, problem: string) {
	sync.guard(&o.lock)
	rows := make([dynamic]Cell_Row)
	names: []string
	if names, problem = cells_there(o); problem != "" {
		return
	}
	for name in names {
		append(&rows, row_of(o, name))
	}
	for &b in BUNDLED {
		if about, found := offered(o, b); found {
			append(&rows, Cell_Row{name = b.name, about = about, state = "on" if waits(o, &b) else "off", origin = "comes with nodecode"})
		}
	}
	slice.sort_by(rows[:], proc(a, b: Cell_Row) -> bool {return a.name < b.name})
	return rows[:], ""
}

@(private)
row_of :: proc(o: ^Organism, name: string) -> (row: Cell_Row) {
	now := read_cell(o, name)
	defer drop_cell(now)
	c := cell_named(o, name)
	row = {name = strings.clone(now.name), about = strings.clone(now.about), state = "off", problem = strings.clone(now.problem), origin = "made here"}
	if entry, _, from_hub := mark_of(now.folder); from_hub {
		row.origin = fmt.aprintf("from %s at %s", entry.git, entry.commit[:min(len(entry.commit), 7)])
	} else if !made(o, name) {
		row.origin = "a folder of yours"
	} else if os.exists(fmt.tprintf("%s/%s", now.folder, BUNDLED_MARK)) {
		row.origin = "comes with nodecode"
	}
	switch {
	case c == nil:
		row.state = "not loaded"
	case c.state == .Failed:
		row.state, row.problem = "failed", c.problem
	case c.state == .On:
		row.state = "on"
		row.changed = now.key != c.key
		if c.runner != nil {
			if state := State(sync.atomic_load(&c.runner.state)); state != .Running && state != .Returned {
				row.state, row.problem = "crashed", tail(c.runner)
			}
		}
	}
	return
}

// tail is an evaluation's last words, left for others to read too.
@(private)
tail :: proc(e: ^Eval) -> string {
	sync.guard(&e.lock)
	said := strings.to_string(e.output)
	said = strings.trim_space(said[boundary(said, max(len(said) - 2000, 0)):])
	#partial switch State(sync.atomic_load(&e.state)) {
	case .Failed:
		return fmt.aprintf("%s%s%s", said, "\n" if said != "" else "", e.failure)
	case .Faulted:
		return fmt.aprintf("%s%sit crashed: %s", said, "\n" if said != "" else "", describe(e))
	}
	return strings.clone(said)
}

// cells_text is the list a person or the model reads.
cells_text :: proc(o: ^Organism) -> string {
	rows, problem := cells(o)
	if problem != "" {
		return problem
	}
	if len(rows) == 0 {
		return fmt.aprintf("no cells yet. They are folders in %s", o.cells_folder)
	}
	b := strings.builder_make()
	if o.pristine {
		strings.write_string(&b, "nothing kept was loaded, because the last starts died early\n")
	}
	for r in rows {
		fmt.sbprintf(&b, "%-16s %-10s %s; %s%s", r.name, r.state, r.about, r.origin, "; changed since it was turned on" if r.changed else "")
		if r.problem != "" {
			first, _, _ := strings.partition(r.problem, "\n")
			fmt.sbprintf(&b, "\n%-16s %s", "", first)
		}
		strings.write_byte(&b, '\n')
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// cell_text is all there is to say of one.
cell_text :: proc(o: ^Organism, name: string) -> string {
	sync.guard(&o.lock)
	if !slice.contains(cell_names(o), name) {
		if b := bundled_named(name); b != nil {
			if about, found := offered(o, b^); found {
				if waits(o, b) {
					return fmt.aprintf("%s: %s\non, comes with nodecode. It is built when /%s is first given; /cells %s off turns it off", name, about, name, name)
				}
				return fmt.aprintf("%s: %s\noff, comes with nodecode. /cells %s on turns it on", name, about, name)
			}
		}
		return fmt.aprintf("there is no cell %s in %s", name, o.cells_folder)
	}
	b := strings.builder_make()
	c := read_cell(o, name)
	defer drop_cell(c)
	row := row_of(o, name)
	fmt.sbprintf(&b, "%s: %s\n%s, %s, in %s", name, row.about, row.state, row.origin, c.folder)
	if row.changed {
		strings.write_string(&b, "\nits files changed since it was turned on; turned on again, it is built anew")
	}
	if row.problem != "" {
		fmt.sbprintf(&b, "\n%s", row.problem)
	}
	if live := cell_named(o, name); live != nil && live.runner != nil && row.problem == "" {
		if said := tail(live.runner); said != "" {
			fmt.sbprintf(&b, "\nits run says:\n%s", said)
		}
	}
	if len(c.names) > 0 {
		fmt.sbprintf(&b, "\nhas %s", strings.join(c.names, ", ", context.temp_allocator))
	}
	if len(c.depends) > 0 {
		fmt.sbprintf(&b, "\nneeds %s", strings.join(c.depends, ", ", context.temp_allocator))
	}
	for each in c.names {
		if lines := usage(c, each[len(COMMAND_PREFIX):]) if strings.has_prefix(each, COMMAND_PREFIX) else ""; lines != "" {
			fmt.sbprintf(&b, "\n%s", lines)
		}
	}
	if c.declared != "" {
		fmt.sbprintf(&b, "\nits generated types are in %s", declared_file(o, name))
	}
	settings := wire.at(c.manifest, "settings")
	for key in sorted_keys(settings) {
		said, problem := setting(o, c, key)
		if type_of(wire.at(settings, key)) == "secret" {
			said = "(set)" if said != "" else "(not set)"
		}
		fmt.sbprintf(&b, "\ncells.%s.%s = %s", name, key, said if problem == "" else problem)
		if doc := wire.str(settings, key, "doc"); doc != "" {
			fmt.sbprintf(&b, "   %s", doc)
		}
	}
	return strings.to_string(b)
}

@(private)
sorted_keys :: proc(value: wire.Value) -> []string {
	keys := make([dynamic]string, context.temp_allocator)
	for key in wire.object(value) {
		append(&keys, key)
	}
	slice.sort(keys[:])
	return keys[:]
}
