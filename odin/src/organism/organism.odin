// organism evaluates Odin inside the running process and keeps what it defines.
//
// The Lisp build evaluates forms in its own image. Odin has no eval, so an
// evaluation here is compiled, together with everything kept so far, into a
// shared library, loaded into this process and called. Definitions are kept
// once the code sent with them has run without failing.
package organism

import "../../sdk/nc"
import "../http"
import "../knowledge"
import "../programs"
import "../sys"
import "../git"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:dynlib"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// The packages evaluated code and cells import from "nodecode:". Those of src are
// the program's own as well.
@(private)
SDK := [?]Inside {
	{"nc", #load_directory("../../sdk/nc")},
	{"cell", #load_directory("../../sdk/cell")},
	{"chat", #load_directory("../../sdk/chat")},
	{"files", #load_directory("../files")},
	{"git", #load_directory("../git")},
	{"programs", #load_directory("../programs")},
	{"sys", #load_directory("../sys")},
	{"wire", #load_directory("../wire")},
}

DEFAULT_YIELD_MS :: 30_000
MAX_YIELD_MS :: 600_000
// How long code runs at least before its call answers, if it was asked to wait so long.
@(private)
LEAST_RUN :: time.Second
@(private)
STOPPED_EARLY :: "it was stopped before it ran"

// What the model reads of one result; docs/eval.mdx's cap.
RESULT_LIMIT :: 32_000

// A command or hook_prompt answers within this or is given up on.
CALL_LIMIT :: 30 * time.Second
// A tool, and a hook_tool that may ask the person, have as long as an evaluation.
TOOL_LIMIT :: 10 * time.Minute

Module :: struct {
	entry: proc "c" (api: ^nc.Host_Api),
	call:  proc "c" (api: ^nc.Host_Api, name, arg: string),
}

Organism :: struct {
	layer, images, cache, sdk:  string,
	// What is generated from each cell's cell.json: a package a cell.
	declared:                   string,
	compiler, compiler_version: string,
	root, cells_folder, memory: string,
	// Where long outputs are kept; empty when nothing is to be.
	outputs:                    string,
	// The config as it last read, for the cells that run.
	settings_lock:              sync.Mutex,
	settings:                   string,
	// The record of what is used.
	ledger:                     string,
	service:                    Service,
	// Moves when an index a conversation was given may name what is gone. Read atomically.
	gone:                       int,

	// Guards everything below, and the files of the layer, the cells and the memory.
	lock:                       sync.Mutex,
	cells:                      [dynamic]^Cell,
	// Neither the layer nor a cell was loaded: two starts before this one died early.
	pristine:                   bool,
	active:                     Module,
	names:                      []string,
	// Moves with every change to the layer, so a module built before one is known to be old.
	generation:                 int,
}

// Service is what the process around the organism does for the cells. Its
// procedures may be called with the organism's lock held.
Service :: struct {
	data:    rawptr,
	request: Request,
	// A cell stopped: what it had put up comes down.
	stopped: proc(data: rawptr, cell: string),
	// Commands came or went.
	changed: proc(data: rawptr),
	// A cell is compiled, which takes seconds. nil once nobody waits for the start.
	building: proc(data: rawptr, cell: string),
	// This organism is not the home's own, and must not answer for it in a chat.
	no_channels: bool,
}

// Request carries out the verbs that are not the organism's own. It is called on
// the code's thread with no lock held, and returns soon after cancel is set.
Request :: proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string)

// Seat is a session's place in the organism. Sessions share the layer and
// nothing else. A thread may hold the organism's lock when it takes a seat's,
// never the other way round.
Seat :: struct {
	organism: ^Organism,
	// Whose seat it is, for the record of what it changes. Empty for nobody's.
	session:  string,
	// Set by whoever runs the session: whether its turn was asked to stop.
	stopped:  ^bool,
	memory:   Memory,

	// Guards the rest.
	lock:     sync.Mutex,
	// It is a fork's: what it defines is its own and never reaches the layer.
	forked:   bool,
	// Its operator asked for a cell, and is to agree to what that does: see want_cell.
	agreeing: bool,
	own:      []Definition,
	// Requests under way, which use what memory points to.
	requests: int,
	// Relative paths and commands start here.
	folder:   string,
	state:    map[string]string,
	evals:    [dynamic]^Eval,
	// The last of those that were let go, as they ended.
	past:     [dynamic]Exec,
	next_id:  int,
	// How long the last evaluation waited for the compiler, likewise.
	readying: time.Duration,
	// Images the running evaluations showed, for the turn to take.
	looked:   [dynamic]Image,
	// What they did, likewise, and how much of it is only counted.
	steps:    [dynamic]Step,
	unlisted: int,
	// The files its code saw, by their key, and how often it looked at any.
	seen:     map[string]Seen,
	looks:    int,
	// Those that the turn wrote.
	written:  [dynamic]Written,
	// Of what is only counted, the files that were written: which, and what they
	// held before and after.
	wrote:    [dynamic][3]string,
}

// Memory is the session behind the evaluated code. Its procedures are called
// from the threads of that code. Without one, state lasts for the process and
// nothing can be recalled.
Memory :: struct {
	data:      rawptr,
	set_state: proc(data: rawptr, key, value: string) -> (problem: string),
	recall:    proc(data: rawptr, kind: nc.Recall, text: string, seq, limit: int) -> (found, problem: string),
	// What the session's window holds, and what leaves it at the next request.
	window:    proc(data: rawptr) -> string,
	drop:      proc(data: rawptr, first, last: int, keep: []int, note: string) -> (told, problem: string),
	request:   Request,
}

Input :: struct {
	define, run: string,
	strings:     wire.Value,
	yield_ms:    int,
}

@(private)
Eval :: struct {
	id:            int,
	seat:          ^Seat,
	// What the model wrote, for the person.
	code:          string,
	module:        Module,
	// Empty runs the module's body; else the command or hook to call with arg.
	name, arg:     string,
	texts:         map[string]string,
	changed:       []Definition,
	generation:    int,
	// Whose code it is; nil is the layer's or the evaluation's own.
	cell:          ^Cell,

	state:         sync.Futex,
	cancel:        bool,
	// It waits on a person or on forks, which is no reason to go on behind the
	// conversation. Read atomically.
	waiting:       bool,
	fault:         Fault,
	fault_address: uintptr,
	thread:        Thread,
	api:           nc.Host_Api,

	// Guards the rest, which the evaluation writes and others read.
	lock:          sync.Mutex,
	output:        strings.Builder,
	seen:          int,
	// More was printed since the last look than is kept.
	overran:       bool,
	// What the commands that run now have printed. The code gets it once they
	// end; until then only the person sees it.
	under_way:     strings.Builder,
	commands:      int,
	result:        string,
	failure:       string,
	note:          string,
	owned:         [dynamic]string,
	// Requests under way.
	waits_on:      [dynamic]^http.Cancel,
	background:    bool,
	reported:      bool,
}

// create readies an organism whose layer lives under the home's root.
// Problems with the layer do not stop it: it then runs without one, and says so.
// A pristine one does not load it. An ephemeral one keeps no output.
create :: proc(root: string, pristine := false, ephemeral := false) -> (o: ^Organism, warning, problem: string) {
	o = new(Organism)
	o.root, o.pristine = strings.clone(root), pristine
	o.layer = fmt.aprintf("%s/odin/layer", root)
	o.cells_folder = fmt.aprintf("%s/odin/cells", root)
	o.declared = fmt.aprintf("%s/odin/declared", root)
	o.memory = fmt.aprintf("%s/odin/memory", root)
	o.ledger = fmt.aprintf("%s/odin/usage.jsonl", root)
	o.images = fmt.aprintf("%s/odin/images", root)
	if !ephemeral {
		o.outputs = fmt.aprintf("%s/odin/outputs", root)
		sweep_outputs(o.outputs)
	}
	cache_home := os.get_env("XDG_CACHE_HOME", context.temp_allocator)
	if cache_home == "" {
		cache_home = fmt.tprintf("%s/.cache", sys.own_home())
	}
	o.cache = fmt.aprintf("%s/nodecode/odin", cache_home)
	for directory in ([]string{o.layer, o.cells_folder, o.declared, o.memory, o.images, o.cache, fmt.tprintf("%s/layers", o.cache)}) {
		// Private: these folders hold code this process will load, and what a person showed it.
		if err := sys.make_folders(directory, {.Read_User, .Write_User, .Execute_User}); err != nil {
			return nil, "", fmt.aprintf("%s cannot be made: %v", directory, err)
		}
	}
	when ODIN_OS == .Windows {
		clear_modules(o.cache)
	}
	o.compiler = os.get_env("NODECODE_ODIN", context.allocator)
	if o.compiler == "" {
		// A release brings its own.
		self, _ := sys.own_program()
		folder, _ := os.split_path(self)
		o.compiler = fmt.aprintf("%s/odin/odin%s", folder, sys.PROGRAM_SUFFIX)
		if !os.exists(o.compiler) {
			o.compiler = "odin"
		}
	}
	version := programs.run({argv = {o.compiler, "version"}, timeout = 10 * time.Second})
	if version.ending != .Exited || version.exit_code != 0 {
		return nil, "", fmt.aprintf("nodecode evaluates Odin and needs its compiler: %q does not run. Install Odin (https://odin-lang.org/docs/install/) or set NODECODE_ODIN to it", o.compiler)
	}
	o.compiler_version = strings.trim_space(version.output)

	digest: [32]byte
	whole := strings.builder_make(context.temp_allocator)
	for each in SDK {
		for file in sources_among(each.files) {
			fmt.sbprintf(&whole, "%s/%s\x00%s", each.folder, file.name, string(file.data))
		}
	}
	hash.hash_string_to_buffer(.SHA256, strings.to_string(whole), digest[:])
	o.sdk = fmt.aprintf("%s/sdk-%s", o.cache, string(hex.encode(digest[:8], context.temp_allocator)))
	for each in SDK {
		folder := fmt.tprintf("%s/%s", o.sdk, each.folder)
		for source in sources_among(each.files) {
			file := fmt.tprintf("%s/%s", folder, source.name)
			if os.exists(file) {
				continue
			}
			sys.make_folders(folder)
			// Another process may just have put the same one there, and read it (place).
			if problem = write_atomically(file, string(source.data)); problem != "" && !os.exists(file) {
				return nil, "", problem
			}
			problem = ""
		}
	}
	guard_install()
	if pristine {
		return
	}
	if warning = reload(o); warning != "" {
		warning = fmt.aprintf("the kept definitions in %s are not loaded: %s", o.layer, warning)
	}
	return o, warning, ""
}

// sit gives a session its seat. stopped may be nil, when nothing stops its turns.
sit :: proc(o: ^Organism, folder: string, memory: Memory = {}, stopped: ^bool = nil, session := "") -> ^Seat {
	seat := new(Seat)
	seat.organism, seat.memory, seat.stopped = o, memory, stopped
	seat.folder, seat.session = strings.clone(folder), strings.clone(session)
	seat.next_id = 1
	return seat
}

// restore replaces the state evaluated code reads, as the session is read anew
// after a move in its tree. That may have changed files too, so none counts as
// seen. It copies what it is given.
restore :: proc(seat: ^Seat, state: map[string]string) {
	sync.guard(&seat.lock)
	forget_all_seen(seat)
	for key, value in seat.state {
		delete(key)
		delete(value)
	}
	clear(&seat.state)
	for key, value in state {
		seat.state[strings.clone(key)] = strings.clone(value)
	}
}

// leave empties a seat nothing runs in any more. The seat itself stays: a
// thread that evaluated code started may still call the host from it.
// false, and nothing done, while something it asked for is still under way.
leave :: proc(seat: ^Seat) -> bool {
	{
		sync.guard(&seat.lock)
		if seat.requests > 0 {
			return false
		}
		seat.memory, seat.stopped = {}, nil
	}
	restore(seat, nil)
	for x in seat.past {
		forget_exec(x)
	}
	delete(seat.past)
	seat.past = nil
	forget_written(seat)
	delete(seat.written)
	delete(seat.seen)
	seat.seen, seat.written = nil, nil
	return true
}

// fork makes the seat a fork's.
fork :: proc(seat: ^Seat) {
	sync.guard(&seat.lock)
	seat.forked = true
}

// join makes a fork's seat an ordinary one. What it defined goes, and so do
// the evaluations it left running, without a word. One that worked in another
// folder than its session's goes to that.
join :: proc(seat: ^Seat, folder: string) {
	sync.guard(&seat.lock)
	seat.forked, seat.own = false, nil
	if seat.folder != folder {
		seat.folder = strings.clone(folder)
	}
	for e in seat.evals {
		cancel(e)
		sync.guard(&e.lock)
		e.reported = true
	}
}

// reload builds and loads the layer as it is on disk. The caller holds the lock,
// or is the only thread.
@(private)
reload :: proc(o: ^Organism) -> (problem: string) {
	files: []Definition
	if files, problem = read_layer(o); problem != "" {
		return
	}
	module: Module
	if len(files) > 0 {
		library := fmt.tprintf("%s/layers/%s%s", o.cache, layer_key(o, files), LIBRARY)
		if !os.exists(library) {
			building := library_path(o)
			defer os.remove(building)
			if problem = compile(o, files, "", nil, building); problem != "" {
				return
			}
			if problem = trial(building); problem != "" {
				return
			}
			if err := place(building, library); err != nil {
				return fmt.aprintf("%s cannot be written: %v", library, err)
			}
		}
		if module, problem = load(library); problem != "" {
			return
		}
	}
	adopt(o, module, files)
	return ""
}

@(private)
adopt :: proc(o: ^Organism, module: Module, files: []Definition) {
	names := make([]string, len(files))
	for file, i in files {
		names[i] = file.name
	}
	o.active, o.names = module, names
	o.generation += 1
}

// library_path is a file name never loaded before: the loader hands back what it
// has when a name comes round again.
@(private)
library_path :: proc(o: ^Organism) -> string {
	@(static)
	count: int
	return fmt.tprintf("%s/module-%d-%d%s", o.cache, os.get_pid(), sync.atomic_add(&count, 1), LIBRARY)
}

// The dynamic loader is the process's, not an organism's. A fork made while
// another thread is inside it would leave the child a lock nobody releases.
@(private)
loader: sync.Mutex

// A library is never unloaded: a thread, or a pointer kept in another module,
// may still lead into it.
@(private)
load :: proc(path: string) -> (module: Module, problem: string) {
	sync.guard(&loader)
	library, ok := dynlib.load_library(path)
	if !ok {
		return {}, fmt.aprintf("the module does not load: %s", dynlib.last_error())
	}
	abi, has_abi := dynlib.symbol_address(library, "nc_abi")
	if !has_abi || (^u32)(abi)^ != nc.ABI_VERSION {
		return {}, "the module was built for another version of nodecode"
	}
	entry, has_entry := dynlib.symbol_address(library, "nc_entry")
	call, has_call := dynlib.symbol_address(library, "nc_call")
	if !has_entry || !has_call {
		return {}, "the module has no entry point"
	}
	note_range(path, library)
	return {entry = auto_cast entry, call = auto_cast call}, ""
}

// eval is the one tool. It answers with the text the model reads.
eval :: proc(seat: ^Seat, input: Input) -> string {
	o := seat.organism
	if strings.trim_space(input.define) == "" && strings.trim_space(input.run) == "" {
		return "ERROR: send `run`, `define` or both"
	}
	asked := time.tick_now()
	e := new(Eval)
	e.seat = seat
	e.code = strings.clone(strings.trim_space(input.run if strings.trim_space(input.run) != "" else input.define))
	for name, value in wire.object(input.strings) {
		e.texts[strings.clone(name)] = strings.clone(value.(string) or_else "")
	}

	definitions, imports, problem := split(input.define)
	if problem != "" {
		return fmt.aprintf("ERROR, nothing ran and nothing was kept:\n%s", problem)
	}
	for &d in definitions {
		d.text = source_of(d, imports)
	}
	e.changed = definitions

	{
		defer {
			sync.guard(&seat.lock)
			seat.readying = time.tick_since(asked)
		}
		// Another may hold it for as long as the compiler takes.
		for !sync.try_lock(&o.lock) {
			if seat.stopped != nil && sync.atomic_load(seat.stopped) {
				return fmt.aprintf("ERROR, nothing ran and nothing was kept:\n%s", STOPPED_EARLY)
			}
			time.sleep(5 * time.Millisecond)
		}
		defer sync.unlock(&o.lock)
		files: []Definition
		if files, problem = read_layer(o); problem == "" {
			problem = clash(files, definitions)
		}
		e.generation = o.generation
		library := library_path(o)
		// The mapping outlives the file.
		defer os.remove(library)
		if problem == "" {
			if own, forked := own_definitions(seat); forked {
				problem = already_kept(files, definitions)
				files = overlay(files, own)
			}
		}
		if problem == "" {
			problem = compile(o, overlay(files, definitions), input.run, imports, library, seat.stopped)
		}
		// Even with nothing defined: a variable is only initialized in a module that
		// uses it, so a kept one can crash for the first time here.
		if problem == "" {
			problem = trial(library)
		}
		if problem == "" {
			e.module, problem = load(library)
		}
		if problem != "" {
			return fmt.aprintf("ERROR, nothing ran and nothing was kept:\n%s", clipped(hidden(problem)))
		}
		note_calls(o, input.run)
	}
	{
		sync.guard(&seat.lock)
		e.id = seat.next_id
		seat.next_id += 1
		append(&seat.evals, e)
	}

	start(e)
	yield := clamp(input.yield_ms, 0, MAX_YIELD_MS) if input.yield_ms != 0 else DEFAULT_YIELD_MS
	window := time.Duration(yield) * time.Millisecond
	started := time.tick_now()
	for wait(e, 50 * time.Millisecond) == .Running {
		if seat.stopped != nil && sync.atomic_load(seat.stopped) {
			stop(e)
			break
		}
		if sync.atomic_load(&e.waiting) {
			asked = time.tick_now()
			started = asked
		}
		// The compiler's time counts, but what is over at once is still answered.
		if time.tick_since(asked) > window && time.tick_since(started) > min(window, LEAST_RUN) {
			break
		}
	}
	text := report(e)
	#partial switch State(sync.atomic_load(&e.state)) {
	case .Failed, .Faulted:
		did(e, {kind = .Failed})
	}
	return text
}

@(private)
start :: proc(e: ^Eval) {
	e.api = host_api(e)
	e.output = strings.builder_make()
	started := thread_start(e, proc "c" (data: rawptr) -> rawptr {
		context = runtime.default_context()
		defer {
			runtime.default_temp_allocator_destroy(auto_cast context.temp_allocator.data)
			// core:os has 4 MB of its own on each thread that opened a file.
			runtime.run_thread_local_cleaners()
		}
		e := (^Eval)(data)
		guard_thread(e)
		if e.name == "" {
			e.module.entry(&e.api)
		} else {
			e.module.call(&e.api, e.name, e.arg)
		}
		// Past here a stop would come too late to mean anything.
		running_here = nil
		unguard_thread()
		if len(e.changed) > 0 {
			note := keep(e)
			sync.guard(&e.lock)
			e.note = note
		}
		finish(e, .Returned)
		return nil
	})
	if !started {
		e.failure = "the system has no thread to run it on"
		finish(e, .Failed)
	}
}

// keep writes an evaluation's definitions to the layer and makes them live.
@(private)
keep :: proc(e: ^Eval) -> string {
	o := e.seat.organism
	{
		sync.guard(&e.seat.lock)
		if e.seat.forked {
			e.seat.own = overlay(e.seat.own, e.changed)
			return strings.clone("[kept in this fork alone]")
		}
	}
	defer if o.service.changed != nil {
		o.service.changed(o.service.data)
	}
	sync.guard(&o.lock)
	names := make([dynamic]string)
	for d in e.changed {
		if problem := write_atomically(fmt.tprintf("%s/%s.odin", o.layer, d.name), d.text); problem != "" {
			return fmt.aprintf("[not kept: %s]", problem)
		}
		append(&names, d.name)
	}
	list := strings.join(names[:], ", ")
	knowledge.note_use(o.ledger, "keep", "", ..names[:])
	warning := git.commit(o.layer, fmt.tprintf("keep %s", list))
	if e.generation == o.generation {
		files, problem := read_layer(o)
		if problem == "" {
			adopt(o, e.module, files)
		} else {
			warning = problem
		}
	} else if problem := reload(o); problem != "" {
		// Another evaluation changed the layer after this one was built.
		warning = fmt.tprintf("kept, but the layer no longer builds whole: %s", problem)
	}
	if warning == "" {
		warning = seal(o, fmt.tprintf("kept %s", list), e.seat.session)
	}
	return fmt.aprintf("[layer: kept %s]%s%s", list, "\n" if warning != "" else "", warning)
}

// report is how an evaluation reads now: its unread output, then its ending.
@(private)
report :: proc(e: ^Eval) -> string {
	state := State(sync.atomic_load(&e.state))
	sync.guard(&e.lock)
	b := strings.builder_make()
	output := strings.to_string(e.output)[e.seen:]
	e.seen += len(output)
	// Whole, ahead of all that cuts: of a key in two neither half is known for one.
	// Once more after, for colours may have stood inside one.
	safe := hidden(output)
	bare := plain(safe)
	shown := hidden(bare)
	path := keep_output(e, safe) if len(shown) > RESULT_LIMIT else ""
	strings.write_string(&b, clipped(shown, path))
	ended := shown == "" || shown[len(shown) - 1] == '\n'
	if raw_data(shown) != raw_data(bare) {
		delete(shown)
	}
	delete(bare)
	if raw_data(safe) != raw_data(output) {
		delete(safe)
	}
	if !ended {
		strings.write_byte(&b, '\n')
	}
	if e.overran {
		e.overran = false
		strings.write_string(&b, "[more was printed than is kept]\n")
	}
	unkept := "\nIts definitions were not kept." if len(e.changed) > 0 else ""
	switch state {
	case .Running:
		e.background = true
		fmt.sbprintf(&b, "[running in the background as eval %d. Its end will be reported to you; nc.eval_status(%d) looks, nc.eval_stop(%d) ends it]", e.id, e.id, e.id)
		return strings.to_string(b)
	case .Returned:
		strings.write_string(&b, e.note)
		if strings.builder_len(b) == 0 {
			strings.write_string(&b, "[done, nothing printed]")
		}
	case .Failed:
		fmt.sbprintf(&b, "ERROR: %s%s", hidden(e.failure), unkept)
	case .Faulted:
		fmt.sbprintf(&b, "ERROR: the code crashed: %s%s\nIts thread is parked and nodecode runs on. If the code wrote through a bad pointer, memory may be damaged: advise the operator to restart.", describe(e), unkept)
	case .Stopped:
		fmt.sbprintf(&b, "[stopped]%s", unkept)
	}
	e.reported = true
	return strings.to_string(b)
}

@(private)
describe :: proc(e: ^Eval) -> string {
	switch e.fault {
	case .Memory:
		if e.fault_address < 4096 {
			return "it read or wrote through a nil pointer"
		}
		return fmt.tprintf("bad memory access at 0x%x, or its stack ran out", e.fault_address)
	case .Trap:
		return "a runtime check failed or it trapped"
	case .Division:
		return "an integer was divided by zero"
	case .Abort:
		return "it aborted, which is also how the C library reports a damaged heap"
	case .None, .Other:
	}
	return "it crashed"
}

// cancel asks an evaluation to stop, and ends what it waits for on the network.
@(private)
cancel :: proc(e: ^Eval) {
	sync.atomic_store(&e.cancel, true)
	sync.guard(&e.lock)
	for c in e.waits_on {
		http.stop(c)
	}
}

// stop ends an evaluation. Code that never leaves libc or the kernel for its
// own module may outlast the attempts; it then stays, asked to stop.
@(private)
stop :: proc(e: ^Eval) -> State {
	cancel(e)
	for _ in 0 ..< 400 {
		if state := wait(e, 5 * time.Millisecond); state != .Running {
			return state
		}
		poke(e)
	}
	return .Running
}

// readied takes how long the last evaluation waited before its code ran.
readied :: proc(seat: ^Seat) -> (took: time.Duration) {
	sync.guard(&seat.lock)
	took, seat.readying = seat.readying, 0
	return
}

// finished reports background evaluations that ended since the last call.
finished :: proc(seat: ^Seat) -> string {
	b := strings.builder_make()
	sync.guard(&seat.lock)
	running := false
	for e in seat.evals {
		if State(sync.atomic_load(&e.state)) == .Running {
			running = true
		} else if e.background && !e.reported {
			fmt.sbprintf(&b, "[eval %d ended]\n%s\n", e.id, report(e))
		}
	}
	// One still running may be looking at any of the others.
	if !running {
		for e in seat.evals {
			if len(seat.past) == EXECS_KEPT {
				forget_exec(seat.past[0])
				ordered_remove(&seat.past, 0)
			}
			append(&seat.past, exec_of(e, true))
			release(e)
		}
		clear(&seat.evals)
	}
	return strings.to_string(b)
}

// background counts the evaluations that go on behind the conversation, and
// those that ended without the model having heard.
background :: proc(seat: ^Seat) -> (running, ended: int) {
	sync.guard(&seat.lock)
	for e in seat.evals {
		if State(sync.atomic_load(&e.state)) == .Running {
			running += 1
		} else if e.background && !e.reported {
			ended += 1
		}
	}
	return
}

// interrupt asks a running evaluation to stop. false when none has the id.
interrupt :: proc(seat: ^Seat, id: int) -> bool {
	found: ^Eval
	{
		sync.guard(&seat.lock)
		for e in seat.evals {
			if e.id == id && State(sync.atomic_load(&e.state)) == .Running {
				found = e
			}
		}
	}
	if found == nil {
		return false
	}
	cancel(found)
	for _ in 0 ..< 400 {
		{
			// Under the lock, so the thread is not joined between the look and the signal.
			sync.guard(&seat.lock)
			if State(sync.atomic_load(&found.state)) != .Running {
				break
			}
			poke(found)
		}
		time.sleep(5 * time.Millisecond)
	}
	return true
}

// quit asks every evaluation to stop and does not wait: the processes they
// started are killed as they notice.
quit :: proc(seat: ^Seat) {
	sync.guard(&seat.lock)
	for e in seat.evals {
		cancel(e)
	}
}

// release frees what a finished evaluation holds, never the Eval itself: a
// thread the code started may still call the host with it. A parked one is left
// whole, since its thread stands on that memory.
@(private)
release :: proc(e: ^Eval) {
	if State(sync.atomic_load(&e.state)) != .Returned {
		return
	}
	thread_join(e)
	sync.guard(&e.lock)
	for text in e.owned {
		delete(text)
	}
	delete(e.code)
	e.code = ""
	delete(e.owned)
	e.owned = nil
	strings.builder_destroy(&e.output)
	strings.builder_destroy(&e.under_way)
	e.output, e.under_way, e.seen = {}, {}, 0
}

// call runs a command or hook of the layer. ok is false, with the reason as text,
// when there is none by that name or it did not return.
call :: proc(seat: ^Seat, name, arg: string) -> (text: string, ok: bool) {
	o := seat.organism
	module: Module
	{
		sync.guard(&o.lock)
		if !has(o, name) {
			return fmt.aprintf("nothing kept is named %s", name), false
		}
		module = o.active
		knowledge.note_use(o.ledger, "call", "", name)
	}
	return called(seat, module, nil, name, arg, CALL_LIMIT)
}

@(private)
called :: proc(seat: ^Seat, module: Module, cell: ^Cell, name, arg: string, limit: time.Duration) -> (text: string, ok: bool) {
	e := new(Eval)
	e.seat, e.module, e.cell = seat, module, cell
	e.name, e.arg = strings.clone(name), strings.clone(arg)
	start(e)
	started := time.tick_now()
	late := false
	for wait(e, 50 * time.Millisecond) == .Running {
		if sync.atomic_load(&e.waiting) {
			started = time.tick_now()
		}
		late = time.tick_since(started) > limit
		if late || seat.stopped != nil && sync.atomic_load(seat.stopped) {
			stop(e)
			break
		}
	}
	if state := State(sync.atomic_load(&e.state)); state != .Returned {
		// Its author's name for it.
		who := strings.trim_prefix(name, ACT_PREFIX)
		if late && (state == .Running || state == .Stopped) {
			return fmt.aprintf("%s: it had not answered after %d seconds, and was told to stop", who, int(time.duration_seconds(limit))), false
		}
		return fmt.aprintf("%s: %s", who, report(e)), false
	}
	thread_join(e)
	sync.guard(&e.lock)
	return e.result, true
}

// Whether the layer has it, which goes before a cell's of the same name.
@(private)
has :: proc(o: ^Organism, name: string) -> bool {
	for known in o.names {
		if known == name {
			return o.active.call != nil
		}
	}
	return false
}

defines :: proc(o: ^Organism, name: string) -> bool {
	sync.guard(&o.lock)
	return has(o, name) || offering(o, name) != nil || strings.has_prefix(name, COMMAND_PREFIX) && waits(o, bundled_named(name[len(COMMAND_PREFIX):]))
}

// definitions is the kept names, and what each file says.
definitions :: proc(o: ^Organism) -> []Definition {
	sync.guard(&o.lock)
	files, _ := read_layer(o)
	return files
}

// forget_definition takes one out of the layer, unless another needs it. The
// caller holds the lock.
@(private)
forget_definition :: proc(o: ^Organism, name: string) -> (said: string, ok: bool) {
	files, problem := read_layer(o)
	if problem != "" {
		return problem, false
	}
	rest := make([dynamic]Definition)
	for file in files {
		if file.name != name {
			append(&rest, file)
		}
	}
	if len(rest) == len(files) {
		return fmt.aprintf("nothing named %s is kept", name), false
	}
	if len(rest) > 0 {
		library := library_path(o)
		defer os.remove(library)
		if problem = compile(o, rest[:], "", nil, library); problem != "" {
			return fmt.aprintf("%s stays: the rest does not build without it:\n%s", name, problem), false
		}
	}
	if err := os.remove(fmt.tprintf("%s/%s.odin", o.layer, name)); err != nil {
		return fmt.aprintf("%s cannot be removed: %v", name, err), false
	}
	knowledge.note_use(o.ledger, "forget", "", name)
	warning := git.commit(o.layer, fmt.tprintf("forget %s", name))
	if problem = reload(o); problem != "" {
		return problem, false
	}
	if warning == "" {
		warning = seal(o, fmt.tprintf("forgot %s", name))
	}
	return fmt.aprintf("forgot %s; git in %s still has it%s%s", name, o.layer, "\n" if warning != "" else "", warning), true
}

// boundary is the first index at or after `index` that does not split a rune.
@(private)
boundary :: proc(text: string, index: int) -> int {
	at := index
	for at < len(text) && text[at] & 0xc0 == 0x80 {
		at += 1
	}
	return at
}
