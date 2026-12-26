package organism

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"

// What a person is shown of a session's evaluations: those that are there, and
// the last that ended.

@(private)
EXECS_KEPT :: 8
// How much of the end of an output is shown.
@(private)
SHOWN_BYTES :: 64 * 1024

Exec :: struct {
	id:            int,
	code:          string,
	running:       bool,
	// How it stands, in a word, and why it failed.
	state, failure: string,
	// The end of what it printed, how many lines that was in all, and how many
	// of them came before this.
	output:        string,
	lines, hidden: int,
}

// execs are a session's: the running ones first, then the ended, each newest
// first. Only the one with the id has its output. They are the temp allocator's.
execs :: proc(seat: ^Seat, id: int) -> []Exec {
	context.allocator = context.temp_allocator
	running, ended := make([dynamic]Exec), make([dynamic]Exec)
	sync.guard(&seat.lock)
	#reverse for e in seat.evals {
		x := exec_of(e, e.id == id)
		append(&running if x.running else &ended, x)
	}
	#reverse for x in seat.past {
		if len(ended) == EXECS_KEPT {
			break
		}
		kept := x
		kept.code, kept.failure = strings.clone(x.code), strings.clone(x.failure)
		kept.output = strings.clone(x.output) if x.id == id else ""
		append(&ended, kept)
	}
	if len(ended) > EXECS_KEPT {
		resize(&ended, EXECS_KEPT)
	}
	append(&running, ..ended[:])
	return running[:]
}

// exec_of is how an evaluation looks now. The caller holds the seat's lock, so
// that it is not released meanwhile.
@(private)
exec_of :: proc(e: ^Eval, with_output: bool) -> (x: Exec) {
	STATES := [State]string{.Running = "running", .Returned = "done", .Failed = "failed", .Faulted = "crashed", .Stopped = "stopped"}
	state := State(sync.atomic_load(&e.state))
	x.id, x.code, x.running, x.state = e.id, strings.clone(e.code), state == .Running, STATES[state]
	sync.guard(&e.lock)
	#partial switch state {
	case .Failed:
		x.failure = strings.clone(hidden(e.failure))
	case .Faulted:
		x.failure = strings.clone(describe(e))
	}
	if !with_output {
		return
	}
	b := strings.builder_make()
	strings.write_string(&b, strings.to_string(e.output))
	if strings.builder_len(b) > 0 && strings.builder_len(e.under_way) > 0 && !strings.has_suffix(strings.to_string(b), "\n") {
		strings.write_byte(&b, '\n')
	}
	strings.write_string(&b, strings.to_string(e.under_way))
	defer strings.builder_destroy(&b)
	whole := strings.trim_right(hidden(strings.to_string(b)), "\r\n")
	if whole == "" {
		return
	}
	shown := whole
	if len(shown) > SHOWN_BYTES {
		shown = shown[len(shown) - SHOWN_BYTES:]
		// From a line's beginning on, unless it is all one line.
		if at := strings.index_byte(shown, '\n'); at >= 0 {
			shown = shown[at + 1:]
		}
	}
	x.output = strings.clone(shown)
	x.lines = strings.count(whole, "\n") + 1
	x.hidden = strings.count(whole[:len(whole) - len(shown)], "\n")
	return
}

@(private)
forget_exec :: proc(x: Exec) {
	delete(x.code)
	delete(x.failure)
	delete(x.output)
}

@(private)
show_command :: proc(e: ^Eval, command: string) {
	sync.guard(&e.lock)
	e.commands += 1
	fmt.sbprintf(&e.under_way, "$ %s\n", command)
}

// Command_Output is what one command of nc.sh prints.
@(private)
Command_Output :: struct {
	eval: ^Eval,
	// The file that has all of it, once it is too much to give back.
	path: string,
}

@(private)
spill :: proc(data: rawptr) -> (file: ^os.File) {
	c := (^Command_Output)(data)
	file, c.path = output_file(c.eval)
	return
}

@(private)
show_output :: proc(data: rawptr, piece: []byte) {
	e := (^Command_Output)(data).eval
	sync.guard(&e.lock)
	strings.write_bytes(&e.under_way, piece)
	// Twice what is shown, so that not every piece moves all of it.
	if over := strings.builder_len(e.under_way) - SHOWN_BYTES; over > SHOWN_BYTES {
		remove_range(&e.under_way.buf, 0, over)
	}
}

@(private)
command_over :: proc(e: ^Eval) {
	sync.guard(&e.lock)
	e.commands -= 1
	// The code never gets what one that was cut had printed; the person keeps it.
	if e.commands == 0 && !sync.atomic_load(&e.cancel) {
		strings.builder_destroy(&e.under_way)
		e.under_way = {}
	}
}
