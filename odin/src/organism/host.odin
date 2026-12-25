package organism

import "../../sdk/nc"
import "../proc_run"
import "../sys"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// The host's side of nc.Host_Api. Each procedure may be called from any thread
// of the evaluated code, and starts at a point where stopping is safe. It takes
// a fresh context, since a context's temp allocator belongs to one thread.

@(private)
host_api :: proc(e: ^Eval) -> nc.Host_Api {
	return {
		version = nc.ABI_VERSION,
		call = e,
		print = proc "c" (call: rawptr, text: string) {
			e := entered(call)
			context = runtime.default_context()
			sync.guard(&e.lock)
			// Unread output past the limit would only be cut by report.
			if strings.builder_len(e.output) - e.seen < proc_run.OUTPUT_LIMIT {
				strings.write_string(&e.output, text)
			} else {
				e.overran = true
			}
		},
		result = proc "c" (call: rawptr, text: string) {
			e := entered(call)
			context = runtime.default_context()
			sync.guard(&e.lock)
			e.result = strings.clone(text)
		},
		fail = proc "c" (call: rawptr, text: string) -> ! {
			e := entered(call)
			context = runtime.default_context()
			failed(e, "%s", text)
		},
		text = proc "c" (call: rawptr, name: string) -> string {
			e := entered(call)
			context = runtime.default_context()
			text, found := e.texts[name]
			if !found {
				failed(e, "the call's `strings` has no %q", name)
			}
			return text
		},
		sh = proc "c" (call: rawptr, command, directory: string, seconds: i32, exit_code: ^i32) -> string {
			e := entered(call)
			context = runtime.default_context()
			show_command(e, command)
			began := time.tick_now()
			c := Command_Output{eval = e}
			r := proc_run.run({argv = {"sh", "-c", command}, directory = resolved(e.seat, directory), timeout = time.Duration(max(seconds, 0)) * time.Second, cancel = &e.cancel, on_output = show_output, both = true, spill = spill, data = &c})
			command_over(e)
			if r.ending != .Not_Started {
				did_run(e, command, r.exit_code, time.tick_since(began))
			}
			if c.path != "" {
				if !r.spilled {
					os.remove(c.path)
					c.path = ""
				} else if !hide_spilled(c.path, &r) {
					c.path = ""
				}
				sweep_outputs(e.seat.organism.outputs)
			}
			output := r.output
			if r.cut > 0 {
				output = fmt.aprintf("%s\n%s\n%s", r.output, cut_mark(r.cut, c.path), r.tail)
				delete(r.output)
				delete(r.tail)
			}
			entered(call)
			exit_code^ = i32(r.exit_code)
			switch r.ending {
			case .Not_Started:
				failed(e, "no process could be started for: %s", command)
			case .Output_Limit:
				where_it_is := fmt.tprintf("; the first %d MB are in %s", proc_run.SPILL_LIMIT / 1_000_000, c.path) if c.path != "" else ""
				failed(e, "stopped: it printed more than %d MB%s", proc_run.SPILL_LIMIT / 1_000_000, where_it_is)
			case .Timed_Out:
				defer delete(output)
				exit_code^ = TIMED_OUT
				line := "\n" if output != "" && !strings.has_suffix(output, "\n") else ""
				return owned(e, fmt.aprintf("%s%s[killed: not over after %d s]\n", output, line, seconds))
			case .Exited, .Cancelled:
			}
			return owned(e, output)
		},
		read_file = proc "c" (call: rawptr, path: string) -> string {
			e := entered(call)
			context = runtime.default_context()
			target := resolved(e.seat, path)
			if is_nowhere(target) {
				return ""
			} else if what := no_file(target); what != "" {
				failed(e, "%s cannot be read: it is %s", path, what)
			}
			data, err := os.read_entire_file(target, context.allocator)
			if err != nil {
				failed(e, "%s cannot be read: %v", path, err)
			}
			did(e, {kind = .Read, what = path})
			saw(e, target, string(data))
			return owned(e, string(data))
		},
		write_file = proc "c" (call: rawptr, path, text: string) {
			e := entered(call)
			context = runtime.default_context()
			target := resolved(e.seat, path)
			if is_nowhere(target) {
				return
			} else if what := no_file(target); what != "" {
				failed(e, "%s cannot be written: it is %s", path, what)
			}
			if why := smuggled(text); why != "" {
				failed(e, "%s", why)
			}
			if slash := strings.last_index_byte(target, '/'); slash > 0 && !os.is_directory(target[:slash]) {
				if err := sys.make_folders(target[:slash]); err != nil {
					failed(e, "%s cannot be made: %v", target[:slash], err)
				}
			}
			created := !os.exists(target)
			old, unread := os.read_entire_file(target, context.allocator)
			defer delete(old)
			if unread == nil && string(old) != text {
				if why := changed_unseen(e, path, target, string(old)); why != "" {
					failed(e, "%s", why)
				}
			}
			if problem := write_through(target, text); problem != "" {
				failed(e, "%s", problem)
			}
			did_write(e, path, string(old), text, created)
			saw(e, target, text)
			wrote(e, target)
		},
		edit = proc "c" (call: rawptr, path, old, new: string) {
			e := entered(call)
			context = runtime.default_context()
			target := resolved(e.seat, path)
			if what := no_file(target); what != "" {
				failed(e, "%s cannot be read: it is %s", path, what)
			}
			data, err := os.read_entire_file(target, context.allocator)
			if err != nil {
				failed(e, "%s cannot be read: %v", path, err)
			}
			text := string(data)
			edited, line, but_for, missed := replaced(text, old, new)
			if why := smuggled(new, old) if missed == "" || strings.contains(text, old) else smuggled(old); why != "" {
				failed(e, "%s", why)
			}
			if missed != "" {
				failed(e, "edit %s: %s", path, missed)
			}
			if problem := write_through(target, edited); problem != "" {
				failed(e, "%s", problem)
			}
			if but_for != "" {
				say(e, fmt.tprintf("edit %s: matched at line %d but for %s", path, line, but_for))
			}
			did_write(e, path, text, edited)
			saw(e, target, edited)
			wrote(e, target)
		},
		state_get = proc "c" (call: rawptr, key: string, found: ^bool) -> string {
			e := entered(call)
			context = runtime.default_context()
			sync.guard(&e.seat.lock)
			value, has_value := e.seat.state[key]
			found^ = has_value
			return owned(e, strings.clone(value))
		},
		state_set = proc "c" (call: rawptr, key, value: string) {
			e := entered(call)
			context = runtime.default_context()
			problem := ""
			{
				sync.guard(&e.seat.lock)
				if e.seat.memory.set_state != nil {
					problem = e.seat.memory.set_state(e.seat.memory.data, key, value)
				}
				if problem == "" {
					if key in e.seat.state {
						delete(e.seat.state[key])
						e.seat.state[key] = strings.clone(value)
					} else {
						e.seat.state[strings.clone(key)] = strings.clone(value)
					}
				}
			}
			if problem != "" {
				failed(e, "%q cannot be kept: %s", key, problem)
			}
		},
		eval_status = proc "c" (call: rawptr, id: i32) -> string {
			e := entered(call)
			context = runtime.default_context()
			return owned(e, report(other(e, id)))
		},
		eval_await = proc "c" (call: rawptr, id, milliseconds: i32) -> string {
			e := entered(call)
			context = runtime.default_context()
			target := other(e, id)
			until := time.tick_add(time.tick_now(), time.Duration(clamp(milliseconds, 0, MAX_YIELD_MS)) * time.Millisecond)
			// In short waits, so that this evaluation can itself be stopped.
			for wait(target, 20 * time.Millisecond) == .Running && time.tick_diff(time.tick_now(), until) > 0 {
				entered(call)
			}
			return owned(e, report(target))
		},
		eval_stop = proc "c" (call: rawptr, id: i32) -> string {
			e := entered(call)
			context = runtime.default_context()
			target := other(e, id)
			if stop(target) == .Running {
				return owned(e, fmt.aprintf("eval %d was asked to stop and has not yet", id))
			}
			return owned(e, report(target))
		},
		recall = proc "c" (call: rawptr, kind: nc.Recall, text: string, seq: i64, limit: i32) -> string {
			e := entered(call)
			context = runtime.default_context()
			problem := "there is no session to recall"
			found: string
			{
				sync.guard(&e.seat.lock)
				if e.seat.memory.recall != nil {
					found, problem = e.seat.memory.recall(e.seat.memory.data, kind, text, int(seq), int(limit))
				}
			}
			if problem != "" {
				failed(e, "%s", problem)
			}
			return owned(e, found)
		},
		look = proc "c" (call: rawptr, path: string) -> string {
			e := entered(call)
			context = runtime.default_context()
			target := resolved(e.seat, path)
			if what := no_file(target); what != "" {
				failed(e, "%s cannot be read: it is %s", path, what)
			}
			data, err := os.read_entire_file(target, context.allocator)
			if err != nil {
				failed(e, "%s cannot be read: %v", path, err)
			}
			image, problem := keep_image(e.seat.organism, data)
			if problem != "" {
				failed(e, "%s cannot be shown: %s", path, problem)
			}
			{
				sync.guard(&e.seat.lock)
				append(&e.seat.looked, image)
			}
			return owned(e, fmt.aprintf("[image: %s, %s, %d bytes; shown to you from the next round until this turn ends]", target, image.media, len(data)))
		},
		window = proc "c" (call: rawptr) -> string {
			e := entered(call)
			context = runtime.default_context()
			listed: string
			{
				sync.guard(&e.seat.lock)
				if e.seat.memory.window != nil {
					listed = e.seat.memory.window(e.seat.memory.data)
				}
			}
			if listed == "" {
				failed(e, "there is no session whose context could be read")
			}
			return owned(e, listed)
		},
		drop = proc "c" (call: rawptr, first, last: i64, keep: [^]int, kept: i64, note: string) -> string {
			e := entered(call)
			context = runtime.default_context()
			problem := "there is no session whose context could be edited"
			told: string
			{
				sync.guard(&e.seat.lock)
				if e.seat.memory.drop != nil {
					told, problem = e.seat.memory.drop(e.seat.memory.data, int(first), int(last), keep[:kept], note)
				}
			}
			if problem != "" {
				failed(e, "%s", problem)
			}
			return owned(e, told)
		},
		request = proc "c" (call: rawptr, verb: nc.Verb, arguments: [^]string, count: i64) -> string {
			e := entered(call)
			context = runtime.default_context()
			// A run's thread asks for as long as its cell is on.
			runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD()
			text, problem := requested(e, verb, arguments[:count])
			entered(call)
			if problem != "" {
				failed(e, "%s", problem)
			}
			return owned(e, text)
		},
	}
}

// entered is every host procedure's first step: a stopped evaluation goes no further.
@(private)
entered :: proc "contextless" (call: rawptr) -> ^Eval {
	e := (^Eval)(call)
	if sync.atomic_load(&e.cancel) {
		park(e, .Stopped)
	}
	return e
}

// failed ends the evaluation from inside it. The caller holds no lock.
@(private)
failed :: proc(e: ^Eval, format: string, args: ..any) -> ! {
	text := fmt.aprintf(format, ..args)
	sync.lock(&e.lock)
	e.failure = text
	sync.unlock(&e.lock)
	park(e, .Failed)
}

// say adds a line of the host's own to what the evaluation printed.
@(private)
say :: proc(e: ^Eval, line: string) {
	sync.guard(&e.lock)
	if printed := strings.to_string(e.output); len(printed) > e.seen && !strings.has_suffix(printed, "\n") {
		strings.write_byte(&e.output, '\n')
	}
	strings.write_string(&e.output, line)
	strings.write_byte(&e.output, '\n')
}

@(private)
owned :: proc(e: ^Eval, text: string) -> string {
	sync.guard(&e.lock)
	append(&e.owned, text)
	return text
}

@(private)
other :: proc(e: ^Eval, id: i32) -> ^Eval {
	found: ^Eval
	{
		sync.guard(&e.seat.lock)
		for candidate in e.seat.evals {
			if candidate.id == int(id) && candidate != e {
				found = candidate
			}
		}
	}
	if found == nil {
		failed(e, "no other evaluation has the id %d, or its end was already reported", id)
	}
	return found
}

// resolved is where a path leads from the session's folder.
resolved :: proc(seat: ^Seat, path: string) -> string {
	sync.guard(&seat.lock)
	switch {
	case path == "":
		return seat.folder
	case sys.is_absolute(path):
		return strings.clone(sys.slashes(path))
	case path == "~" || strings.has_prefix(path, "~/"):
		return fmt.aprintf("%s%s", sys.own_home(), path[1:])
	}
	return fmt.aprintf("%s/%s", seat.folder, sys.slashes(path))
}

// What a command that had its seconds ends with, as timeout(1) has it.
@(private)
TIMED_OUT :: 124

// is_nowhere is whether a path is the one that has nothing and takes all.
@(private)
is_nowhere :: proc(path: string) -> bool {
	when ODIN_OS == .Windows {
		if strings.equal_fold(path[strings.last_index_byte(path, '/') + 1:], "nul") {
			return true
		}
	}
	return path == "/dev/null"
}

// no_file is what a path leads to that is no file: reading it may never end, no
// stop reaches a thread that does, and a file written would take its place.
@(private)
no_file :: proc(path: string) -> string {
	info, err := os.stat(path, context.temp_allocator)
	if err != nil {
		return ""
	}
	#partial switch info.type {
	case .Named_Pipe:
		return "a named pipe"
	case .Socket:
		return "a socket"
	case .Block_Device, .Character_Device:
		return "a device"
	}
	return ""
}

// write_through replaces the file a link leads to, never the link.
@(private)
write_through :: proc(path, text: string) -> string {
	whole, there := sys.real_path(path)
	return write_atomically(whole if there else path, text)
}
