package programs

import "../sys"
import "core:strings"
import "core:sync"
import win "core:sys/windows"
import "core:time"

@(private)
LOOK_AGAIN :: 5 * time.Millisecond

// run waits for a child to end. It is in a job of its own, with all it starts.
run :: proc(options: Options, allocator := context.allocator) -> Result {
	assert(len(options.argv) > 0)
	refused :: proc(code: int, text: string, allocator := context.allocator) -> Result {
		return {output = strings.clone(text, allocator), exit_code = code, ending = .Exited}
	}
	if options.directory != "" {
		kind := win.GetFileAttributesW(win.utf8_to_wstring(sys.native(options.directory), context.temp_allocator))
		if kind == win.INVALID_FILE_ATTRIBUTES || kind & win.FILE_ATTRIBUTE_DIRECTORY == 0 {
			return refused(126, "cannot enter the folder\n", allocator)
		}
	}
	null := sys.nowhere()
	defer sys.close(null)
	input := null
	if options.input != "" {
		input = sys.of_handle(win.CreateFileW(win.utf8_to_wstring(sys.native(options.input), context.temp_allocator), win.GENERIC_READ, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, win.OPEN_EXISTING, win.FILE_ATTRIBUTE_NORMAL, nil))
		if input == sys.NONE {
			return refused(126, "", allocator)
		}
	}
	defer if input != null {
		sys.close(input)
	}
	from, to, piped := sys.pipe()
	if !piped {
		return {ending = .Not_Started, exit_code = -1}
	}
	defer sys.close(from)
	beside, errors := sys.NONE, null if options.stdout_only else to
	if options.errors {
		if beside, errors, piped = sys.pipe(); !piped {
			sys.close(to)
			return {ending = .Not_Started, exit_code = -1}
		}
	}
	defer if options.errors {
		sys.close(beside)
	}
	child, problem := sys.start(options.argv, options.directory, {input, to, errors}, {.In_A_Job, .Apart}, options.environment)
	sys.close(to)
	if options.errors {
		sys.close(errors)
	}
	if problem != "" {
		delete(problem)
		return refused(127, "" if options.stdout_only else "command not found\n", allocator)
	}
	defer sys.let_go(child)
	pipe, _ := sys.handle_of(from)

	got := Taken{out = strings.builder_make(allocator)}
	got.tail.allocator, got.errors.allocator = allocator, allocator
	ending := Ending.Exited
	started := time.tick_now()
	exited_at: time.Tick
	exited, ended := false, false
	quiet := !options.errors
	for !(exited && ended && quiet) {
		there: u32
		if !ended && !win.PeekNamedPipe(pipe, nil, 0, nil, &there, nil) {
			ended = true
		}
		if there > 0 {
			chunk: [16384]byte
			if n := sys.read(from, chunk[:]); n > 0 && !take(&got, options, chunk[:n]) {
				ending = .Output_Limit
				break
			}
		} else if exited && time.tick_since(exited_at) > DRAIN_AFTER_EXIT {
			break
		}
		if options.errors {
			// Left open at its end, for it is read no more than is there.
			heard, _ := sys.handle_of(beside)
			more: u32
			quiet = exited
			if win.PeekNamedPipe(heard, nil, 0, nil, &more, nil) && more > 0 {
				chunk: [16384]byte
				if n := sys.read(beside, chunk[:]); n > 0 && !take_error(&got, options, chunk[:n]) {
					ending = .Output_Limit
					break
				}
				there += more
				quiet = false
			}
		}
		if !exited && win.WaitForSingleObject(child.handle, 0) == win.WAIT_OBJECT_0 {
			exited = true
			exited_at = time.tick_now()
		}
		if options.cancel != nil && sync.atomic_load(options.cancel) {
			ending = .Cancelled
			break
		}
		if options.timeout > 0 && time.tick_since(started) > options.timeout {
			ending = .Timed_Out
			break
		}
		if there == 0 && !(exited && ended) {
			time.sleep(LOOK_AGAIN)
		}
	}
	if ending != .Exited || options.whole {
		sys.end_job(child, KILLED)
	}
	win.WaitForSingleObject(child.handle, win.INFINITE)
	code: win.DWORD
	win.GetExitCodeProcess(child.handle, &code)
	r := taken(&got)
	r.exit_code, r.ending = int(code), ending
	return r
}

// What a killed process ends with, as a shell elsewhere has it.
@(private)
KILLED :: 128 + 9

// attend runs a program on this terminal, as a shell does, and waits for it.
attend :: proc(argv: []string, directory: string) -> (exit_code: int, started: bool) {
	child, problem := sys.start(argv, directory, {sys.STDIN, sys.STDOUT, sys.STDERR})
	if problem != "" {
		delete(problem)
		return -1, false
	}
	defer sys.let_go(child)
	win.WaitForSingleObject(child.handle, win.INFINITE)
	code: win.DWORD
	win.GetExitCodeProcess(child.handle, &code)
	return int(code), true
}

// detach starts a process that outlives this one, and that no signal of this
// terminal reaches. It gets the three descriptors as its standard ones.
detach :: proc(argv: []string, directory: string, input, output, errors: sys.FD) -> bool {
	child, problem := sys.start(argv, directory, {input, output, errors}, {.Apart})
	if problem != "" {
		delete(problem)
		return false
	}
	sys.let_go(child)
	return true
}
