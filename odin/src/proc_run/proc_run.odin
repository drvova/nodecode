// proc_run runs a child process in a process group of its own, with its
// output captured and the whole group killable from another thread.
//
// core:os starts processes too, but offers no process group, and killing only
// `sh` leaves what it started running.
package proc_run

import "core:c"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:time"

OUTPUT_LIMIT :: 1_000_000

// How long output is still read after the child exits, for a grandchild that
// kept the pipe open: `server &` must not hold the call for the server's life.
@(private)
DRAIN_AFTER_EXIT :: 100 * time.Millisecond

@(private)
POLL_MS :: 20

Options :: struct {
	argv:      []string,
	directory: string,
	// 0 waits for as long as the child runs.
	timeout:   time.Duration,
	// Set by another thread to kill the group.
	cancel:    ^bool,
	// Keeps stderr out of the output, for a caller that parses stdout.
	stdout_only: bool,
	// A file to read as standard input; else the child has none.
	input:     string,
	// 0 is OUTPUT_LIMIT.
	limit:     int,
	// Set to be given the output as it comes, in place of the result and with no limit.
	on_output: proc(data: rawptr, piece: []byte),
	data:      rawptr,
}

Ending :: enum {
	Exited,
	Not_Started,
	Timed_Out,
	Cancelled,
	Output_Limit,
}

Result :: struct {
	output:    string,
	exit_code: int,
	ending:    Ending,
}

run :: proc(options: Options, allocator := context.allocator) -> Result {
	assert(len(options.argv) > 0)
	argv := make([]cstring, len(options.argv) + 1, context.temp_allocator)
	for arg, i in options.argv {
		argv[i] = strings.clone_to_cstring(arg, context.temp_allocator)
	}
	directory := strings.clone_to_cstring(options.directory, context.temp_allocator)
	input := strings.clone_to_cstring(options.input if options.input != "" else "/dev/null", context.temp_allocator)
	limit := options.limit if options.limit > 0 else OUTPUT_LIMIT

	pipe: [2]posix.FD
	if posix.pipe(&pipe) != .OK {
		return {ending = .Not_Started, exit_code = -1}
	}
	// Another thread's child must not inherit this pipe and hold it open.
	posix.fcntl(pipe[0], .SETFD, posix.FD_CLOEXEC)
	posix.fcntl(pipe[1], .SETFD, posix.FD_CLOEXEC)

	pid := posix.fork()
	switch pid {
	case -1:
		posix.close(pipe[0])
		posix.close(pipe[1])
		return {ending = .Not_Started, exit_code = -1}
	case 0:
		become(raw_data(argv), directory, len(options.directory) > 0, input, pipe[1], options.stdout_only)
	}
	// Both sides set the group, so neither a kill nor the exec can come first.
	posix.setpgid(pid, pid)
	posix.close(pipe[1])
	defer posix.close(pipe[0])

	out := strings.builder_make(allocator)
	ending := Ending.Exited
	status: c.int
	started := time.tick_now()
	exited_at: time.Tick
	exited := false
	loop: for {
		watch := posix.pollfd{fd = pipe[0], events = {.IN}}
		if posix.poll(&watch, 1, POLL_MS) > 0 {
			chunk: [16384]byte
			n := posix.read(pipe[0], &chunk[0], len(chunk))
			if n > 0 && options.on_output != nil {
				options.on_output(options.data, chunk[:n])
			} else if n > 0 {
				strings.write_bytes(&out, chunk[:n])
				if strings.builder_len(out) > limit {
					ending = .Output_Limit
					break loop
				}
			} else if n == 0 {
				break loop
			}
		} else if exited && time.tick_since(exited_at) > DRAIN_AFTER_EXIT {
			break loop
		}
		if !exited && posix.waitpid(pid, &status, {.NOHANG}) == pid {
			exited = true
			exited_at = time.tick_now()
		}
		if options.cancel != nil && sync.atomic_load(options.cancel) {
			ending = .Cancelled
			break loop
		}
		if options.timeout > 0 && time.tick_since(started) > options.timeout {
			ending = .Timed_Out
			break loop
		}
	}
	if ending != .Exited {
		posix.kill(-pid, .SIGKILL)
	}
	// End of output is not the end of the child: it may have closed its stdout.
	for !exited {
		if posix.waitpid(pid, &status, {.NOHANG}) == pid {
			break
		}
		cancelled := options.cancel != nil && sync.atomic_load(options.cancel)
		late := options.timeout > 0 && time.tick_since(started) > options.timeout
		if ending == .Exited && (cancelled || late) {
			ending = .Cancelled if cancelled else .Timed_Out
			posix.kill(-pid, .SIGKILL)
		}
		time.sleep(2 * time.Millisecond)
	}

	code := -1
	if posix.WIFEXITED(status) {
		code = int(posix.WEXITSTATUS(status))
	} else if posix.WIFSIGNALED(status) {
		code = 128 + int(posix.WTERMSIG(status))
	}
	return {output = strings.to_string(out), exit_code = code, ending = ending}
}

// become is the child's half, between fork and exec: only async-signal-safe
// calls, because another thread may have held any lock when the fork happened.
@(private)
become :: proc "contextless" (argv: [^]cstring, directory: cstring, change: bool, input: cstring, output: posix.FD, stdout_only: bool) -> ! {
	posix.setpgid(0, 0)
	// An ignored signal stays ignored across exec, and the host ignores SIGPIPE.
	posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
	null := posix.open("/dev/null", {.RDWR})
	from := posix.open(input, {})
	if from == -1 {
		posix._exit(126)
	}
	posix.dup2(from, posix.STDIN_FILENO)
	posix.dup2(output, posix.STDOUT_FILENO)
	posix.dup2(null if stdout_only else output, posix.STDERR_FILENO)
	if change && posix.chdir(directory) != .OK {
		message := "cannot enter the folder\n"
		posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
		posix._exit(126)
	}
	posix.execvp(argv[0], argv)
	message := "command not found\n"
	posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
	posix._exit(127)
}

// detach starts a process that outlives this one: in a session of its own, so
// no terminal's signal reaches it, and the child of nobody here. It gets the
// three descriptors as its standard ones.
detach :: proc(argv: []string, directory: string, input, output, errors: posix.FD) -> bool {
	words := make([]cstring, len(argv) + 1, context.temp_allocator)
	for arg, i in argv {
		words[i] = strings.clone_to_cstring(arg, context.temp_allocator)
	}
	folder := strings.clone_to_cstring(directory, context.temp_allocator)
	pid := posix.fork()
	if pid == 0 {
		posix.setsid()
		if posix.fork() != 0 {
			posix._exit(0)
		}
		posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
		posix.dup2(input, posix.STDIN_FILENO)
		posix.dup2(output, posix.STDOUT_FILENO)
		posix.dup2(errors, posix.STDERR_FILENO)
		posix.chdir(folder)
		posix.execvp(words[0], raw_data(words))
		posix._exit(127)
	}
	if pid < 0 {
		return false
	}
	status: c.int
	for posix.waitpid(pid, &status, {}) != pid && posix.errno() == .EINTR {
	}
	return true
}
