package programs

import "../sys"
import "core:c"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:time"

@(private)
POLL_MS :: 20

foreign import libc "system:c"
foreign libc {
	environ: [^]cstring
}

@(private)
words_of :: proc(argv: []string) -> [^]cstring {
	words := make([]cstring, len(argv) + 1, context.temp_allocator)
	for arg, i in argv {
		words[i] = strings.clone_to_cstring(arg, context.temp_allocator)
	}
	return raw_data(words)
}

// environment_with is this process's with what a child is to have otherwise.
@(private)
environment_with :: proc(changes: []string) -> []string {
	all, _ := os.environ(context.temp_allocator)
	left := make([dynamic]string, context.temp_allocator)
	next: for each in all {
		name, _, _ := strings.partition(each, "=")
		for change in changes {
			if other, _, _ := strings.partition(change, "="); other == name {
				continue next
			}
		}
		append(&left, each)
	}
	for change in changes {
		if strings.contains_rune(change, '=') {
			append(&left, change)
		}
	}
	return left[:]
}

// run waits for a child to end. It is a process group of its own.
run :: proc(options: Options, allocator := context.allocator) -> Result {
	assert(len(options.argv) > 0)
	argv := words_of(options.argv)
	variables := words_of(environment_with(options.environment)) if len(options.environment) > 0 else nil
	directory := strings.clone_to_cstring(options.directory, context.temp_allocator)
	null := posix.open("/dev/null", {.RDWR, .CLOEXEC})
	defer posix.close(null)
	input := null
	if options.input != "" {
		if input = posix.open(strings.clone_to_cstring(options.input, context.temp_allocator), {.CLOEXEC}); input == -1 {
			return {ending = .Exited, exit_code = 126}
		}
	}
	defer if input != null {
		posix.close(input)
	}

	pipe: [2]posix.FD
	if posix.pipe(&pipe) != .OK {
		return {ending = .Not_Started, exit_code = -1}
	}
	beside := [2]posix.FD{-1, -1}
	if options.errors && posix.pipe(&beside) != .OK {
		posix.close(pipe[0])
		posix.close(pipe[1])
		return {ending = .Not_Started, exit_code = -1}
	}
	// Another thread's child must not inherit these and hold them open.
	for fd in ([4]posix.FD{pipe[0], pipe[1], beside[0], beside[1]}) {
		posix.fcntl(fd, .SETFD, posix.FD_CLOEXEC)
	}
	defer posix.close(beside[0])

	pid := posix.fork()
	switch pid {
	case -1:
		posix.close(pipe[0])
		posix.close(pipe[1])
		posix.close(beside[1])
		return {ending = .Not_Started, exit_code = -1}
	case 0:
		become(argv, variables, directory, len(options.directory) > 0, input, pipe[1], beside[1] if options.errors else null if options.stdout_only else pipe[1])
	}
	// Both sides set the group, so neither a kill nor the exec can come first.
	posix.setpgid(pid, pid)
	posix.close(pipe[1])
	posix.close(beside[1])
	defer posix.close(pipe[0])

	got := Taken{out = strings.builder_make(allocator)}
	got.tail.allocator, got.errors.allocator = allocator, allocator
	ending := Ending.Exited
	status: c.int
	started := time.tick_now()
	exited_at: time.Tick
	exited := false
	ended := [2]bool{false, !options.errors}
	loop: for {
		// One that is at its end is -1, and is not looked at.
		watch := [2]posix.pollfd{{fd = pipe[0], events = {.IN}}, {fd = beside[0], events = {.IN}}}
		if ended[0] {
			watch[0].fd = -1
		}
		if ended[1] {
			watch[1].fd = -1
		}
		if posix.poll(&watch[0], 2, POLL_MS) > 0 {
			for w, i in watch {
				if w.revents == {} {
					continue
				}
				chunk: [16384]byte
				n := posix.read(w.fd, &chunk[0], len(chunk))
				ended[i] = n == 0
				if n > 0 && !(take(&got, options, chunk[:n]) if i == 0 else take_error(&got, options, chunk[:n])) {
					ending = .Output_Limit
					break loop
				}
			}
			if ended == {true, true} {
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
	defer if options.whole && ending == .Exited {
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

	r := taken(&got)
	r.exit_code, r.ending = -1, ending
	if posix.WIFEXITED(status) {
		r.exit_code = int(posix.WEXITSTATUS(status))
	} else if posix.WIFSIGNALED(status) {
		r.exit_code = 128 + int(posix.WTERMSIG(status))
	}
	return r
}

// become is the child's half, between fork and exec: only async-signal-safe
// calls, because another thread may have held any lock when the fork happened.
@(private)
become :: proc "contextless" (argv, variables: [^]cstring, directory: cstring, change: bool, input, output, errors: posix.FD) -> ! {
	posix.setpgid(0, 0)
	// An ignored signal stays ignored across exec, and the host ignores SIGPIPE.
	posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
	posix.dup2(input, posix.STDIN_FILENO)
	posix.dup2(output, posix.STDOUT_FILENO)
	posix.dup2(errors, posix.STDERR_FILENO)
	if change && posix.chdir(directory) != .OK {
		message := "cannot enter the folder\n"
		posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
		posix._exit(126)
	}
	if variables != nil {
		environ = variables
	}
	posix.execvp(argv[0], argv)
	message := "command not found\n"
	posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
	posix._exit(127)
}

// attend runs a program on this terminal, as a shell does, and waits for it.
attend :: proc(argv: []string, directory: string) -> (exit_code: int, started: bool) {
	words := words_of(argv)
	folder := strings.clone_to_cstring(directory, context.temp_allocator)
	pid := posix.fork()
	if pid == 0 {
		posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
		posix.chdir(folder)
		posix.execvp(words[0], words)
		posix._exit(127)
	}
	if pid < 0 {
		return -1, false
	}
	status: c.int
	for posix.waitpid(pid, &status, {}) != pid && posix.errno() == .EINTR {
	}
	return int(posix.WEXITSTATUS(status)) if posix.WIFEXITED(status) else 128 + int(posix.WTERMSIG(status)), true
}

// detach starts a process that outlives this one: in a session of its own, so
// no terminal's signal reaches it, and the child of nobody here. It gets the
// three descriptors as its standard ones. false is that it did not start.
detach :: proc(argv: []string, directory: string, input, output, errors: sys.FD) -> bool {
	words := words_of(argv)
	folder := strings.clone_to_cstring(directory, context.temp_allocator)
	// An exec that works closes it with nothing said.
	failed: [2]posix.FD
	if posix.pipe(&failed) != .OK {
		return false
	}
	posix.fcntl(failed[0], .SETFD, posix.FD_CLOEXEC)
	posix.fcntl(failed[1], .SETFD, posix.FD_CLOEXEC)
	defer posix.close(failed[0])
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
		posix.execvp(words[0], words)
		no := byte(1)
		posix.write(failed[1], &no, 1)
		posix._exit(127)
	}
	posix.close(failed[1])
	if pid < 0 {
		return false
	}
	status: c.int
	for posix.waitpid(pid, &status, {}) != pid && posix.errno() == .EINTR {
	}
	no: byte
	n := posix.read(failed[0], &no, 1)
	for n < 0 && posix.errno() == .EINTR {
		n = posix.read(failed[0], &no, 1)
	}
	return n == 0
}
