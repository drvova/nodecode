package cyber_security

import "core:c"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:time"

Lookup :: enum {
	Missing,
	Found,
	Script,
}

// program_path looks along the PATH and, unlike core:os, never in the folder
// nodecode stands in.
program_path :: proc(name: string) -> (path: string, how: Lookup) {
	list := os.get_env("PATH", context.temp_allocator)
	for folder in strings.split_iterator(&list, ":") {
		if !strings.has_prefix(folder, "/") {
			continue
		}
		path = fmt.tprintf("%s/%s", folder, name)
		if !os.is_directory(path) && posix.access(strings.clone_to_cstring(path, context.temp_allocator), {.X_OK}) == .OK {
			return path, .Found
		}
	}
	return "", .Missing
}

// perform runs a job's words in a process group of their own, which ends whole
// when the time is up or the cell is turned off.
perform :: proc(job: ^Job) {
	argv := make([]cstring, len(job.argv) + 1, context.temp_allocator)
	for word, i in job.argv {
		argv[i] = strings.clone_to_cstring(word, context.temp_allocator)
	}
	directory := strings.clone_to_cstring(job.directory, context.temp_allocator)
	pipes: [2][2]posix.FD
	for &pipe, i in pipes {
		if posix.pipe(&pipe) != .OK {
			if i == 1 {
				posix.close(pipes[0][0])
				posix.close(pipes[0][1])
			}
			job.problem = "it could not be started"
			return
		}
		for end in pipe {
			posix.fcntl(end, .SETFD, posix.FD_CLOEXEC)
		}
	}
	defer for pipe in pipes {
		posix.close(pipe[0])
	}
	pid := posix.fork()
	if pid == 0 {
		become(raw_data(argv), directory, pipes[0][1], pipes[1][1])
	}
	for pipe in pipes {
		posix.close(pipe[1])
	}
	if pid < 0 {
		job.problem = "it could not be started"
		return
	}
	// Both sides set the group, so that a kill cannot come before it.
	posix.setpgid(pid, pid)

	status: c.int
	exited := false
	began := time.tick_now()
	exited_at: time.Tick
	open := [2]bool{true, true}
	for !exited || open[0] || open[1] {
		watched: [2]posix.pollfd
		for is_open, i in open {
			watched[i] = {fd = pipes[i][0] if is_open else -1, events = {.IN}}
		}
		if posix.poll(&watched[0], 2, 20 if open[0] || open[1] else 2) > 0 {
			for w, i in watched {
				if w.revents == {} {
					continue
				}
				chunk: [16384]byte
				n := posix.read(pipes[i][0], &chunk[0], len(chunk))
				if n <= 0 {
					open[i] = false
				} else if i == 0 {
					append(&job.output, ..chunk[:n])
				} else {
					append(&job.errors, ..chunk[:n])
				}
			}
		} else if exited && time.tick_since(exited_at) > 100 * time.Millisecond {
			// Something it left behind holds the pipe.
			break
		}
		if !exited && posix.waitpid(pid, &status, {.NOHANG}) == pid {
			exited, exited_at = true, time.tick_now()
		}
		switch {
		case sync.atomic_load(&ended):
			job.problem = "the cell was turned off"
		case time.tick_since(began) > job.limit:
			job.problem = "it took too long"
		case len(job.output) + len(job.errors) > OUTPUT_LIMIT:
			job.problem = "it printed too much"
		}
		if job.problem != "" {
			break
		}
	}
	if !exited || open[0] || open[1] {
		posix.kill(-pid, .SIGKILL)
	}
	if !exited {
		posix.waitpid(pid, &status, {})
	}
	job.code = int(posix.WEXITSTATUS(status)) if posix.WIFEXITED(status) else 128 + int(posix.WTERMSIG(status))
}

// become is the child's half, between fork and exec: only calls that are safe
// there, as another thread may have held any lock when the fork happened.
become :: proc "contextless" (argv: [^]cstring, directory: cstring, output, errors: posix.FD) -> ! {
	posix.setpgid(0, 0)
	// nodecode ignores it, and what is ignored stays so across exec.
	posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
	posix.dup2(posix.open("/dev/null", {.RDWR}), posix.STDIN_FILENO)
	posix.dup2(output, posix.STDOUT_FILENO)
	posix.dup2(errors, posix.STDERR_FILENO)
	if posix.chdir(directory) == .OK {
		posix.execv(argv[0], argv)
	}
	posix._exit(126)
}
