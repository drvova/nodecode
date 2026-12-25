package inspect

import "core:c"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sys/posix"
import "core:time"

// program_path looks along the PATH, and never in the folder nodecode stands in.
program_path :: proc(name: string) -> (path: string, found: bool) {
	list := os.get_env("PATH", context.temp_allocator)
	for folder in strings.split_iterator(&list, ":") {
		path = fmt.tprintf("%s/%s", folder, name)
		if strings.has_prefix(folder, "/") && !os.is_directory(path) && posix.access(strings.clone_to_cstring(path, context.temp_allocator), {.X_OK}) == .OK {
			return path, true
		}
	}
	return "", false
}

// perform runs a job in a process group of its own, which ends whole when its
// time is up or the cell is turned off.
perform :: proc(job: ^Job) {
	words :: proc(list: []string) -> [^]cstring {
		all := make([]cstring, len(list) + 1, context.temp_allocator)
		for each, i in list {
			all[i] = strings.clone_to_cstring(each, context.temp_allocator)
		}
		return raw_data(all)
	}
	argv, envp := words(job.argv), words(job.environment)
	directory := strings.clone_to_cstring(job.directory, context.temp_allocator)
	pipe: [2]posix.FD
	if posix.pipe(&pipe) != .OK {
		job.problem = "it could not be started"
		return
	}
	defer posix.close(pipe[0])
	for end in pipe {
		posix.fcntl(end, .SETFD, posix.FD_CLOEXEC)
	}
	pid := posix.fork()
	if pid == 0 {
		become(argv, envp, directory, pipe[1])
	}
	posix.close(pipe[1])
	if pid < 0 {
		job.problem = "it could not be started"
		return
	}
	// Both sides set the group, so that a kill cannot come before it.
	posix.setpgid(pid, pid)

	status: c.int
	exited, open := false, true
	began := time.tick_now()
	exited_at: time.Tick
	for job.problem == "" && !(exited && !open) {
		watched := posix.pollfd{fd = pipe[0] if open else -1, events = {.IN}}
		if posix.poll(&watched, 1, 20) > 0 {
			chunk: [16384]byte
			if n := posix.read(pipe[0], &chunk[0], len(chunk)); n > 0 {
				append(&job.output, ..chunk[:n])
			} else {
				open = false
			}
		} else if exited && time.tick_since(exited_at) > 100 * time.Millisecond {
			// Something it left behind holds the pipe.
			break
		}
		if !exited && posix.waitpid(pid, &status, {.NOHANG}) == pid {
			exited, exited_at = true, time.tick_now()
		}
		job.problem = overdue(job, began)
	}
	// All of it: what a job leaves behind is not to outlive it.
	posix.kill(-pid, .SIGKILL)
	if !exited {
		posix.waitpid(pid, &status, {})
	}
	job.code = int(posix.WEXITSTATUS(status)) if posix.WIFEXITED(status) else 128 + int(posix.WTERMSIG(status))
}

// become is the child's half, between fork and exec: only calls that are safe
// there, as another thread may have held any lock when the fork happened.
become :: proc "contextless" (argv, envp: [^]cstring, directory: cstring, output: posix.FD) -> ! {
	posix.setpgid(0, 0)
	// nodecode ignores it, and what is ignored stays so across exec.
	posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
	posix.dup2(posix.open("/dev/null", {.RDWR}), posix.STDIN_FILENO)
	posix.dup2(output, posix.STDOUT_FILENO)
	posix.dup2(output, posix.STDERR_FILENO)
	if posix.chdir(directory) == .OK {
		posix.execve(argv[0], argv, envp)
	}
	posix._exit(126)
}
