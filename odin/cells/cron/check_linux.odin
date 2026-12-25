package cron

import "core:c"
import "core:strings"
import "core:sys/posix"
import "core:time"

// perform runs a check through sh, in a process group of its own, which ends whole when
// its time is up or the cell is turned off.
perform :: proc(check: ^Check) {
	line := strings.clone_to_cstring(check.command, context.temp_allocator)
	folder := strings.clone_to_cstring(check.folder, context.temp_allocator)
	argv := [4]cstring{"sh", "-c", line, nil}
	output := posix.open(strings.clone_to_cstring(check.output, context.temp_allocator), {.WRONLY, .CREAT, .TRUNC, .CLOEXEC}, {.IRUSR, .IWUSR})
	if output < 0 {
		check.problem = "could not be started"
		return
	}
	defer posix.close(output)
	pid := posix.fork()
	if pid == 0 {
		// Only what is safe between fork and exec: another thread may have held any lock.
		posix.setpgid(0, 0)
		posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
		posix.dup2(posix.open("/dev/null", {}), posix.STDIN_FILENO)
		posix.dup2(output, posix.STDOUT_FILENO)
		posix.dup2(output, posix.STDERR_FILENO)
		if posix.chdir(folder) != .OK {
			message := "its folder is not there\n"
			posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
			posix._exit(126)
		}
		posix.execvp(argv[0], raw_data(argv[:]))
		posix._exit(127)
	}
	if pid < 0 {
		check.problem = "could not be started"
		return
	}
	// Both sides set the group, so that a kill cannot come before it.
	posix.setpgid(pid, pid)
	began := time.tick_now()
	status: c.int
	for posix.waitpid(pid, &status, {.NOHANG}) != pid {
		if check.problem = overdue(check, began); check.problem != "" {
			posix.kill(-pid, .SIGKILL)
			posix.waitpid(pid, &status, {})
			return
		}
		free_all(context.temp_allocator)
		time.sleep(10 * time.Millisecond)
	}
	check.code = int(posix.WEXITSTATUS(status)) if posix.WIFEXITED(status) else 128 + int(posix.WTERMSIG(status))
}
