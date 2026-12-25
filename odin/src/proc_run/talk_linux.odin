package proc_run

import "../sys"
import "core:c"
import "core:strings"
import "core:sys/posix"
import "core:time"

@(private)
Child :: posix.pid_t

// open starts a child to talk with, in a process group of its own. What it says
// on standard error goes to a file.
open :: proc(argv: []string, directory: string, errors: sys.FD) -> (p: Peer, ok: bool) {
	words := make([]cstring, len(argv) + 1, context.temp_allocator)
	for arg, i in argv {
		words[i] = strings.clone_to_cstring(arg, context.temp_allocator)
	}
	folder := strings.clone_to_cstring(directory, context.temp_allocator)
	theirs, to := sys.pipe() or_return
	from, their_out, piped := sys.pipe()
	if !piped {
		sys.close(theirs)
		sys.close(to)
		return
	}
	pid := posix.fork()
	if pid == 0 {
		become(raw_data(words), folder, true, theirs, their_out, errors)
	}
	sys.close(theirs)
	sys.close(their_out)
	if pid < 0 {
		sys.close(to)
		sys.close(from)
		return
	}
	posix.setpgid(pid, pid)
	return {to, from, pid}, true
}

// hear reads what the peer said, and waits for it no longer than the limit.
// n is 0 when nothing came, and ended when nothing will.
hear :: proc(p: Peer, into: []byte, limit: time.Duration) -> (n: int, ended: bool) {
	watch := posix.pollfd{fd = p.from, events = {.IN}}
	if posix.poll(&watch, 1, c.int(time.duration_milliseconds(limit))) <= 0 {
		return
	}
	n = sys.read(p.from, into)
	return max(n, 0), n <= 0
}

// hang_up ends the peer, and all that it started.
hang_up :: proc(p: Peer) {
	sys.close(p.to)
	status: c.int
	gone := false
	for began := time.tick_now(); !gone && time.tick_since(began) < LAST_WORDS; {
		if gone = posix.waitpid(p.child, &status, {.NOHANG}) == p.child; !gone {
			time.sleep(5 * time.Millisecond)
		}
	}
	posix.kill(-p.child, .SIGKILL)
	if !gone {
		posix.waitpid(p.child, &status, {})
	}
	sys.close(p.from)
}
