package programs

import "../sys"
import win "core:sys/windows"
import "core:time"

@(private)
Child :: sys.Process

// open starts a child to talk with, in a job of its own. What it says on
// standard error goes to a file.
open :: proc(argv: []string, directory: string, errors: sys.FD) -> (p: Peer, ok: bool) {
	theirs, to := sys.pipe() or_return
	defer sys.close(theirs)
	from, their_out, piped := sys.pipe()
	if !piped {
		sys.close(to)
		return
	}
	defer sys.close(their_out)
	child, problem := sys.start(argv, directory, {theirs, their_out, errors}, {.In_A_Job, .Apart})
	if problem != "" {
		delete(problem)
		sys.close(to)
		sys.close(from)
		return
	}
	return {to, from, child}, true
}

// hear reads what the peer said, and waits for it no longer than the limit.
// n is 0 when nothing came, and ended when nothing will.
hear :: proc(p: Peer, into: []byte, limit: time.Duration) -> (n: int, ended: bool) {
	pipe, _ := sys.handle_of(p.from)
	began := time.tick_now()
	for {
		there: u32
		if !win.PeekNamedPipe(pipe, nil, 0, nil, &there, nil) {
			return 0, true
		}
		if there > 0 {
			n = sys.read(p.from, into)
			return max(n, 0), n <= 0
		}
		if time.tick_since(began) >= limit {
			return
		}
		time.sleep(LOOK_AGAIN)
	}
}

// hang_up ends the peer, and all that it started.
hang_up :: proc(p: Peer) {
	sys.close(p.to)
	win.WaitForSingleObject(p.child.handle, win.DWORD(time.duration_milliseconds(LAST_WORDS)))
	sys.end_job(p.child, KILLED)
	sys.let_go(p.child)
	sys.close(p.from)
}
