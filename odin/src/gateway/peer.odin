package gateway

import "base:runtime"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:thread"

// A client that falls this far behind is let go: it can attach again and be
// sent what it missed.
MAX_BEHIND :: 64 * 1024 * 1024
MAX_LINE :: 64 * 1024 * 1024

// Peer is one client's connection. Its commands are carried out on its reading
// thread, one after the other; what it is sent goes out on a thread of its own,
// so a client that does not read holds up nobody.
Peer :: struct {
	g:        ^Gateway,
	fd:       posix.FD,
	// The sessions it follows. The reading thread's own.
	follows:  [dynamic]^Live,
	// It puts questions to a person. Guarded by Gateway.lock.
	answers:  bool,

	// Guards the rest.
	lock:     sync.Mutex,
	more:     sync.Cond,
	outbox:   [dynamic]string,
	behind:   int,
	over:     bool,
}

@(private)
peer_start :: proc(g: ^Gateway, fd: posix.FD) {
	peer := new(Peer)
	peer.g, peer.fd = g, fd
	{
		sync.guard(&g.lock)
		append(&g.peers, peer)
		g.used = true
	}
	send(peer, hello(g))
	thread.create_and_start_with_poly_data(peer, peer_read, runtime.default_context(), .Normal, true)
}

@(private)
peer_read :: proc(peer: ^Peer) {
	writer := thread.create_and_start_with_poly_data(peer, peer_write, runtime.default_context())
	lines := Lines{fd = peer.fd}
	for {
		free_all(context.temp_allocator)
		line, ok := next_line(&lines)
		if !ok {
			break
		}
		if line = strings.trim_space(line); line != "" {
			obey(peer, line)
		}
	}
	unfollow(peer)
	{
		sync.guard(&peer.lock)
		peer.over = true
		sync.cond_signal(&peer.more)
	}
	posix.shutdown(peer.fd, .RDWR)
	thread.join(writer)
	thread.destroy(writer)
	posix.close(peer.fd)
	delete(lines.buffer)
	g := peer.g
	{
		sync.guard(&g.lock)
		for other, i in g.peers {
			if other == peer {
				unordered_remove(&g.peers, i)
				break
			}
		}
	}
	for text in peer.outbox {
		delete(text)
	}
	delete(peer.outbox)
	delete(peer.follows)
	free(peer)
	nudge(g)
}

@(private)
peer_write :: proc(peer: ^Peer) {
	for {
		batch: [dynamic]string
		{
			sync.guard(&peer.lock)
			for len(peer.outbox) == 0 && !peer.over {
				sync.cond_wait(&peer.more, &peer.lock)
			}
			if peer.over {
				return
			}
			batch, peer.outbox = peer.outbox, nil
		}
		ok := true
		for text in batch {
			ok = ok && write_all(peer.fd, text)
			sync.guard(&peer.lock)
			peer.behind -= len(text)
			delete(text)
		}
		delete(batch)
		if !ok {
			// Its reading thread sees the end and takes the client out.
			posix.shutdown(peer.fd, .RDWR)
			return
		}
	}
}

// send queues whole lines for a client. It never waits.
@(private)
send :: proc(peer: ^Peer, text: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&peer.lock)
	if peer.over {
		return
	}
	// One text may be larger, or a long session could not be shown at all.
	if peer.behind > MAX_BEHIND {
		peer.over = true
		sync.cond_signal(&peer.more)
		posix.shutdown(peer.fd, .RDWR)
		return
	}
	append(&peer.outbox, strings.clone(text))
	peer.behind += len(text)
	sync.cond_signal(&peer.more)
}

write_all :: proc(fd: posix.FD, text: string) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n := posix.write(fd, raw_data(rest), len(rest))
		if n < 0 && posix.errno() == .EINTR {
			continue
		}
		if n <= 0 {
			return false
		}
		rest = rest[n:]
	}
	return true
}

// Lines reads a descriptor line by line.
Lines :: struct {
	fd:         posix.FD,
	buffer:     [dynamic]byte,
	start, end: int,
}

// next_line is good until the next call. false is the end, or a line past MAX_LINE.
next_line :: proc(l: ^Lines) -> (line: string, ok: bool) {
	looked := l.start
	for {
		for i in looked ..< l.end {
			if l.buffer[i] == '\n' {
				line = string(l.buffer[l.start:i])
				l.start = i + 1
				return line, true
			}
		}
		looked = l.end
		if l.start > 0 {
			copy(l.buffer[:], l.buffer[l.start:l.end])
			looked -= l.start
			l.end -= l.start
			l.start = 0
		}
		if l.end == len(l.buffer) {
			if l.end >= MAX_LINE {
				return "", false
			}
			resize(&l.buffer, max(65536, 2 * len(l.buffer)))
		}
		n := posix.read(l.fd, &l.buffer[l.end], len(l.buffer[l.end:]))
		if n < 0 && posix.errno() == .EINTR {
			continue
		}
		if n <= 0 {
			if l.end > l.start {
				// A last line without its end, as a file or a careless program leaves it.
				line = string(l.buffer[l.start:l.end])
				l.start, l.end = 0, 0
				return line, true
			}
			return "", false
		}
		l.end += int(n)
	}
}
