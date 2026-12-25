package gateway

import "../http"
import "../sys"
import "base:runtime"
import "core:strings"
import "core:sync"
import "core:thread"

// A client that falls this far behind is let go: it can attach again and be
// sent what it missed.
MAX_BEHIND :: 64 * 1024 * 1024

// Peer is one client's connection. Its commands are carried out on its reading
// thread, one after the other; what it is sent goes out on a thread of its own,
// so a client that does not read holds up nobody.
Peer :: struct {
	g:        ^Gateway,
	fd:       sys.FD,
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
	trace:    string,
	// The sessions it asked something beside, whose threads have yet to tell it.
	beside:   [dynamic]^Live,
}

@(private)
peer_start :: proc(g: ^Gateway, fd: sys.FD) {
	peer := new(Peer)
	peer.g, peer.fd = g, fd
	{
		sync.guard(&g.lock)
		append(&g.peers, peer)
		g.used = true
	}
	send(peer, hello(g))
	sys.apart(peer, peer_read)
}

@(private)
peer_read :: proc(peer: ^Peer) {
	writer := thread.create_and_start_with_poly_data(peer, peer_write, runtime.default_context())
	lines := sys.Lines{fd = peer.fd}
	for {
		free_all(context.temp_allocator)
		line, ok := sys.next_line(&lines)
		if !ok {
			break
		}
		if line = strings.trim_space(line); line != "" {
			peer.trace = strings.clone(line[:min(len(line), 160)], runtime.heap_allocator())
			obey(peer, line)
			peer.trace = strings.concatenate({"DONE ", peer.trace}, runtime.heap_allocator())
		}
	}
	peer.trace = "unfollow"
	unfollow(peer)
	peer.trace = "join"
	{
		sync.guard(&peer.lock)
		peer.over = true
		sync.cond_signal(&peer.more)
	}
	sys.hang_up(peer.fd)
	thread.join(writer)
	thread.destroy(writer)
	peer.trace = "beside"
	{
		sync.guard(&peer.lock)
		for live in peer.beside {
			http.stop(&live.beside)
		}
		for len(peer.beside) > 0 {
			sync.cond_wait(&peer.more, &peer.lock)
		}
	}
	sys.close(peer.fd)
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
	delete(peer.beside)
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
			ok = ok && sys.write_all(peer.fd, text)
			sync.guard(&peer.lock)
			peer.behind -= len(text)
			delete(text)
		}
		delete(batch)
		if !ok {
			// Its reading thread sees the end and takes the client out.
			sys.hang_up(peer.fd)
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
		sys.hang_up(peer.fd)
		return
	}
	append(&peer.outbox, strings.clone(text))
	peer.behind += len(text)
	sync.cond_signal(&peer.more)
}
