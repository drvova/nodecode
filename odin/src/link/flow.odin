package link

import "../http"
import "../sys"
import "../web"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:math/bits"
import "core:mem/virtual"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"

// Flow is one browser request that came down the line: for a page, or for the
// page's socket. Its thread owns it; Link.lock guards all that changes.
@(private)
Flow :: struct {
	l:                       ^Link,
	id:                      u32,
	arena:                   virtual.Arena,
	socket:                  bool,
	method, path, ip, place: string,
	headers:                 []http.Header,
	// The allowed browser it is of. Empty until that is known.
	browser:                 string,
	started:                 bool,
	// The other end is done with it, or must be: nothing more is sent.
	over:                    bool,
	// The gateway's end of a socket, -1 while there is none.
	fd:                      sys.FD,
	// What the browser said on it and the gateway has not been given.
	inbox:                   [dynamic]byte,
}

// A data frame: the flow as a big-endian number, a byte of flags, the bytes.
@(private)
FRAME_HEAD :: 5
@(private)
FRAME_TEXT :: 1
@(private)
FRAME_MORE :: 2
@(private)
FRAME_DATA :: 256 * 1024
@(private)
MAX_FLOWS :: 256
@(private)
MAX_INBOX :: 64 * 1024 * 1024
// How long one request waits for an ask to be answered. The page asks again.
@(private)
ASK_WAIT :: 25 * time.Second

@(private)
PAGES := #load_directory("page")

@(private)
on_open :: proc(l: ^Link, id: u32, text: string) {
	flow := new(Flow, runtime.heap_allocator())
	flow.l, flow.id, flow.fd = l, id, sys.NONE
	context.allocator = virtual.arena_allocator(&flow.arena)
	about, _ := wire.parse(text)
	flow.socket = wire.str(about, "kind") == "ws"
	flow.method, flow.path = wire.str(about, "method"), wire.str(about, "path")
	flow.ip, flow.place = wire.str(about, "ip"), wire.str(about, "place")
	pairs := wire.array(about, "headers")
	flow.headers = make([]http.Header, len(pairs))
	for pair, i in pairs {
		if both := wire.array(pair); len(both) == 2 {
			flow.headers[i] = {strings.to_lower(both[0].(string) or_else ""), both[1].(string) or_else ""}
		}
	}
	{
		sync.guard(&l.lock)
		if len(l.flows) < MAX_FLOWS && !(id in l.flows) {
			l.flows[id] = flow
			if flow.socket {
				start(flow)
			}
			return
		}
	}
	control(l.ws, id, "reset", "too many requests at once")
	free_flow(flow)
}

// on_data takes a piece of a message. A page takes no request with a body, so
// one that comes is let go.
@(private)
on_data :: proc(l: ^Link, id: u32, flags: byte, bytes: []byte) {
	sync.guard(&l.lock)
	flow := l.flows[id]
	if flow == nil || !flow.socket || flow.over {
		return
	}
	if len(flow.inbox) + len(bytes) > MAX_INBOX {
		end_flow(flow)
		return
	}
	at := len(flow.inbox)
	append(&flow.inbox, ..bytes)
	for &b in flow.inbox[at:] {
		if b == '\n' {
			b = ' '
		}
	}
	if flags & FRAME_MORE == 0 {
		append(&flow.inbox, '\n')
	}
	sync.cond_broadcast(&l.changed)
}

// on_end: a request is whole, or a browser closed its socket.
@(private)
on_end :: proc(l: ^Link, id: u32) {
	sync.guard(&l.lock)
	flow := l.flows[id]
	switch {
	case flow == nil:
	case flow.socket:
		delete_key(&l.flows, id)
		end_flow(flow)
	case !flow.started:
		start(flow)
	}
}

@(private)
on_reset :: proc(l: ^Link, id: u32) {
	sync.guard(&l.lock)
	if flow := l.flows[id]; flow != nil {
		delete_key(&l.flows, id)
		end_flow(flow)
	}
}

// start gives a flow its thread, which holds the line. The caller holds the lock.
@(private)
start :: proc(flow: ^Flow) {
	flow.started = true
	flow.l.holders += 1
	// The thread outlives the flow, so it is not kept in the flow's arena.
	context.allocator = runtime.heap_allocator()
	thread.create_and_start_with_poly_data(flow, run, runtime.default_context(), .Normal, true)
}

// end_flow has a flow's thread come to its end. One that has none is gone at
// once, so its number must be out of the flows by then or soon. The caller holds the lock.
@(private)
end_flow :: proc(flow: ^Flow) {
	sync.atomic_store(&flow.over, true)
	if flow.fd != sys.NONE {
		sys.hang_up(flow.fd)
	}
	sync.cond_broadcast(&flow.l.changed)
	if !flow.started {
		free_flow(flow)
	}
}

@(private)
free_flow :: proc(flow: ^Flow) {
	virtual.arena_destroy(&flow.arena)
	delete(flow.inbox)
	free(flow, runtime.heap_allocator())
}

@(private)
run :: proc(flow: ^Flow) {
	l := flow.l
	if flow.socket {
		bridge(flow)
	} else {
		fmt.eprintln("PROBE", time.now()._nsec / 1000000 % 1000000, "flow", flow.id)
		reply := answer(flow)
		fmt.eprintln("PROBE", time.now()._nsec / 1000000 % 1000000, "answered", flow.id, reply.status)
		if flow.method == "HEAD" {
			reply.body = ""
		}
		send_head(flow, reply.status, reply.headers)
		if reply.body != "" {
			send_data(flow, transmute([]byte)reply.body)
		}
	}
	fmt.eprintln("PROBE", time.now()._nsec / 1000000 % 1000000, "sent", flow.id)
	// Not under the lock: a slow line must not keep a person from cutting it.
	if forget(flow) {
		control(l.ws, flow.id, "end")
	}
	sync.guard(&l.lock)
	l.holders -= 1
	sync.cond_broadcast(&l.changed)
	free_flow(flow)
	free_all(context.temp_allocator)
}

// forget says whether the other end still counted on the flow.
@(private)
forget :: proc(flow: ^Flow) -> bool {
	sync.guard(&flow.l.lock)
	if flow.l.flows[flow.id] != flow {
		return false
	}
	delete_key(&flow.l.flows, flow.id)
	return true
}

@(private)
control :: proc(ws: ^http.Websocket, id: u32, kind: string, why := "") {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"t":"%s","s":%d`, kind, id)
	if why != "" {
		wire.str_member(&b, "why", why)
	}
	strings.write_byte(&b, '}')
	http.send_text(ws, strings.to_string(b))
}

@(private)
send_head :: proc(flow: ^Flow, status: int, headers: []http.Header = nil) {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"t":"head","s":%d,"status":%d,"headers":[`, flow.id, status)
	for h in headers {
		wire.comma(&b)
		strings.write_byte(&b, '[')
		wire.quote(&b, h.name)
		strings.write_byte(&b, ',')
		wire.quote(&b, h.value)
		strings.write_byte(&b, ']')
	}
	strings.write_string(&b, "]}")
	if !sync.atomic_load(&flow.over) {
		http.send_text(flow.l.ws, strings.to_string(b))
	}
}

// send_data sends a message in as many frames as it takes, so that others get
// their turn on the line between them.
@(private)
send_data :: proc(flow: ^Flow, bytes: []byte, text := false) -> bool {
	frame := make([]byte, FRAME_HEAD + min(len(bytes), FRAME_DATA))
	defer delete(frame)
	(^u32)(raw_data(frame))^ = bits.to_be_u32(flow.id)
	rest := bytes
	for {
		piece := rest[:min(len(rest), FRAME_DATA)]
		rest = rest[len(piece):]
		// Only a socket has messages for a frame to be a part of.
		frame[4] = (FRAME_TEXT if text else 0) | (FRAME_MORE if text && len(rest) > 0 else 0)
		copy(frame[FRAME_HEAD:], piece)
		if sync.atomic_load(&flow.over) || !http.send_binary(flow.l.ws, frame[:FRAME_HEAD + len(piece)]) {
			return false
		}
		if len(rest) == 0 {
			return true
		}
	}
}

// from_here says whether a page of this machine's own address asks. A browser
// sends its cookie along for other sites' pages too.
@(private)
from_here :: proc(flow: ^Flow) -> bool {
	sync.guard(&flow.l.lock)
	return flow.l.origin != "" && header(flow, "origin") == flow.l.origin
}

@(private)
header :: proc(flow: ^Flow, name: string) -> string {
	return web.header({headers = flow.headers}, name)
}

@(private)
known :: proc(flow: ^Flow) -> bool {
	// One hold of the lock for both, or a removal in between would miss the flow.
	sync.guard(&flow.l.lock)
	browser := allowed_browser(flow.l, header(flow, "cookie"))
	flow.browser = strings.clone(browser, virtual.arena_allocator(&flow.arena))
	return browser != ""
}

@(private)
answer :: proc(flow: ^Flow) -> web.Reply {
	path, _, query := strings.partition(flow.path, "?")
	is_known := known(flow)
	switch {
	case strings.has_prefix(path, "/_link/"):
		return pairing(flow, path, query, is_known)
	case !is_known && flow.method == "GET" && strings.contains(header(flow, "accept"), "text/html"):
		return {302, web.headers({"location", "/_link/pair"}), ""}
	case !is_known:
		return web.plain(401, "this browser is not allowed on this machine")
	case flow.method != "GET" && flow.method != "HEAD":
		return web.plain(405)
	}
	return web.page(path)
}

@(private)
pairing :: proc(flow: ^Flow, path, query: string, is_known: bool) -> web.Reply {
	name := path[len("/_link/"):]
	if name == "ask" {
		return asking(flow, query, is_known)
	}
	if name == "pair" {
		if is_known {
			return {302, web.headers({"location", "/web/"}), ""}
		}
		name = "pair.html"
	}
	for file in PAGES {
		if file.name == name && flow.method == "GET" {
			return web.document(name, string(file.data))
		}
	}
	return web.plain(404)
}

@(private)
asking :: proc(flow: ^Flow, query: string, is_known: bool) -> web.Reply {
	l := flow.l
	json :: proc(status: int, body: string, more: ..http.Header) -> web.Reply {
		all := make([dynamic]http.Header, context.temp_allocator)
		append(&all, http.Header{"content-type", "application/json"})
		append(&all, ..more)
		return {status, web.headers(..all[:]), body}
	}
	refused :: proc(status: int, message: string) -> web.Reply {
		b := strings.builder_make(context.temp_allocator)
		strings.write_string(&b, `{"error":{`)
		wire.str_member(&b, "message", message)
		strings.write_string(&b, "}}")
		return json(status, strings.to_string(b))
	}
	switch {
	case flow.method == "GET":
		state, cookie := await_ask(flow, strings.trim_prefix(query, "id="), ASK_WAIT)
		body := fmt.tprintf(`{{"state":"%v"}}`, state)
		if cookie != "" {
			return json(200, body, {"set-cookie", fmt.tprintf("%s=%s; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=31536000", COOKIE, cookie)})
		}
		return json(200, body)
	case flow.method != "POST":
		return refused(405, "GET or POST")
	case !from_here(flow):
		return refused(403, "the ask came from another page than this machine's")
	case is_known:
		return json(200, `{"state":"allowed"}`)
	}
	ask, problem := begin_ask(l, flow.ip, agent_name(header(flow, "user-agent")), place_name(flow.place))
	if problem != "" {
		return refused(429, problem)
	}
	machine: string
	{
		sync.guard(&l.lock)
		machine = strings.clone(l.machine, context.temp_allocator)
	}
	l.host.tell(l.host.data, fmt.tprintf("link: %s%s asks to open this machine. If its page shows %s, /link allow %s lets it in", agent_name(header(flow, "user-agent")), place_of(place_name(flow.place)), spoken(ask.code), ask.code), false)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "id", ask.id)
	wire.str_member(&b, "code", spoken(ask.code))
	wire.str_member(&b, "machine", machine)
	fmt.sbprintf(&b, `,"seconds":%d}}`, int(ASK_LIMIT / time.Second))
	return json(200, strings.to_string(b))
}

// bridge joins a page's socket to the gateway, a message a line each way.
@(private)
bridge :: proc(flow: ^Flow) {
	l := flow.l
	status := 101
	path, _, _ := strings.partition(flow.path, "?")
	near, far := sys.NONE, sys.NONE
	made: bool
	switch {
	case !known(flow):
		status = 401
	case !from_here(flow):
		status = 403
	case path != "/gateway":
		status = 404
	case:
		if near, far, made = sys.pair(); !made {
			status = 503
		}
	}
	if status != 101 {
		send_head(flow, status)
		forget(flow)
		return
	}
	{
		sync.guard(&l.lock)
		flow.fd = near
	}
	// Taken before the gateway's first line follows it.
	send_head(flow, 101)
	l.host.adopt(l.host.data, far)
	out := thread.create_and_start_with_poly_data(flow, proc(flow: ^Flow) {
		lines := sys.Lines{fd = flow.fd}
		for {
			line, ok := sys.next_line(&lines)
			if !ok || !send_data(flow, transmute([]byte)line, text = true) {
				break
			}
		}
		delete(lines.buffer)
		sync.guard(&flow.l.lock)
		end_flow(flow)
	}, runtime.default_context())
	for {
		said: [dynamic]byte
		{
			sync.guard(&l.lock)
			for len(flow.inbox) == 0 && !flow.over {
				sync.cond_wait(&l.changed, &l.lock)
			}
			if flow.over {
				sys.hang_up(flow.fd)
				break
			}
			said, flow.inbox = flow.inbox, nil
		}
		written := sys.write_all(flow.fd, string(said[:]))
		delete(said)
		if !written {
			sync.guard(&l.lock)
			end_flow(flow)
		}
	}
	thread.join(out)
	thread.destroy(out)
	sync.guard(&l.lock)
	sys.close(flow.fd)
	flow.fd = sys.NONE
}
