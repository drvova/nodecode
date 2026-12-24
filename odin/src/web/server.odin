// web is the organism's page for a browser: a small server on this machine's
// loopback address that hands out the page and joins its WebSocket to the
// gateway. The page speaks the gateway's own protocol, a message a line, so
// there is no other interface to it.
//
// Loopback is open to every account and every site a browser shows, so a
// request must name this server as its host and its origin, and a socket must
// first give the token, which only the link holds.
package web

import "../home"
import "../http"
import "../wire"
import "base:runtime"
import "core:crypto"
import "core:encoding/hex"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:thread"
import "core:time"

// How long a browser has for its request, and a page for its token.
PATIENCE :: 10 * time.Second
MAX_VISITS :: 128

// Host is the gateway: it takes a connected socket as a client.
Host :: struct {
	data:  rawptr,
	adopt: proc(data: rawptr, fd: posix.FD),
}

Server :: struct {
	host:     Host,
	// Where the port and the token are kept while the page is on, so that a
	// link outlives the process.
	file:     string,

	// Guards the rest.
	lock:     sync.Mutex,
	on:       bool,
	port:     int,
	token:    string,
	listener: posix.FD,
	taker:    ^thread.Thread,
	visits:   [dynamic]posix.FD,
}

// resume opens the page again when an earlier process left it on.
resume :: proc(s: ^Server) -> (problem: string) {
	if os.exists(s.file) {
		problem = open(s)
	}
	return
}

// open begins to serve, on the port it had if that is free.
open :: proc(s: ^Server) -> (problem: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&s.lock)
	if s.on {
		return ""
	}
	data, _ := os.read_entire_file(s.file, context.temp_allocator)
	kept, _ := wire.parse(string(data), false, context.temp_allocator)
	port := wire.integer(kept, "port")
	token := wire.str(kept, "token")
	if len(token) != 64 {
		token = new_token()
	}
	listener: net.TCP_Socket
	err: net.Network_Error = net.Bind_Error.Address_In_Use
	if port > 0 && port < 65536 {
		listener, err = net.listen_tcp({net.IP4_Loopback, port}, 64)
	}
	if err != nil {
		if listener, err = net.listen_tcp({net.IP4_Loopback, 0}, 64); err != nil {
			return fmt.aprintf("no port of this machine can be opened: %v", err)
		}
	}
	at, _ := net.bound_endpoint(listener)
	if at.port != port || token != wire.str(kept, "token") {
		if problem = home.write_private(s.file, fmt.tprintf(`{{"port":%d,"token":"%s"}}`, at.port, token)); problem != "" {
			net.close(listener)
			return
		}
	}
	s.listener, s.port = posix.FD(listener), at.port
	posix.fcntl(s.listener, .SETFD, posix.FD_CLOEXEC)
	delete(s.token)
	s.token = strings.clone(token)
	sync.atomic_store(&s.on, true)
	s.taker = thread.create_and_start_with_poly_data(s, take, runtime.default_context())
	return ""
}

// close ends the page, those that are open included. Its links are void from then on.
close :: proc(s: ^Server) -> (was: bool, problem: string) {
	sync.guard(&s.lock)
	if err := os.remove(s.file); err != nil && os.exists(s.file) {
		problem = fmt.aprintf("%s cannot be removed: %v", s.file, err)
	}
	if !s.on {
		return
	}
	sync.atomic_store(&s.on, false)
	taker := s.taker
	sync.unlock(&s.lock)
	thread.join(taker)
	thread.destroy(taker)
	sync.lock(&s.lock)
	for fd in s.visits {
		posix.shutdown(fd, .RDWR)
	}
	return true, problem
}

// address is the page's link for a person who works in a folder. What is behind
// the # stays in the browser. It is empty while the page is off.
address :: proc(s: ^Server, folder: string, allocator := context.allocator) -> string {
	sync.guard(&s.lock)
	if !s.on {
		return ""
	}
	where_ := ""
	if folder != "" {
		where_ = fmt.tprintf("&in=%s", net.percent_encode(folder, context.temp_allocator))
	}
	return fmt.aprintf("http://127.0.0.1:%d/web/#t=%s%s", s.port, s.token, where_, allocator = allocator)
}

@(private)
new_token :: proc() -> string {
	raw: [32]byte
	crypto.rand_bytes(raw[:])
	return string(hex.encode(raw[:], context.temp_allocator))
}

@(private)
Visit :: struct {
	s:  ^Server,
	fd: posix.FD,
}

@(private)
take :: proc(s: ^Server) {
	for sync.atomic_load(&s.on) {
		watch := posix.pollfd{fd = s.listener, events = {.IN}}
		if posix.poll(&watch, 1, 200) <= 0 {
			continue
		}
		fd := posix.accept(s.listener, nil, nil)
		if fd == -1 {
			time.sleep(50 * time.Millisecond)
			continue
		}
		posix.fcntl(fd, .SETFD, posix.FD_CLOEXEC)
		sync.guard(&s.lock)
		if len(s.visits) >= MAX_VISITS {
			posix.close(fd)
			continue
		}
		append(&s.visits, fd)
		thread.create_and_start_with_poly_data(Visit{s, fd}, visit, runtime.default_context(), .Normal, true)
	}
	posix.close(s.listener)
}

@(private)
visit :: proc(v: Visit) {
	defer free_all(context.temp_allocator)
	ws := new(http.Websocket)
	defer free(ws)
	fd := v.fd
	ws.data = &fd
	ws.receive = proc(data: rawptr, into: []byte) -> int {
		for {
			n := posix.recv((^posix.FD)(data)^, raw_data(into), len(into), {})
			if n >= 0 || posix.errno() != .EINTR {
				return int(max(n, 0))
			}
		}
	}
	ws.transmit = proc(data: rawptr, bytes: []byte) -> bool {
		return wire.write_all((^posix.FD)(data)^, string(bytes))
	}
	patience(fd, PATIENCE)
	if upgraded := serve(v.s, ws); upgraded {
		join(v.s, ws, fd)
	}
	sync.guard(&v.s.lock)
	for other, i in v.s.visits {
		if other == fd {
			unordered_remove(&v.s.visits, i)
			break
		}
	}
	posix.shutdown(fd, .WR)
	posix.close(fd)
}

@(private)
patience :: proc(fd: posix.FD, limit: time.Duration) {
	_ = net.set_option(net.TCP_Socket(fd), .Receive_Timeout, limit)
}

// Request is the head of a browser's request. Header names are in lower case.
Request :: struct {
	method, path: string,
	headers:      []http.Header,
}

header :: proc(r: Request, name: string) -> string {
	for h in r.headers {
		if h.name == name {
			return h.value
		}
	}
	return ""
}

@(private)
read_request :: proc(ws: ^http.Websocket) -> (r: Request, status: int) {
	end := -1
	for end < 0 {
		if ws.end == len(ws.buffer) {
			return {}, 431
		}
		if !http.read_ahead(ws) {
			return {}, 0
		}
		end = strings.index(string(ws.buffer[:ws.end]), "\r\n\r\n")
	}
	text := strings.clone(string(ws.buffer[:end]), context.temp_allocator)
	ws.start = end + 4
	line, _ := strings.split_lines_iterator(&text)
	words := strings.split(line, " ", context.temp_allocator)
	if len(words) != 3 || !strings.has_prefix(words[1], "/") || !strings.has_prefix(words[2], "HTTP/1.") {
		return {}, 400
	}
	r.method, r.path = words[0], words[1]
	headers := make([dynamic]http.Header, context.temp_allocator)
	for field in strings.split_lines_iterator(&text) {
		name, colon, value := strings.partition(field, ":")
		if colon == "" {
			return {}, 400
		}
		append(&headers, http.Header{strings.to_lower(name, context.temp_allocator), strings.trim_space(value)})
	}
	r.headers = headers[:]
	return r, 200
}

// serve answers a request. true when it was for a socket, which it now is.
@(private)
serve :: proc(s: ^Server, ws: ^http.Websocket) -> (upgraded: bool) {
	r, status := read_request(ws)
	if status == 0 {
		return
	}
	host := header(r, "host")
	switch {
	case status != 200:
	case host != fmt.tprintf("127.0.0.1:%d", s.port) && host != fmt.tprintf("localhost:%d", s.port):
		// A site can give its own name this address.
		status = 403
	case r.path == "/gateway":
		origin := header(r, "origin")
		key := header(r, "sec-websocket-key")
		switch {
		case origin != "" && origin != fmt.tprintf("http://%s", host):
			status = 403
		case r.method != "GET", !strings.equal_fold(header(r, "upgrade"), "websocket"), header(r, "sec-websocket-version") != "13", key == "":
			status = 400
		case:
			taken := fmt.tprintf("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n", http.websocket_accept(key))
			return ws.transmit(ws.data, transmute([]byte)taken)
		}
	case r.method != "GET" && r.method != "HEAD":
		status = 405
	}
	reply := page(r.path) if status == 200 else plain(status)
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "HTTP/1.1 %d \r\nContent-Length: %d\r\nConnection: close\r\n", reply.status, len(reply.body))
	for h in reply.headers {
		fmt.sbprintf(&b, "%s: %s\r\n", h.name, h.value)
	}
	strings.write_string(&b, "\r\n")
	if ws.transmit(ws.data, b.buf[:]) && r.method != "HEAD" {
		ws.transmit(ws.data, transmute([]byte)reply.body)
	}
	return false
}

// join makes a socket that gives the token a client of the gateway, until either ends.
@(private)
join :: proc(s: ^Server, ws: ^http.Websocket, fd: posix.FD) {
	said: [dynamic]byte
	defer delete(said)
	if http.next_message(ws, &said, 4096) != .Text || !admitted(s, string(said[:])) {
		http.send_text(ws, `{"sequence":0,"payload":{"type":"sync_protocol_error","code":"unauthorized","message":"the link is not, or no longer, this page's","permanent":true}}`)
		http.say_goodbye(ws)
		return
	}
	patience(fd, 0)
	pair: [2]posix.FD
	if posix.socketpair(.UNIX, .STREAM, .IP, &pair) != .OK {
		return
	}
	for end in pair {
		posix.fcntl(end, .SETFD, posix.FD_CLOEXEC)
	}
	s.host.adopt(s.host.data, pair[0])
	Way :: struct {
		ws:       ^http.Websocket,
		from, to: posix.FD,
	}
	out := thread.create_and_start_with_poly_data(Way{ws, pair[1], fd}, proc(way: Way) {
		lines := wire.Lines{fd = way.from}
		for {
			line, ok := wire.next_line(&lines)
			if !ok || !http.send_text(way.ws, line) {
				break
			}
		}
		delete(lines.buffer)
		posix.shutdown(way.to, .RDWR)
	}, runtime.default_context())
	for http.next_message(ws, &said) == .Text {
		if !wire.write_all(pair[1], as_line(&said)) {
			break
		}
	}
	posix.shutdown(pair[1], .RDWR)
	thread.join(out)
	thread.destroy(out)
	posix.close(pair[1])
}

// as_line makes a message one line. JSON has a line break only where a space does as well.
as_line :: proc(message: ^[dynamic]byte) -> string {
	for &b in message {
		if b == '\n' {
			b = ' '
		}
	}
	append(message, '\n')
	return string(message[:])
}

@(private)
admitted :: proc(s: ^Server, message: string) -> bool {
	value, ok := wire.parse(message, false, context.temp_allocator)
	token := wire.str(value, "token")
	sync.guard(&s.lock)
	return ok && s.on && wire.str(value, "type") == "gateway_connect" && crypto.compare_constant_time(transmute([]byte)token, transmute([]byte)s.token) == 1
}
