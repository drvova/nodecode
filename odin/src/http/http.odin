// http is the client a provider request goes through: HTTP/1.1, or HTTP/2 where it
// is asked for, over TLS 1.3, one connection per request, the body handed over as it
// arrives. Compression is never offered, since a stream is read as it comes.
package http

import "../sys"
import "core:crypto/tls"
import "core:encoding/base64"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

Header :: struct {
	name, value: string,
}

Request :: struct {
	method:  string,
	url:     string,
	headers: []Header,
	body:    string,
	// A proxy for this request alone. Empty reads HTTPS_PROXY, HTTP_PROXY and NO_PROXY.
	proxy:   string,
	// How long the peer may stay silent.
	idle:    time.Duration,
	// Receives the body of a 2xx answer, piece by piece. Returning false ends the request.
	on_body: proc(data: rawptr, piece: []byte) -> bool,
	data:    rawptr,
	// Ends the request from another thread; nil when nothing will.
	cancel:  ^Cancel,
	// Asks for a WebSocket in place of an answer. open_websocket sets it.
	upgrade: bool,
	// Speaks HTTP/2, which the peer must know. The answer's trailers are put to its
	// headers.
	h2:      bool,
}

Failure :: enum {
	None,
	Bad_Url,
	Connect,
	Proxy,
	Tls,
	Send,
	// The connection ended, or went silent, before the answer was whole.
	Cut,
	Bad_Answer,
	Cancelled,
}

Response :: struct {
	status:  int,
	headers: [dynamic]Header,
	// Only of an answer that is not 2xx, and at most MAX_ERROR_BODY of it.
	body:    string,
	failure: Failure,
	detail:  string,
}

MAX_HEAD :: 64 * 1024
MAX_ERROR_BODY :: 64 * 1024

// Cancel stops one conversation: the request it has in flight, and whatever
// else watches `stopped`, which is read and written atomically.
Cancel :: struct {
	stopped: bool,
	// Guards the descriptor's number, which another connection gets once it is closed.
	lock:    sync.Mutex,
	fd:      sys.FD,
	busy:    bool,
}

stop :: proc(c: ^Cancel) {
	sync.guard(&c.lock)
	sync.atomic_store(&c.stopped, true)
	if c.busy {
		sys.hang_up(c.fd)
	}
}

// cut ends the request in flight and lets the turn go on: it fails as one whose
// peer went silent.
cut :: proc(c: ^Cancel) {
	sync.guard(&c.lock)
	if c.busy {
		sys.hang_up(c.fd)
	}
}

// ready forgets an earlier stop. A turn calls it once, before its first request.
ready :: proc(c: ^Cancel) {
	sync.atomic_store(&c.stopped, false)
}

is_stopped :: proc "contextless" (c: ^Cancel) -> bool {
	return c != nil && sync.atomic_load(&c.stopped)
}

@(private)
on_descriptor :: proc(c: ^Cancel, fd: sys.FD, busy: bool) {
	if c != nil {
		sync.guard(&c.lock)
		c.fd, c.busy = fd, busy
	}
}

Url :: struct {
	secure:     bool,
	host, path: string,
	port:       int,
	user:       string,
}

parse_url :: proc(text: string) -> (url: Url, ok: bool) {
	scheme, mark, rest := strings.partition(text, "://")
	if mark == "" {
		return {}, false
	}
	switch strings.to_lower(scheme, context.temp_allocator) {
	case "https":
		url.secure, url.port = true, 443
	case "http":
		url.port = 80
	case:
		return {}, false
	}
	slash := strings.index_any(rest, "/?#")
	authority := rest if slash < 0 else rest[:slash]
	// The fragment is the reader's own, and goes to nobody.
	url.path, _, _ = strings.partition("" if slash < 0 else rest[slash:], "#")
	if !strings.has_prefix(url.path, "/") {
		url.path = strings.concatenate({"/", url.path}, context.temp_allocator)
	}
	if at := strings.last_index_byte(authority, '@'); at >= 0 {
		url.user, authority = authority[:at], authority[at + 1:]
	}
	url.host = authority
	colon := strings.last_index_byte(authority, ':')
	if colon >= 0 && strings.index_byte(authority[colon:], ']') < 0 {
		url.host = authority[:colon]
		port, is_number := strconv.parse_int(authority[colon + 1:], 10)
		if !is_number || port < 1 || port > 65535 {
			return {}, false
		}
		url.port = port
	}
	url.host = strings.trim_suffix(strings.trim_prefix(url.host, "["), "]")
	return url, url.host != "" && !strings.contains_any(text, " \r\n")
}

@(private)
Connection :: struct {
	tcp:    net.TCP_Socket,
	open:   bool,
	secure: bool,
	host:   string,
	tls:    tls.Socket,
	buffer: [16384]byte,
	start, end: int,
}

@(private)
receive :: proc(c: ^Connection) -> bool {
	if c.start < c.end {
		return true
	}
	c.start, c.end = 0, 0
	n: int
	if c.secure {
		err: tls.Error
		n, err = tls.recv(&c.tls, c.buffer[:])
	} else {
		n, _ = net.recv_tcp(c.tcp, c.buffer[:])
	}
	c.end = max(n, 0)
	return c.end > 0
}

@(private)
send_all :: proc(c: ^Connection, text: string) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n: int
		if c.secure {
			err: tls.Error
			n, err = tls.send(&c.tls, rest)
			if err != nil {
				return false
			}
		} else {
			err: net.TCP_Send_Error
			n, err = net.send_tcp(c.tcp, rest)
			if err != nil {
				return false
			}
		}
		if n <= 0 {
			return false
		}
		rest = rest[n:]
	}
	return true
}

// read_line returns a line without its CRLF, from the temp allocator.
@(private)
read_line :: proc(c: ^Connection, limit := MAX_HEAD) -> (line: string, ok: bool) {
	b := strings.builder_make(context.temp_allocator)
	for strings.builder_len(b) <= limit {
		if !receive(c) {
			return "", false
		}
		ch := c.buffer[c.start]
		c.start += 1
		if ch == '\n' {
			return strings.trim_suffix(strings.to_string(b), "\r"), true
		}
		strings.write_byte(&b, ch)
	}
	return "", false
}

send :: proc(request: Request) -> (response: Response) {
	c := new(Connection)
	defer hang_up(c, request.cancel)
	if request.h2 {
		if url, _, ok := reach(c, request, &response); ok {
			talk_h2(c, url, request, &response)
		}
	} else if begin(c, request, &response) {
		read_body(c, request, &response)
	}
	if is_stopped(request.cancel) {
		response.failure = .Cancelled
	}
	return
}

@(private)
hang_up :: proc(c: ^Connection, cancel: ^Cancel) {
	if c.open {
		on_descriptor(cancel, sys.FD(c.tcp), false)
		if c.secure {
			tls.close(&c.tls)
		} else {
			net.close(c.tcp)
		}
	}
	free(c)
}

@(private)
failed :: proc(r: ^Response, cancel: ^Cancel, failure: Failure, format: string, args: ..any) {
	r.failure = .Cancelled if is_stopped(cancel) else failure
	r.detail = fmt.aprintf(format, ..args)
}

// Through is what a request says to a proxy that reads it, none when the
// connection goes straight through.
@(private)
Through :: struct {
	proxy:         bool,
	authorization: string,
}

// reach connects to where the request goes, through the proxy and TLS where there
// are. When it cannot, response says why.
@(private)
reach :: proc(c: ^Connection, request: Request, response: ^Response) -> (url: Url, through: Through, reached: bool) {
	url_ok: bool
	if url, url_ok = parse_url(request.url); !url_ok {
		failed(response, request.cancel, .Bad_Url, "%q is not an http or https address", request.url)
		return
	}
	proxy_text := request.proxy if request.proxy != "" else proxy_for(url)
	proxy: Url
	if proxy_text != "" {
		proxy_ok: bool
		proxy, proxy_ok = parse_url(proxy_text)
		// The address may hold a password, so it is not repeated.
		if !proxy_ok || proxy.secure {
			failed(response, request.cancel, .Proxy, "the proxy address is not http://HOST:PORT")
			return
		}
	}

	target := proxy if proxy_text != "" else url
	dial_err: net.Network_Error
	c.tcp, dial_err = net.dial_tcp_from_hostname_with_port_override(target.host, target.port)
	if dial_err != nil {
		failed(response, request.cancel, .Connect, "cannot reach %s:%d: %v", target.host, target.port, dial_err)
		return
	}
	c.open = true
	on_descriptor(request.cancel, sys.FD(c.tcp), true)
	if request.idle > 0 {
		allow_silence(c, request.idle)
	}
	if is_stopped(request.cancel) {
		failed(response, request.cancel, .Cancelled, "stopped")
		return
	}

	authorization := ""
	if proxy.user != "" {
		user, _ := net.percent_decode(proxy.user, context.temp_allocator)
		authorization = fmt.tprintf("Proxy-Authorization: Basic %s\r\n", base64.encode(transmute([]byte)user, allocator = context.temp_allocator))
	}
	if url.secure {
		if proxy_text != "" {
			host := bracketed(url.host)
			ok := send_all(c, fmt.tprintf("CONNECT %s:%d HTTP/1.1\r\nHost: %s:%d\r\n%s\r\n", host, url.port, host, url.port, authorization))
			status := read_head(c, nil) if ok else 0
			if status != 200 {
				failed(response, request.cancel, .Proxy, "the proxy at %s:%d answered %d to CONNECT %s", proxy.host, proxy.port, status, url.host)
				return
			}
		}
		spoken := []tls.Alpn_Protocols{.Http_2} if request.h2 else nil
		if err := tls.client_handshake(&c.tls, c.tcp, url.host, alpn_protocols = spoken); err != nil {
			failed(response, request.cancel, .Tls, "TLS with %s failed: %v", url.host, err)
			return
		}
		c.secure = true
		if request.h2 && c.tls.alpn_protocol != .Http_2 {
			failed(response, request.cancel, .Tls, "%s does not speak HTTP/2", url.host)
			return
		}
	} else if proxy_text != "" {
		if request.h2 {
			failed(response, request.cancel, .Proxy, "HTTP/2 goes through a proxy only to an https address")
			return
		}
		through = {true, authorization}
	}
	c.host = url.host
	return url, through, true
}

// begin connects, sends the request and reads the head of its answer. false
// when there is none, and response says why.
@(private)
begin :: proc(c: ^Connection, request: Request, response: ^Response) -> bool {
	url, through, reached := reach(c, request, response)
	if !reached {
		return false
	}

	head := strings.builder_make(context.temp_allocator)
	default_port := url.port == (443 if url.secure else 80)
	fmt.sbprintf(&head, "%s ", request.method)
	if through.proxy {
		fmt.sbprintf(&head, "http://%s:%d", bracketed(url.host), url.port)
	}
	fmt.sbprintf(&head, "%s HTTP/1.1\r\nHost: %s", url.path, bracketed(url.host))
	if !default_port {
		fmt.sbprintf(&head, ":%d", url.port)
	}
	strings.write_string(&head, "\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n" if request.upgrade else "\r\nConnection: close\r\n")
	strings.write_string(&head, through.authorization)
	for header in request.headers {
		// A line break in a key would start a header of its own.
		if strings.contains_any(header.value, "\r\n") {
			failed(response, request.cancel, .Send, "the value of the %s header holds a line break", header.name)
			return false
		}
		fmt.sbprintf(&head, "%s: %s\r\n", header.name, header.value)
	}
	if request.body != "" || request.method == "POST" {
		fmt.sbprintf(&head, "Content-Length: %d\r\n", len(request.body))
	}
	strings.write_string(&head, "\r\n")
	if !send_all(c, strings.to_string(head)) || !send_all(c, request.body) {
		failed(response, request.cancel, .Send, "%s closed the connection while the request was sent", url.host)
		return false
	}

	for {
		clear(&response.headers)
		response.status = read_head(c, &response.headers)
		// 1xx answers come ahead of the real one.
		if response.status < 100 || response.status >= 200 || (response.status == 101 && request.upgrade) {
			break
		}
	}
	if response.status == 0 {
		failed(response, request.cancel, .Cut, "%s closed the connection, or stayed silent, before it answered", url.host)
		return false
	}
	return true
}

@(private)
allow_silence :: proc(c: ^Connection, limit: time.Duration) {
	_ = net.set_option(c.tcp, .Receive_Timeout, limit)
	_ = net.set_option(c.tcp, .Send_Timeout, limit)
}

@(private)
read_body :: proc(c: ^Connection, request: Request, response: ^Response) {
	host := c.host
	good := response.status >= 200 && response.status < 300
	kept := strings.builder_make()
	defer response.body = strings.to_string(kept)

	// deliver hands on what is buffered, at most `limit` bytes of it.
	deliver :: proc(c: ^Connection, request: Request, good: bool, kept: ^strings.Builder, limit: int) -> (n: int, more: bool) {
		piece := c.buffer[c.start:][:min(c.end - c.start, limit)]
		c.start += len(piece)
		if good {
			return len(piece), request.on_body == nil || request.on_body(request.data, piece)
		}
		strings.write_bytes(kept, piece[:min(len(piece), max(0, MAX_ERROR_BODY - strings.builder_len(kept^)))])
		return len(piece), true
	}
	cut_short :: proc(r: ^Response, host: string) {
		r.failure = .Cut
		r.detail = fmt.aprintf("%s closed the connection, or stayed silent, in the middle of its answer", host)
	}

	if response.status == 204 || response.status == 304 {
		return
	}
	if strings.contains(strings.to_lower(header(response^, "transfer-encoding"), context.temp_allocator), "chunked") {
		for {
			line, ok := read_line(c, 1024)
			if !ok {
				cut_short(response, host)
				return
			}
			digits, _, _ := strings.partition(line, ";")
			size, is_hex := strconv.parse_int(strings.trim_space(digits), 16)
			if !is_hex || size < 0 {
				response.failure = .Bad_Answer
				response.detail = fmt.aprintf("%s sent a chunk with no length", host)
				return
			}
			if size == 0 {
				return
			}
			for size > 0 {
				if !receive(c) {
					cut_short(response, host)
					return
				}
				n, more := deliver(c, request, good, &kept, size)
				if !more {
					return
				}
				size -= n
			}
			if _, ended := read_line(c, 2); !ended {
				cut_short(response, host)
				return
			}
		}
	}
	left, sized := strconv.parse_int(header(response^, "content-length"), 10)
	if !sized {
		left = max(int)
	}
	for left > 0 {
		if !receive(c) {
			if sized {
				cut_short(response, host)
			}
			return
		}
		n, more := deliver(c, request, good, &kept, left)
		if !more {
			return
		}
		left -= n
	}
}

// read_head reads a status line and its headers. 0 when there was no whole head.
@(private)
read_head :: proc(c: ^Connection, headers: ^[dynamic]Header) -> int {
	line, ok := read_line(c)
	if !ok || !strings.has_prefix(line, "HTTP/1.") || len(line) < 12 {
		return 0
	}
	status, is_number := strconv.parse_int(line[9:12], 10)
	if !is_number {
		return 0
	}
	total := 0
	for {
		line, ok = read_line(c)
		total += len(line)
		if !ok || total > MAX_HEAD {
			return 0
		}
		if line == "" {
			return status
		}
		if headers != nil {
			name, _, value := strings.partition(line, ":")
			append(headers, Header{strings.to_lower(name), strings.clone(strings.trim_space(value))})
		}
	}
}

header :: proc(response: Response, name: string) -> string {
	for h in response.headers {
		if h.name == name {
			return h.value
		}
	}
	return ""
}

// forget_headers frees a response's headers.
forget_headers :: proc(r: ^Response) {
	for h in r.headers {
		delete(h.name)
		delete(h.value)
	}
	delete(r.headers)
	r.headers = nil
}

@(private)
bracketed :: proc(host: string) -> string {
	return fmt.tprintf("[%s]", host) if strings.contains(host, ":") else host
}

@(private)
proxy_for :: proc(url: Url) -> string {
	either :: proc(lower, upper: string) -> string {
		value := os.get_env(lower, context.temp_allocator)
		return value if value != "" else os.get_env(upper, context.temp_allocator)
	}
	// Upper-case HTTP_PROXY is not read: a CGI caller can set it with a header.
	proxy := either("https_proxy", "HTTPS_PROXY") if url.secure else os.get_env("http_proxy", context.temp_allocator)
	if proxy == "" || no_proxy(url.host, either("no_proxy", "NO_PROXY")) {
		return ""
	}
	return proxy
}

// no_proxy says whether a host is on the list: exactly, below a listed
// domain, or "*". A loopback address never goes through a proxy.
@(private)
no_proxy :: proc(host, list: string) -> bool {
	if host == "localhost" || host == "::1" || strings.has_prefix(host, "127.") {
		return true
	}
	rest := list
	for entry in strings.split_iterator(&rest, ",") {
		name := strings.trim_prefix(strings.trim_prefix(strings.trim_space(entry), "*"), ".")
		if strings.trim_space(entry) == "*" {
			return true
		}
		if name != "" && (host == name || (strings.has_suffix(host, name) && host[len(host) - len(name) - 1] == '.')) {
			return true
		}
	}
	return false
}
