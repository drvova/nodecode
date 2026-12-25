package http

import "core:fmt"
import "core:net"
import "core:strings"
import "core:testing"
import "core:thread"
import "core:time"

// Answers one connection with raw bytes, then closes it.
@(private = "file")
Peer :: struct {
	listener: net.TCP_Socket,
	answer:   string,
	hold:     time.Duration,
	heard:    strings.Builder,
	th:       ^thread.Thread,
	url:      string,
}

@(private = "file")
peer_start :: proc(p: ^Peer) {
	p.listener, _ = net.listen_tcp({net.IP4_Loopback, 0})
	at, _ := net.bound_endpoint(p.listener)
	p.url = fmt.tprintf("http://127.0.0.1:%d/v1/x", at.port)
	p.heard = strings.builder_make(context.temp_allocator)
	p.th = thread.create_and_start_with_poly_data(p, proc(p: ^Peer) {
		client, _, err := net.accept_tcp(p.listener)
		if err != nil {
			return
		}
		buffer: [4096]byte
		n, _ := net.recv_tcp(client, buffer[:])
		strings.write_bytes(&p.heard, buffer[:n])
		net.send_tcp(client, transmute([]byte)p.answer)
		time.sleep(p.hold)
		net.close(client)
	}, context)
}

@(private = "file")
peer_stop :: proc(p: ^Peer) {
	thread.join(p.th)
	thread.destroy(p.th)
	net.close(p.listener)
}

@(private = "file")
ask :: proc(answer: string, hold: time.Duration = 0, idle := 5 * time.Second, cancel: ^Cancel = nil) -> (r: Response, body, heard: string) {
	p := Peer{answer = answer, hold = hold}
	peer_start(&p)
	b := strings.builder_make()
	r = send({method = "POST", url = p.url, headers = {{"X-A", "1"}}, body = "hello", idle = idle, cancel = cancel, data = &b, on_body = proc(data: rawptr, piece: []byte) -> bool {
		strings.write_bytes((^strings.Builder)(data), piece)
		return true
	}})
	peer_stop(&p)
	return r, strings.to_string(b), strings.to_string(p.heard)
}

@(test)
answers_are_read_whole_or_called_cut :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	r, body, heard := ask("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nX-B: c \r\n\r\n5\r\nhello\r\n6;x=1\r\n world\r\n0\r\n\r\n")
	testing.expect_value(t, r.failure, Failure.None)
	testing.expect_value(t, body, "hello world")
	testing.expect_value(t, header(r, "x-b"), "c")
	testing.expect(t, strings.has_prefix(heard, "POST /v1/x HTTP/1.1\r\nHost: 127.0.0.1:"), heard)
	testing.expect(t, strings.contains(heard, "Content-Length: 5\r\n"), heard)

	r, body, _ = ask("HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhel")
	testing.expect_value(t, r.failure, Failure.Cut)

	r, body, _ = ask("HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nhel")
	testing.expect_value(t, r.failure, Failure.Cut)

	r, body, _ = ask("HTTP/1.1 429 Slow\r\nRetry-After: 2\r\nContent-Length: 4\r\n\r\nwait")
	testing.expect_value(t, r.status, 429)
	testing.expect_value(t, r.body, "wait")
	testing.expect_value(t, body, "")

	r, _, _ = ask("")
	testing.expect_value(t, r.failure, Failure.Cut)

	r, _, _ = ask("HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nhel", hold = time.Second, idle = 100 * time.Millisecond)
	testing.expect_value(t, r.failure, Failure.Cut)

	cancel: Cancel
	stopper := thread.create_and_start_with_poly_data(&cancel, proc(cancel: ^Cancel) {
		time.sleep(100 * time.Millisecond)
		stop(cancel)
	})
	r, _, _ = ask("HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nhel", hold = 500 * time.Millisecond, cancel = &cancel)
	thread.join(stopper)
	thread.destroy(stopper)
	testing.expect_value(t, r.failure, Failure.Cancelled)
}

@(test)
addresses_are_read_and_refused :: proc(t: ^testing.T) {
	u, ok := parse_url("https://user:p@h.example:8443/a?b")
	testing.expect(t, ok && u.secure && u.port == 8443 && u.host == "h.example" && u.path == "/a?b" && u.user == "user:p")
	u, ok = parse_url("https://h.example?a=/b#part")
	testing.expect(t, ok && u.host == "h.example" && u.path == "/?a=/b", u.path)
	u, ok = parse_url("http://[::1]:80")
	testing.expect(t, ok && u.host == "::1" && u.path == "/")
	for bad in ([]string{"h.example", "ftp://h", "http://", "http://h:99999", "http://h/a b", "http://h/\r\nX: 1"}) {
		_, ok = parse_url(bad)
		testing.expect(t, !ok, bad)
	}
}

@(test)
the_no_proxy_list_covers_domains_and_not_lookalikes :: proc(t: ^testing.T) {
	list := "example.com, .corp,*.svc.local"
	for host in ([]string{"example.com", "a.example.com", "x.corp", "a.svc.local", "127.0.0.1", "localhost"}) {
		testing.expect(t, no_proxy(host, list), host)
	}
	for host in ([]string{"badexample.com", "example.com.evil", "corpx"}) {
		testing.expect(t, !no_proxy(host, list), host)
	}
}
