package web

import "../http"
import "core:strings"
import "core:testing"

@(private = "file")
read :: proc(text: string) -> (Request, int) {
	rest := new_clone(text, context.temp_allocator)
	ws := new(http.Websocket, context.temp_allocator)
	ws.data = rest
	ws.receive = proc(data: rawptr, into: []byte) -> int {
		rest := (^string)(data)
		n := copy(into[:min(7, len(into))], rest^)
		rest^ = rest^[n:]
		return n
	}
	return read_request(ws)
}

@(test)
test_requests :: proc(t: ^testing.T) {
	r, status := read("GET /web/ HTTP/1.1\r\nHOST: localhost:1\r\nAccept:text/html\r\n\r\nmore")
	testing.expect_value(t, status, 200)
	testing.expect_value(t, r.path, "/web/")
	testing.expect_value(t, header(r, "host"), "localhost:1")
	testing.expect_value(t, header(r, "accept"), "text/html")

	for text in ([]string{"GET /\r\n\r\n", "GET http://a/ HTTP/1.1\r\n\r\n", "GET / SMTP/1.1\r\n\r\n", "GET / HTTP/1.1\r\nno colon\r\n\r\n"}) {
		_, status = read(text)
		testing.expectf(t, status == 400, "%q got %d", text, status)
	}
	_, status = read("GET / HTTP/1.1\r\nHost: a")
	testing.expect_value(t, status, 0)
	_, status = read(strings.concatenate({"GET / HTTP/1.1\r\nA: ", strings.repeat("a", 40_000, context.temp_allocator)}, context.temp_allocator))
	testing.expect_value(t, status, 431)
}
