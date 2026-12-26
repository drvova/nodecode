package web

import "../http"
import "../messages"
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

// The page's own script has the names as text, so a wrong one is found here.
@(test)
test_the_page_says_and_hears_what_the_gateway_does :: proc(t: ^testing.T) {
	is_asked :: proc(name: string) -> bool {
		_, known := messages.asked(name)
		return known
	}
	is_heard :: proc(name: string) -> bool {
		_, told := messages.named(&messages.TOLD, name)
		_, fact := messages.named(&messages.FACTS, name)
		_, piece := messages.named(&messages.PIECES, name)
		return told || fact || piece
	}
	MARKS := [?]struct {
		ahead: string,
		known: proc(name: string) -> bool,
		least: int,
	} {
		{`.ask("`, is_asked, 20},
		{`send({ type: "`, is_asked, 1},
		{`stringify({ type: "`, proc(name: string) -> bool {return name == messages.CONNECT}, 1},
		{`case "`, is_heard, 20},
		{`payload.type === "`, is_heard, 3},
		{`(type === "`, is_heard, 4},
	}
	for mark in MARKS {
		found := 0
		for file in FILES {
			if !strings.has_suffix(file.name, ".js") {
				continue
			}
			rest := string(file.data)
			for at := strings.index(rest, mark.ahead); at >= 0; at = strings.index(rest, mark.ahead) {
				rest = rest[at + len(mark.ahead):]
				name := rest[:strings.index_byte(rest, '"')]
				testing.expectf(t, mark.known(name), "%s: %s%s is no name of a message", file.name, mark.ahead, name)
				found += 1
			}
		}
		testing.expectf(t, found >= mark.least, "%s is found %d times", mark.ahead, found)
	}
}
