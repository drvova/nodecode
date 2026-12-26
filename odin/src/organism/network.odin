package organism

import "../home"
import "../http"
import "../sys"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// What evaluated code asks of the network.

@(private)
MAX_REDIRECTS :: 5
@(private)
MAX_ANSWER :: 64 * 1024 * 1024

// Socket is a WebSocket a cell holds.
@(private)
Socket :: struct {
	id:     int,
	ws:     ^http.Websocket,
	cancel: http.Cancel,
	// Guarded by the cell's socket lock. It is freed by the last who used it.
	users:  int,
	gone:   bool,
}

// waiting has an evaluation's end cut the request short.
@(private)
waiting :: proc(e: ^Eval, c: ^http.Cancel, on: bool) {
	sync.guard(&e.lock)
	if on {
		append(&e.waits_on, c)
		if sync.atomic_load(&e.cancel) {
			http.stop(c)
		}
	} else if at, found := slice.linear_search(e.waits_on[:], c); found {
		unordered_remove(&e.waits_on, at)
	}
}

@(private)
headers_of :: proc(arguments: []string) -> []http.Header {
	headers := make([]http.Header, len(arguments) / 2, context.temp_allocator)
	for &h, i in headers {
		h = {arguments[2 * i], arguments[2 * i + 1]}
	}
	return headers
}

@(private)
unfit_header :: proc(headers: []http.Header) -> string {
	for h in headers {
		if h.name == "" || strings.contains_any(h.name, " :\r\n") || strings.contains_any(h.value, "\r\n\x00") {
			return fmt.aprintf("%q cannot be a header, or its value has a line break", h.name)
		}
	}
	return ""
}

// fetched answers with a line of the status and what failed, one for each
// header, an empty one, and the body.
@(private)
fetched :: proc(e: ^Eval, url, method, body: string, seconds: int, headers: []http.Header) -> (text, problem: string) {
	if problem = unfit_header(headers); problem != "" {
		return
	}
	if method == "" || strings.contains_any(method, " \r\n") {
		return "", fmt.aprintf("%q is no method", method)
	}
	Answer :: struct {
		body:     [dynamic]byte,
		too_long: bool,
	}
	c := new(http.Cancel)
	defer free(c)
	waiting(e, c, true)
	defer waiting(e, c, false)
	address, sent := url, headers
	answer: Answer
	defer delete(answer.body)
	response: http.Response
	for hop := 0;; hop += 1 {
		clear(&answer.body)
		response = http.send({
			method = method, url = address, headers = sent, body = body, cancel = c, data = &answer,
			idle = time.Duration(clamp(seconds, 1, 3600)) * time.Second,
			on_body = proc(data: rawptr, piece: []byte) -> bool {
				answer := (^Answer)(data)
				if len(answer.body) + len(piece) > MAX_ANSWER {
					answer.too_long = true
					return false
				}
				append(&answer.body, ..piece)
				return true
			},
		})
		next := ""
		switch response.status {
		case 301, 302, 303, 307, 308:
			next = http.header(response, "location")
		}
		if response.failure != .None || next == "" || method != "GET" && method != "HEAD" {
			break
		}
		from, _ := http.parse_url(address)
		address = joined(address, next)
		to, ok := http.parse_url(address)
		switch {
		case hop == MAX_REDIRECTS:
			response.failure, response.detail = .Bad_Answer, "it redirects without end"
		case !ok || from.secure && !to.secure:
			response.failure, response.detail = .Bad_Answer, fmt.tprintf("it redirects to %s, which is not followed", address)
		}
		if response.failure != .None {
			break
		}
		if from.host != to.host || from.port != to.port {
			// What was meant for one host is not another's: a header may be a key.
			kept := make([dynamic]http.Header, context.temp_allocator)
			for h in sent {
				if strings.equal_fold(h.name, "accept") || strings.equal_fold(h.name, "user-agent") {
					append(&kept, h)
				}
			}
			sent = kept[:]
		}
	}
	b := strings.builder_make()
	if response.failure != .None || answer.too_long {
		why := fmt.tprintf("the answer is over %d MB", MAX_ANSWER >> 20) if answer.too_long else response.detail if response.detail != "" else fmt.tprintf("%v", response.failure)
		one_line, _ := strings.replace_all(why, "\n", " ", context.temp_allocator)
		fmt.sbprintf(&b, "0 %s\n\n", one_line)
		return strings.to_string(b), ""
	}
	fmt.sbprintf(&b, "%d\n", response.status)
	for h in response.headers {
		fmt.sbprintf(&b, "%s: %s\n", strings.to_lower(h.name, context.temp_allocator), h.value)
	}
	strings.write_byte(&b, '\n')
	strings.write_string(&b, response.body if response.body != "" else string(answer.body[:]))
	return strings.to_string(b), ""
}

// joined is where a Location leads from an address.
@(private)
joined :: proc(from, to: string) -> string {
	if strings.contains(to, "://") {
		return to
	}
	scheme, _, rest := strings.partition(from, "://")
	if strings.has_prefix(to, "//") {
		return fmt.tprintf("%s:%s", scheme, to)
	}
	end := strings.index_any(rest, "/?#")
	host := rest if end < 0 else rest[:end]
	if strings.has_prefix(to, "/") {
		return fmt.tprintf("%s://%s%s", scheme, host, to)
	}
	path := "/" if end < 0 else rest[end:]
	if cut := strings.index_any(path, "?#"); cut >= 0 {
		path = path[:cut]
	}
	return fmt.tprintf("%s://%s/%s%s", scheme, host, strings.trim_prefix(path[:strings.last_index_byte(path, '/') + 1], "/"), to)
}

@(private)
open_socket :: proc(e: ^Eval, url: string, silence: int, headers: []http.Header) -> (text, problem: string) {
	if e.cell == nil {
		return "", "only a cell can hold a WebSocket; make one, whose run keeps it"
	}
	if problem = unfit_header(headers); problem != "" {
		return
	}
	address := url
	if strings.has_prefix(url, "ws") {
		address = fmt.tprintf("http%s", url[2:])
	}
	s := new(Socket)
	waiting(e, &s.cancel, true)
	response: http.Response
	s.ws, response = http.open_websocket({url = address, headers = headers, cancel = &s.cancel, idle = 30 * time.Second})
	waiting(e, &s.cancel, false)
	if s.ws == nil {
		free(s)
		if response.failure != .None {
			return fmt.aprintf("0 %s", response.detail if response.detail != "" else fmt.tprintf("%v", response.failure)), ""
		}
		return fmt.aprintf("0 it answered %d %s", response.status, strings.trim_space(response.body)), ""
	}
	http.limit_silence(s.ws, time.Duration(clamp(silence, 1, 3600)) * time.Second)
	c := e.cell
	late: bool
	{
		sync.guard(&c.socket_lock)
		if late = c.no_sockets; !late {
			c.last_socket += 1
			s.id = c.last_socket
			append(&c.sockets, s)
		}
	}
	if late {
		http.close_websocket(s.ws, &s.cancel)
		free(s)
		return "", "the cell is being turned off"
	}
	return fmt.aprintf("%d ", s.id), ""
}

// socket finds one and holds it until let_go. nil when it has ended.
@(private)
socket :: proc(c: ^Cell, id: string) -> ^Socket {
	if c == nil {
		return nil
	}
	number, _ := strconv.parse_int(id, 10)
	sync.guard(&c.socket_lock)
	for s in c.sockets {
		if s.id == number {
			s.users += 1
			return s
		}
	}
	return nil
}

@(private)
let_go :: proc(c: ^Cell, s: ^Socket) {
	last: bool
	{
		sync.guard(&c.socket_lock)
		s.users -= 1
		last = s.gone && s.users == 0
	}
	if last {
		http.close_websocket(s.ws, &s.cancel)
		free(s)
	}
}

// end_socket takes one out. Who waits in it is woken.
@(private)
end_socket :: proc(c: ^Cell, s: ^Socket) {
	{
		sync.guard(&c.socket_lock)
		if at, found := slice.linear_search(c.sockets[:], s); found {
			unordered_remove(&c.sockets, at)
		}
		s.gone = true
	}
	http.stop(&s.cancel)
}

@(private)
end_sockets :: proc(c: ^Cell) {
	for {
		s: ^Socket
		{
			sync.guard(&c.socket_lock)
			c.no_sockets = true
			if len(c.sockets) == 0 {
				return
			}
			s = c.sockets[0]
			s.users += 1
		}
		end_socket(c, s)
		let_go(c, s)
	}
}

// heard answers with + and a message, or - and why the socket ended.
@(private)
heard :: proc(c: ^Cell, id: string) -> string {
	s := socket(c, id)
	if s == nil {
		return strings.clone("-0 ")
	}
	defer let_go(c, s)
	message := make([dynamic]byte)
	defer delete(message)
	if http.next_message(s.ws, &message) == .Closed {
		end_socket(c, s)
		return fmt.aprintf("-%d %s", s.ws.code, s.ws.reason)
	}
	return strings.concatenate({"+", string(message[:])})
}

@(private)
sent :: proc(c: ^Cell, id, text: string) -> string {
	s := socket(c, id)
	if s == nil {
		return ""
	}
	defer let_go(c, s)
	return strings.clone("sent") if http.send_text(s.ws, text) else ""
}

// secret_of reads the one place a cell's secret is kept in: the file or the
// variable the config names, or else the variable its cell.json does.
@(private)
secret_of :: proc(file, variable, usual: string) -> (secret, problem: string) {
	named := variable
	switch {
	case file != "" && variable != "":
		return "", "is named twice, by a file and by a variable; keep one"
	case file != "":
		path := sys.from_home(file)
		data, err := os.read_entire_file(path, context.allocator)
		if err != nil {
			return "", fmt.aprintf("cannot be read from %s: %v", path, err)
		}
		if secret = strings.trim_space(string(data)); secret == "" {
			problem = fmt.aprintf("is in %s, which is empty", path)
		}
		home.note_secret(fmt.tprintf("the key in %s", path), secret)
		return
	case variable == "":
		named = usual
	}
	if named != "" {
		secret = strings.trim_space(os.get_env(named, context.allocator))
		home.note_secret(named, secret)
	}
	if secret == "" && variable != "" {
		problem = fmt.aprintf("is in the variable %s, which is not set where nodecode runs", variable)
	}
	return
}
