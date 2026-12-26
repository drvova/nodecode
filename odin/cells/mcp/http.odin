package mcp

import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// Streamable HTTP: each message is a POST to the one address, and a request's
// answer is in that POST's own, as JSON or as a stream of events.

Http :: struct {
	url:               string,
	// With what their references name.
	headers:           []nc.Header,
	// What the server calls this conversation, once it did.
	session, protocol: string,
	// It may ask for an OAuth sign-in.
	signs_in:          bool,
}

// Fetch is one HTTP request on a thread of its own, since nc.http ends only
// with an answer or a silence, and a call has a time of its own.
@(private = "file")
Fetch :: struct {
	// Everything below is in it.
	arena:                        virtual.Arena,
	url, method, body:            string,
	headers:                      []nc.Header,
	seconds:                      int,
	response:                     nc.Response,
	done:                         bool,
	// Nobody waits for it any more.
	left:                         bool,
}

// fetch asks an address and answers in temporary memory. late is true when
// there was no answer in time.
fetch :: proc(url: string, method := "GET", headers: []nc.Header = nil, body := "", until: time.Tick) -> (r: nc.Response, is_late: bool) {
	f := new(Fetch, runtime.heap_allocator())
	{
		context.allocator = virtual.arena_allocator(&f.arena)
		f.url, f.method, f.body = strings.clone(url), strings.clone(method), strings.clone(body)
		f.headers = make([]nc.Header, len(headers))
		for h, i in headers {
			f.headers[i] = {strings.clone(h.name), strings.clone(h.value)}
		}
		// Past until, or both would end at once, and which is seen first says
		// whether the server was slow or is lost.
		f.seconds = max(int(time.duration_seconds(left_until(until))), 0) + 2
	}
	spawn(f, proc(data: rawptr) {
		f := (^Fetch)(data)
		response: nc.Response
		{
			context.allocator = virtual.arena_allocator(&f.arena)
			response = nc.http(f.url, f.method, f.headers, f.body, f.seconds)
		}
		sync.lock(&lock)
		f.response, f.done = response, true
		left := f.left
		sync.cond_broadcast(&changed)
		sync.unlock(&lock)
		if left {
			drop(f)
		}
	})
	{
		sync.guard(&lock)
		for !f.done && !cell.ending() && left_until(until) > 0 {
			pause(left_until(until))
		}
		if !f.done {
			f.left = true
			return {failure = "it took too long"}, true
		}
	}
	if f.response.status == 0 && left_until(until) <= 0 {
		drop(f)
		return {failure = "it took too long"}, true
	}
	r = {status = f.response.status, failure = strings.clone(f.response.failure, context.temp_allocator), body = strings.clone(f.response.body, context.temp_allocator)}
	r.headers = make([]nc.Header, len(f.response.headers), context.temp_allocator)
	for h, i in f.response.headers {
		r.headers[i] = {strings.clone(h.name, context.temp_allocator), strings.clone(h.value, context.temp_allocator)}
	}
	drop(f)
	return
}

@(private = "file")
drop :: proc(f: ^Fetch) {
	virtual.arena_destroy(&f.arena)
	free(f, runtime.heap_allocator())
}

// connect_http is a connection to an address, on which nothing was said yet.
connect_http :: proc(s: ^Server) -> (c: ^Connection, problem: Maybe(string)) {
	headers := make([]nc.Header, len(s.spec.headers), runtime.heap_allocator())
	for h, i in s.spec.headers {
		value := resolved(h.value, fmt.tprintf("headers.%s", h.name)) or_return
		headers[i] = {h.name, strings.clone(value, runtime.heap_allocator())}
	}
	c = new(Connection, runtime.heap_allocator())
	c.owner, c.name, c.timeout, c.is_http, c.holders = s, s.spec.name, s.spec.timeout, true, 1
	c.http = {url = s.spec.url, headers = headers, signs_in = signs_in(s.spec)}
	return
}

@(private = "file")
headers_of :: proc(c: ^Connection, token: string) -> []nc.Header {
	all := make([dynamic]nc.Header, context.temp_allocator)
	append(&all, nc.Header{"content-type", "application/json"}, nc.Header{"accept", "application/json, text/event-stream"})
	{
		sync.guard(&lock)
		append(&all, nc.Header{"mcp-protocol-version", strings.clone(c.http.protocol if c.http.protocol != "" else PROTOCOL, context.temp_allocator)})
		if c.http.session != "" {
			append(&all, nc.Header{"mcp-session-id", strings.clone(c.http.session, context.temp_allocator)})
		}
	}
	if token != "" {
		append(&all, nc.Header{"authorization", fmt.tprintf("Bearer %s", token)})
	}
	append(&all, ..c.http.headers)
	return all[:]
}

// post sends one message, which it frees, and finds the answer to id, unless
// that is 0. The result is in temporary memory.
post :: proc(c: ^Connection, text: string, id: int, until: time.Tick) -> (answer: wire.Value, problem: Problem) {
	context.allocator = context.temp_allocator
	defer delete(text, runtime.heap_allocator())
	for again in ([2]bool{false, true}) {
		if sync.atomic_load(&c.closing) {
			return nil, {.Gone, "the connection was closed"}
		}
		started := time.tick_now()
		token := token_for(c, until) if c.http.signs_in else ""
		r, is_late := fetch(c.http.url, "POST", headers_of(c, token), text, until)
		if is_late {
			return nil, late(shown(c.http.url), time.tick_since(started))
		}
		if r.status == 0 {
			return nil, {.Gone, r.failure}
		}
		had_session := keep_session(c, nc.header(r, "mcp-session-id"))
		// Ahead of the body: that is an OAuth error then, and no answer.
		if c.http.signs_in && (r.status == 401 || r.status == 403) {
			why: string
			switch unauthorized(c, token, nc.header(r, "www-authenticate"), r.status, until, &why) {
			case .Try_Again:
				if !again {
					continue
				}
				return nil, {.Sign_In, needs_sign_in(c.name, "the server refused the renewed token too")}
			case .Sign_In:
				return nil, {.Sign_In, why}
			case .Not_Ours:
			}
		}
		is_good := r.status >= 200 && r.status < 300
		if id == 0 && is_good {
			return
		}
		found: bool
		if answer, found = answer_in(c, r, id); found {
			return answer, {}
		}
		switch {
		case r.status == 404 && had_session:
			return nil, {.Expired, "HTTP 404: the server ended the session"}
		case r.status >= 300 && r.status < 400:
			return nil, {.Gone, fmt.tprintf("HTTP %d: it moved to %s; put that in its url", r.status, shown(nc.header(r, "location")))}
		case is_good:
			return nil, {.Gone, fmt.tprintf("HTTP %d without an answer, of the type %q", r.status, nc.header(r, "content-type"))}
		}
		return nil, {.Gone, fmt.tprintf("HTTP %d from %s", r.status, shown(c.http.url))}
	}
	return
}

@(private = "file")
keep_session :: proc(c: ^Connection, session: string) -> (had: bool) {
	sync.guard(&lock)
	had = c.http.session != ""
	if session != "" && session != c.http.session {
		delete(c.http.session, runtime.heap_allocator())
		c.http.session = strings.clone(session, runtime.heap_allocator())
	}
	return
}

// answer_in finds the answer to id in what an address said, and takes what it
// says of itself on the way.
@(private = "file")
answer_in :: proc(c: ^Connection, r: nc.Response, id: int) -> (answer: wire.Value, found: bool) {
	texts := []string{r.body}
	if strings.has_prefix(nc.header(r, "content-type"), "text/event-stream") {
		texts = events_of(r.body)
	}
	for text in texts {
		value, ok := wire.parse(text)
		if !ok {
			continue
		}
		messages := wire.array(value)
		if wire.is_object(value) {
			messages = []wire.Value{value}
		}
		for message in messages {
			sync.guard(&lock)
			// Its other half tells an answer from an OAuth server's {"error": ...}.
			if wire.str(message, "jsonrpc") != "2.0" || heard(c, message) {
				continue
			}
			if number, is_number := wire.integer(message, "id"); is_number && number == id && !found {
				answer, found = message, true
			}
		}
	}
	return
}

// events_of is the data of each event of a stream.
events_of :: proc(body: string) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	data := strings.builder_make(context.temp_allocator)
	rest := body
	for {
		line, more := strings.split_lines_iterator(&rest)
		if line == "" || !more {
			if strings.builder_len(data) > 0 {
				append(&found, strings.clone(strings.to_string(data), context.temp_allocator))
				strings.builder_reset(&data)
			}
			if !more {
				return found[:]
			}
			continue
		}
		if strings.has_prefix(line, "data:") {
			if strings.builder_len(data) > 0 {
				strings.write_byte(&data, '\n')
			}
			strings.write_string(&data, strings.trim_prefix(line[len("data:"):], " "))
		}
	}
}

// end_session tells an address that its session is over.
end_session :: proc(c: ^Connection) {
	{
		sync.guard(&lock)
		if c.http.session == "" {
			return
		}
	}
	token := kept_token(c) if c.http.signs_in else ""
	fetch(c.http.url, "DELETE", headers_of(c, token), "", time.tick_add(time.tick_now(), 2 * time.Second))
}
