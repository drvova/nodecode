package engine

import "../home"
import "../http"
import "../organism"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:strings"
import "core:sync"
import "core:time"

// The Responses dialect over a WebSocket. The connection stays open between the
// requests of a conversation, and the other side keeps its last answer in memory:
// the next request names that one and carries only what came after it. Anything that
// does not go on from there exactly is asked whole, on another line.

@(private)
Line :: struct {
	ws:    ^http.Websocket,
	// Whom it leads to, what was asked last, and what was answered, as digests.
	whom:  Digest,
	asked: Digest,
	said:  Digest,
	// The answer's name there.
	id:    string,
	born:  time.Tick,
}

@(private)
Digest :: [32]byte

@(private)
MAX_LINES :: 4
// The other side ends one after an hour.
@(private)
LINE_LIFE :: 55 * time.Minute

@(private)
lines_lock: sync.Mutex
// Those nobody uses now, the one that waited longest first.
@(private)
lines: [dynamic]^Line

@(private)
digest :: proc(texts: ..string) -> (d: Digest) {
	hash.hash_string_to_buffer(.SHA256, strings.join(texts, "\x00", context.temp_allocator), d[:])
	return
}

@(private)
digest_said :: proc(m: Message) -> Digest {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, m.text)
	for call in m.calls {
		wire.quote(&b, call.id)
		wire.quote(&b, call.name)
		wire.quote(&b, call.arguments)
	}
	return digest(strings.to_string(b))
}

@(private)
hang_up :: proc(l: ^Line, cancel: ^http.Cancel) {
	context.allocator = runtime.heap_allocator()
	http.close_websocket(l.ws, cancel)
	delete(l.id)
	free(l)
}

// Talk is a request made over a line, until it is known what became of the answer.
@(private)
Talk :: struct {
	line:  ^Line,
	asked: Digest,
}

// ask_on_line sends a request and hands on the answer's events. It says what
// http.send would have.
@(private)
ask_on_line :: proc(p: home.Provider, url: string, headers: []http.Header, system: string, messages: []Message, prefix: string, tools: []organism.Tool, cancel: ^http.Cancel, events: ^Events) -> (talk: Talk, response: http.Response) {
	whom := digest(url, p.key, p.proxy)
	body := responses_body(p, system, messages, prefix, tools)
	defer delete(body)
	talk.asked = digest(body)

	last := len(messages) - 1
	for last >= 0 && messages[last].role != .Assistant {
		last -= 1
	}
	if last >= 0 && last + 1 < len(messages) {
		before := responses_body(p, system, messages[:last], prefix, tools)
		talk.line = take_line(whom, digest(before), digest_said(messages[last]))
		delete(before)
	}
	if talk.line != nil {
		http.lend_websocket(talk.line.ws, cancel)
		rest := responses_body(p, system, messages, prefix, tools, last + 1, talk.line.id)
		response = converse_on(talk.line, rest, p.idle, events)
		delete(rest)
		a := events.answer
		lost := response.failure != .None || strings.has_prefix(a.error, "previous_response_not_found") || strings.has_prefix(a.error, "websocket_connection_limit_reached")
		if !lost || events.first != {} || http.is_stopped(cancel) {
			return
		}
		// The line had ended while nobody used it, or the answer was forgotten.
		hang_up(talk.line, cancel)
		talk.line = nil
		delete(response.detail)
		delete(a.error)
		a.error, a.status, a.usage = "", 0, {}
	}
	{
		// It outlives the turn.
		context.allocator = runtime.heap_allocator()
		ws: ^http.Websocket
		if ws, response = http.open_websocket({url = url, headers = headers, proxy = p.proxy, idle = p.idle, cancel = cancel}); ws == nil {
			return
		}
		http.forget_headers(&response)
		talk.line = new(Line)
		talk.line^ = {ws = ws, whom = whom, born = time.tick_now()}
	}
	response = converse_on(talk.line, body, p.idle, events)
	return
}

@(private)
converse_on :: proc(l: ^Line, body: string, idle: time.Duration, events: ^Events) -> (response: http.Response) {
	response.status = 200
	if idle > 0 {
		http.limit_silence(l.ws, idle)
	}
	piece: [dynamic]byte
	defer delete(piece)
	if http.send_text(l.ws, body) {
		for {
			kind: http.Message
			{
				context.allocator = runtime.heap_allocator()
				kind = http.next_message(l.ws, &piece)
			}
			if kind == .Closed {
				break
			}
			strings.write_bytes(&events.event, piece[:])
			dispatch(events)
			if a := events.answer; events.garbled || a.complete || a.error != "" || a.looped != "" {
				return
			}
		}
	}
	response.failure = .Cut
	response.detail = strings.clone("the WebSocket was closed, or stayed silent, before the answer was whole")
	return
}

// end_talk keeps the line for what comes next when the answer was whole, and hangs
// up otherwise.
@(private)
end_talk :: proc(t: Talk, answered: bool, id: string, said: Message, cancel: ^http.Cancel) {
	l := t.line
	if l == nil {
		return
	}
	if !answered || id == "" || http.is_stopped(cancel) {
		hang_up(l, cancel)
		return
	}
	http.lend_websocket(l.ws, cancel, false)
	context.allocator = runtime.heap_allocator()
	delete(l.id)
	l.id, l.asked, l.said = strings.clone(id), t.asked, digest_said(said)
	over: ^Line
	{
		sync.guard(&lines_lock)
		append(&lines, l)
		if len(lines) > MAX_LINES {
			over = lines[0]
			ordered_remove(&lines, 0)
		}
	}
	if over != nil {
		hang_up(over, nil)
	}
}

@(private)
take_line :: proc(whom, asked, said: Digest) -> (found: ^Line) {
	sync.guard(&lines_lock)
	for l, i in lines {
		if l.whom == whom && l.asked == asked && l.said == said {
			ordered_remove(&lines, i)
			if time.tick_since(l.born) > LINE_LIFE {
				hang_up(l, nil)
				return nil
			}
			return l
		}
	}
	return nil
}
