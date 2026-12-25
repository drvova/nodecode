package http

import "../sys"
import "core:crypto"
import "core:crypto/legacy/sha1"
import "core:encoding/base64"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

// Websocket is one end of a WebSocket (RFC 6455), whatever carries it. One
// thread may read while others write. No extension is offered or taken.
Websocket :: struct {
	data:       rawptr,
	// 0 when the connection has ended.
	receive:    proc(data: rawptr, into: []byte) -> int,
	transmit:   proc(data: rawptr, bytes: []byte) -> bool,
	// The client's end, whose frames are masked.
	client:     bool,

	writing:    sync.Mutex,
	// What was read and not used yet. A server that read the request into it
	// leaves what came behind the head.
	buffer:     [32 * 1024]byte,
	start, end: int,

	// What the peer's goodbye said: 0 and nothing when it left without one.
	code:       int,
	reason:     string,
}

Message :: enum {
	Closed,
	Text,
	Binary,
}

MAX_MESSAGE :: 64 * 1024 * 1024

@(private)
Opcode :: enum u8 {
	Continued = 0,
	Text      = 1,
	Binary    = 2,
	Close     = 8,
	Ping      = 9,
	Pong      = 10,
}

// open_websocket asks an address, http or https, for a WebSocket. Without one,
// ws is nil and response says why: a failure, or the status it answered with.
open_websocket :: proc(request: Request) -> (ws: ^Websocket, response: Response) {
	nonce: [16]byte
	crypto.rand_bytes(nonce[:])
	key := base64.encode(nonce[:], allocator = context.temp_allocator)
	headers := make([dynamic]Header, context.temp_allocator)
	append(&headers, ..request.headers)
	append(&headers, Header{"Sec-WebSocket-Version", "13"}, Header{"Sec-WebSocket-Key", key})
	asked := request
	asked.method, asked.headers, asked.upgrade = "GET", headers[:], true

	c := new(Connection)
	if !begin(c, asked, &response) {
		hang_up(c, request.cancel)
		return
	}
	if response.status >= 400 {
		read_body(c, asked, &response)
	}
	if response.status != 101 || header(response, "sec-websocket-accept") != websocket_accept(key) {
		if response.status == 101 {
			response.failure = .Bad_Answer
			response.detail = fmt.aprintf("%s took the upgrade without the proof of a WebSocket", c.host)
		}
		hang_up(c, request.cancel)
		return
	}
	ws = new(Websocket)
	ws.data, ws.client = c, true
	ws.receive = proc(data: rawptr, into: []byte) -> int {
		peer := (^Connection)(data)
		if !receive(peer) {
			return 0
		}
		n := copy(into, peer.buffer[peer.start:peer.end])
		peer.start += n
		return n
	}
	ws.transmit = proc(data: rawptr, bytes: []byte) -> bool {
		return send_all((^Connection)(data), string(bytes))
	}
	return
}

// close_websocket ends one that open_websocket opened. Nobody may use it any more.
close_websocket :: proc(ws: ^Websocket, cancel: ^Cancel) {
	hang_up((^Connection)(ws.data), cancel)
	delete(ws.reason)
	free(ws)
}

// lend_websocket has a cancel end an opened one, or no longer.
lend_websocket :: proc(ws: ^Websocket, cancel: ^Cancel, lent := true) {
	on_descriptor(cancel, sys.FD((^Connection)(ws.data).tcp), lent)
}

// limit_silence sets how long the peer of an opened one may say nothing.
limit_silence :: proc(ws: ^Websocket, limit: time.Duration) {
	allow_silence((^Connection)(ws.data), limit)
}

// websocket_accept is the server's proof that it read the client's key.
websocket_accept :: proc(key: string) -> string {
	digest: [sha1.DIGEST_SIZE]byte
	ctx: sha1.Context
	sha1.init(&ctx)
	sha1.update(&ctx, transmute([]byte)strings.concatenate({key, "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"}, context.temp_allocator))
	sha1.final(&ctx, digest[:])
	return base64.encode(digest[:], allocator = context.temp_allocator)
}

// next_message reads a whole message into `into`, answering pings on the way.
// Closed is the end: a goodbye, a cut connection, or a peer that breaks the
// protocol or sends more than the limit.
next_message :: proc(ws: ^Websocket, into: ^[dynamic]byte, limit := MAX_MESSAGE) -> Message {
	clear(into)
	kind := Message.Closed
	for {
		head: [14]byte
		if !take(ws, head[:2]) {
			return .Closed
		}
		final, op := head[0] & 0x80 != 0, Opcode(head[0] & 0x0f)
		masked := head[1] & 0x80 != 0
		length := u64(head[1] & 0x7f)
		if head[0] & 0x70 != 0 || masked == ws.client {
			return .Closed
		}
		if more := 2 if length == 126 else 8 if length == 127 else 0; more > 0 {
			if !take(ws, head[2:][:more]) {
				return .Closed
			}
			length = 0
			for b in head[2:][:more] {
				length = length << 8 | u64(b)
			}
		}
		mask: [4]byte
		if masked && !take(ws, mask[:]) {
			return .Closed
		}
		if op >= .Close {
			control: [125]byte
			if !final || length > len(control) || !take(ws, control[:length]) {
				return .Closed
			}
			said := control[:length]
			unmask(said, mask)
			#partial switch op {
			case .Close:
				if len(said) >= 2 {
					ws.code, ws.reason = int(said[0]) << 8 | int(said[1]), strings.clone(string(said[2:]))
				}
				transmit_frame(ws, .Close, true, said[:min(len(said), 2)])
				return .Closed
			case .Ping:
				if !transmit_frame(ws, .Pong, true, said) {
					return .Closed
				}
			case .Pong:
			case:
				return .Closed
			}
			continue
		}
		switch {
		case op == .Continued && kind != .Closed:
		case op == .Text && kind == .Closed:
			kind = .Text
		case op == .Binary && kind == .Closed:
			kind = .Binary
		case:
			return .Closed
		}
		had := len(into)
		if length > u64(limit - had) {
			return .Closed
		}
		resize(into, had + int(length))
		if !take(ws, into[had:]) {
			return .Closed
		}
		unmask(into[had:], mask)
		if final {
			return kind
		}
	}
}

send_text :: proc(ws: ^Websocket, text: string) -> bool {
	return transmit_frame(ws, .Text, true, transmute([]byte)text)
}

send_binary :: proc(ws: ^Websocket, bytes: []byte) -> bool {
	return transmit_frame(ws, .Binary, true, bytes)
}

// say_goodbye tells the peer that nothing follows.
say_goodbye :: proc(ws: ^Websocket) -> bool {
	return transmit_frame(ws, .Close, true, {0x03, 0xe8})
}

// read_ahead fills what is free of the buffer once. A server reads a request with it.
read_ahead :: proc(ws: ^Websocket) -> bool {
	n := ws.receive(ws.data, ws.buffer[ws.end:])
	ws.end += max(n, 0)
	return n > 0
}

@(private)
take :: proc(ws: ^Websocket, into: []byte) -> bool {
	rest := into
	for len(rest) > 0 {
		if ws.start == ws.end {
			ws.start, ws.end = 0, 0
			if !read_ahead(ws) {
				return false
			}
		}
		n := copy(rest, ws.buffer[ws.start:ws.end])
		ws.start += n
		rest = rest[n:]
	}
	return true
}

@(private)
unmask :: proc(bytes: []byte, mask: [4]byte) {
	if mask != {} {
		for &b, i in bytes {
			b ~= mask[i & 3]
		}
	}
}

@(private)
transmit_frame :: proc(ws: ^Websocket, op: Opcode, final: bool, payload: []byte) -> bool {
	frame := make([dynamic]byte, 0, len(payload) + 14)
	defer delete(frame)
	append(&frame, u8(op) | (0x80 if final else 0))
	masks: u8 = 0x80 if ws.client else 0
	switch size := len(payload); {
	case size < 126:
		append(&frame, masks | u8(size))
	case size < 65536:
		append(&frame, masks | 126, u8(size >> 8), u8(size))
	case:
		append(&frame, masks | 127)
		for shift := 56; shift >= 0; shift -= 8 {
			append(&frame, u8(u64(size) >> uint(shift)))
		}
	}
	at := len(frame)
	mask: [4]byte
	if ws.client {
		crypto.rand_bytes(mask[:])
		append(&frame, ..mask[:])
		at += 4
	}
	append(&frame, ..payload)
	unmask(frame[at:], mask)
	sync.guard(&ws.writing)
	return ws.transmit(ws.data, frame[:])
}
