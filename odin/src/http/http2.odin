package http

import "core:encoding/endian"
import "core:fmt"
import "core:strconv"
import "core:strings"

// HTTP/2 (RFC 9113) as far as one request on a connection of its own needs it.
// gRPC has to have it: the outcome of a call comes in headers behind the body.

@(private)
Frame :: enum u8 {
	Data,
	Headers,
	Priority,
	Reset,
	Settings,
	Push,
	Ping,
	Goodbye,
	Window,
	Continued,
}

@(private)
END_STREAM :: 0x1
@(private)
ACK :: 0x1
@(private)
END_HEADERS :: 0x4
@(private)
PADDED :: 0x8
@(private)
PRIORITIZED :: 0x20

// The largest frame either end may send unless it was told otherwise; it is not.
@(private)
MAX_H2_FRAME :: 16384
// How much of the answer may be on its way.
@(private)
H2_WINDOW :: 1 << 20
@(private)
H2_FIRST_WINDOW :: 65535

@(private)
H2_HELLO :: "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

@(private)
send_frame :: proc(c: ^Connection, kind: Frame, flags: u8, stream: u32, payload: string) -> bool {
	head: [9]byte
	endian.unchecked_put_u32be(head[:], u32(len(payload)) << 8 | u32(kind))
	head[4] = flags
	endian.unchecked_put_u32be(head[5:], stream)
	// In one piece, or the peer would get a packet for each head.
	return send_all(c, strings.concatenate({string(head[:]), payload}, context.temp_allocator))
}

@(private)
allow_more :: proc(c: ^Connection, stream: u32, n: int) -> bool {
	more: [4]byte
	endian.unchecked_put_u32be(more[:], u32(n))
	return send_frame(c, .Window, 0, stream, string(more[:]))
}

@(private)
take_whole :: proc(c: ^Connection, into: []byte) -> bool {
	rest := into
	for len(rest) > 0 {
		if !receive(c) {
			return false
		}
		n := copy(rest, c.buffer[c.start:c.end])
		c.start += n
		rest = rest[n:]
	}
	return true
}

// talk_h2 sends the request on a connection that speaks HTTP/2, and reads its
// answer. The headers behind the body are put to those ahead of it.
@(private)
talk_h2 :: proc(c: ^Connection, url: Url, request: Request, response: ^Response) {
	STREAM :: u32(1)
	host := url.host

	settings: [18]byte
	for setting, i in ([][2]u32{{1, 0}, {2, 0}, {4, H2_WINDOW}}) {
		// No table of headers, nothing pushed, and how much may be on its way.
		endian.unchecked_put_u16be(settings[i * 6:], u16(setting[0]))
		endian.unchecked_put_u32be(settings[i * 6 + 2:], setting[1])
	}
	fields := strings.builder_make(context.temp_allocator)
	write_field(&fields, ":method", request.method)
	write_field(&fields, ":scheme", "https" if url.secure else "http")
	at_default := url.port == (443 if url.secure else 80)
	write_field(&fields, ":authority", bracketed(host) if at_default else fmt.tprintf("%s:%d", bracketed(host), url.port))
	write_field(&fields, ":path", url.path)
	for h in request.headers {
		if strings.contains_any(h.value, "\r\n") {
			failed(response, request.cancel, .Send, "the value of the %s header holds a line break", h.name)
			return
		}
		write_field(&fields, strings.to_lower(h.name, context.temp_allocator), h.value)
	}

	sent := send_all(c, H2_HELLO) && send_frame(c, .Settings, 0, 0, string(settings[:])) && allow_more(c, 0, H2_WINDOW - H2_FIRST_WINDOW)
	block := strings.to_string(fields)
	for first := true; sent && (first || block != ""); first = false {
		piece := block[:min(len(block), MAX_H2_FRAME)]
		block = block[len(piece):]
		flags := u8(END_HEADERS if block == "" else 0)
		if first && request.body == "" {
			flags |= END_STREAM
		}
		sent = send_frame(c, .Headers if first else .Continued, flags, STREAM, piece)
	}

	body := request.body
	// What the peer takes yet, of this stream and of all, and where a stream begins.
	of_stream, of_all, at_first := H2_FIRST_WINDOW, H2_FIRST_WINDOW, H2_FIRST_WINDOW
	kept := strings.builder_make()
	defer response.body = strings.to_string(kept)
	gathered := make([dynamic]byte, context.temp_allocator)
	payload: [MAX_H2_FRAME]byte
	ends_stream, gathering := false, false
	unsaid := 0
	for {
		for sent && body != "" && min(of_stream, of_all) > 0 {
			piece := body[:min(len(body), MAX_H2_FRAME, of_stream, of_all)]
			body = body[len(piece):]
			of_stream -= len(piece)
			of_all -= len(piece)
			sent = send_frame(c, .Data, END_STREAM if body == "" else 0, STREAM, piece)
		}
		head: [9]byte
		// A peer that refuses may close its end at once; what it said is still read.
		if !take_whole(c, head[:]) {
			failed(response, request.cancel, .Send if !sent else .Cut, "%s closed the connection, or stayed silent, %s", host, "while the request was sent" if !sent else "before it answered" if response.status == 0 else "in the middle of its answer")
			return
		}
		length, kind, flags := int(endian.unchecked_get_u32be(head[:]) >> 8), Frame(head[3]), head[4]
		stream := endian.unchecked_get_u32be(head[5:]) & 0x7fffffff
		if length > MAX_H2_FRAME || !take_whole(c, payload[:length]) {
			failed(response, request.cancel, .Bad_Answer if length > MAX_H2_FRAME else .Cut, "%s broke off an HTTP/2 frame, or sent one too large", host)
			return
		}
		data := payload[:length]
		if gathering && (kind != .Continued || stream != STREAM) {
			failed(response, request.cancel, .Bad_Answer, "%s broke off its headers", host)
			return
		}
		if (kind == .Data || kind == .Headers) && stream == STREAM {
			padding := 0
			if flags & PADDED != 0 && len(data) > 0 {
				padding = int(data[0])
				data = data[1:]
			}
			if kind == .Headers && flags & PRIORITIZED != 0 {
				data = data[min(5, len(data)):]
			}
			if padding > len(data) {
				failed(response, request.cancel, .Bad_Answer, "%s sent a frame that is all padding", host)
				return
			}
			data = data[:len(data) - padding]
			ends_stream = flags & END_STREAM != 0
		}
		#partial switch kind {
		case .Data:
			if stream != STREAM || response.status == 0 {
				failed(response, request.cancel, .Bad_Answer, "%s answered without a head", host)
				return
			}
			if response.status >= 200 && response.status < 300 {
				if request.on_body != nil && !request.on_body(request.data, data) {
					return
				}
			} else {
				strings.write_bytes(&kept, data[:min(len(data), max(0, MAX_ERROR_BODY - strings.builder_len(kept)))])
			}
			if ends_stream {
				return
			}
			if unsaid += length; unsaid >= H2_WINDOW / 2 {
				if !allow_more(c, 0, unsaid) || !allow_more(c, STREAM, unsaid) {
					sent = false
				}
				unsaid = 0
			}
		case .Headers, .Continued:
			if stream != STREAM || (kind == .Continued && !gathering) || len(gathered) + len(data) > MAX_HEAD {
				failed(response, request.cancel, .Bad_Answer, "%s sent headers that belong to nothing, or too many", host)
				return
			}
			append(&gathered, ..data)
			if gathering = flags & END_HEADERS == 0; gathering {
				continue
			}
			came := len(response.headers)
			if !read_fields(gathered[:], &response.headers) {
				failed(response, request.cancel, .Bad_Answer, "%s sent headers that cannot be read", host)
				return
			}
			clear(&gathered)
			if response.status == 0 {
				status, _ := strconv.parse_int(header(response^, ":status"), 10)
				if status < 100 {
					failed(response, request.cancel, .Bad_Answer, "%s answered without a status", host)
					return
				}
				if status < 200 && !ends_stream {
					// 1xx answers come ahead of the real one.
					resize(&response.headers, came)
					continue
				}
				response.status = status
			}
			if ends_stream {
				return
			}
		case .Settings:
			if flags & ACK != 0 {
				continue
			}
			for ; len(data) >= 6; data = data[6:] {
				if endian.unchecked_get_u16be(data) == 4 {
					now := int(endian.unchecked_get_u32be(data[2:]))
					of_stream += now - at_first
					at_first = now
				}
			}
			sent = send_frame(c, .Settings, ACK, 0, "") && sent
		case .Ping:
			if flags & ACK == 0 {
				sent = send_frame(c, .Ping, ACK, 0, string(data)) && sent
			}
		case .Window:
			if len(data) == 4 {
				more := int(endian.unchecked_get_u32be(data) & 0x7fffffff)
				if stream == 0 {
					of_all += more
				} else if stream == STREAM {
					of_stream += more
				}
			}
		case .Reset, .Goodbye:
			// A goodbye may let what was begun come to its end.
			at := 0 if kind == .Reset else 4
			if len(data) < at + 4 || (kind == .Reset && stream != STREAM) || (kind == .Goodbye && endian.unchecked_get_u32be(data) & 0x7fffffff >= STREAM) {
				continue
			}
			failed(response, request.cancel, .Cut, "%s broke off the answer (HTTP/2 error %d)", host, endian.unchecked_get_u32be(data[at:]))
			return
		case .Push:
			failed(response, request.cancel, .Bad_Answer, "%s pushed what nobody asked for", host)
			return
		}
	}
}
