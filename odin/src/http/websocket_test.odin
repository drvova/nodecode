package http

import "core:testing"

// Carries frames from memory, a byte at a time, and keeps what is sent.
@(private = "file")
Tape :: struct {
	said: []byte,
	sent: [dynamic]byte,
}

@(private = "file")
over_tape :: proc(tape: ^Tape, client := false) -> ^Websocket {
	ws := new(Websocket, context.temp_allocator)
	ws.data, ws.client = tape, client
	ws.receive = proc(data: rawptr, into: []byte) -> int {
		tape := (^Tape)(data)
		n := copy(into[:min(1, len(into))], tape.said)
		tape.said = tape.said[n:]
		return n
	}
	ws.transmit = proc(data: rawptr, bytes: []byte) -> bool {
		append(&(^Tape)(data).sent, ..bytes)
		return true
	}
	return ws
}

@(private = "file")
hear :: proc(said: []byte, client := false, limit := MAX_MESSAGE) -> (kind: Message, message: string, sent: []byte) {
	tape := Tape{said = said, sent = make([dynamic]byte, context.temp_allocator)}
	into := make([dynamic]byte, context.temp_allocator)
	kind = next_message(over_tape(&tape, client), &into, limit)
	return kind, string(into[:]), tape.sent[:]
}

@(test)
test_websocket_accept :: proc(t: ^testing.T) {
	// The example of RFC 6455, 1.3.
	testing.expect_value(t, websocket_accept("dGhlIHNhbXBsZSBub25jZQ=="), "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=")
}

@(test)
test_websocket_messages :: proc(t: ^testing.T) {
	// The examples of RFC 6455, 5.7.
	kind, message, _ := hear({0x81, 0x85, 0x37, 0xfa, 0x21, 0x3d, 0x7f, 0x9f, 0x4d, 0x51, 0x58})
	testing.expect_value(t, kind, Message.Text)
	testing.expect_value(t, message, "Hello")

	sent: []byte
	kind, message, sent = hear({0x01, 0x03, 'H', 'e', 'l', 0x89, 0x02, 'u', 'p', 0x80, 0x02, 'l', 'o'}, client = true)
	testing.expect_value(t, kind, Message.Text)
	testing.expect_value(t, message, "Hello")
	testing.expect(t, len(sent) == 8 && sent[0] == 0x8a && sent[1] == 0x82, "the ping is answered, masked")

	// A client's frames without a mask, a server's with one, a continuation of
	// nothing, a message inside another, an extension's bit, a long ping, and
	// one that is too long.
	for said in ([][]byte{{0x81, 0x01, 'a'}, {0x80, 0x81, 0, 0, 0, 0, 'a'}, {0x01, 0x81, 0, 0, 0, 0, 'a', 0x81, 0x81, 0, 0, 0, 0, 'b'}, {0xc1, 0x81, 0, 0, 0, 0, 'a'}, {0x89, 0xfe, 0, 126, 0, 0, 0, 0}, {0x81, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0, 0, 0, 0}}) {
		kind, _, _ = hear(said)
		testing.expectf(t, kind == .Closed, "%v was taken", said)
	}
	kind, _, _ = hear({0x81, 0x81, 0, 0, 0, 0, 'a'}, client = true)
	testing.expect_value(t, kind, Message.Closed)
	kind, _, _ = hear({0x01, 0x82, 0, 0, 0, 0, 'a', 'b', 0x80, 0x82, 0, 0, 0, 0, 'c', 'd'}, limit = 3)
	testing.expect_value(t, kind, Message.Closed)
}

@(test)
test_websocket_lengths :: proc(t: ^testing.T) {
	for size in ([]int{0, 125, 126, 65535, 65536}) {
		tape: Tape
		defer delete(tape.sent)
		payload := make([]byte, size, context.temp_allocator)
		for &b, i in payload {
			b = u8(i)
		}
		testing.expect(t, send_binary(over_tape(&tape, client = true), payload))
		kind, message, _ := hear(tape.sent[:])
		testing.expect_value(t, kind, Message.Binary)
		testing.expectf(t, message == string(payload), "%d bytes come back otherwise", size)
	}
}
