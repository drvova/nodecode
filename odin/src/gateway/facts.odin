package gateway

import "../history"
import "../messages"
import "../store"
import "../wire"
import "core:fmt"
import "core:strings"

// facts adds what an event of the log tells a client, as the Lisp gateway's
// AccumulatedFrame objects. A turn's start is two of them: the turn, then what
// it was asked.
@(private)
facts :: proc(out: ^[dynamic]string, session: string, event: store.Event) {
	kind := messages.named(&messages.FACTS, event.kind) or_else .Asked
	about, _ := wire.parse(event.payload, false, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	switch kind {
	case .Started:
		if parent := wire.str(about, "parent-turn-id"); parent != "" {
			wire.str_member(&b, "parent-turn-id", parent)
		}
		wake := wire.str(about, "wake") != ""
		if wake {
			wire.raw_member(&b, "wake", "true")
		}
		strings.write_byte(&b, '}')
		append(out, fact(session, event, .Started, strings.to_string(b), wire.str(about, "command-id")))
		b = strings.builder_make(context.temp_allocator)
		strings.write_string(&b, `{"message":{"role":"user"`)
		images := len(wire.array(about, "images"))
		wire.str_member(&b, "content", event.text if event.text != "" || images == 0 else fmt.tprintf("[%d images]", images))
		strings.write_byte(&b, '}')
		if typed := wire.str(about, "typed"); typed != "" {
			wire.str_member(&b, "typed", typed)
		}
		if wake {
			wire.raw_member(&b, "wake", "true")
		}
		if found := facts_in(wire.str(about, "aside")); found != "" {
			wire.str_member(&b, "facts", found)
		}
		strings.write_byte(&b, '}')
		append(out, fact(session, event, .Asked, strings.to_string(b), wire.str(about, "command-id")))
		return
	case .Answer:
		strings.write_string(&b, `"message":{"role":"assistant"`)
		wire.str_member(&b, "content", event.text)
		wire.str_member(&b, "model", wire.str(about, "model"))
		thought := strings.builder_make(context.temp_allocator)
		for t in wire.array(about, "thinking") {
			strings.write_string(&thought, wire.str(t, "text"))
		}
		if strings.builder_len(thought) > 0 {
			wire.str_member(&b, "reasoning_content", strings.to_string(thought))
		}
		strings.write_byte(&b, '}')
		if wire.str(about, "onward") != "" {
			wire.raw_member(&b, "goes-on", "true")
		}
		// What was read from the cache is no work of this answer.
		took := 0
		for part in ([]string{"input", "output", "cache-write"}) {
			took += wire.integer(about, "usage", part)
		}
		if took > 0 {
			wire.raw_member(&b, "tokens", fmt.tprint(took))
		}
		asked := history.Calls{count = 1, provider = wire.str(about, "provider"), model = wire.str(about, "model")}
		asked.usage = {wire.integer(about, "usage", "input"), wire.integer(about, "usage", "output"), wire.integer(about, "usage", "cache-read"), wire.integer(about, "usage", "cache-write")}
		if bill := priced({asked}); is_priced(bill) {
			wire.raw_member(&b, "dollars", fmt.tprintf("%.6f", bill.cost))
		}
	case .Call:
		wire.str_member(&b, "call-id", wire.str(about, "id"))
		wire.str_member(&b, "tool-name", wire.str(about, "name"))
		wire.str_member(&b, "arguments", event.text)
	case .Result:
		wire.str_member(&b, "call-id", wire.str(about, "id"))
		wire.str_member(&b, "result", event.text)
		failed := strings.has_prefix(event.text, "ERROR")
		steps := wire.array(about, "steps")
		for step in steps {
			failed ||= wire.str(step, "kind") == "failed"
		}
		wire.raw_member(&b, "failed", "true" if failed else "false")
		if len(steps) > 0 {
			wire.member(&b, "steps")
			wire.encode(&b, wire.at(about, "steps"))
		}
	case .Changed:
		wire.member(&b, "steps")
		wire.encode(&b, wire.at(about, "steps"))
	case .Failed:
		wire.str_member(&b, "detail", event.text)
	case .Errand_Ended:
		wire.str_member(&b, "answer", event.text)
		for key in ([]string{"id", "task", "outcome", "reason"}) {
			wire.str_member(&b, key, wire.str(about, key))
		}
		wire.member(&b, "files")
		wire.encode(&b, wire.at(about, "files"))
	case .Completed, .Cancelled:
	case .Asked:
		// It comes of a start, and is no event of the log.
		return
	}
	strings.write_byte(&b, '}')
	append(out, fact(session, event, kind, strings.to_string(b), ""))
}

@(private)
fact :: proc(session: string, event: store.Event, kind: messages.Fact, payload, command: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"seq":%d`, event.seq)
	wire.str_member(&b, "session_id", session)
	wire.str_member(&b, "turn_id", event.turn)
	strings.write_string(&b, `,"event":{`)
	wire.str_member(&b, "type", messages.FACTS[kind])
	wire.raw_member(&b, "payload", payload)
	fmt.sbprintf(&b, `,"metadata":{{"log_position":%d`, event.seq)
	wire.str_member(&b, "turn_id", event.turn)
	if command != "" {
		wire.str_member(&b, "command_id", command)
	}
	wire.str_member(&b, "occurred_at", event.at)
	strings.write_string(&b, "}}}")
	return strings.to_string(b)
}

// frame is one line to a client. session is empty, and sequence 0, for what is
// outside a session's stream; cursor is 0 for what is not in the log.
@(private)
frame :: proc(session, payload: string, sequence := 0, cursor := 0, durable := false) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"sequence":%d`, sequence)
	if session != "" {
		wire.str_member(&b, "session_id", session)
	}
	if cursor > 0 {
		wire.member(&b, "cursor")
		fmt.sbprint(&b, cursor)
	}
	if durable {
		wire.raw_member(&b, "durable", "true")
	}
	wire.raw_member(&b, "payload", payload)
	strings.write_string(&b, "}\n")
	return strings.to_string(b)
}

@(private)
delta :: proc(turn: string, kind: messages.Piece, text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	begin(&b, .Delta)
	wire.str_member(&b, "turn_id", turn)
	strings.write_string(&b, `,"delta":{`)
	wire.str_member(&b, "type", messages.PIECES[kind])
	if kind != .Reset {
		wire.str_member(&b, "text", text)
	}
	strings.write_string(&b, "}}")
	return strings.to_string(b)
}

// begin opens a payload with its type.
@(private)
begin :: proc(b: ^strings.Builder, kind: messages.Told) {
	strings.write_byte(b, '{')
	wire.str_member(b, "type", messages.TOLD[kind])
}

// event_told is a fact as it comes to who follows.
@(private)
event_told :: proc(fact: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	begin(&b, .Event)
	wire.raw_member(&b, "frame", fact)
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

@(private)
typed :: proc(kind: messages.Told, session: string, members: ..[2]string) -> string {
	b := strings.builder_make(context.temp_allocator)
	begin(&b, kind)
	if session != "" {
		wire.str_member(&b, "session_id", session)
	}
	for member in members {
		wire.str_member(&b, member[0], member[1])
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}
