package engine

import "../wire"
import "core:strings"
import "core:sync"
import "core:time"

// Events cuts a body into its server-sent events and hands on each one's data
// as JSON. Every dialect puts the event's type inside the data as well, so the
// `event:` lines are not needed.
@(private)
Events :: struct {
	line:    strings.Builder,
	event:   strings.Builder,
	handle:  proc(a: ^Assembly, data: wire.Value),
	answer:  ^Assembly,
	// Data that was no JSON. The stream is then not what it claims to be.
	garbled: bool,
	// Posted once, when the answer has begun; nil when nobody waits for that.
	begun:   ^sync.Sema,
	// When it had; zero before that.
	first:   time.Tick,
}

@(private)
events_feed :: proc(data: rawptr, piece: []byte) -> bool {
	events := (^Events)(data)
	for c in piece {
		if c != '\n' {
			strings.write_byte(&events.line, c)
			continue
		}
		line := strings.trim_suffix(strings.to_string(events.line), "\r")
		if line == "" {
			dispatch(events)
		} else if strings.has_prefix(line, "data:") {
			if strings.builder_len(events.event) > 0 {
				strings.write_byte(&events.event, '\n')
			}
			strings.write_string(&events.event, strings.trim_prefix(line[len("data:"):], " "))
		}
		strings.builder_reset(&events.line)
	}
	return !events.garbled && !events.answer.complete && events.answer.looped == ""
}

@(private)
dispatch :: proc(events: ^Events) {
	text := strings.to_string(events.event)
	if text == "" {
		return
	}
	defer strings.builder_reset(&events.event)
	if strings.trim_space(text) == "[DONE]" {
		events.answer.complete = true
		return
	}
	value, ok := wire.parse(text, false, context.temp_allocator)
	if !ok {
		events.garbled = true
		return
	}
	events.handle(events.answer, value)
	if a := events.answer; a.error != "" && a.until == {} && (a.status == 429 || says_limit(a.error) || says_limit(text)) {
		a.status = 429
		a.until, _ = reset_of(nil, value)
	}
	mark_begun(events)
}

// mark_begun notes when the answer's first word came.
@(private)
mark_begun :: proc(events: ^Events) {
	if events.first == {} && (len(events.answer.blocks) > 0 || strings.builder_len(events.answer.text) > 0) {
		events.first = time.tick_now()
		if events.begun != nil {
			sync.sema_post(events.begun)
			events.begun = nil
		}
	}
}

@(private)
events_destroy :: proc(events: ^Events) {
	strings.builder_destroy(&events.line)
	strings.builder_destroy(&events.event)
}
