package engine

import "../wire"
import "core:strings"

// Events cuts a body into its server-sent events and hands on each one's data
// as JSON. Both dialects put the event's type inside the data as well, so the
// `event:` lines are not needed.
@(private)
Events :: struct {
	line:    strings.Builder,
	event:   strings.Builder,
	handle:  proc(a: ^Assembly, data: wire.Value),
	answer:  ^Assembly,
	// Data that was no JSON. The stream is then not what it claims to be.
	garbled: bool,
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
	return !events.garbled && !events.answer.complete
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
}

@(private)
events_destroy :: proc(events: ^Events) {
	strings.builder_destroy(&events.line)
	strings.builder_destroy(&events.event)
}
