package engine

import "../home"
import "../wire"
import "core:strings"

// SAP AI Core takes a conversation as chat completions does, inside a
// configuration of its orchestration service, and answers with the chunks of
// that dialect inside its own events.

// sap_body puts a chat-completions request into one of orchestration. The last
// message has to be a template. Its text is a value for that and no part of it:
// what a person or a file says may look like a blank to fill in.
@(private)
sap_body :: proc(p: home.Provider, request: string) -> string {
	asked, _ := wire.parse(request, false, context.temp_allocator)
	messages := wire.array(asked, "messages")
	last := messages[len(messages) - 1]
	b := strings.builder_make()
	strings.write_string(&b, `{"config":{"stream":{"enabled":true},"modules":{"prompt_templating":{"model":{`)
	wire.str_member(&b, "name", home.asked_name(p))
	strings.write_string(&b, `,"params":{"stream_options":{"include_usage":true}`)
	// The other vendors' models have it under names of their own.
	if effort := wire.str(asked, "reasoning_effort"); effort != "" && strings.has_prefix(home.asked_name(p), "gpt-") {
		wire.str_member(&b, "reasoning_effort", effort)
	}
	strings.write_string(&b, `}},"prompt":{"template":[{`)
	BLANK :: `"{{?said}}"`
	said, blank := "", false
	for key, value in wire.object(last) {
		if key != "content" {
			wire.member(&b, key)
			wire.encode(&b, value)
		}
	}
	wire.member(&b, "content")
	if parts := wire.array(last, "content"); parts != nil {
		strings.write_byte(&b, '[')
		for part in parts {
			wire.comma(&b)
			if wire.str(part, "type") != "text" {
				wire.encode(&b, part)
				continue
			}
			// There is one at most.
			said, blank = wire.str(part, "text"), true
			strings.write_string(&b, `{"type":"text","text":` + BLANK + "}")
		}
		strings.write_byte(&b, ']')
	} else {
		said, blank = wire.str(last, "content"), true
		strings.write_string(&b, BLANK)
	}
	strings.write_string(&b, "}]")
	if tools := wire.at(asked, "tools"); tools != nil {
		wire.member(&b, "tools")
		wire.encode(&b, tools)
	}
	strings.write_string(&b, `}}}},"placeholder_values":{`)
	if blank {
		wire.str_member(&b, "said", said)
	}
	strings.write_string(&b, `},"messages_history":[`)
	for m in messages[:len(messages) - 1] {
		wire.comma(&b)
		wire.encode(&b, m)
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
sap_event :: proc(a: ^Assembly, chunk: wire.Value) {
	if errors := wire.array(chunk, "error"); len(errors) > 0 {
		a.error, a.status = strings.clone(wire.str(errors[0], "message")), wire.integer(errors[0], "code")
		return
	}
	if wire.at(chunk, "error") != nil {
		completions_event(a, chunk)
		return
	}
	completions_event(a, wire.at(chunk, "final_result"))
}
