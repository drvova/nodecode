package engine

import "../home"
import "../wire"
import "core:fmt"
import "core:strings"

// The OpenAI chat-completions dialect, as many hosts speak it.

@(private)
completions_body :: proc(p: home.Provider, system: string, messages: []Message) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "model", p.model)
	wire.raw_member(&b, "stream", "true")
	wire.raw_member(&b, "stream_options", `{"include_usage":true}`)
	// Hosts have no common way to turn reasoning off, so off sends nothing.
	if p.effort != "" && p.effort != "off" && p.effort != "none" {
		wire.str_member(&b, "reasoning_effort", p.effort)
	}
	wire.member(&b, "tools")
	fmt.sbprintf(&b, `[{{"type":"function","function":{{"name":"eval","parameters":%s`, EVAL_TOOL_SCHEMA)
	wire.str_member(&b, "description", EVAL_TOOL_TEXT)
	strings.write_string(&b, "}}]")

	// A host in thinking mode wants reasoning_content on every assistant message
	// once one had it. Mistral's schema has no such field and refuses it.
	reasoned := false
	if !strings.contains(p.endpoint, "mistral.ai/") {
		for m in messages {
			reasoned |= len(m.thinking) > 0
		}
	}
	wire.member(&b, "messages")
	strings.write_byte(&b, '[')
	strings.write_byte(&b, '{')
	wire.str_member(&b, "role", "system")
	wire.str_member(&b, "content", system)
	strings.write_byte(&b, '}')
	for m in messages {
		if m.role == .User && m.text == "" {
			continue
		}
		wire.comma(&b)
		strings.write_byte(&b, '{')
		switch m.role {
		case .User:
			wire.str_member(&b, "role", "user")
			wire.str_member(&b, "content", m.text)
		case .Tool:
			wire.str_member(&b, "role", "tool")
			wire.str_member(&b, "tool_call_id", m.call_id)
			wire.str_member(&b, "content", m.text)
		case .Assistant:
			wire.str_member(&b, "role", "assistant")
			wire.str_member(&b, "content", m.text)
			if reasoned {
				thought := strings.builder_make(context.temp_allocator)
				for t in m.thinking {
					strings.write_string(&thought, t.text)
				}
				wire.str_member(&b, "reasoning_content", strings.to_string(thought))
			}
			if len(m.calls) > 0 {
				wire.member(&b, "tool_calls")
				strings.write_byte(&b, '[')
				for call in m.calls {
					wire.comma(&b)
					strings.write_byte(&b, '{')
					wire.str_member(&b, "id", call.id)
					wire.str_member(&b, "type", "function")
					wire.member(&b, "function")
					strings.write_byte(&b, '{')
					wire.str_member(&b, "name", call.name)
					wire.str_member(&b, "arguments", call.arguments)
					strings.write_string(&b, "}}")
				}
				strings.write_byte(&b, ']')
			}
		}
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
completions_event :: proc(a: ^Assembly, chunk: wire.Value) {
	if error := wire.at(chunk, "error"); wire.object(error) != nil {
		a.error = strings.clone(wire.str(error, "message"))
		if a.error == "" {
			a.error = "the provider reported an error without a message"
		}
		a.status = wire.integer(error, "code")
	}
	if usage := wire.at(chunk, "usage"); wire.object(usage) != nil {
		// Its prompt count includes what the cache served; ours does not.
		cached := wire.integer(usage, "prompt_tokens_details", "cached_tokens")
		a.usage.cache_read = cached
		a.usage.input = max(0, wire.integer(usage, "prompt_tokens") - cached)
		a.usage.output = wire.integer(usage, "completion_tokens")
	}
	choices := wire.array(chunk, "choices")
	if len(choices) == 0 {
		return
	}
	delta := wire.at(choices[0], "delta")
	thought := wire.str(delta, "reasoning_content")
	if thought == "" {
		thought = wire.str(delta, "reasoning")
	}
	if thought != "" {
		strings.write_string(&block_at(a, -1, .Thinking).text, thought)
		show(a, .Thinking, thought)
	}
	text := wire.str(delta, "content")
	strings.write_string(&a.text, text)
	show(a, .Text, text)
	for call in wire.array(delta, "tool_calls") {
		block := block_at(a, wire.integer(call, "index"), .Call)
		if id := wire.str(call, "id"); id != "" && block.id == "" {
			block.id = strings.clone(id)
		}
		if name := wire.str(call, "function", "name"); name != "" && block.name == "" {
			block.name = strings.clone(name)
		}
		strings.write_string(&block.text, wire.str(call, "function", "arguments"))
	}
	switch wire.str(choices[0], "finish_reason") {
	case "":
	case "stop":
		a.finish = .Stop
	case "tool_calls", "function_call":
		a.finish = .Tool_Calls
	case "length":
		a.finish = .Length
	case "content_filter":
		a.finish = .Refused
	case:
		a.finish = .Other
	}
}
