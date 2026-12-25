package engine

import "../home"
import "../organism"
import "../wire"
import "core:strings"

// The OpenAI chat-completions dialect, as many hosts speak it.

@(private)
completions_body :: proc(p: home.Provider, system: string, messages: []Message, tools: []organism.Tool = nil) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	if p.way == .Watsonx {
		// It streams by its address, and stops at 1024 tokens unless told not to.
		wire.str_member(&b, "model_id", p.model)
		wire.str_member(&b, "project_id", p.project)
		wire.raw_member(&b, "max_tokens", "0")
	} else {
		wire.str_member(&b, "model", home.asked_name(p))
		wire.raw_member(&b, "stream", "true")
		wire.raw_member(&b, "stream_options", `{"include_usage":true}`)
	}
	// Hosts have no common way to turn reasoning off, so off sends nothing.
	if p.effort != "" && p.effort != "off" {
		wire.str_member(&b, "reasoning_effort", p.effort)
	}
	if len(tools) > 0 {
		wire.member(&b, "tools")
		strings.write_byte(&b, '[')
		for tool in tools {
			wire.comma(&b)
			strings.write_string(&b, `{"type":"function","function":`)
			offer(&b, tool, "parameters")
			strings.write_byte(&b, '}')
		}
		strings.write_byte(&b, ']')
	}

	// A host in thinking mode wants reasoning_content on every assistant message
	// once one had it. Mistral's schema has no such field and refuses it.
	reasoned := false
	if p.way != .Sap && !strings.contains(p.endpoint, "mistral.ai/") && !strings.contains(p.endpoint, "/publishers/mistralai/") {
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
	for m, i in messages {
		if m.role == .User {
			completions_said(&b, m.text, m.images)
			continue
		}
		wire.comma(&b)
		strings.write_byte(&b, '{')
		#partial switch m.role {
		case .Tool:
			wire.str_member(&b, "role", "tool")
			wire.str_member(&b, "tool_call_id", m.call_id)
			wire.str_member(&b, "content", m.text)
		case .Assistant:
			wire.str_member(&b, "role", "assistant")
			wire.str_member(&b, "content", m.text)
			if reasoned {
				wire.str_member(&b, "reasoning_content", thought_of(m))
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
		if m.role == .Tool {
			if shown := round_images(messages, i); len(shown) > 0 {
				completions_said(&b, IMAGES_ABOVE, shown)
			}
		}
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
completions_said :: proc(b: ^strings.Builder, text: string, images: []Image) {
	if text == "" && len(images) == 0 {
		return
	}
	wire.comma(b)
	strings.write_byte(b, '{')
	wire.str_member(b, "role", "user")
	if len(images) == 0 {
		wire.str_member(b, "content", text)
	} else {
		wire.member(b, "content")
		strings.write_byte(b, '[')
		if text != "" {
			strings.write_string(b, `{"type":"text"`)
			wire.str_member(b, "text", text)
			strings.write_byte(b, '}')
		}
		for image in images {
			wire.comma(b)
			strings.write_string(b, `{"type":"image_url","image_url":{`)
			wire.str_member(b, "url", data_url(image))
			strings.write_string(b, "}}")
		}
		strings.write_byte(b, ']')
	}
	strings.write_byte(b, '}')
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
