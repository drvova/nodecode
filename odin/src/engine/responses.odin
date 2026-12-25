package engine

import "../home"
import "../organism"
import "../wire"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:strings"

// The OpenAI Responses dialect. Nothing is stored on the other side: each
// request carries the whole conversation, the model's own reasoning included,
// which the API hands out encrypted for that. A line that stays open carries less
// (see lines.odin): only what is there from `since` on, behind the answer `after`.

@(private)
responses_body :: proc(p: home.Provider, system: string, messages: []Message, prefix: string, tools: []organism.Tool = nil, since := 0, after := "") -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "model", home.asked_name(p))
	wire.raw_member(&b, "store", "false")
	if p.websocket {
		wire.str_member(&b, "type", "response.create")
		if after != "" {
			wire.str_member(&b, "previous_response_id", after)
		}
	} else {
		wire.raw_member(&b, "stream", "true")
	}
	wire.str_member(&b, "instructions", system)
	// Requests that begin alike should land on the machine that has it cached.
	key := hash.hash_string(.SHA256, strings.join({p.id, p.model, system, offered(tools)}, "\x00", context.temp_allocator), context.temp_allocator)
	wire.str_member(&b, "prompt_cache_key", string(hex.encode(key[:16], context.temp_allocator)))
	if p.reasons != .No && p.effort != "" {
		wire.member(&b, "reasoning")
		strings.write_byte(&b, '{')
		wire.str_member(&b, "effort", "none" if p.effort == "off" else p.effort)
		if p.summary != "" && p.effort != "off" {
			wire.str_member(&b, "summary", p.summary)
		}
		strings.write_byte(&b, '}')
	}
	if p.reasons != .No {
		wire.raw_member(&b, "include", `["reasoning.encrypted_content"]`)
	}
	if len(tools) > 0 {
		wire.member(&b, "tools")
		strings.write_byte(&b, '[')
		for tool in tools {
			wire.comma(&b)
			offer(&b, tool, "parameters", "function")
		}
		strings.write_byte(&b, ']')
	}

	// DeepSeek's thinking models, and Kimi's, want reasoning on every answer they are shown.
	model := strings.to_lower(p.model, context.temp_allocator)
	always := strings.contains(model, "deepseek") || (strings.contains(model, "kimi") && strings.contains(model, "thinking"))

	wire.member(&b, "input")
	strings.write_byte(&b, '[')
	for i in since ..< len(messages) {
		m := messages[i]
		switch m.role {
		case .User:
			responses_said(&b, m.text, m.images)
		case .Tool:
			wire.comma(&b)
			strings.write_string(&b, `{"type":"function_call_output"`)
			wire.str_member(&b, "call_id", m.call_id)
			wire.str_member(&b, "output", m.text)
			strings.write_byte(&b, '}')
			if shown := round_images(messages, i); len(shown) > 0 {
				responses_said(&b, IMAGES_ABOVE, shown)
			}
		case .Assistant:
			reasoned := false
			for t in m.thinking {
				if m.prefix != prefix || t.id == "" || (t.text == "" && t.signature == "") {
					continue
				}
				reasoned = true
				wire.comma(&b)
				strings.write_string(&b, `{"type":"reasoning"`)
				wire.str_member(&b, "id", t.id)
				wire.member(&b, "summary")
				strings.write_byte(&b, '[')
				if t.text != "" {
					strings.write_string(&b, `{"type":"summary_text"`)
					wire.str_member(&b, "text", t.text)
					strings.write_byte(&b, '}')
				}
				strings.write_byte(&b, ']')
				if t.signature != "" {
					wire.str_member(&b, "encrypted_content", t.signature)
				}
				strings.write_byte(&b, '}')
			}
			if always && !reasoned {
				wire.comma(&b)
				strings.write_string(&b, `{"type":"reasoning","summary":[],"content":[{"type":"reasoning_text"`)
				wire.str_member(&b, "text", thought_of(m) if len(m.thinking) > 0 else " ")
				strings.write_string(&b, "}]}")
			}
			if m.text != "" {
				wire.comma(&b)
				strings.write_string(&b, `{"role":"assistant","content":[{"type":"output_text"`)
				wire.str_member(&b, "text", m.text)
				strings.write_string(&b, "}]}")
			}
			for call in m.calls {
				wire.comma(&b)
				strings.write_string(&b, `{"type":"function_call"`)
				wire.str_member(&b, "call_id", call.id)
				wire.str_member(&b, "name", call.name)
				wire.str_member(&b, "arguments", call.arguments)
				strings.write_byte(&b, '}')
			}
		}
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
responses_said :: proc(b: ^strings.Builder, text: string, images: []Image) {
	if text == "" && len(images) == 0 {
		return
	}
	wire.comma(b)
	strings.write_string(b, `{"role":"user","content":[`)
	if text != "" {
		strings.write_string(b, `{"type":"input_text"`)
		wire.str_member(b, "text", text)
		strings.write_byte(b, '}')
	}
	for image in images {
		wire.comma(b)
		strings.write_string(b, `{"type":"input_image"`)
		wire.str_member(b, "image_url", data_url(image))
		strings.write_byte(b, '}')
	}
	strings.write_string(b, "]}")
}

@(private)
responses_event :: proc(a: ^Assembly, frame: wire.Value) {
	at := wire.integer(frame, "output_index")
	switch wire.str(frame, "type") {
	case "response.output_text.delta", "response.refusal.delta":
		text := wire.str(frame, "delta")
		strings.write_string(&a.text, text)
		show(a, .Text, text)
	case "response.output_item.added", "response.output_item.done":
		item := wire.at(frame, "item")
		switch wire.str(item, "type") {
		case "reasoning":
			block := block_at(a, at, .Thinking)
			if block.id == "" {
				block.id = strings.clone(wire.str(item, "id"))
			}
			if sealed := wire.str(item, "encrypted_content"); sealed != "" {
				strings.builder_reset(&block.signature)
				strings.write_string(&block.signature, sealed)
			}
		case "function_call":
			block := block_at(a, at, .Call)
			if block.id == "" {
				block.id = strings.clone(wire.str(item, "call_id"))
				block.name = strings.clone(wire.str(item, "name"))
			}
			// A host may send the arguments only once they are whole.
			if whole := wire.str(item, "arguments"); strings.builder_len(block.text) == 0 {
				strings.write_string(&block.text, whole)
			}
		}
	case "response.function_call_arguments.delta":
		strings.write_string(&block_at(a, at, .Call).text, wire.str(frame, "delta"))
	case "response.reasoning_summary_part.added":
		if wire.integer(frame, "summary_index") > 0 {
			strings.write_string(&block_at(a, at, .Thinking).text, "\n\n")
			show(a, .Thinking, "\n\n")
		}
	case "response.reasoning_summary_text.delta", "response.reasoning_text.delta":
		text := wire.str(frame, "delta")
		strings.write_string(&block_at(a, at, .Thinking).text, text)
		show(a, .Thinking, text)
	case "response.completed":
		responses_usage(a, frame)
		a.finish, a.complete = .Stop, true
		a.id = strings.clone(wire.str(frame, "response", "id"))
		for block in a.blocks {
			if block.kind == .Call {
				a.finish = .Tool_Calls
			}
		}
	case "response.incomplete":
		responses_usage(a, frame)
		a.complete = true
		a.finish = .Refused if wire.str(frame, "response", "incomplete_details", "reason") == "content_filter" else .Length
	case "response.failed":
		responses_usage(a, frame)
		responses_error(a, wire.at(frame, "response", "error"))
	case "error":
		error := wire.at(frame, "error")
		responses_error(a, error if wire.object(error) != nil else frame)
		// A WebSocket has no other place for it.
		if a.status == 0 {
			a.status = wire.integer(frame, "status")
		}
	}
}

@(private)
responses_usage :: proc(a: ^Assembly, frame: wire.Value) {
	usage := wire.at(frame, "response", "usage")
	cached := wire.integer(usage, "input_tokens_details", "cached_tokens")
	a.usage.cache_read = cached
	a.usage.input = max(0, wire.integer(usage, "input_tokens") - cached)
	a.usage.output = wire.integer(usage, "output_tokens")
}

@(private)
responses_error :: proc(a: ^Assembly, error: wire.Value) {
	code, message := wire.str(error, "code"), wire.str(error, "message")
	a.error = fmt.aprintf("%s%s%s", code, ": " if code != "" && message != "" else "", message)
	if a.error == "" {
		a.error = "the provider reported an error without a message"
	}
	switch code {
	case "rate_limit_exceeded":
		a.status = 429
	case "context_length_exceeded", "model_context_window_exceeded", "insufficient_quota", "usage_not_included", "invalid_prompt", "cyber_policy":
		// Asked again, it would fail again.
		a.status = 400
	}
}
