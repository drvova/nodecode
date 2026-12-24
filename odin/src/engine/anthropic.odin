package engine

import "../home"
import "../wire"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:strings"

// The Messages API dialect.

@(private)
ANTHROPIC_MAX_TOKENS :: 32_000

// Tokens of thinking per rung, for models that spend a budget.
@(private)
thinking_budget :: proc(effort: string) -> int {
	switch effort {
	case "", "off", "none":
		return 0
	case "minimal":
		return 1024
	case "low":
		return 4000
	case "medium":
		return 8000
	}
	return 16000
}

// adaptive says whether a model decides for itself how much to think. Those
// are the ones that declare a rung above high. One that declares nothing is
// taken for adaptive, as every current model is.
@(private)
adaptive :: proc(p: home.Provider) -> bool {
	for rung in p.efforts {
		if rung == "xhigh" || rung == "max" {
			return true
		}
	}
	return len(p.efforts) == 0
}

// thinking_prefix names what a reply's signed thinking is bound to. The API
// refuses a thinking block replayed behind another model, system prompt or tool
// set, so thinking goes back only behind the prefix it was made under. The
// messages need no part in it: window drops the thinking an eviction moved.
@(private)
thinking_prefix :: proc(p: home.Provider, system: string) -> string {
	text := strings.join({p.endpoint, p.model, system, EVAL_TOOL_SCHEMA, EVAL_TOOL_TEXT}, "\x00", context.temp_allocator)
	return string(hex.encode(hash.hash_string(.SHA256, text, context.temp_allocator)))
}

@(private)
anthropic_body :: proc(p: home.Provider, system: string, messages: []Message, prefix: string) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "model", p.model)
	wire.member(&b, "max_tokens")
	fmt.sbprint(&b, ANTHROPIC_MAX_TOKENS)
	wire.raw_member(&b, "stream", "true")
	thinks := p.effort != "" && p.effort != "off" && p.effort != "none"
	if thinks && adaptive(p) {
		// Without display the newest models leave the thinking text out.
		wire.raw_member(&b, "thinking", `{"type":"adaptive","display":"summarized"}`)
		wire.member(&b, "output_config")
		strings.write_byte(&b, '{')
		wire.str_member(&b, "effort", p.effort)
		strings.write_byte(&b, '}')
	} else if thinks {
		wire.member(&b, "thinking")
		fmt.sbprintf(&b, `{{"type":"enabled","budget_tokens":%d}}`, thinking_budget(p.effort))
	}
	wire.member(&b, "tools")
	fmt.sbprintf(&b, `[{{"name":"eval","input_schema":%s`, EVAL_TOOL_SCHEMA)
	wire.str_member(&b, "description", EVAL_TOOL_TEXT)
	strings.write_string(&b, "}]")

	// The cache reads up to a marked block. The marks: the system prompt, which
	// covers the tools before it, where the last request ended, and this one's end.
	wire.member(&b, "system")
	strings.write_string(&b, `[{"type":"text"`)
	wire.str_member(&b, "text", system)
	strings.write_string(&b, CACHE_MARK)
	strings.write_string(&b, "}]")

	last, before := -1, -1
	for m, i in messages {
		if m.role != .Assistant {
			// Neighbours of one role are one message on this wire.
			if last >= 0 && last != i - 1 {
				before = last
			}
			last = i
		}
	}
	wire.member(&b, "messages")
	strings.write_byte(&b, '[')
	open := false
	role: string
	for m, i in messages {
		if !has_blocks(m, prefix) {
			continue
		}
		this := "assistant" if m.role == .Assistant else "user"
		if !open || this != role {
			if open {
				strings.write_string(&b, "]}")
			}
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "role", this)
			wire.member(&b, "content")
			strings.write_byte(&b, '[')
			open, role = true, this
		}
		anthropic_blocks(&b, m, prefix, i == last || i == before)
	}
	if open {
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
CACHE_MARK :: `,"cache_control":{"type":"ephemeral"}`

// The API refuses an empty message and an empty text block.
@(private)
has_blocks :: proc(m: Message, prefix: string) -> bool {
	return m.role == .Tool || m.text != "" || len(m.calls) > 0 || (m.prefix == prefix && len(m.thinking) > 0)
}

@(private)
anthropic_blocks :: proc(b: ^strings.Builder, m: Message, prefix: string, mark: bool) {
	switch m.role {
	case .User:
		wire.comma(b)
		strings.write_string(b, `{"type":"text"`)
		wire.str_member(b, "text", m.text)
	case .Tool:
		wire.comma(b)
		strings.write_string(b, `{"type":"tool_result"`)
		wire.str_member(b, "tool_use_id", m.call_id)
		wire.str_member(b, "content", m.text)
	case .Assistant:
		if m.prefix == prefix {
			for t in m.thinking {
				if t.redacted != "" {
					wire.comma(b)
					strings.write_string(b, `{"type":"redacted_thinking"`)
					wire.str_member(b, "data", t.redacted)
					strings.write_byte(b, '}')
				} else if t.signature != "" {
					wire.comma(b)
					strings.write_string(b, `{"type":"thinking"`)
					wire.str_member(b, "thinking", t.text)
					wire.str_member(b, "signature", t.signature)
					strings.write_byte(b, '}')
				}
			}
		}
		if m.text != "" {
			wire.comma(b)
			strings.write_string(b, `{"type":"text"`)
			wire.str_member(b, "text", m.text)
			strings.write_byte(b, '}')
		}
		for call in m.calls {
			wire.comma(b)
			strings.write_string(b, `{"type":"tool_use"`)
			wire.str_member(b, "id", call.id)
			wire.str_member(b, "name", call.name)
			// The API wants an object here, whatever the model wrote.
			wire.raw_member(b, "input", call.arguments if is_object(call.arguments) else "{}")
			strings.write_byte(b, '}')
		}
		return
	}
	if mark {
		strings.write_string(b, CACHE_MARK)
	}
	strings.write_byte(b, '}')
}

@(private)
is_object :: proc(text: string) -> bool {
	value, ok := wire.parse(text, false, context.temp_allocator)
	return ok && wire.object(value) != nil || strings.trim_space(text) == "{}"
}

@(private)
anthropic_event :: proc(a: ^Assembly, frame: wire.Value) {
	index := wire.integer(frame, "index")
	switch wire.str(frame, "type") {
	case "message_start":
		anthropic_usage(a, wire.at(frame, "message", "usage"))
	case "content_block_start":
		switch wire.str(frame, "content_block", "type") {
		case "tool_use":
			block := block_at(a, index, .Call)
			block.id = strings.clone(wire.str(frame, "content_block", "id"))
			block.name = strings.clone(wire.str(frame, "content_block", "name"))
		case "thinking":
			block_at(a, index, .Thinking)
		case "redacted_thinking":
			block_at(a, index, .Thinking).redacted = strings.clone(wire.str(frame, "content_block", "data"))
		}
	case "content_block_delta":
		switch wire.str(frame, "delta", "type") {
		case "text_delta":
			text := wire.str(frame, "delta", "text")
			strings.write_string(&a.text, text)
			show(a, .Text, text)
		case "thinking_delta":
			text := wire.str(frame, "delta", "thinking")
			strings.write_string(&block_at(a, index, .Thinking).text, text)
			show(a, .Thinking, text)
		case "signature_delta":
			strings.write_string(&block_at(a, index, .Thinking).signature, wire.str(frame, "delta", "signature"))
		case "input_json_delta":
			strings.write_string(&block_at(a, index, .Call).text, wire.str(frame, "delta", "partial_json"))
		}
	case "message_delta":
		anthropic_usage(a, wire.at(frame, "usage"))
		switch wire.str(frame, "delta", "stop_reason") {
		case "":
		case "end_turn", "stop_sequence":
			a.finish = .Stop
		case "tool_use":
			a.finish = .Tool_Calls
		case "max_tokens":
			a.finish = .Length
		case "refusal":
			a.finish = .Refused
		case:
			a.finish = .Other
		}
	case "message_stop":
		a.complete = true
	case "error":
		kind := wire.str(frame, "error", "type")
		a.error = fmt.aprintf("%s: %s", kind, wire.str(frame, "error", "message"))
		switch kind {
		case "rate_limit_error":
			a.status = 429
		case "overloaded_error":
			a.status = 529
		case "api_error":
			a.status = 500
		case "invalid_request_error":
			a.status = 400
		case "authentication_error":
			a.status = 401
		case "permission_error":
			a.status = 403
		case "not_found_error":
			a.status = 404
		}
	}
}

// The last frame repeats counts cumulatively, some as zero: a zero never
// replaces a count already given.
@(private)
anthropic_usage :: proc(a: ^Assembly, usage: wire.Value) {
	take :: proc(into: ^int, usage: wire.Value, key: string) {
		if n, found := wire.integer(usage, key); found && n > 0 {
			into^ = n
		}
	}
	take(&a.usage.input, usage, "input_tokens")
	take(&a.usage.output, usage, "output_tokens")
	take(&a.usage.cache_read, usage, "cache_read_input_tokens")
	take(&a.usage.cache_write, usage, "cache_creation_input_tokens")
}
