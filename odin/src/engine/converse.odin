package engine

import "../home"
import "../organism"
import "../wire"
import "core:encoding/endian"
import "core:fmt"
import "core:hash"
import "core:strings"

// Amazon Bedrock's Converse dialect, which has one shape for the models of every
// maker, and streams in frames of its own instead of server-sent events.

@(private)
is_claude :: proc(p: home.Provider) -> bool {
	return strings.contains(p.model, "claude")
}

@(private)
converse_body :: proc(p: home.Provider, system: string, messages: []Message, prefix: string, tools: []organism.Tool = nil) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	most := min(ANTHROPIC_MAX_TOKENS, p.output) if p.output > 0 else ANTHROPIC_MAX_TOKENS
	if is_claude(p) || p.output > 0 {
		wire.member(&b, "inferenceConfig")
		fmt.sbprintf(&b, `{{"maxTokens":%d}}`, most)
	}
	fields := strings.builder_make(context.temp_allocator)
	if is_claude(p) {
		claude_thinking(&fields, p, most)
	} else if p.effort != "" && p.effort != "off" && (strings.contains(p.model, "openai.") || strings.contains(p.model, "xai.")) {
		wire.member(&fields, "reasoning")
		strings.write_byte(&fields, '{')
		wire.str_member(&fields, "effort", p.effort)
		strings.write_byte(&fields, '}')
	}
	if strings.builder_len(fields) > 0 {
		wire.member(&b, "additionalModelRequestFields")
		fmt.sbprintf(&b, "{{%s}}", strings.trim_prefix(strings.to_string(fields), ","))
	}
	if len(tools) > 0 {
		wire.member(&b, "toolConfig")
		strings.write_string(&b, `{"tools":[`)
		for tool in tools {
			wire.comma(&b)
			strings.write_string(&b, `{"toolSpec":`)
			it := tool
			it.schema = fmt.tprintf(`{{"json":%s}}`, tool.schema)
			offer(&b, it, "inputSchema")
			strings.write_byte(&b, '}')
		}
		strings.write_string(&b, "]}")
	}

	// Claude 3 has models that refuse the mark.
	marks := is_claude(p) && !strings.contains(p.model, "claude-3-")
	wire.member(&b, "system")
	strings.write_string(&b, "[{")
	wire.str_member(&b, "text", system)
	strings.write_byte(&b, '}')
	if marks {
		strings.write_string(&b, CACHE_POINT)
	}
	strings.write_byte(&b, ']')

	wire.member(&b, "messages")
	strings.write_byte(&b, '[')
	role := ""
	for m, i in messages {
		blocks := strings.builder_make(context.temp_allocator)
		converse_blocks(&blocks, messages, i, prefix, len(tools) > 0)
		if strings.builder_len(blocks) == 0 {
			continue
		}
		this := "assistant" if m.role == .Assistant else "user"
		// Neighbours of one role are one message on this wire.
		if this != role {
			if role != "" {
				strings.write_string(&b, "]}")
			}
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "role", this)
			wire.member(&b, "content")
			strings.write_byte(&b, '[')
			role = this
		} else {
			wire.comma(&b)
		}
		strings.write_string(&b, strings.to_string(blocks))
	}
	if marks && role == "user" {
		strings.write_string(&b, CACHE_POINT)
	}
	if role != "" {
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
CACHE_POINT :: `,{"cachePoint":{"type":"default"}}`

// converse_blocks writes a message's blocks, none for one that is empty. The API
// takes calls and results only beside the tools: without those they are text.
@(private)
converse_blocks :: proc(b: ^strings.Builder, messages: []Message, i: int, prefix: string, with_tools: bool) {
	said :: proc(b: ^strings.Builder, text: string) {
		// It refuses a blank text.
		if strings.trim_space(text) == "" {
			return
		}
		wire.comma(b)
		strings.write_byte(b, '{')
		wire.str_member(b, "text", text)
		strings.write_byte(b, '}')
	}
	m := messages[i]
	switch m.role {
	case .User:
		for image in m.images {
			converse_image(b, image)
		}
		said(b, m.text)
	case .Tool:
		if !with_tools {
			said(b, fmt.tprintf("[result] %s", m.text))
			return
		}
		wire.comma(b)
		strings.write_string(b, `{"toolResult":{`)
		wire.str_member(b, "toolUseId", m.call_id)
		wire.member(b, "content")
		strings.write_string(b, "[{")
		wire.str_member(b, "text", m.text)
		strings.write_string(b, `}],"status":"success"}}`)
		if shown := round_images(messages, i); len(shown) > 0 {
			said(b, IMAGES_ABOVE)
			for image in shown {
				converse_image(b, image)
			}
		}
	case .Assistant:
		for t in m.thinking {
			if m.prefix != prefix || (t.signature == "" && t.redacted == "") {
				continue
			}
			wire.comma(b)
			strings.write_string(b, `{"reasoningContent":{`)
			if t.redacted != "" {
				wire.str_member(b, "redactedContent", t.redacted)
			} else {
				wire.member(b, "reasoningText")
				strings.write_byte(b, '{')
				wire.str_member(b, "text", t.text)
				wire.str_member(b, "signature", t.signature)
				strings.write_byte(b, '}')
			}
			strings.write_string(b, "}}")
		}
		said(b, m.text)
		for call in m.calls {
			if !with_tools {
				said(b, fmt.tprintf("[called %s] %s", call.name, call.arguments))
				continue
			}
			wire.comma(b)
			strings.write_string(b, `{"toolUse":{`)
			wire.str_member(b, "toolUseId", call.id)
			wire.str_member(b, "name", call.name)
			wire.raw_member(b, "input", call.arguments if is_object(call.arguments) else "{}")
			strings.write_string(b, "}}")
		}
	}
}

@(private)
converse_image :: proc(b: ^strings.Builder, image: Image) {
	wire.comma(b)
	strings.write_string(b, `{"image":{`)
	wire.str_member(b, "format", strings.trim_prefix(image.media, "image/"))
	wire.member(b, "source")
	strings.write_byte(b, '{')
	wire.str_member(b, "bytes", image_data(image))
	strings.write_string(b, "}}}")
}

// frames_feed is events_feed for a body of frames: it hands on each one's JSON
// as the only member of an object, named after what the frame's head says it is.
@(private)
frames_feed :: proc(data: rawptr, piece: []byte) -> bool {
	events := (^Events)(data)
	strings.write_bytes(&events.line, piece)
	for {
		held := events.line.buf[:]
		// Its length, that of its head, and a sum over both.
		if len(held) < 12 {
			break
		}
		whole, head := int(endian.unchecked_get_u32be(held)), int(endian.unchecked_get_u32be(held[4:]))
		if endian.unchecked_get_u32be(held[8:]) != hash.crc32(held[:8]) || whole < 16 + head || whole > MAX_FRAME {
			events.garbled = true
			return false
		}
		if len(held) < whole {
			break
		}
		if endian.unchecked_get_u32be(held[whole - 4:]) != hash.crc32(held[:whole - 4]) {
			events.garbled = true
			return false
		}
		kind, why := frame_kind(held[12:12 + head])
		body := string(held[12 + head:whole - 4])
		if kind != "" {
			strings.write_byte(&events.event, '{')
			wire.member(&events.event, kind)
			if why != "" {
				strings.write_byte(&events.event, '{')
				wire.str_member(&events.event, "message", why)
				strings.write_byte(&events.event, '}')
			} else {
				strings.write_string(&events.event, body if strings.trim_space(body) != "" else "{}")
			}
			strings.write_byte(&events.event, '}')
			dispatch(events)
		}
		remove_range(&events.line.buf, 0, whole)
	}
	return !events.garbled && !events.answer.complete && events.answer.looped == ""
}

@(private)
MAX_FRAME :: 24 * 1024 * 1024

// frame_kind reads a frame's head: a list of names, each with a value whose type
// is a byte ahead of it. why is the text of an error that has no body.
@(private)
frame_kind :: proc(head: []byte) -> (kind, why: string) {
	rest := head
	for len(rest) > 0 {
		length := int(rest[0])
		if len(rest) < length + 2 {
			return
		}
		name, type := string(rest[1:1 + length]), rest[1 + length]
		rest = rest[length + 2:]
		size := 0
		switch type {
		case 2:
			size = 1
		case 3:
			size = 2
		case 4:
			size = 4
		case 5, 8:
			size = 8
		case 9:
			size = 16
		case 6, 7:
			if len(rest) < 2 {
				return
			}
			size = int(endian.unchecked_get_u16be(rest))
			rest = rest[2:]
		}
		if len(rest) < size {
			return
		}
		switch name {
		case ":event-type", ":exception-type", ":error-code":
			kind = string(rest[:size])
		case ":error-message":
			why = string(rest[:size])
		}
		rest = rest[size:]
	}
	return
}

@(private)
converse_event :: proc(a: ^Assembly, frame: wire.Value) {
	for kind, value in wire.object(frame) {
		index := wire.integer(value, "contentBlockIndex")
		switch kind {
		case "messageStart", "contentBlockStop":
		case "contentBlockStart":
			if call := wire.at(value, "start", "toolUse"); wire.object(call) != nil {
				block := block_at(a, index, .Call)
				block.id, block.name = strings.clone(wire.str(call, "toolUseId")), strings.clone(wire.str(call, "name"))
			}
		case "contentBlockDelta":
			delta := wire.at(value, "delta")
			if text := wire.str(delta, "text"); text != "" {
				strings.write_string(&a.text, text)
				show(a, .Text, text)
			}
			if call := wire.at(delta, "toolUse"); wire.object(call) != nil {
				strings.write_string(&block_at(a, index, .Call).text, wire.str(call, "input"))
			}
			if thought := wire.at(delta, "reasoningContent"); wire.object(thought) != nil {
				block := block_at(a, index, .Thinking)
				strings.write_string(&block.text, wire.str(thought, "text"))
				strings.write_string(&block.signature, wire.str(thought, "signature"))
				if hidden := wire.str(thought, "redactedContent"); hidden != "" {
					block.redacted = strings.clone(hidden)
				}
				show(a, .Thinking, wire.str(thought, "text"))
			}
		case "messageStop":
			switch wire.str(value, "stopReason") {
			case "end_turn", "stop_sequence":
				a.finish = .Stop
			case "tool_use":
				a.finish = .Tool_Calls
			case "max_tokens", "model_context_window_exceeded":
				a.finish = .Length
			case "guardrail_intervened", "content_filtered":
				a.finish = .Refused
			case:
				a.finish = .Other
			}
		case "metadata":
			// The last there is.
			usage := wire.at(value, "usage")
			a.usage = {
				input = wire.integer(usage, "inputTokens"), output = wire.integer(usage, "outputTokens"),
				cache_read = wire.integer(usage, "cacheReadInputTokens"), cache_write = wire.integer(usage, "cacheWriteInputTokens"),
			}
			a.complete = a.finish != .None
		case:
			// What is left are its errors, each by its name.
			a.error = fmt.aprintf("%s: %s", kind, wire.str(value, "message"))
			switch kind {
			case "throttlingException":
				a.status = 429
			case "serviceUnavailableException":
				a.status = 503
			case "validationException":
				a.status = 400
			case "accessDeniedException":
				a.status = 403
			case:
				a.status = 500
			}
		}
	}
}
