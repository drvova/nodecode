package engine

import "../home"
import "../organism"
import "../wire"
import "core:fmt"
import "core:strings"

// The Gemini API's generateContent dialect.

// What the API takes in place of a signature on a call it did not make itself.
@(private)
GOOGLE_NO_SIGNATURE :: "skip_thought_signature_validator"

@(private)
google_url :: proc(p: home.Provider) -> string {
	// A tuned model's name brings its collection with it.
	folder := "" if strings.contains(home.asked_name(p), "/") else "models/"
	return fmt.tprintf("%s/%s%s:streamGenerateContent?alt=sse", p.endpoint, folder, home.asked_name(p))
}

@(private)
google_body :: proc(p: home.Provider, system: string, messages: []Message, prefix: string, tools: []organism.Tool = nil) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	if p.reasons != .No && p.effort != "" {
		wire.member(&b, "generationConfig")
		strings.write_string(&b, `{"thinkingConfig":{`)
		switch p.effort {
		case "off":
			wire.raw_member(&b, "includeThoughts", "false")
			wire.str_member(&b, "thinkingLevel", "off")
		case "xhigh", "max":
			// Its ladder ends at high.
			wire.raw_member(&b, "includeThoughts", "true")
			wire.str_member(&b, "thinkingLevel", "high")
		case:
			wire.raw_member(&b, "includeThoughts", "true")
			wire.str_member(&b, "thinkingLevel", p.effort)
		}
		strings.write_string(&b, "}}")
	}
	wire.member(&b, "systemInstruction")
	strings.write_string(&b, `{"parts":[{`)
	wire.str_member(&b, "text", system)
	strings.write_string(&b, "}]}")
	if len(tools) > 0 {
		wire.member(&b, "tools")
		strings.write_string(&b, `[{"functionDeclarations":[`)
		for tool in tools {
			wire.comma(&b)
			offer(&b, tool, "parametersJsonSchema")
		}
		strings.write_string(&b, "]}]")
	}

	// A result names its call by the function as well.
	names := make(map[string]string, context.temp_allocator)
	wire.member(&b, "contents")
	strings.write_byte(&b, '[')
	open := false
	role: string
	for m, i in messages {
		if m.role != .Tool && m.text == "" && len(m.calls) == 0 && len(m.images) == 0 {
			continue
		}
		this := "model" if m.role == .Assistant else "user"
		if !open || this != role {
			if open {
				strings.write_string(&b, "]}")
			}
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "role", this)
			wire.member(&b, "parts")
			strings.write_byte(&b, '[')
			open, role = true, this
		}
		if m.role == .Tool {
			wire.comma(&b)
			strings.write_string(&b, `{"functionResponse":{`)
			name := names[m.call_id] or_else "eval"
			wire.str_member(&b, "name", name)
			wire.member(&b, "response")
			strings.write_byte(&b, '{')
			wire.str_member(&b, "name", name)
			wire.str_member(&b, "content", m.text)
			strings.write_string(&b, "}}}")
			for image in round_images(messages, i) {
				google_image(&b, image)
			}
			continue
		}
		if m.text != "" {
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "text", m.text)
			strings.write_byte(&b, '}')
		}
		for image in m.images {
			google_image(&b, image)
		}
		signed := false
		for call in m.calls {
			signed |= call.signature != "" && m.prefix == prefix
		}
		for call, k in m.calls {
			names[call.id] = call.name
			wire.comma(&b)
			strings.write_string(&b, `{"functionCall":{`)
			wire.str_member(&b, "name", call.name)
			wire.raw_member(&b, "args", call.arguments if is_object(call.arguments) else "{}")
			strings.write_byte(&b, '}')
			switch {
			case signed && call.signature != "":
				wire.str_member(&b, "thoughtSignature", call.signature)
			case !signed && k == 0:
				wire.str_member(&b, "thoughtSignature", GOOGLE_NO_SIGNATURE)
			}
			strings.write_byte(&b, '}')
		}
	}
	if open {
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
google_image :: proc(b: ^strings.Builder, image: Image) {
	wire.comma(b)
	strings.write_string(b, `{"inlineData":{`)
	wire.str_member(b, "mimeType", image.media)
	wire.str_member(b, "data", image_data(image))
	strings.write_string(b, "}}")
}

@(private)
google_event :: proc(a: ^Assembly, frame: wire.Value) {
	if error := wire.at(frame, "error"); wire.object(error) != nil {
		a.error = strings.clone(wire.str(error, "message"))
		if a.error == "" {
			a.error = "the provider reported an error without a message"
		}
		a.status = wire.integer(error, "code")
	}
	usage := wire.at(frame, "usageMetadata")
	if n, found := wire.integer(usage, "cachedContentTokenCount"); found {
		a.usage.cache_read = n
	}
	if n, found := wire.integer(usage, "promptTokenCount"); found {
		a.usage.input = max(0, n - a.usage.cache_read)
	}
	if n, found := wire.integer(usage, "candidatesTokenCount"); found {
		a.usage.output = n + wire.integer(usage, "thoughtsTokenCount")
	}
	if reason := wire.str(frame, "promptFeedback", "blockReason"); reason != "" {
		a.finish = .Refused
	}
	candidates := wire.array(frame, "candidates")
	if len(candidates) == 0 {
		return
	}
	for part in wire.array(candidates[0], "content", "parts") {
		if call := wire.at(part, "functionCall"); wire.object(call) != nil {
			block := block_at(a, len(a.blocks), .Call)
			// The API gives calls no ids, or ids that only count.
			block.id = fmt.aprintf("tool-%d", len(a.blocks))
			block.name = strings.clone(wire.str(call, "name"))
			if arguments := wire.at(call, "args"); wire.object(arguments) != nil {
				wire.encode(&block.text, arguments)
			} else {
				strings.write_string(&block.text, "{}")
			}
			strings.write_string(&block.signature, wire.str(part, "thoughtSignature"))
			continue
		}
		text := wire.str(part, "text")
		if thought, _ := wire.at(part, "thought").(bool); thought {
			strings.write_string(&block_at(a, -1, .Thinking).text, text)
			show(a, .Thinking, text)
			continue
		}
		strings.write_string(&a.text, text)
		show(a, .Text, text)
	}
	switch wire.str(candidates[0], "finishReason") {
	case "":
	case "STOP":
		a.finish = .Stop
		for block in a.blocks {
			if block.kind == .Call {
				a.finish = .Tool_Calls
			}
		}
	case "MAX_TOKENS":
		a.finish = .Length
	case "IMAGE_SAFETY", "RECITATION", "SAFETY", "BLOCKLIST", "PROHIBITED_CONTENT", "SPII":
		a.finish = .Refused
	case "MALFORMED_FUNCTION_CALL":
		a.error = "the model wrote a call that cannot be read"
	case:
		a.finish = .Other
	}
}
