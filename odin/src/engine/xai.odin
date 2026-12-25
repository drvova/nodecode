package engine

import "../home"
import "../http"
import "../organism"
import "../protobuf"
import "core:encoding/endian"
import "core:fmt"
import "core:net"
import "core:strconv"
import "core:strings"

// xAI's own dialect: Protocol Buffers over gRPC, as its SDK speaks it. The numbers
// are those of github.com/xai-org/xai-proto, proto/xai/api/v1/chat.proto.

@(private)
Xai_Role :: enum u64 {
	User      = 1,
	Assistant = 2,
	System    = 3,
	Tool      = 5,
}

@(private)
xai_body :: proc(p: home.Provider, system: string, messages: []Message, prefix: string, tools: []organism.Tool = nil) -> string {
	b := strings.builder_make(context.temp_allocator)
	xai_said(&b, .System, system)
	for m, i in messages {
		switch m.role {
		case .User:
			xai_said(&b, .User, m.text, m.images)
		case .Tool:
			xai_said(&b, .Tool, m.text, answers = m.call_id)
			if shown := round_images(messages, i); len(shown) > 0 {
				xai_said(&b, .User, IMAGES_ABOVE, shown)
			}
		case .Assistant:
			said := strings.builder_make(context.temp_allocator)
			xai_content(&said, m.text)
			protobuf.put_number(&said, 2, u64(Xai_Role.Assistant))
			for call in m.calls {
				function := strings.builder_make(context.temp_allocator)
				protobuf.put_text(&function, 1, call.name)
				protobuf.put_text(&function, 2, call.arguments)
				it := strings.builder_make(context.temp_allocator)
				protobuf.put_text(&it, 1, call.id)
				// One that is run here, and was.
				protobuf.put_number(&it, 2, 1)
				protobuf.put_number(&it, 3, 1)
				protobuf.put_text(&it, 10, strings.to_string(function))
				protobuf.put_text(&said, 4, strings.to_string(it))
			}
			if m.prefix == prefix {
				for t in m.thinking {
					if t.text != "" {
						protobuf.put_text(&said, 5, t.text)
					}
					if t.signature != "" {
						protobuf.put_text(&said, 6, t.signature)
					}
				}
			}
			protobuf.put_text(&b, 1, strings.to_string(said))
		}
	}
	protobuf.put_text(&b, 2, home.asked_name(p))
	for tool in tools {
		function := strings.builder_make(context.temp_allocator)
		protobuf.put_text(&function, 1, tool.name)
		protobuf.put_text(&function, 2, tool.about)
		protobuf.put_text(&function, 4, tool.schema)
		it := strings.builder_make(context.temp_allocator)
		protobuf.put_text(&it, 1, strings.to_string(function))
		protobuf.put_text(&b, 17, strings.to_string(it))
	}
	if p.reasons != .No {
		effort := u64(0)
		switch p.effort {
		case "low":
			effort = 1
		case "medium":
			effort = 2
		case "high":
			effort = 3
		case "off", "none":
			effort = 4
		case "xhigh":
			effort = 5
		}
		if effort > 0 {
			protobuf.put_number(&b, 19, effort)
		}
		// Its thinking comes sealed, to be given back.
		protobuf.put_number(&b, 24, 1)
	}
	message := strings.to_string(b)
	head: [5]byte
	endian.unchecked_put_u32be(head[1:], u32(len(message)))
	return strings.concatenate({string(head[:]), message})
}

@(private)
xai_said :: proc(b: ^strings.Builder, role: Xai_Role, text: string, images: []Image = nil, answers := "") {
	if text == "" && len(images) == 0 && role != .Tool {
		return
	}
	said := strings.builder_make(context.temp_allocator)
	if text != "" || len(images) == 0 {
		xai_content(&said, text)
	}
	for image in images {
		address := strings.builder_make(context.temp_allocator)
		protobuf.put_text(&address, 1, data_url(image))
		content := strings.builder_make(context.temp_allocator)
		protobuf.put_text(&content, 2, strings.to_string(address))
		protobuf.put_text(&said, 1, strings.to_string(content))
	}
	protobuf.put_number(&said, 2, u64(role))
	if answers != "" {
		protobuf.put_text(&said, 7, answers)
	}
	protobuf.put_text(b, 1, strings.to_string(said))
}

@(private)
xai_content :: proc(b: ^strings.Builder, text: string) {
	content := strings.builder_make(context.temp_allocator)
	protobuf.put_text(&content, 1, text)
	protobuf.put_text(b, 1, strings.to_string(content))
}

// xai_feed cuts a body into its messages, each with a byte that says whether it is
// packed, which nobody asked for, and its length ahead of it.
@(private)
xai_feed :: proc(data: rawptr, piece: []byte) -> bool {
	events := (^Events)(data)
	strings.write_bytes(&events.line, piece)
	for {
		held := events.line.buf[:]
		if len(held) < 5 {
			break
		}
		size := int(endian.unchecked_get_u32be(held[1:]))
		if held[0] != 0 || size > MAX_FRAME {
			events.garbled = true
			return false
		}
		if len(held) < 5 + size {
			break
		}
		if !xai_chunk(events.answer, string(held[5:5 + size])) {
			events.garbled = true
			return false
		}
		mark_begun(events)
		remove_range(&events.line.buf, 0, 5 + size)
	}
	return events.answer.looped == ""
}

@(private)
xai_chunk :: proc(a: ^Assembly, chunk: string) -> bool {
	rest := chunk
	for f in protobuf.next(&rest) {
		if f.kind != .Bytes {
			continue
		}
		switch f.number {
		case 2:
			xai_output(a, f.bytes) or_return
		case 6:
			counts: [12]int
			usage := f.bytes
			for n in protobuf.next(&usage) {
				if n.kind == .Varint && n.number < len(counts) {
					counts[n.number] = int(n.value)
				}
			}
			completion, prompt, total, reasoning, cached := counts[1], counts[2], counts[3], counts[6], counts[7]
			a.usage.cache_read = cached
			a.usage.input = max(0, prompt - cached)
			// The total tells whether the thinking is counted in.
			a.usage.output = max(completion, min(total - prompt, completion + reasoning))
			if usage != "" {
				return false
			}
		}
	}
	return rest == ""
}

@(private)
xai_output :: proc(a: ^Assembly, output: string) -> bool {
	rest := output
	for f in protobuf.next(&rest) {
		switch {
		case f.number == 1 && f.kind == .Bytes:
			xai_delta(a, f.bytes) or_return
		case f.number == 3 && f.kind == .Varint:
			switch f.value {
			case 0:
			case 1, 2, 5:
				a.finish = .Length
			case 3:
				a.finish = .Stop
			case 4:
				a.finish = .Tool_Calls
			case:
				a.finish = .Other
			}
		}
	}
	return rest == ""
}

@(private)
xai_delta :: proc(a: ^Assembly, delta: string) -> bool {
	rest := delta
	for f in protobuf.next(&rest) {
		if f.kind != .Bytes || f.bytes == "" {
			continue
		}
		switch f.number {
		case 1:
			strings.write_string(&a.text, f.bytes)
			show(a, .Text, f.bytes)
		case 3:
			// A call comes whole.
			id, name, arguments: string
			it := f.bytes
			for part in protobuf.next(&it) {
				switch part.number {
				case 1:
					id = part.bytes
				case 10:
					function := part.bytes
					for word in protobuf.next(&function) {
						switch word.number {
						case 1:
							name = word.bytes
						case 2:
							arguments = word.bytes
						}
					}
				}
			}
			if it != "" {
				return false
			}
			block := block_at(a, len(a.blocks), .Call)
			block.id, block.name = strings.clone(id), strings.clone(name)
			strings.write_string(&block.text, arguments)
		case 4:
			strings.write_string(&block_at(a, -1, .Thinking).text, f.bytes)
			show(a, .Thinking, f.bytes)
		case 5:
			strings.write_string(&block_at(a, -1, .Thinking).signature, f.bytes)
		}
	}
	return rest == ""
}

// grpc_ending is how a call came out, as a status of HTTP: gRPC says it in a header
// behind the answer, or alone where there is none.
@(private)
grpc_ending :: proc(response: http.Response) -> (status: int, why: string) {
	// By their numbers, from OK to UNAUTHENTICATED.
	@(static, rodata)
	LIKE := [17]int{200, 500, 500, 400, 504, 404, 409, 403, 429, 400, 409, 400, 501, 500, 503, 500, 401}
	code, told := strconv.parse_int(http.header(response, "grpc-status"), 10)
	if !told {
		return
	}
	status = LIKE[code] if code >= 0 && code < len(LIKE) else 500
	why, _ = net.percent_decode(http.header(response, "grpc-message"), context.temp_allocator)
	if why == "" && status != 200 {
		why = fmt.tprintf("gRPC error %d", code)
	}
	return
}
