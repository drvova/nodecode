package client

import "../gateway"
import "../wire"
import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:strings"
import "core:sys/posix"
import "core:thread"

// The JSON-RPC 2.0 half that mcp and acp share: one message a line each way.

PARSE_ERROR :: -32700
INVALID_REQUEST :: -32600
NO_METHOD :: -32601
INVALID_PARAMS :: -32602
INTERNAL_ERROR :: -32603
NOT_READY :: -32002

// read_messages hands on every message of stdin until it ends. id is as the
// client wrote it, or empty for a notification.
@(private)
read_messages :: proc(data: rawptr, handle: proc(data: rawptr, id, method: string, message: wire.Value)) {
	lines := gateway.Lines{fd = posix.STDIN_FILENO}
	for {
		free_all(context.temp_allocator)
		line, ok := gateway.next_line(&lines)
		if !ok {
			return
		}
		if line = strings.trim_space(line); line == "" {
			continue
		}
		message, parsed := wire.parse(line, false, context.temp_allocator)
		if !parsed {
			respond_error("null", PARSE_ERROR, "not JSON")
			continue
		}
		if wire.object(message) == nil {
			respond_error("null", INVALID_REQUEST, "a message is one JSON object")
			continue
		}
		id := ""
		if value, has := wire.object(message)["id"]; has {
			if _, null := value.(json.Null); !null {
				b := strings.builder_make(context.temp_allocator)
				wire.encode(&b, value)
				id = strings.to_string(b)
			}
		}
		handle(data, id, wire.str(message, "method"), message)
	}
}

// respond answers a request with an encoded result.
@(private)
respond :: proc(id, result: string) {
	print_line(fmt.tprintf(`{{"jsonrpc":"2.0","id":%s,"result":%s}}`, id, result))
}

@(private)
respond_error :: proc(id: string, code: int, message: string) {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"jsonrpc":"2.0","id":%s,"error":{{"code":%d`, id, code)
	wire.str_member(&b, "message", message)
	strings.write_string(&b, "}}")
	print_line(strings.to_string(b))
}

@(private)
in_background :: proc(data: rawptr, body: proc(data: rawptr)) {
	thread.create_and_start_with_data(data, body, runtime.default_context(), .Normal, true)
}
