package engine

import "../home"
import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:net"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:testing"
import "core:thread"
import "core:time"

// Provider answers one scripted reply to each request in turn, and keeps what
// it was asked.
@(private = "file")
Fake :: struct {
	listener: net.TCP_Socket,
	replies:  []string,
	asked:    [dynamic]string,
	th:       ^thread.Thread,
	url:      string,
}

@(private = "file")
fake_start :: proc(f: ^Fake, replies: ..string) {
	f.replies = slice.clone(replies)
	f.listener, _ = net.listen_tcp({net.IP4_Loopback, 0})
	at, _ := net.bound_endpoint(f.listener)
	f.url = fmt.aprintf("http://127.0.0.1:%d/v1", at.port)
	f.th = thread.create_and_start_with_poly_data(f, proc(f: ^Fake) {
		for reply in f.replies {
			client, _, err := net.accept_tcp(f.listener)
			if err != nil {
				return
			}
			heard := strings.builder_make()
			buffer: [8192]byte
			for {
				n, _ := net.recv_tcp(client, buffer[:])
				if n <= 0 {
					break
				}
				strings.write_bytes(&heard, buffer[:n])
				head, end, body := strings.partition(strings.to_string(heard), "\r\n\r\n")
				if end == "" {
					continue
				}
				mark := strings.index(head, "Content-Length: ")
				length, _ := strconv.parse_int(strings.trim_space(strings.split_lines(head[mark + 16:])[0]))
				if len(body) >= length {
					append(&f.asked, strings.clone(body))
					break
				}
			}
			net.send_tcp(client, transmute([]byte)reply)
			net.close(client)
		}
	}, context)
}

@(private = "file")
fake_stop :: proc(f: ^Fake) {
	thread.join(f.th)
	net.close(f.listener)
}

@(private = "file")
ok_stream :: proc(events: ..string) -> string {
	b := strings.builder_make()
	strings.write_string(&b, "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n")
	for event in events {
		fmt.sbprintf(&b, "data: %s\n\n", event)
	}
	return strings.to_string(b)
}

@(private = "file")
echo :: proc(o: ^organism.Organism, input: organism.Input) -> string {
	return fmt.aprintf("ran %s", input.run)
}

@(private = "file")
session :: proc(dialect: home.Dialect, url: string) -> Session {
	path := "/messages" if dialect == .Anthropic else "/chat/completions"
	return {
		provider = {id = "fake", model = "m", dialect = dialect, endpoint = fmt.aprintf("%s%s", url, path), key = "k", idle = 5 * time.Second, request_retries = 2, stream_retries = 2, effort = "high"},
		folder = "/w", evaluate = echo,
	}
}

// Rounds share the process's one request slot, so one test runs them all.
@(test)
a_turn_runs_its_calls_and_replays_them :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	{
		f: Fake
		fake_start(&f,
			ok_stream(
				`{"type":"message_start","message":{"usage":{"input_tokens":10,"cache_read_input_tokens":3}}}`,
				`{"type":"content_block_start","index":0,"content_block":{"type":"thinking"}}`,
				`{"type":"content_block_delta","index":0,"delta":{"type":"thinking_delta","thinking":"hm"}}`,
				`{"type":"content_block_delta","index":0,"delta":{"type":"signature_delta","signature":"sig"}}`,
				`{"type":"content_block_start","index":1,"content_block":{"type":"tool_use","id":"c1","name":"eval"}}`,
				`{"type":"content_block_delta","index":1,"delta":{"type":"input_json_delta","partial_json":"{\"run\":"}}`,
				`{"type":"content_block_delta","index":1,"delta":{"type":"input_json_delta","partial_json":"\"x\"}"}}`,
				`{"type":"message_delta","delta":{"stop_reason":"tool_use"},"usage":{"output_tokens":5,"input_tokens":0}}`,
				`{"type":"message_stop"}`,
			),
			"HTTP/1.1 529 Busy\r\nRetry-After: 0.01\r\nContent-Length: 34\r\n\r\n{\"error\":{\"message\":\"overloaded\"}}",
			// Cut before message_stop: asked again whole.
			ok_stream(`{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"hal"}}`),
			ok_stream(
				`{"type":"content_block_delta","index":0,"delta":{"type":"text_delta","text":"done"}}`,
				`{"type":"message_delta","delta":{"stop_reason":"end_turn"}}`, `{"type":"message_stop"}`,
			),
		)
		s := session(.Anthropic, f.url)
		s.instructions = "RULES"
		ending, problem := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, len(s.messages), 4)
		testing.expect_value(t, s.messages[2].text, "ran x")
		testing.expect_value(t, s.messages[3].text, "done")
		testing.expect_value(t, s.usage, Usage{10, 5, 3, 0})
		testing.expect_value(t, len(f.asked), 4)
		sent, is_json := wire.parse(f.asked[3])
		testing.expect(t, is_json, f.asked[3])
		testing.expect_value(t, f.asked[3], f.asked[1])
		turns := wire.array(sent, "messages")
		testing.expect_value(t, len(turns), 3)
		testing.expect_value(t, wire.str(wire.array(turns[0], "content")[0], "text"), "RULES\ngo")
		replayed := wire.array(turns[1], "content")
		testing.expect_value(t, wire.str(replayed[0], "signature"), "sig")
		testing.expect_value(t, wire.str(replayed[1], "input", "run"), "x")
		testing.expect_value(t, wire.str(wire.array(turns[2], "content")[0], "tool_use_id"), "c1")
		testing.expect_value(t, strings.count(f.asked[3], "cache_control"), 3)
	}
	{
		f: Fake
		fake_start(&f,
			ok_stream(
				`{"choices":[{"delta":{"reasoning_content":"why","content":null}}]}`,
				`{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"a","function":{"name":"eval","arguments":"{\"run\":\"1\"}"}},{"index":1,"id":"b","function":{"name":"other","arguments":"{}"}}]}}]}`,
				`{"choices":[{"delta":{},"finish_reason":"tool_calls"}]}`,
				`{"choices":[],"usage":{"prompt_tokens":9,"completion_tokens":2,"prompt_tokens_details":{"cached_tokens":4}}}`,
				`[DONE]`,
			),
			ok_stream(`{"choices":[{"delta":{"content":"ok"},"finish_reason":"stop"}]}`),
		)
		s := session(.Openai_Completions, f.url)
		ending, problem := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, s.usage, Usage{5, 2, 4, 0})
		sent, _ := wire.parse(f.asked[1])
		turns := wire.array(sent, "messages")
		testing.expect_value(t, len(turns), 5)
		testing.expect_value(t, wire.str(turns[2], "reasoning_content"), "why")
		testing.expect_value(t, wire.str(turns[3], "content"), "ran 1")
		testing.expect(t, strings.contains(wire.str(turns[4], "content"), "no tool named"))
	}
	{
		// A refused request is not sent twice, and its reason is the one given.
		f: Fake
		fake_start(&f, "HTTP/1.1 400 Bad\r\nContent-Length: 36\r\n\r\n{\"error\":{\"message\":\"model is gone\"}}")
		s := session(.Anthropic, f.url)
		ending, problem := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect(t, strings.contains(problem, "HTTP 400: model is gone") || strings.contains(problem, "model is gone"), problem)
	}
}

@(test)
thinking_goes_back_only_behind_its_own_prefix :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	p := home.Provider{model = "m", endpoint = "e"}
	m := Message{role = .Assistant, text = "hi", prefix = thinking_prefix(p, "one")}
	append(&m.thinking, Thinking{text = "t", signature = "s"})
	history := []Message{{role = .User, text = "a"}, m, {role = .User, text = "b"}}
	testing.expect(t, strings.contains(anthropic_body(p, "one", history, thinking_prefix(p, "one")), `"signature"`))
	testing.expect(t, !strings.contains(anthropic_body(p, "two", history, thinking_prefix(p, "two")), `"signature"`))
}

@(test)
retries_wait_as_the_provider_asks_or_back_off :: proc(t: ^testing.T) {
	near :: proc(t: ^testing.T, got, want: time.Duration) {
		testing.expectf(t, got >= want * 9 / 10 && got <= want * 11 / 10, "%v is not about %v", got, want)
	}
	testing.expect_value(t, retry_delay(1, 429, 90 * time.Second), time.Minute)
	near(t, retry_delay(1, 500, 0), 200 * time.Millisecond)
	near(t, retry_delay(3, 500, 0), 800 * time.Millisecond)
	near(t, retry_delay(40, 500, 0), 8 * time.Second)
	near(t, retry_delay(1, 503, 0), 5 * time.Second)
	near(t, retry_delay(9, 503, 0), time.Minute)
	for status in ([]int{0, 408, 429, 500, 529}) {
		testing.expect(t, retryable(status))
	}
	for status in ([]int{400, 401, 402, 404, 422}) {
		testing.expect(t, !retryable(status))
	}
}

@(test)
a_kept_file_shows_as_its_declaration :: proc(t: ^testing.T) {
	testing.expect_value(t, signature("package you; import \"core:fmt\"; \n// Doc: a :: b\ntwice :: proc(n: int) -> int { return n }\n"), "twice :: proc(n: int) -> int")
	testing.expect_value(t, signature("package you; \nLIMIT :: 3\n"), "LIMIT :: 3")
}
