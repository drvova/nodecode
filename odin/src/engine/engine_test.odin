package engine

import "../home"
import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:net"
import "core:os"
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

// spent is what the provider counted over a conversation.
spent :: proc(s: Session) -> (total: Usage) {
	for m in s.messages {
		total.input += m.usage.input
		total.output += m.usage.output
		total.cache_read += m.usage.cache_read
		total.cache_write += m.usage.cache_write
	}
	return
}

echo :: proc(seat: ^organism.Seat, input: organism.Input) -> string {
	return fmt.aprintf("ran %s", input.run)
}

@(private = "file")
session :: proc(dialect: home.Dialect, url: string) -> Session {
	path: string
	switch dialect {
	case .Anthropic:
		path = "/messages"
	case .Openai_Completions:
		path = "/chat/completions"
	case .Openai_Responses:
		path = "/responses"
	case .Google, .Converse, .Xai, .Acp:
	}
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
		testing.expect_value(t, spent(s), Usage{10, 5, 3, 0})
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
		testing.expect_value(t, spent(s), Usage{5, 2, 4, 0})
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
	{
		f: Fake
		fake_start(&f,
			ok_stream(
				`{"type":"response.output_item.added","output_index":0,"item":{"type":"reasoning","id":"rs_1"}}`,
				`{"type":"response.reasoning_summary_text.delta","output_index":0,"summary_index":0,"delta":"hm"}`,
				`{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","encrypted_content":"SEALED"}}`,
				`{"type":"response.output_item.added","output_index":1,"item":{"type":"function_call","call_id":"c1","name":"eval","arguments":""}}`,
				`{"type":"response.function_call_arguments.delta","output_index":1,"delta":"{\"run\":\"x\"}"}`,
				`{"type":"response.output_item.done","output_index":1,"item":{"type":"function_call","call_id":"c1","name":"eval","arguments":"{\"run\":\"x\"}"}}`,
				`{"type":"response.completed","response":{"usage":{"input_tokens":10,"input_tokens_details":{"cached_tokens":4},"output_tokens":3}}}`,
			),
			// No terminal event: it was cut.
			ok_stream(`{"type":"response.output_text.delta","output_index":0,"delta":"hal"}`),
			ok_stream(`{"type":"response.output_text.delta","output_index":0,"delta":"done"}`, `{"type":"response.completed","response":{}}`),
		)
		s := session(.Openai_Responses, f.url)
		s.provider.summary = "auto"
		ending, problem := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, spent(s), Usage{6, 3, 4, 0})
		testing.expect_value(t, s.messages[3].text, "done")
		sent, _ := wire.parse(f.asked[2])
		testing.expect_value(t, wire.str(sent, "reasoning", "effort"), "high")
		input := wire.array(sent, "input")
		testing.expect_value(t, len(input), 4)
		testing.expect_value(t, wire.str(input[1], "encrypted_content"), "SEALED")
		testing.expect_value(t, wire.str(input[2], "arguments"), `{"run":"x"}`)
		testing.expect_value(t, wire.str(input[3], "output"), "ran x")
	}
	{
		f: Fake
		fake_start(&f,
			ok_stream(
				`{"candidates":[{"content":{"parts":[{"text":"hm","thought":true},{"functionCall":{"name":"eval","args":{"run":"x"}},"thoughtSignature":"SIG"},{"functionCall":{"name":"eval","args":{"run":"y"}}}]}}],"usageMetadata":{"promptTokenCount":10}}`,
				`{"candidates":[{"content":{"parts":[{"text":""}]},"finishReason":"STOP"}],"usageMetadata":{"promptTokenCount":10,"candidatesTokenCount":2,"thoughtsTokenCount":5}}`,
			),
			ok_stream(`{"candidates":[{"content":{"parts":[{"text":"done"}]},"finishReason":"STOP"}]}`),
		)
		s := session(.Google, f.url)
		ending, problem := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, spent(s), Usage{10, 7, 0, 0})
		sent, _ := wire.parse(f.asked[1])
		turns := wire.array(sent, "contents")
		testing.expect_value(t, len(turns), 3)
		parts := wire.array(turns[1], "parts")
		testing.expect_value(t, len(parts), 2)
		testing.expect_value(t, wire.str(parts[0], "thoughtSignature"), "SIG")
		testing.expect_value(t, wire.str(parts[1], "thoughtSignature"), "")
		testing.expect_value(t, wire.str(wire.array(turns[2], "parts")[1], "functionResponse", "response", "content"), "ran y")
	}
	{
		// The chosen model is refused, loops and is slow, a turn each; what stands behind it answers.
		LOOP :: "the same words again and again, "
		circles := fmt.aprintf(`{{"choices":[{{"delta":{{"content":"%s"}}}}]}}`, strings.repeat(LOOP, 12))
		answer := ok_stream(`{"choices":[{"delta":{"content":"ok"},"finish_reason":"stop"}]}`)
		main, behind: Fake
		fake_start(&main,
			"HTTP/1.1 401 No\r\nContent-Length: 0\r\n\r\n",
			ok_stream(circles),
			ok_stream(`{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"a","function":{"name":"eval","arguments":"{}"}}]},"finish_reason":"tool_calls"}]}`),
			ok_stream(`{"choices":[{"delta":{},"finish_reason":"content_filter"}]}`),
			ok_stream(`{"choices":[{"delta":{"content":"back"},"finish_reason":"stop"}]}`),
		)
		calls := ok_stream(`{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"b","function":{"name":"eval","arguments":"{}"}}]},"finish_reason":"tool_calls"}]}`)
		fake_start(&behind, answer, answer, calls, "HTTP/1.1 400 Bad\r\nContent-Length: 0\r\n\r\n")
		s := session(.Openai_Completions, main.url)
		s.provider.stream_retries = 0
		s.failover = {on = {.Outage, .Broken_Answer, .Refusal}}
		second := session(.Openai_Completions, behind.url).provider
		second.model = "second"
		s.failover.chain = {second}
		for _ in 0 ..< 2 {
			ending, problem := run_turn(&s, "go", "", {})
			testing.expect_value(t, problem, "")
			testing.expect_value(t, ending, Ending.Completed)
			testing.expect_value(t, s.messages[len(s.messages) - 1].text, "ok")
		}
		// A refusal lends one round only.
		_, problem := run_turn(&s, "go", "", {})
		testing.expect_value(t, problem, "")
		testing.expect_value(t, s.messages[len(s.messages) - 1].text, "back")
		fake_stop(&main)
		// Nobody listens there any more.
		s.provider.request_retries = 0
		_, problem = run_turn(&s, "go", "", {})
		fake_stop(&behind)
		testing.expect(t, strings.has_prefix(problem, "every model failed\n1. fake/m · ") && strings.contains(problem, "\n2. fake/second · fake answered HTTP 400"), problem)
	}
	{
		// One that accepts and says nothing.
		silent, _ := net.listen_tcp({net.IP4_Loopback, 0})
		defer net.close(silent)
		at, _ := net.bound_endpoint(silent)
		behind: Fake
		fake_start(&behind, ok_stream(`{"choices":[{"delta":{"content":"ok"},"finish_reason":"stop"}]}`))
		s := session(.Openai_Completions, fmt.aprintf("http://127.0.0.1:%d", at.port))
		s.failover = {chain = {session(.Openai_Completions, behind.url).provider}, on = {.Slow_Start}, first_token = 100 * time.Millisecond}
		began := time.tick_now()
		_, problem := run_turn(&s, "go", "", {})
		fake_stop(&behind)
		testing.expect_value(t, problem, "")
		testing.expect(t, time.tick_since(began) < 3 * time.Second)
	}
}

@(test)
a_loop_is_told_from_repetition :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	feed :: proc(level: home.Watch, text: string) -> string {
		g := Guard{level = level}
		rest := text
		for rest != "" {
			piece := rest[:min(len(rest), 37)]
			rest = rest[len(piece):]
			if how := watch(&g, .Text, piece); how != "" {
				return how
			}
		}
		return watch_end(&g)
	}
	testing.expect(t, strings.contains(feed(.Exact, strings.repeat("I will check the file. ", 20)), "back to back"))
	testing.expect_value(t, feed(.Off, strings.repeat("I will check the file. ", 20)), "")
	testing.expect_value(t, feed(.Exact, strings.repeat("0 ", 3000)), "")
	testing.expect_value(t, feed(.Exact, strings.repeat("-", 700)), "")
	testing.expect_value(t, feed(.Exact, strings.repeat("| a | b |\n", 60)), "")
	testing.expect(t, feed(.Exact, strings.repeat("| a | b |\n", 300)) != "")

	same, various := strings.builder_make(), strings.builder_make()
	subjects := []string{"parser", "socket", "window", "ledger", "folder", "thread", "colour", "bridge", "market", "garden", "engine", "letter"}
	for subject, i in subjects {
		fmt.sbprintf(&same, "Now let me think about attempt %d once more, because the approach should handle every case that we have discussed so far.\n\n", i)
		fmt.sbprintf(&various, "The %s holds %s_%d and nothing else that matters, so its owner writes it when a %s closes.\n\n", subject, subject, i, subjects[(i + 5) % 12])
	}
	testing.expect(t, strings.contains(feed(.Semantic, strings.to_string(same)), "near-identical"), feed(.Semantic, strings.to_string(same)))
	testing.expect_value(t, feed(.Exact, strings.to_string(same)), "")
	testing.expect_value(t, feed(.Semantic, strings.to_string(various)), "")
}

@(test)
a_dialect_carries_images_its_own_way :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	folder, _ := os.make_directory_temp("", "nc-*", context.temp_allocator)
	defer os.remove_all(folder)
	file := fmt.tprintf("%s/seen.png", folder)
	_ = os.write_entire_file(file, "PNG")
	image := []Image{{file, "image/png"}}
	m := Message{role = .Assistant}
	append(&m.calls, Tool_Call{id = "a", name = "eval", arguments = "{}"}, Tool_Call{id = "b", name = "eval", arguments = "{}"})
	messages := []Message{{role = .User, text = "see", images = image}, m, {role = .Tool, call_id = "a", text = "one", images = image}, {role = .Tool, call_id = "b", text = "two"}}
	p := home.Provider{model = "m"}
	for body, i in ([]string{anthropic_body(p, "", messages, ""), completions_body(p, "", messages), responses_body(p, "", messages, ""), google_body(p, "", messages, "")}) {
		sent, ok := wire.parse(body)
		testing.expect(t, ok, body)
		testing.expect_value(t, strings.count(body, "UE5H"), 2)
		switch i {
		case 0:
			testing.expect_value(t, len(wire.array(sent, "messages")), 3)
		case 1:
			testing.expect_value(t, wire.str(wire.array(sent, "messages")[5], "role"), "user")
		case 2:
			testing.expect_value(t, wire.str(wire.array(sent, "input")[5], "role"), "user")
		case 3:
			testing.expect_value(t, len(wire.array(wire.array(sent, "contents")[2], "parts")), 3)
		}
	}
}

@(test)
thinking_is_turned_off_as_the_model_says :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := home.Provider{model = "off-test", endpoint = "e", dialect = .Anthropic, effort = "off", efforts = {"low", "max"}}
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"thinking":{"type":"disabled"}`))
	testing.expect(t, !learn_thinking(p, {status = 400, detail = "max_tokens is too large"}))
	testing.expect(t, learn_thinking(p, {status = 400, detail = `send "thinking": {"type": "between_tools"} instead of {"type": "disabled"}`}))
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"thinking":{"type":"between_tools"}`))
	testing.expect(t, learn_thinking(p, {status = 400, detail = `"thinking.type.between_tools" is not supported. Use "thinking.type.adaptive"`}))
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"effort":"low"`))
	p.efforts = {"low", "high"}
	p.effort, p.output = "high", 8000
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"budget_tokens":6976`))
}

@(test)
a_model_that_refuses_adaptive_thinking_gets_a_budget :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	// Nothing is known of it, as where the catalog is still to come.
	p := home.Provider{model = "budget-test", endpoint = "e", dialect = .Anthropic, effort = "low"}
	refusal := Attempt{status = 400, detail = "adaptive thinking is not supported on this model"}
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"type":"adaptive"`))
	testing.expect(t, learn_thinking(p, refusal))
	testing.expect(t, strings.contains(anthropic_body(p, "", nil, ""), `"thinking":{"type":"enabled","budget_tokens":4000}`))
	testing.expect(t, !learn_thinking(p, refusal), "it would ask the same for ever")
	p.effort = "off"
	testing.expect(t, !strings.contains(anthropic_body(p, "", nil, ""), `"thinking"`))
}

@(test)
thinking_goes_back_only_behind_its_own_prefix :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	p := home.Provider{model = "m", endpoint = "e", dialect = .Anthropic}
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
the_prompt_stays_short :: proc(t: ^testing.T) {
	// What stood here before forks had kinds, and sixty tokens more. Each word of
	// it is paid for by every session.
	testing.expect(t, len(SYSTEM_PROMPT) + len(EVAL_TOOL_TEXT) <= 4403 + 60 * 4, fmt.tprint(len(SYSTEM_PROMPT) + len(EVAL_TOOL_TEXT)))
}
