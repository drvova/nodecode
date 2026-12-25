package mcp

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:thread"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

@(private = "file")
spec_from :: proc(entry: string, name := "it") -> Spec {
	context.allocator = context.temp_allocator
	value, _ := wire.parse(entry)
	return spec_of(name, value, true)
}

@(test)
test_an_entry_is_read_or_refused_with_the_reason :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	s := spec_from(`{"command": "npx", "args": ["-y", "x"], "env": {"KEY": "${env:SECRET}"}, "timeout_ms": 1500, "lazy": false}`)
	testing.expect_value(t, s.problem, "")
	testing.expect(t, !s.is_http && s.enabled && !s.lazy && s.timeout == 1500 * time.Millisecond && len(s.args) == 2)
	testing.expect_value(t, s.env[0], nc.Header{"KEY", "${env:SECRET}"})
	s = spec_from(`{"url": "https://a.example/mcp", "timeout_ms": 0, "oauth": false}`)
	testing.expect(t, s.problem == "" && s.is_http && s.timeout == DEFAULT_TIMEOUT && s.oauth.off)

	for each in ([][2]string {
		{`{}`, "needs a command or a url"},
		{`{"url": "file:///x"}`, "http://"},
		{`{"command": "x", "transport": "carrier"}`, "transport"},
		{`{"command": "x", "args": [1]}`, "args"},
		{`{"command": "x", "args": "-y"}`, "args"},
		{`{"command": "x", "timeout_ms": -1}`, "timeout_ms"},
		{`{"command": "x", "enabled": "yes"}`, "enabled"},
		{`{"url": "https://a", "headers": {"a b": "x"}}`, "header"},
		{`{"url": "https://a", "headers": {"k": "${file:key}"}}`, "whole path"},
		{`{"url": "https://a", "oauth": {"callback_port": 70000}}`, "callback_port"},
		{`{"url": "https://a", "oauth": {"auth_server_metadata_url": "http://b/x"}}`, "https"},
	}) {
		refused := spec_from(each[0])
		testing.expectf(t, strings.contains(refused.problem, each[1]), "%s: %q", each[0], refused.problem)
	}
	testing.expect(t, spec_from(`{"command": "x"}`, "a b").problem != "")
}

@(test)
test_a_reference_is_read_and_its_value_never_told :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	path := fmt.tprintf("%s/mcp-test-%d", os.temp_dir(context.temp_allocator) or_else ".", os.get_pid())
	defer os.remove(path)
	_ = os.write_entire_file(path, "  sesame\n")
	value, problem := resolved(fmt.tprintf("Bearer ${{file:%s}}!", path), "headers.authorization")
	testing.expect(t, problem == nil)
	testing.expect_value(t, value, "Bearer sesame!")

	_ = os.write_entire_file(path, "sesame\nopen")
	_, problem = resolved(fmt.tprintf("${{file:%s}}", path), "headers.x")
	testing.expect(t, problem != nil && !strings.contains(problem.?, "sesame"))
	for text in ([]string{"${env:SURELY_NOT_SET_9}", "${SURELY_NOT_SET_9}", "${what:ever}", "${}", "${file:rel}", "key${open"}) {
		_, problem = resolved(text, "env.X")
		testing.expectf(t, problem != nil, "%s went through", text)
	}
	testing.expect(t, !strings.contains(problem.?, "key"))
	value, problem = resolved("5$ {x}", "env.X")
	testing.expect(t, problem == nil && value == "5$ {x}")
}

// Two that wait at once on one connection, which are answered the other way
// round, with other things in between.
@(test)
test_each_request_gets_its_own_answer :: proc(t: ^testing.T) {
	c := new(Connection, context.temp_allocator)
	c.outbox.allocator, c.waiting.allocator = context.allocator, context.allocator
	defer delete(c.outbox)
	defer delete(c.waiting)
	Asker :: struct {
		c:      ^Connection,
		method: string,
		got:    string,
	}
	askers := [2]Asker{{c = c, method = "one"}, {c = c, method = "two"}}
	workers: [2]^thread.Thread
	for &asker, i in askers {
		workers[i] = thread.create_and_start_with_poly_data(&asker, proc(a: ^Asker) {
			result, problem := request(a.c, a.method, "", time.tick_add(time.tick_now(), 20 * time.Second))
			a.got = strings.clone(wire.str(result, "for") if problem.kind == .None else problem.text, runtime.heap_allocator())
		})
	}
	ids: [2]int
	{
		sync.guard(&lock)
		for len(c.outbox) < 2 {
			sync.cond_wait(&changed, &lock)
		}
		for text in c.outbox {
			value, _ := wire.parse(text, allocator = context.temp_allocator)
			ids[0 if wire.str(value, "method") == "one" else 1] = wire.integer(value, "id")
			delete(text, runtime.heap_allocator())
		}
		clear(&c.outbox)
	}
	took(c, "npm notice: hello")
	took(c, `{"jsonrpc":"2.0","id":"q","method":"ping"}`)
	took(c, `{"jsonrpc":"2.0","id":9,"method":"roots/list"}`)
	took(c, `{"jsonrpc":"2.0","id":99,"result":{"for":"nobody"}}`)
	took(c, fmt.tprintf(`{{"jsonrpc":"2.0","id":%d,"result":{{"for":"two"}}}}`, ids[1]))
	took(c, fmt.tprintf(`{{"jsonrpc":"2.0","id":%d,"error":{{"code":-3,"message":"no"}}}}`, ids[0]))
	for worker in workers {
		thread.join(worker)
		thread.destroy(worker)
	}
	testing.expect_value(t, askers[0].got, "no (code -3)")
	testing.expect_value(t, askers[1].got, "two")
	testing.expect_value(t, len(c.waiting), 0)
	testing.expect_value(t, len(c.outbox), 2)
	testing.expect_value(t, c.outbox[0], `{"jsonrpc":"2.0","id":"q","result":{}}`)
	testing.expect(t, strings.contains(c.outbox[1], "-32601"))

	_, problem := request(c, "slow", "", time.tick_add(time.tick_now(), 20 * time.Millisecond))
	testing.expect_value(t, problem.kind, Trouble.Late)
	testing.expect(t, strings.contains(c.outbox[3], "notifications/cancelled"))
	for asker in askers {
		delete(asker.got, runtime.heap_allocator())
	}
	for text in c.outbox {
		delete(text, runtime.heap_allocator())
	}
}

@(test)
test_a_stream_is_taken_apart_into_its_events :: proc(t: ^testing.T) {
	found := events_of(": hi\r\nevent: message\r\ndata: {\"a\":\r\ndata: 1}\r\n\r\nid: 4\n\ndata:last")
	testing.expect_value(t, len(found), 2)
	testing.expect_value(t, found[0], "{\"a\":\n1}")
	testing.expect_value(t, found[1], "last")
}

@(test)
test_an_answer_is_text :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for each in ([][2]string {
		{`{"content":[{"type":"text","text":"a"},{"type":"text","text":"b"}]}`, "a\nb"},
		{`{"content":[{"type":"image","mimeType":"image/png","data":"AAAA"}]}`, "[image of the type image/png, 4 bytes in base64]"},
		{`{"content":[{"type":"resource","resource":{"uri":"x:y","text":"z"}}]}`, "[resource x:y]\nz"},
		{`{"content":[],"structuredContent":{"n":1}}`, `{"n":1}`},
		{`{"other":true}`, `{"other":true}`},
	}) {
		value, _ := wire.parse(each[0])
		testing.expect_value(t, rendered(value), each[1])
	}
	testing.expect_value(t, clipped("aé", 2), "a\n[1 of 3 bytes; a higher limit shows more]")
	testing.expect_value(t, takes(`{"properties":{"b":{},"a":{}},"required":["b"]}`), "a, b*")
}

@(test)
test_a_tool_is_found_however_it_is_spelt :: proc(t: ^testing.T) {
	s := Server{tools = []Tool{{name = "get-page"}, {name = "a_b"}, {name = "ab"}}}
	known, problem := find_tool(&s, "get_page")
	testing.expect(t, problem == nil && known == "get-page")
	known, problem = find_tool(&s, "ab")
	testing.expect(t, problem == nil && known == "ab")
	_, problem = find_tool(&s, "A-B")
	testing.expect(t, problem != nil && strings.contains(problem.?, "get-page, a_b, ab"))
}

@(test)
test_an_address_to_sign_in_is_known_among_others :: proc(t: ^testing.T) {
	url, redirect := address_to_sign_in("see http://docs.example/x, then https://a.example/authorize?response_type=code&client_id=c&redirect_uri=http%3A%2F%2Flocalhost%3A99%2Fcb.")
	testing.expect_value(t, url, "https://a.example/authorize?response_type=code&client_id=c&redirect_uri=http%3A%2F%2Flocalhost%3A99%2Fcb")
	testing.expect_value(t, redirect, "http://localhost:99/cb")
	url, _ = address_to_sign_in("https://a.example/authorize?client_id=c")
	testing.expect_value(t, url, "")
}

@(test)
test_an_address_is_taken_apart :: proc(t: ^testing.T) {
	a, ok := address_of("HTTPS://user:pw@A.example:8443/p?q=1&r=a+b%26#f")
	testing.expect(t, ok && a.secure)
	testing.expect_value(t, a.host, "a.example")
	testing.expect_value(t, a.port, 8443)
	testing.expect_value(t, parameter(a.query, "r"), "a b&")
	testing.expect_value(t, shown("https://user:pw@a.example/p?key=1"), "https://a.example/p")
	testing.expect(t, is_safe("http://127.0.0.1:1/x") && is_safe("https://a") && !is_safe("http://a") && !is_safe("http://127.0.0.1.evil.example/"))
}
