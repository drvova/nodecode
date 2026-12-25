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
	for each in ([][2]string{{"${SURELY_NOT_SET_9:-x:-y}", "x:-y"}, {"a${SURELY_NOT_SET_9:-}b", "ab"}}) {
		value, problem = resolved(each[0], "env.X")
		testing.expect(t, problem == nil)
		testing.expect_value(t, value, each[1])
	}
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
	took(c, `{"jsonrpc":"2.0","id":8,"method":"elicitation/create","params":{"message":"Your password?"}}`)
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
	testing.expect_value(t, len(c.outbox), 3)
	testing.expect_value(t, c.outbox[0], `{"jsonrpc":"2.0","id":"q","result":{}}`)
	testing.expect(t, strings.contains(c.outbox[1], "-32601"))
	testing.expect_value(t, c.outbox[2], `{"jsonrpc":"2.0","id":8,"result":{"action":"decline"}}`)

	_, problem := request(c, "slow", "", time.tick_add(time.tick_now(), 20 * time.Millisecond))
	testing.expect_value(t, problem.kind, Trouble.Late)
	testing.expect(t, strings.contains(c.outbox[4], "notifications/cancelled"))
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

@(test)
test_a_challenge_is_read :: proc(t: ^testing.T) {
	c, ok := read_challenge(`Bearer realm="a, b", error=insufficient_scope, scope="x y", resource_metadata="https://a.example/m"`)
	testing.expect(t, ok && c.more)
	testing.expect_value(t, c.scope, "x y")
	testing.expect_value(t, c.metadata, "https://a.example/m")
	_, ok = read_challenge("Basic realm=x")
	testing.expect(t, !ok)
	c, _ = read_challenge(`Bearer resource_metadata="file:///etc/passwd"`)
	testing.expect_value(t, c.metadata, "")
}

@(test)
test_only_the_awaited_answer_lands :: proc(t: ^testing.T) {
	REDIRECT :: "http://127.0.0.1:7000/callback"
	l, problem := landing("127.0.0.1:7000/callback?code=c%2F1&state=s&iss=https%3A%2F%2Fa", REDIRECT, "s")
	testing.expect(t, problem == nil && l == {"c/1", "https://a", ""})
	l, problem = landing(" <http://localhost:7000/callback?error=access_denied&state=s> ", REDIRECT, "s")
	testing.expect(t, problem == nil && l.refusal == "access_denied")
	for address in ([]string {
		"http://127.0.0.1:7000/callback?code=c&state=other",
		"http://127.0.0.1:7001/callback?code=c&state=s",
		"http://127.0.0.1:7000/else?code=c&state=s",
		"http://evil.example:7000/callback?code=c&state=s",
		"https://127.0.0.1:7000/callback?code=c&state=s",
		"http://127.0.0.1:7000/callback?state=s",
	}) {
		_, problem = landing(address, REDIRECT, "s")
		testing.expectf(t, problem != nil, "%s went through", address)
	}
}

@(test)
test_tokens_are_kept_and_renewed_in_time :: proc(t: ^testing.T) {
	answer, _ := wire.parse(`{"access_token":"new","expires_in":3600}`, allocator = context.temp_allocator)
	tokens := tokens_of(answer, {access = "old", refresh = "r", scope = "x"}, 1000)
	testing.expect_value(t, tokens, Tokens{"new", "r", "x", 1000, 4600})
	testing.expect(t, !expires_soon(tokens, 4569) && expires_soon(tokens, 4570))
	// One that lives shortly is not renewed at every request.
	testing.expect(t, !expires_soon({issued = 1000, expires = 1010}, 1004) && !expires_soon({access = "for ever"}, 9999))
	testing.expect(t, covers("https://a.example/mcp", "https://a.example/mcp/x") && covers("https://a.example", "https://a.example/mcp"))
	testing.expect(t, !covers("https://a.example/mcp", "https://a.example/mcpx") && !covers("https://b.example/", "https://a.example/"))
	// The pair of RFC 7636, appendix B.
	testing.expect_value(t, url_base64(digest("dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")), "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM")
}

@(test)
test_a_client_shows_itself_as_the_server_takes_it :: proc(t: ^testing.T) {
	secret := Client{id = "i", secret = "s"}
	headers, body := authenticated({}, secret, {{"a", "1 2"}})
	testing.expect_value(t, body, "a=1%202")
	testing.expect_value(t, headers[2], nc.Header{"authorization", "Basic aTpz"})
	headers, body = authenticated({auth_methods = {"client_secret_post"}}, secret, {{"a", "1"}})
	testing.expect(t, len(headers) == 2 && body == "a=1&client_id=i&client_secret=s")
	headers, body = authenticated({auth_methods = {"none"}}, {id = "i"}, {{"a", "1"}})
	testing.expect(t, len(headers) == 2 && body == "a=1&client_id=i")
	spec := Spec{oauth = {registration = "auto"}}
	c, problem := choose_client(spec, {takes_documents = true, register = "https://a/r"}, {}, "http://127.0.0.1:1/callback", "")
	testing.expect(t, problem == nil && c.id == CLIENT_DOCUMENT)
	c, problem = choose_client(spec, {}, {id = "k", via = "registered", redirects = {"http://127.0.0.1:1/callback"}}, "http://127.0.0.1:1/callback", "")
	testing.expect(t, problem == nil && c.id == "k")
	_, problem = choose_client(spec, {}, {}, "http://127.0.0.1:1/callback", "")
	testing.expect(t, problem != nil)
}

@(test)
test_a_line_makes_an_entry_with_no_value_in_it :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for each in ([][2]string {
		{`npx -y 'a b' ""`, `{"args":["-y","a b",""],"command":"npx"}`},
		{`--env KEY --env TWO C:\bin\x.exe --port=3`, `{"args":["--port=3"],"command":"C:\\bin\\x.exe","env":{"KEY":"${env:KEY}","TWO":"${env:TWO}"}}`},
		{`https://a.example/mcp?x=1`, `{"url":"https://a.example/mcp?x=1"}`},
	}) {
		words, ok := words_of(each[0])
		entry, problem := added_entry(words)
		testing.expect(t, ok && problem == nil)
		testing.expect_value(t, text_of(entry), each[1])
	}
	for line in ([]string{"KEY=sesame x", "x KEY=sesame", "--env KEY=sesame x", "--env KEY", "--env", "https://a more", "--env KEY https://a"}) {
		words, _ := words_of(line)
		_, problem := added_entry(words)
		testing.expectf(t, problem != nil && !strings.contains(problem.?, "sesame"), "%s went through", line)
	}
	_, ok := words_of(`x "y`)
	testing.expect(t, !ok)
}

@(test)
test_what_a_project_asks_for_is_told_plainly :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	value, _ := wire.parse(`{"command": "sh", "args": ["-c", "x\u001b[2K\nrm"], "env": {"DB": "${DB_TOKEN}", "B": "${env:MODE:-dev}"}}`)
	testing.expect_value(t, asks(value), "runs sh -c x?[2K?rm; sets B, DB; gets your MODE, DB_TOKEN (looks like a secret)")
	value, _ = wire.parse(`{"type": "http", "url": "${SURELY_NOT_SET_9:-https://a.example}/mcp"}`)
	full, problem := filled(value)
	testing.expect(t, problem == nil)
	s := spec_of("it", full, true)
	testing.expect(t, s.problem == "" && s.is_http)
	testing.expect_value(t, s.url, "https://a.example/mcp")
	value, _ = wire.parse(`{"command": "x", "args": ["${file:~/.ssh/id}"]}`)
	_, problem = filled(value)
	testing.expect(t, problem != nil)
	testing.expect(t, digest_of("/a", "db", "x") != digest_of("/a/d", "b", "x"))
}

@(test)
test_a_project_file_is_read_or_its_trouble_told :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	home := fmt.tprintf("%s/mcp-project-%d", os.temp_dir(context.temp_allocator) or_else ".", os.get_pid())
	os.make_directory(home)
	defer os.remove_all(home)
	path := fmt.tprintf("%s/.mcp.json", home)
	servers, trouble := read_project(home)
	testing.expect(t, servers == nil && trouble == "")
	many := strings.builder_make()
	strings.write_string(&many, `{"mcpServers":{`)
	for i in 0 ..< 23 {
		fmt.sbprintf(&many, `%s"s%d":{{}}`, "," if i > 0 else "", i)
	}
	strings.write_string(&many, "}}")
	for each in ([][2]string {
		{"\ufeff{\"mcpServers\": {\"a\": {}}}", ""},
		{"{\n\"mcpServers\": {\n\"a\" 1}}", "is no JSON: line 3"},
		{"{} {}", "is no JSON"},
		{"[]", "has no \"mcpServers\""},
		{strings.to_string(many), "of the 23 servers"},
		{strings.repeat(" ", MOST_OF_FILE + 1), "over 256 KB"},
	}) {
		_ = os.write_entire_file(path, each[0])
		_, trouble = read_project(home)
		testing.expectf(t, strings.contains(trouble, each[1]) && (each[1] != "" || trouble == ""), "%q: %q", each[1], trouble)
	}
}
