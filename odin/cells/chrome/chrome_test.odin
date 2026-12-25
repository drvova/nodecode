package chrome

import own "declared:chrome"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:testing"
import "core:thread"
import "core:time"
import "nodecode:wire"

SECRET :: "0123456789abcdef0123456789abcdef"
ORIGIN :: "chrome-extension://aaaa"
BEARER :: "Authorization: Bearer " + SECRET + "\r\n"

@(private = "file")
Running :: struct {
	b:      ^Bridge,
	worker: ^thread.Thread,
}

@(private = "file")
begin :: proc(t: ^testing.T, origin := "") -> (r: Running) {
	claimed: bool
	for !claimed {
		// Another may take the port in between.
		probe, err := net.listen_tcp({net.IP4_Loopback, 0})
		testing.expect_value(t, err, nil)
		at, _ := net.bound_endpoint(probe)
		net.close(probe)
		r.b = make_bridge(at.port, "1.2", "Nodecode Chrome Connector", SECRET, origin)
		r.b.retry = 10 * time.Millisecond
		claimed = claim(r.b)
	}
	r.worker = thread.create_and_start_with_poly_data(r.b, work)
	return
}

@(private = "file")
end :: proc(r: Running) {
	close(r.b)
	thread.destroy(r.worker)
}

@(private = "file")
dial :: proc(b: ^Bridge, line, headers: string, body := "", host := "127.0.0.1") -> net.TCP_Socket {
	socket, _ := net.dial_tcp(net.IP4_Loopback, b.port)
	length := fmt.tprintf("Content-Length: %d\r\n", len(body)) if body != "" else ""
	said := fmt.tprintf("%s HTTP/1.1\r\nHost: %s:%d\r\n%s%s\r\n%s", line, host, b.port, headers, length, body)
	net.send_tcp(socket, transmute([]byte)said)
	return socket
}

@(private = "file")
hear :: proc(socket: net.TCP_Socket) -> (status: int, head: string, body: wire.Value) {
	if socket == {} {
		// Nobody listened.
		return
	}
	got := make([dynamic]byte, context.temp_allocator)
	piece: [4096]byte
	for {
		n, err := net.recv_tcp(socket, piece[:])
		if n <= 0 || err != nil {
			break
		}
		append(&got, ..piece[:n])
	}
	net.close(socket)
	text: string
	head, _, text = strings.partition(string(got[:]), "\r\n\r\n")
	if len(head) > 12 {
		status, _ = strconv.parse_int(head[9:12])
	}
	body, _ = wire.parse(text, allocator = context.temp_allocator)
	return
}

@(test)
test_only_the_extension_of_this_home_is_let_in :: proc(t: ^testing.T) {
	r := begin(t, ORIGIN)
	defer end(r)
	r.b.hold = 10 * time.Millisecond
	Case :: struct {
		line, headers, body: string,
		status:              int,
		says:                string,
	}
	for c in ([]Case {
			{"GET /next?name=x", "Origin: https://evil.example\r\n" + BEARER, "", 403, "browser origin"},
			{"GET /next?name=x", "Sec-Fetch-Site: cross-site\r\n" + BEARER, "", 403, "browser origin"},
			{"OPTIONS /result", "Origin: https://evil.example\r\n", "", 403, "browser origin"},
			{"OPTIONS /result", "Origin: " + ORIGIN + "\r\n", "", 200, ""},
			{"GET /next?name=x", "Origin: " + ORIGIN + "\r\n", "", 200, "unauthorized"},
			{"GET /next?name=x", "Authorization: Bearer 0123456789abcdef0123456789abcdee\r\n", "", 200, "unauthorized"},
			{"GET /next?name=x", "Origin: chrome-extension://bbbb\r\n" + BEARER, "", 403, "another extension"},
			{"POST /result", "Origin: " + ORIGIN + "\r\n", `{"id":"1","ok":true}`, 401, "secret"},
			{"POST /result", BEARER, `{"id":"1","ok":true}`, 404, "unknown command"},
			{"POST /result", BEARER, `{"id"`, 400, "invalid JSON"},
			{"POST /result", BEARER, "", 400, "body required"},
			{"POST /result", BEARER + "Content-Length: 16777217\r\n", "", 413, "too large"},
			{"POST /command", "", `{"action":"tab.list"}`, 401, "secret"},
			{"POST /command", "Origin: " + ORIGIN + "\r\n" + BEARER, `{"action":"tab.list"}`, 403, "local processes"},
			{"POST /command", BEARER, `{}`, 400, "Missing command action"},
			{"GET /else", "", "", 404, "not found"},
		}) {
		status, _, body := hear(dial(r.b, c.line, c.headers, c.body))
		testing.expectf(t, status == c.status, "%s, %s: %d, not %d", c.line, c.headers, status, c.status)
		said := first(body, "reason", "error")
		testing.expectf(t, strings.contains(said, c.says), "%s, %s: %s", c.line, c.headers, said)
	}
	status, _, _ := hear(dial(r.b, "GET /status", "", host = "evil.example"))
	testing.expect_value(t, status, 403)
	status, _, _ = hear(dial(r.b, "GET /next", fmt.tprintf("X: %s\r\n", strings.repeat("a", MAX_HEAD, context.temp_allocator))))
	testing.expect_value(t, status, 431)
	_, head, _ := hear(dial(r.b, "GET /next?name=x", "Origin: " + ORIGIN + "\r\n"))
	testing.expect(t, strings.contains(head, "Access-Control-Allow-Origin: " + ORIGIN) && strings.contains(head, "X-Pi-Chrome-Version: 1.2"), head)
}

@(private = "file")
Sending :: struct {
	b:       ^Bridge,
	seconds: f64,
	result:  string,
	trouble: Trouble,
}

@(private = "file")
send_apart :: proc(s: ^Sending) -> ^thread.Thread {
	return thread.create_and_start_with_poly_data(s, proc(s: ^Sending) {
		result, failure := send(s.b, "tab.list", `{"k":"é"}`, s.seconds)
		trouble, _ := failure.?
		// This thread's temporary memory goes with it.
		s.result, s.trouble = strings.clone(json_text(result)), {trouble.kind, strings.clone(trouble.text)}
	})
}

@(private = "file")
pending :: proc(b: ^Bridge, wanted: string) -> bool {
	for _ in 0 ..< 1000 {
		if strings.contains(status_json(b), wanted) {
			return true
		}
		time.sleep(5 * time.Millisecond)
	}
	return false
}

@(test)
test_a_command_goes_to_a_poll_that_lives :: proc(t: ^testing.T) {
	r := begin(t)
	defer end(r)
	// The first left, as a Chrome that was closed does. The second is another extension.
	net.close(dial(r.b, "GET /next?name=Nodecode%20Chrome%20Connector%20a&instance=a", BEARER))
	other := dial(r.b, "GET /next?name=Other", BEARER)
	testing.expect(t, pending(r.b, `"foreignClient":"Other"`))
	s := Sending{b = r.b, seconds = 20}
	sender := send_apart(&s)
	testing.expect(t, pending(r.b, `"queuedCommands":1`))
	status, _, body := hear(dial(r.b, "GET /next?name=Nodecode%20Chrome%20Connector%20a&instance=a", BEARER))
	testing.expect_value(t, status, 200)
	testing.expect_value(t, wire.str(body, "command", "action"), "tab.list")
	testing.expect_value(t, wire.str(body, "command", "params", "k"), "é")
	status, _, _ = hear(dial(r.b, "POST /result", BEARER, fmt.tprintf(`{{"id":"%s","ok":true,"result":["ü",19.99]}}`, wire.str(body, "command", "id"))))
	testing.expect_value(t, status, 200)
	thread.destroy(sender)
	testing.expect_value(t, s.result, `["ü",19.99]`)
	testing.expect_value(t, s.trouble.text, "")
	net.close(other)
}

@(test)
test_two_profiles_are_refused_until_one_is_quiet :: proc(t: ^testing.T) {
	r := begin(t)
	defer end(r)
	r.b.hold = 0
	for instance in ([]string{"a", "b"}) {
		hear(dial(r.b, fmt.tprintf("GET /next?name=Nodecode%%20Chrome%%20Connector&instance=%s", instance), BEARER))
	}
	_, failure := send(r.b, "tab.list", "{}", 0.05)
	testing.expect(t, strings.contains(failure.(Trouble).text, "2 Chrome profiles"))
	r.b.quiet = 0
	_, failure = send(r.b, "tab.list", "{}", 0.05)
	testing.expect(t, strings.contains(failure.(Trouble).text, "is polling (last seen"), failure.(Trouble).text)
}

@(test)
test_what_does_not_come_back_is_told :: proc(t: ^testing.T) {
	r := begin(t)
	_, failure := send(r.b, "tab.list", "{}", 0.05)
	testing.expect_value(t, failure.(Trouble).kind, Kind.Timeout)
	testing.expect(t, strings.contains(failure.(Trouble).text, "never seen"), failure.(Trouble).text)
	hear(dial(r.b, "GET /next", ""))
	_, failure = send(r.b, "tab.list", "{}", 0.05)
	testing.expect(t, strings.contains(failure.(Trouble).text, "without this bridge's secret"), failure.(Trouble).text)
	testing.expect(t, strings.contains(status_json(r.b), `"pendingCommands":0`))

	// The end of the bridge is the end of what waits, and of the port's use.
	s := Sending{b = r.b, seconds = 60}
	sender := send_apart(&s)
	testing.expect(t, pending(r.b, `"queuedCommands":1`))
	end(r)
	thread.destroy(sender)
	testing.expect_value(t, s.trouble, Trouble{.Offline, "the Chrome bridge stopped"})
	again, err := net.listen_tcp({net.IP4_Loopback, r.b.port})
	testing.expect_value(t, err, nil)
	net.close(again)
}

@(test)
test_the_port_is_taken_over_once_it_is_free :: proc(t: ^testing.T) {
	r := begin(t)
	next := make_bridge(r.b.port, "1.2", "x", SECRET, "")
	next.retry = 5 * time.Millisecond
	testing.expect(t, !claim(next))
	worker := thread.create_and_start_with_poly_data(next, work)
	end(r)
	status: int
	for _ in 0 ..< 1000 {
		if status, _, _ = hear(dial(next, "GET /status", "")); status == 200 {
			break
		}
		time.sleep(5 * time.Millisecond)
	}
	testing.expect_value(t, status, 200)
	end({next, worker})
}

@(test)
test_the_extension_is_renewed_and_the_secret_kept :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	above, err := os.make_directory_temp("", "chrome-*", context.allocator)
	testing.expect_value(t, err, nil)
	defer os.remove_all(above)
	folder := fmt.tprintf("%s/chrome-extension", above)
	worker, manifest := fmt.tprintf("%s/service_worker.js", folder), fmt.tprintf("%s/manifest.json", folder)
	read :: proc(path: string) -> string {
		data, _ := os.read_entire_file(path, context.temp_allocator)
		return string(data)
	}
	testing.expect_value(t, install(folder), "")
	testing.expect_value(t, read(worker), EXTENSION[2][1])
	secret, problem := secret_of(folder)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(secret), 64)

	// One of this version is left as it is, an older one is not, and the secret stays.
	_ = os.write_entire_file(worker, "mine")
	testing.expect_value(t, install(folder), "")
	testing.expect_value(t, read(worker), "mine")
	_ = os.write_entire_file(manifest, `{"version":"0.0.1"}`)
	testing.expect_value(t, install(folder), "")
	testing.expect_value(t, read(worker), EXTENSION[2][1])
	again, _ := secret_of(folder)
	testing.expect_value(t, again, secret)
	when ODIN_OS != .Windows {
		info, _ := os.stat(fmt.tprintf("%s/bridge-secret.txt", folder), context.allocator)
		testing.expect_value(t, info.mode, os.Permissions{.Read_User, .Write_User})
		info, _ = os.stat(folder, context.allocator)
		testing.expect_value(t, info.mode, os.Permissions{.Read_User, .Write_User, .Execute_User})
	}
}

when ODIN_OS == .Linux {
	@(test)
	test_the_id_is_the_one_chrome_gives :: proc(t: ^testing.T) {
		// Chromium's own, of components/crx_file/id_util_unittest.cc.
		testing.expect_value(t, extension_id("test"), "jpignaibiiemhngfjkcpokkamffknabf")
	}
}

@(test)
test_an_argument_is_one_wherever_it_stands :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	said, _ := wire.parse(`{"uid":"el-1","text":null,"args":{"uid":"el-2","text":"é","submit":false,"x":2.5,"targetId":"7","paths":["a","b"],"limit":5,"selector":null,"unlisted":{"k":1}}}`)
	a := asked("fill", wire.read(own.Chrome_Fill, said))
	testing.expect_value(t, json_text(a.params), `{"paths":["a","b"],"submit":false,"targetId":"7","text":"é","uid":"el-1","unlisted":{"k":1},"x":2.5}`)
	testing.expect_value(t, a.limit, 200)
	testing.expect_value(t, a.target, "el-1")
	a = asked("tabs", wire.read(own.Chrome_Tabs, nil))
	testing.expect_value(t, len(a.params), 0)
	testing.expect_value(t, a.limit, USUAL_LIMIT)
}

SNAPSHOT :: `{"title":"Fix the\n bridge","url":"https://x/42","mode":"%s","viewport":{"width":1440,"height":900,"scrollY":480},
"summary":{"focused":{"uid":"el-4","role":"textbox","label":"Add a comment"},"hints":["one"]},
"diff":{"changes":[{"kind":"focus","before":null,"after":"el-4"},{"kind":"textChanged"}],"added":[{"uid":"el-7","role":"checkbox","label":"Viewed"}],"updated":[{"uid":"el-3","after":{"label":"Squash"}}]},
"query":"merge","matches":[{"uid":"el-2","role":"button","label":"Merge","rect":{"x":842,"y":512.5,"width":168,"height":32}},{"kind":"region","uid":"el-40","label":"Box","headings":["Merge","Now"]}],
"layout":[{"uid":"el-41","tag":"form","label":"Leave a comment","actions":[{"uid":"el-2","label":"Merge"},{"uid":"el-3","label":"Squash","disabled":true}]}],
"forms":{"fields":[{"uid":"el-8","role":"textbox","label":"Password","required":true,"valueRedacted":true,"rect":{"x":1,"y":2,"width":3,"height":4}}]},
"elements":[{"uid":"el-2","role":"button","label":"Merge","context":{"uid":"el-40","label":"Box"}},{"uid":"el-3","tag":"button","label":"Squash","disabled":true,"occluded":{"tag":"div"}}],
"textSnippets":[{"uid":"el-51","text":"It   removes a sleep."}],"textTruncated":true,
"pageMap":{"regions":[{"uid":"el-40","kind":"region","label":"Box","actions":[{"uid":"el-2","role":"button","label":"Merge"}]}],"headings":[{"uid":"el-60","level":1,"text":"Fix"}]}}`

@(test)
test_a_snapshot_has_what_its_mode_is_for :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Case :: struct {
		mode:      string,
		has, hasnt: []string,
	}
	for c in ([]Case {
			{"auto", {
				"# Chrome snapshot (auto)\nFix the bridge\nhttps://x/42\nviewport=1440x900 scroll=0,480\nfocused: el-4 textbox Add a comment\n",
				"- focus:  -> el-4\n- text changed\n- added el-7 checkbox Viewed\n- updated el-3 Squash\n",
				"## Matches for \"merge\"\n- el-2 button Merge @ 842,512.5 168x32\n- el-40 region Box headings=Merge | Now\n",
				"- el-41 form Leave a comment @ ?\n  actions: el-2 Merge; el-3 disabled Squash\n",
				"- el-8 textbox required Password value=[redacted] @ 1,2 3x4\n",
				"- el-2 button Merge in el-40 Box @ ?\n- el-3 button [disabled,occluded-by-div] Squash @ ?\n",
				"- el-51 It removes a sleep.\n- ... page text truncated",
			}, {"## Page map"}},
			{"interactive", {"## Visible actions"}, {"## Text snippets"}},
			{"pageMap", {"- el-40 region: Box\n  - el-2 button Merge\n", "- el-60 h1 Fix"}, {"## Visible actions", "## Forms"}},
			{"changes", {"## Changed since last snapshot"}, {"## Layout"}},
			{"full", {`{"diff":`, `"mode":"full"`}, {"# Chrome"}},
		}) {
		text, _ := strings.replace(SNAPSHOT, "%s", c.mode, 1)
		snapshot, ok := wire.parse(text)
		testing.expect(t, ok)
		said := format_snapshot(snapshot)
		for each in c.has {
			testing.expectf(t, strings.contains(said, each), "%s: no %q in\n%s", c.mode, each, said)
		}
		for each in c.hasnt {
			testing.expectf(t, !strings.contains(said, each), "%s: %q in\n%s", c.mode, each, said)
		}
		short := format_snapshot(snapshot, 300)
		testing.expect(t, len(short) < 420 && strings.contains(short, "[truncated: 300 of "), short)
	}
	testing.expect_value(t, format_snapshot(nil), "null")
}

@(test)
test_what_an_action_tells :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for c in ([][2]string {
			{`{"input":"chrome"}`, "Clicked el-2"},
			{`{"input":"dom","reason":"hidden page"}`, "Clicked el-2 - page-level events, not trusted input (hidden page)"},
			{`{"elementVisible":false,"occludedBy":{"tag":"div","id":"toast"},"valueMatches":false}`, "Clicked el-2 - element NOT visible; occluded by <div#toast>; input value did not stick"},
			{`{"result":{"defaultPrevented":true},"snapshot":{"title":"After","mode":"auto"}}`, "Clicked el-2 - defaultPrevented=true\n\n# Chrome snapshot (auto)\nAfter"},
		}) {
		answer, _ := wire.parse(c[0])
		testing.expect_value(t, format_action("Clicked el-2", answer), c[1])
	}
	tabs, _ := wire.parse(`[{"id":7,"active":true,"title":"PR","url":"https://x/42","group":{"title":"Nodecode: s-1"}},{"id":9,"title":"","url":"about:blank"}]`)
	testing.expect_value(t, format_tabs(tabs), "- 7* [Nodecode: s-1] PR  https://x/42\n- 9 (untitled)  about:blank")
	found, _ := wire.parse(`{"target":{"uid":"el-2","role":"button","label":"Go"},"clickSuggestion":{"uid":"el-2","x":2.5,"y":4},"formContext":{"fields":[{"uid":"el-4","role":"textbox","label":"Name","value":"hi"}]}}`)
	testing.expect_value(t, format_inspect(found), "# Chrome inspect el-2\nbutton Go\nsuggested click: uid el-2, or x 2.5 and y 4\n\n## Form context\n- el-4 textbox Name value=hi")
}
