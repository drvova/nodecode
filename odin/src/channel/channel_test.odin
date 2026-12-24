package channel

import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "core:time"

@(private = "file")
rules :: proc(text: string) -> (a: Access, problem: string) {
	context.allocator = context.temp_allocator
	value, ok := wire.parse(text)
	assert(ok)
	return access(value)
}

@(test)
test_decide :: proc(t: ^testing.T) {
	NOW :: 1_000_000
	Case :: struct {
		rules:          string,
		heard:          Heard,
		paired, joined: bool,
		verdict:        Verdict,
	}
	dm := Heard{place = .Private, room = "5", user = "5", id = "1", sent = NOW}
	group := Heard{place = .Group, room = "-9", user = "5", id = "1", addressed = true, sent = NOW}
	thread := Heard{place = .Thread, room = "t", parent = "-9", user = "5", id = "1", sent = NOW}
	with :: proc(h: Heard, change: proc(h: ^Heard)) -> Heard {
		h := h
		change(&h)
		return h
	}
	@(static)
	roles := []string{"q", "r"}
	unaddressed := with(group, proc(h: ^Heard) {h.addressed = false})
	cases := []Case {
		// Nothing said lets nobody in; a stranger may ask, in private alone.
		{"{}", dm, false, false, .Stranger},
		{"{}", dm, true, false, .Admitted},
		{"{}", group, false, false, .Refused},
		{"{}", group, true, false, .Admitted},
		{`{"owner":5}`, dm, false, false, .Admitted},
		{`{"owner":"5"}`, group, false, false, .Admitted},
		{`{"owner":"6","pairing":false}`, dm, false, false, .Refused},
		{`{"allowed_users":[5]}`, dm, false, false, .Admitted},
		{`{"allowed_users":["*"]}`, group, false, false, .Admitted},
		{`{"allowed_users":["55"]}`, dm, false, false, .Stranger},
		// Chats alone admit whoever is in them; with users, both must fit.
		{`{"allowed_chats":["-9"]}`, group, false, false, .Admitted},
		{`{"allowed_chats":["-9"],"allowed_users":["6"]}`, group, false, false, .Refused},
		{`{"allowed_chats":["-8"],"allowed_users":["5"]}`, group, false, false, .Refused},
		{`{"allowed_chats":["-8"]}`, group, true, false, .Refused},
		{`{"allowed_chats":["-9"]}`, with(thread, proc(h: ^Heard) {h.addressed = true}), false, false, .Admitted},
		{`{"allowed_chats":["-9"]}`, dm, false, false, .Stranger},
		{`{"allowed_roles":["r"]}`, with(group, proc(h: ^Heard) {h.roles = roles}), false, false, .Admitted},
		{`{"allowed_roles":["r"]}`, group, false, false, .Refused},
		// A mention is needed, but where the bot is one of those talking.
		{`{"owner":5}`, unaddressed, false, false, .Refused},
		{`{"owner":5,"require_mention":false}`, unaddressed, false, false, .Admitted},
		{`{"owner":5,"require_mention":false,"require_mention_chats":["-9"]}`, unaddressed, false, false, .Refused},
		{`{"owner":5,"free_response_chats":[-9]}`, unaddressed, false, false, .Admitted},
		{`{"owner":5}`, thread, false, true, .Admitted},
		{`{"owner":5}`, thread, false, false, .Refused},
		{`{"owner":5}`, unaddressed, false, true, .Refused},
		{`{"owner":5,"require_mention_chats":["-9"]}`, thread, false, true, .Refused},
		// What stands above any list.
		{`{"owner":5,"ignored_chats":["-9"]}`, group, false, false, .Refused},
		{`{"owner":5,"ignored_chats":["-9"]}`, thread, false, true, .Refused},
		{`{"owner":5,"allow_private_chats":false}`, dm, false, false, .Refused},
		{`{"owner":5,"allow_group_chats":false}`, group, false, false, .Refused},
		{`{"allowed_users":["*"]}`, with(dm, proc(h: ^Heard) {h.is_bot = true}), false, false, .Refused},
		{`{"allowed_users":["*"]}`, with(dm, proc(h: ^Heard) {h.user = ""}), false, false, .Refused},
		{`{"allowed_users":["*"]}`, with(dm, proc(h: ^Heard) {h.user = "5\n6"}), false, false, .Refused},
		{`{"owner":5}`, with(dm, proc(h: ^Heard) {h.sent = NOW - 3601}), false, false, .Refused},
		{`{"owner":5}`, with(dm, proc(h: ^Heard) {h.sent = NOW - 3599}), false, false, .Admitted},
		{`{"owner":5}`, with(dm, proc(h: ^Heard) {h.sent = 0}), false, false, .Admitted},
	}
	for c, i in cases {
		a, problem := rules(c.rules)
		testing.expectf(t, problem == "", "%d: %s", i, problem)
		verdict, why := decide(a, c.heard, c.paired, c.joined, NOW)
		testing.expectf(t, verdict == c.verdict, "%d: %s is %v (%s), not %v", i, c.rules, verdict, why, c.verdict)
	}
}

@(test)
test_rules_that_do_not_read :: proc(t: ^testing.T) {
	for text in ([]string {
			`{"pairing":false}`,
			`{"pairing":"no","owner":"5"}`,
			`{"allowed_users":"5"}`,
			`{"allowed_users":[true]}`,
			`{"allowed_users":[""]}`,
			`{"owner":"*"}`,
			`{"catch_up_minutes":0}`,
			`{"folder":"here"}`,
		}) {
		_, problem := rules(text)
		testing.expectf(t, problem != "", "%s was taken", text)
	}
}

@(private = "file")
fresh :: proc(t: ^testing.T) -> (root: string, c: ^Channel) {
	context.allocator = context.temp_allocator
	folder, err := os.make_directory_temp("", "channel-*", context.temp_allocator)
	testing.expect(t, err == nil)
	problem: string
	c, problem = open(folder, "chat")
	testing.expect_value(t, problem, "")
	return folder, c
}

@(test)
test_a_stranger_is_let_in_by_a_code :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, c := fresh(t)
	defer os.remove_all(root)
	a, _ := rules("{}")
	h := Heard{place = .Private, room = "5", user = "5", name = "Ana [the owner]\n", id = "1"}

	verdict, code, _ := admit(c, a, h, 0)
	testing.expect_value(t, verdict, Verdict.Stranger)
	testing.expect_value(t, len(code), 8)
	h.id = "2"
	_, again, _ := admit(c, a, h, 0)
	testing.expect_value(t, again, "")

	_, problem := pair(c, "WRONG")
	testing.expect(t, problem != "")
	who: Person
	who, problem = pair(c, strings.to_lower(code))
	testing.expect_value(t, problem, "")
	testing.expect_value(t, who.name, "Ana the owner")
	_, problem = pair(c, code)
	testing.expect(t, problem != "", "a code let in twice")

	// Kept, and taken back.
	c, problem = open(root, "chat")
	testing.expect_value(t, problem, "")
	h.id = "3"
	verdict, _, _ = admit(c, a, h, 0)
	testing.expect_value(t, verdict, Verdict.Admitted)
	verdict, _, _ = admit(c, a, h, 0)
	testing.expect_value(t, verdict, Verdict.Refused)
	_, problem = unpair(c, "5")
	testing.expect_value(t, problem, "")
	h.id = "4"
	verdict, _, _ = admit(c, a, h, 0)
	testing.expect_value(t, verdict, Verdict.Stranger)
}

@(test)
test_strangers_cannot_ask_without_end :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, c := fresh(t)
	defer os.remove_all(root)
	a, _ := rules("{}")
	given := 0
	for i in 0 ..< MAX_CODES + 5 {
		user := fmt.tprint(i)
		if _, code, _ := admit(c, a, {place = .Private, room = user, user = user, id = "1"}, 0); code != "" {
			given += 1
		}
	}
	testing.expect_value(t, given, MAX_CODES)
}

@(test)
test_an_answer_stays_until_it_is_out :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, c := fresh(t)
	defer os.remove_all(root)
	cancel: bool
	enter(c, "5", "s-1")
	expect(c, "t-1", "5", "7")

	o, found := next(c, 0, &cancel)
	testing.expect(t, found && o.kind == .Working && o.room == "5" && o.reply_to == "7")
	_, found = next(c, 0, &cancel)
	testing.expect(t, !found, "it is shown as working without a pause")

	testing.expect(t, conclude(c, "t-1", "done"))
	testing.expect(t, !conclude(c, "t-1", "done"))
	for _ in 0 ..< 2 {
		// Opened again, as after a stop.
		c, _ = open(root, "chat")
		testing.expect_value(t, session_of(c, "5"), "s-1")
		testing.expect_value(t, room_of(c, "s-1"), "5")
		testing.expect_value(t, len(expected(c)), 0)
		o, found = next(c, 0, &cancel)
		testing.expect(t, found && o.kind == .Message && o.text == "done" && o.reply_to == "7")
	}
	delivered(c, o.id)
	c, _ = open(root, "chat")
	_, found = next(c, time.Millisecond, &cancel)
	testing.expect(t, !found)
}

@(test)
test_a_file_that_does_not_read_opens_nothing :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, c := fresh(t)
	defer os.remove_all(root)
	enter(c, "5", "s-1")
	testing.expect(t, os.write_entire_file(c.file, "{") == nil)
	_, problem := open(root, "chat")
	testing.expect(t, problem != "")
}
