package experience

import "core:strings"
import "core:testing"
import "nodecode:cell"

@(test)
test_a_reflection_only_reads_and_keeps :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for source in ([]string {
			`nc.print(nc.remember("a", "one (1) thing", kind = "lesson"))`,
			"nc.skill(\"a\", `when os.remove(\"x\") is due`, nc.text(\"steps\")) // nc.sh(\"ls\")",
			"found := nc.index(\"deploy\")\nif (found != \"\") {\n\tnc.print(found, 2 * (3 + 4))\n}",
			"",
		}) {
		testing.expect_value(t, offender_of(source), "")
	}
	for each in ([][2]string {
			{`nc.sh("ls")`, "nc.sh"},
			{`nc.print(nc.sh("ls"))`, "nc.sh"},
			{`f := nc.write_file; f("a", "b")`, "nc.write_file"},
			{`os.remove("a")`, "remove"},
			{`print := os.remove; print("a")`, "print"},
			{`f := [1]type_of(os.remove){os.remove}`, "type_of"},
			{`(os.remove)("a")`, "a call through a value"},
			{`fs[0]("a")`, "a call through a value"},
			{`mine /* nc.print */ ("a")`, "mine"},
			{`x.nc.print("a")`, "print"},
			{`nc := os.args`, "nc"},
			{"import \"core:os\"\nnc.print(1)", "import"},
			{`} evil :: proc() {`, "proc"},
			{`#force_inline nc.print(1)`, "#"},
			{`for {}`, "for"},
		}) {
		testing.expect_value(t, offender_of(each[0]), each[1])
	}
	testing.expect(t, refusal("eval", `{"run":"nc.print(1)"}`) == "")
	testing.expect(t, strings.contains(refusal("eval", `{"run":"nc.print(1)","define":"a :: 1"}`), "define is something else"))
	testing.expect(t, strings.contains(refusal("report_issue", `{}`), "report_issue is something else"))
}

@(test)
test_which_turns_count :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	calls := []cell.Made{{tool = "eval"}}
	ran, quiet := cell.Turn{stage = .Completed, calls = calls}, cell.Turn{stage = .Completed}
	woken := cell.Turn{stage = .Completed, wake = true, calls = calls}
	Case :: struct {
		turn:                  cell.Turn,
		by, reflect, switched: string,
		counts:                bool,
	}
	for c in ([]Case {
			{ran, "", "tools", "", true},
			{quiet, "", "tools", "", false},
			{quiet, "", "every", "", true},
			{{stage = .Failed, reason = "p answered HTTP 500: x"}, "", "tools", "", true},
			{{stage = .Failed, reason = "p answered HTTP 429: x"}, "", "every", "", false},
			{{stage = .Cancelled}, "", "tools", "", true},
			{ran, "", "off", "", false},
			{ran, "", "off", "on", true},
			{quiet, "", "off", "on", false},
			{ran, "", "every", "off", false},
			// The operator typed in a session that a cell began, and there a wake is the cell's.
			{ran, "team", "tools", "", true},
			{woken, "team", "tools", "", false},
			{woken, "", "tools", "", true},
		}) {
		why := passed_over(c.turn, {cell = c.by}, c.reflect, c.switched)
		testing.expectf(t, (why == "") == c.counts, "%v: %q", c, why)
	}
	testing.expect(t, is_origin({id = "s"}))
	for about in ([]cell.Session{{id = "s", apart = true}, {id = "s", cell = "experience"}, {}}) {
		testing.expectf(t, !is_origin(about), "%v", about)
	}
}

@(test)
test_a_recap_is_its_first_lines :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	recap, urgent := recap_of("\n one \n\n two\nthree", 2)
	testing.expect_value(t, recap, "one\ntwo")
	testing.expect(t, !urgent)
	recap, urgent = recap_of("ATTENTION: the disk is full\nmore", 1)
	testing.expect_value(t, recap, "the disk is full")
	testing.expect(t, urgent)
	recap, _ = recap_of(strings.repeat("é", 2000), 1)
	testing.expect_value(t, strings.rune_count(recap), MOST_RECAP)
	recap, _ = recap_of(" \n ", 1)
	testing.expect_value(t, recap, "")
}

@(test)
test_a_budget_ends_the_calls :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	turn := cell.Turn{calls = {{}, {}}, rounds = {{input = 10, output = 5, cache_read = 900, cache_write = 1}}}
	testing.expect_value(t, over_budget(turn, -1, -1), "")
	testing.expect_value(t, over_budget(turn, 3, 17), "")
	testing.expect(t, over_budget(turn, 2, -1) != "")
	testing.expect(t, over_budget(turn, -1, 16) != "")
	testing.expect(t, over_budget({}, 0, -1) != "")
}

@(test)
test_a_session_has_one_turn_waiting_and_the_list_an_end :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	put_job({"s-1", "t-1"})
	put_job({"s-2", "t-2"})
	put_job({"s-1", "t-3"})
	testing.expect_value(t, len(jobs), 2)
	testing.expect_value(t, jobs[1].turn, "t-3")
	keep(&known("s-kept", add = true).switched, "off")
	for i in 0 ..< MOST_ORIGINS + 5 {
		known(strings.concatenate({"s-", strings.repeat("x", i)}), add = true)
	}
	testing.expect_value(t, len(state.origins), MOST_ORIGINS)
	testing.expect_value(t, known("s-kept").switched, "off")
}
