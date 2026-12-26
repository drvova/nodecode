package cron

import "core:testing"
import "core:time"
import "core:time/datetime"
import "nodecode:cell"
import "nodecode:wire"

@(private = "file")
NEW_YORK := datetime.TZ_Region {
	rrule = {
		has_dst = true,
		std_name = "EST", std_offset = -5 * HOUR, std_date = {type = .Month_Week_Day, month = 3, week = 2, time = 2 * HOUR},
		dst_name = "EDT", dst_offset = -4 * HOUR, dst_date = {type = .Month_Week_Day, month = 11, week = 1, time = 2 * HOUR},
	},
}

// Its summer goes over the new year.
@(private = "file")
SYDNEY := datetime.TZ_Region {
	rrule = {
		has_dst = true,
		std_name = "AEST", std_offset = 10 * HOUR, std_date = {type = .Month_Week_Day, month = 10, week = 1, time = 2 * HOUR},
		dst_name = "AEDT", dst_offset = 11 * HOUR, dst_date = {type = .Month_Week_Day, month = 4, week = 1, time = 3 * HOUR},
	},
}

@(private = "file")
utc :: proc(text: string) -> i64 {
	at, _ := parse_moment(text, nil)
	return at
}

@(test)
a_schedule_is_read_as_it_is_said :: proc(t: ^testing.T) {
	// A Friday.
	now := utc("2026-09-04 10:00")
	for c in ([][3]string {
		{"30m", "2026-09-04 10:30", "2026-09-04 11:00"},
		{"every hour", "2026-09-04 11:00", "2026-09-04 12:00"},
		{"1h 30m", "2026-09-04 11:30", "2026-09-04 13:00"},
		{"in 45m", "2026-09-04 10:45", ""},
		{"at 17:30", "2026-09-04 17:30", ""},
		{"at 9am", "2026-09-05 09:00", ""},
		{"2026-09-10T09:00", "2026-09-10 09:00", ""},
		{"2026-09-10T09:00+02:00", "2026-09-10 07:00", ""},
		{"Every day at 9am", "2026-09-05 09:00", "2026-09-06 09:00"},
		{"weekdays at 9:30", "2026-09-07 09:30", "2026-09-08 09:30"},
		{"weekends at noon", "2026-09-05 12:00", "2026-09-06 12:00"},
		{"every monday 9am", "2026-09-07 09:00", "2026-09-14 09:00"},
		{"every mon, wed and fri at 18:00", "2026-09-04 18:00", "2026-09-07 18:00"},
		{"0 9 * * 1-5", "2026-09-07 09:00", "2026-09-08 09:00"},
		{"*/20 * * * *", "2026-09-04 10:20", "2026-09-04 10:40"},
		{"5/20 10 * * *", "2026-09-04 10:05", "2026-09-04 10:25"},
		{"0 0 29 feb *", "2028-02-29 00:00", "2032-02-29 00:00"},
		{"0 0 31 * *", "2026-10-31 00:00", "2026-12-31 00:00"},
		// Either field of days is enough when both are given.
		{"0 0 13 * fri", "2026-09-11 00:00", "2026-09-13 00:00"},
		{"0 0 * * 7", "2026-09-06 00:00", "2026-09-13 00:00"},
	}) {
		s, problem := parse_schedule(c[0], now, nil)
		testing.expectf(t, problem == "", "%s: %s", c[0], problem)
		first, _ := next_fire(s, now, nil)
		testing.expectf(t, local_text(first, nil) == c[1], "%s: first %s", c[0], local_text(first, nil))
		second, more := next_fire(s, first, nil, first)
		testing.expectf(t, (local_text(second, nil) if more else "") == c[2], "%s: then %s", c[0], local_text(second, nil))
	}
	for text in ([]string {
		"", "soon", "30s", "every 59 seconds", "0m", "in a while", "at 25:00", "at 9:5", "13pm", "every blursday at 9am", "2026-09-03T09:00", "2026-02-30T09:00", "99999999999m",
		"60 * * * *", "* 24 * * *", "0 0 0 * *", "0 0 * 13 *", "*/0 * * * *", "5-1 * * * *", "0 9 * *", "0 0 30 2 *", "0 0 31 4,6 *",
	}) {
		s, problem := parse_schedule(text, now, nil)
		testing.expectf(t, problem != "", "%q was read as %v", text, s)
	}
}

@(test)
a_clock_that_jumps_neither_loses_nor_doubles_a_fire :: proc(t: ^testing.T) {
	for c in ([]struct {
		zone:                    ^datetime.TZ_Region,
		schedule, after, comes:  string,
	} {
		// 2:30 is not there on March 8 in New York, 7:00 UTC is 3:00 as the clock lands.
		{&NEW_YORK, "every day at 2:30am", "2026-03-07 08:00", "2026-03-08 07:00"},
		{&NEW_YORK, "every day at 2:30am", "2026-03-08 07:00", "2026-03-09 06:30"},
		{&NEW_YORK, "every day at 3am", "2026-03-07 09:00", "2026-03-08 07:00"},
		// 1:30 is there twice on November 1.
		{&NEW_YORK, "every day at 1:30am", "2026-10-31 06:00", "2026-11-01 05:30"},
		{&NEW_YORK, "every day at 1:30am", "2026-11-01 05:30", "2026-11-02 06:30"},
		// What names no hour goes on through it.
		{&NEW_YORK, "30 * * * *", "2026-11-01 05:30", "2026-11-01 06:30"},
		{&NEW_YORK, "0 0 8 3 *", "2026-01-01 00:00", "2026-03-08 05:00"},
		{&SYDNEY, "every day at 2:30am", "2026-10-02 20:00", "2026-10-03 16:00"},
		{&SYDNEY, "every day at 2:30am", "2026-04-03 20:00", "2026-04-04 15:30"},
		{&SYDNEY, "every day at 2:30am", "2026-04-04 15:30", "2026-04-05 16:30"},
		{&SYDNEY, "every day at 9am", "2026-12-31 00:00", "2026-12-31 22:00"},
	}) {
		after := utc(c.after)
		s, problem := parse_schedule(c.schedule, after, c.zone)
		testing.expect_value(t, problem, "")
		at, _ := next_fire(s, after, c.zone)
		testing.expectf(t, local_text(at, nil) == c.comes, "%s after %s: %s", c.schedule, c.after, local_text(at, nil))
	}
	for c in ([][2]string{{"2026-07-01T09:00", "2026-07-01 13:00"}, {"2026-12-01T09:00", "2026-12-01 14:00"}, {"2026-03-08T02:30", "2026-03-08 07:00"}, {"2026-11-01T01:30", "2026-11-01 05:30"}}) {
		at, _ := parse_moment(c[0], &NEW_YORK)
		testing.expectf(t, local_text(at, nil) == c[1], "%s: %s", c[0], local_text(at, nil))
	}
	// The changes that are on record go before the rule.
	records := []datetime.TZ_Record{{time = 1000, utc_offset = 60}, {time = 2000, utc_offset = 120}, {time = 3000, utc_offset = 60}}
	zone := datetime.TZ_Region{records = records, rrule = {std_name = "X", std_offset = 180}}
	testing.expect_value(t, [4]i64{offset_at(&zone, 1000), offset_at(&zone, 1999), offset_at(&zone, 2000), offset_at(&zone, 3000)}, [4]i64{60, 60, 120, 180})
}

@(test)
late_fires_keep_their_phase_and_their_grace :: proc(t: ^testing.T) {
	due := utc("2026-09-04 10:00")
	every := Schedule{kind = .Every, seconds = 30 * MINUTE}
	at, _ := next_fire(every, due + 95 * MINUTE, nil, due)
	testing.expect_value(t, local_text(at, nil), "2026-09-04 12:00")
	testing.expect_value(t, grace(every, due, nil), 15 * MINUTE)
	testing.expect_value(t, grace({kind = .Every, seconds = MINUTE}, due, nil), 2 * MINUTE)
	testing.expect_value(t, grace({kind = .Cron, fields = "0 10 * * *"}, due, nil), 2 * HOUR)
	testing.expect_value(t, grace({kind = .Once, at = due}, due, nil), 2 * MINUTE)
}

@(test)
a_wake_backs_off_and_comes_back :: proc(t: ^testing.T) {
	job := Job{state = .Active, wake = {shortest = 15 * MINUTE, longest = HOUR, gap = 15 * MINUTE, fired = 1000}}
	defer delete(job.wake.spent)
	turn := cell.Turn{rounds = {{input = 10, output = 5, cache_read = 3, cache_write = 2}, {input = 1}}}
	wake_settled(&job, turn, "", 1060)
	testing.expect_value(t, job.next, 1000 + 30 * MINUTE)
	testing.expect_value(t, tokens_used(&job.wake, 1060), 21)
	testing.expect_value(t, tokens_used(&job.wake, 1060 + DAY), 0)
	wake_settled(&job, turn, "", 1060)
	wake_settled(&job, turn, "", 1060)
	testing.expect_value(t, job.wake.gap, HOUR)
	wake_settled(&job, turn, "The build is red.\nMore.", 1060)
	testing.expect_value(t, job.next, 1060 + 15 * MINUTE)
	testing.expect_value(t, job.wake.said, "The build is red.")
	job.wake.asked = 45 * MINUTE
	wake_settled(&job, turn, "", 1060)
	testing.expect(t, job.wake.picked && job.next == 1060 + 45 * MINUTE)
	testing.expect_value(t, promise_in("All done. I'll check back when the build ends.\nBye"), "I'll check back when the build ends.")
	testing.expect_value(t, promise_in("I will now write the tests and then follow up"), "")
	testing.expect(t, is_silent(" [silent]\n") && !is_silent("Silent night"))
}

@(test)
a_wake_may_only_look :: proc(t: ^testing.T) {
	texts, _ := wire.parse(`{"line":"git log --oneline | head -5","bad":"rm -rf x"}`, allocator = context.temp_allocator)
	for code in ([]string {
		`nc.print(nc.read_file("a.txt"))`,
		`for line, i in strings.split_lines(nc.sh("git -C /x status && ls -la")) { if i < 3 { nc.print(line) } }`,
		`out, code := nc.sh_status(nc.text("line")); fmt.println(code, len(out))`,
		"import \"core:strings\"\nParts :: struct { a: int }\np := Parts{a = 1}; nc.print(p.a)",
		`nc.print(nc.sh("grep -rn 'a > b' src 2>/dev/null; tail -n 5 log.txt"))`,
	}) {
		why := code_refusal(code, texts)
		testing.expectf(t, why == "", "%s: %s", code, why)
	}
	for code in ([]string {
		`nc.write_file("a", "b")`,
		`os.remove("a")`,
		"import \"core:os\"\nos.remove(\"a\")",
		"import x \"core:sys/linux\"\nx.unlink(\"a\")",
		`nc.sh(line)`,
		`nc.sh(nc.text("bad"))`,
		`nc.sh("ls" + rest)`,
		`f := nc.sh; f("rm x")`,
		`write := nc.write_file`,
		`mine()`,
		`context.allocator.procedure(nil, .Free, 0, 0, nil, 0)`,
		`Api :: struct { f: proc(string) }; a: Api; a.f("x")`,
		`foreign import c "system:c"`,
		`nc := strings; nc.print(1)`,
		`p := transmute(^int)uintptr(8); p^ = 1`,
		`nc.session_prompt("s", "x")`,
	}) {
		testing.expectf(t, code_refusal(code, texts) != "", "%s went through", code)
	}
	for line in ([]string {
		"rm x", "ls > x", "ls; rm x", "ls | tee x", "ls & rm x", "ls $(rm x)", "ls `rm x`", `echo "$(rm x)"`, "ls\nrm x", "find . -delete", "find . -exec rm {} +", "sort -o x y", "sort --outp=x y", "tail -f x", "git push",
		"git -c core.pager=x log", "git branch new", "git log --output=x", "git grep -Orm x", "sed -i s/a/b/ x", "sed -n '1w x' y", "gh pr merge 1", "date -s 1", "uniq a b", "docker logs -f x", "FOO=1 ls", "'ls", "/tmp/ls", "",
	}) {
		testing.expectf(t, line_refusal(line) != "", "%q went through", line)
	}
	mine := []string{"web_fetch"}
	testing.expect_value(t, call_refusal("web_fetch", nil, mine), "")
	testing.expect(t, call_refusal("slack", nil, mine) != "")
	remove, _ := wire.parse(`{"action":"remove","id":"x"}`, allocator = context.temp_allocator)
	defines, _ := wire.parse(`{"run":"nc.print(1)","define":"x :: 1"}`, allocator = context.temp_allocator)
	testing.expect(t, call_refusal("cron", remove, mine) != "" && call_refusal("eval", defines, mine) != "")
}

@(test)
a_check_ends_with_its_whole_group :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	check := Check{command = "echo one; echo two >&2; exit 1", folder = ".", limit = 20 * time.Second}
	perform(&check)
	testing.expect_value(t, check.ran.exit_code, 1)
	testing.expect_value(t, check.ran.output, "one\ntwo\n")
	// Its child would print once it was let go.
	began := time.tick_now()
	check = {command = "(sleep 30; echo late) & echo $!; wait", folder = ".", limit = 200 * time.Millisecond}
	perform(&check)
	testing.expect_value(t, cut_off(check.ran.ending), "took longer than check_timeout_seconds")
	testing.expect(t, time.tick_since(began) < 10 * time.Second)
}
