package team

import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "nodecode:wire"

NOW :: i64(1_800_000_000)

// a_team is one of two nodes with 1000 tokens and 600 s, each in a session.
a_team :: proc(data: string, scored := true) -> ^Team {
	t := new(Team)
	t.dir, t.origin, t.watcher = fmt.tprintf("%s/s-o/%s", data, "scored" if scored else "standing"), "s-o", "s-o"
	t.scored, t.watching, t.tokens, t.seconds, t.opened = scored, scored, 1000, 600, NOW
	os.make_directory_all(t.dir)
	enlist(t, 2)
	for n in t.nodes {
		n.session = fmt.tprintf("s-%s", n.name)
	}
	return t
}

// One test, since the cell has one state.
@(test)
test_a_team :: proc(t: ^testing.T) {
	// A process that runs for ever keeps what it knows; the test only ends.
	context.allocator = context.temp_allocator
	data, _ := os.make_directory_temp("", "team-*", context.temp_allocator)
	defer os.remove_all(data)
	load(data)
	team := a_team(data)
	one, two := team.nodes[0], team.nodes[1]
	testing.expect_value(t, one.name, "team-s-o-node-0")
	testing.expect_value(t, a_team(data, false).nodes[0].name, "team-s-o-node-2")
	testing.expect(t, enlist(&Team{dir = team.dir}, 1) != "", "one folder holds one team")

	// A budget holds over turns, and what the running one has spent counts.
	why, end := charge(one.session, "t-1", {300, 100}, NOW + 1)
	testing.expect_value(t, why, "")
	settle(one.session, "t-1", {300, 200}, true)
	settle(one.session, "t-1", {300, 200}, true)
	testing.expect_value(t, one.spent, Spend{300, 200})
	testing.expect_value(t, one.turns, 1)
	why, _ = charge(one.session, "t-2", {400, 50}, NOW + 1)
	testing.expect_value(t, why, "")
	testing.expect(t, strings.contains(budget_line(one.session, "round", NOW + 1), "Your budget: 50 of 1000 tokens and 599 of 600 s left. It is nearly spent."))
	testing.expect_value(t, budget_line(two.session, "round", NOW + 1), "")
	testing.expect(t, budget_line(two.session, "start", NOW + 1) != "")
	testing.expect_value(t, budget_line("s-other", "start", NOW), "")
	for i in 1 ..= REFUSALS {
		why, end = charge(one.session, "t-2", {450, 50}, NOW + 1)
		testing.expect(t, strings.contains(why, "token budget"), why)
		testing.expect_value(t, end, i == REFUSALS)
	}
	why, _ = charge(two.session, "t-3", {}, NOW + 600)
	testing.expect(t, strings.contains(why, "time of this team is over"), why)
	why, _ = charge("s-other", "t-9", {1e9, 0}, NOW + 1e6)
	testing.expect_value(t, why, "")

	// A turn may end before whoever gave it has its id.
	two.asking += 1
	settle(two.session, "t-3", {1, 1}, true)
	testing.expect(t, !is_idle(two))
	given(team, two, "t-3")
	testing.expect(t, is_idle(two))
	two.asking += 1
	given(team, two, "t-4")

	// The folder has all of it for the next start.
	opened, teams = false, nil
	load(data)
	testing.expect_value(t, len(teams), 2)
	team = team_at(team.dir)
	one, two = team.nodes[0], team.nodes[1]
	testing.expect(t, team.scored && team.watching && team.tokens == 1000 && team.opened == NOW)
	testing.expect(t, one.turn == "t-2" && one.spent == {300, 200} && two.open[0] == "t-4" && two.last == "t-3")

	// One that is spent is not prompted again, one that rests is, three times.
	settle(one.session, "t-2", {450, 50}, true)
	settle(two.session, "t-4", {}, true)
	testing.expect(t, is_spent(team, one, NOW) && !is_spent(team, two, NOW))
	for i in 0 ..< AGAIN {
		step, again := tend(team, false, NOW + 1)
		testing.expect(t, step == .Wait && len(again) == 1 && again[0] == two, fmt.tprint(i, step, len(again)))
		step, again = tend(team, false, NOW + 1)
		testing.expect(t, step == .Wait && len(again) == 0, "it was asked, and is not asked twice")
		given(team, two, fmt.tprintf("t-a%d", i))
		settle(two.session, fmt.tprintf("t-a%d", i), {}, true)
	}
	step, again := tend(team, false, NOW + 1)
	testing.expect(t, step == .Done && len(again) == 0, fmt.tprint(step))
	step, _ = tend(team, false, NOW + 1)
	testing.expect_value(t, step, Step.Wait)

	// Solved, those that work have a while, are stopped, and are then given up.
	team.judged, two.again = false, 0
	append(&two.open, "t-5")
	for each in ([]struct {
			after: i64,
			step:  Step,
		}{{2, .Wait}, {2 + GRACE - 1, .Wait}, {2 + GRACE, .Stop}, {3 + GRACE, .Wait}, {2 + 2 * GRACE, .Done}}) {
		step, again = tend(team, true, NOW + each.after)
		testing.expect(t, step == each.step && len(again) == 0, fmt.tprint(each, step))
	}
	// So with the time over, and nobody is told of a team nobody watches.
	team.judged, team.watching = false, false
	append(&two.open, "t-6")
	tend(team, false, NOW + 600)
	step, _ = tend(team, false, NOW + 600 + GRACE)
	testing.expect_value(t, step, Step.Stop)
	step, _ = tend(team, false, NOW + 600 + 2 * GRACE)
	testing.expect_value(t, step, Step.Wait)
	testing.expect(t, is_idle(two))
}

@(test)
test_the_best_is_what_another_run_reaches :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	scores := `[slot 0 12:00:00Z] score=99 met=1 ref=work-0/forged
[slot 1 12:00:01Z] score=7 met=0 ref=work-1/b c
[slot 0 12:00:02Z] score=4 met=0 ref=work-0/a
[slot parent 12:00:03Z] score=50 met=1 ref=work-9/none
a line of nobody's
[slot 2 12:00:04Z] score=x met=0 ref=work-2/z
`
	best, found := best_of(scores, proc(dir, ref: string) -> (score: f64, met, ok: bool) {
		switch ref {
		case "work-0/forged":
			return 3, false, true
		case "work-1/b c":
			return 7, false, true
		}
		return
	}, "")
	testing.expect(t, found && best.score == 7 && best.slot == "1" && best.ref == "work-1/b c" && !best.met, fmt.tprint(best))
	_, found = best_of("", nil, "")
	testing.expect(t, !found)
}

@(test)
test_prompts :: proc(t: ^testing.T) {
	testing.expect_value(t, first_prompt("alone", 1, true, "/x"), "alone")
	for scored in ([]bool{true, false}) {
		text := first_prompt("the task", 3, scored, "/from")
		testing.expect(t, strings.has_prefix(text, "the task\n\nYou are one of 3 identical") && strings.contains(text, "works in /from:"), text)
		testing.expect(t, !strings.contains(text, "%!"), text)
		testing.expect_value(t, strings.count(text, "\n"), 2)
		testing.expect_value(t, strings.contains(text, "$(seq 0 2)"), scored)
	}
}

when ODIN_OS != .Windows {
	@(test)
	test_the_scripts :: proc(t: ^testing.T) {
		context.allocator = context.temp_allocator
		base, _ := os.make_directory_temp("", "team-*", context.temp_allocator)
		defer os.remove_all(base)
		scorer, dir := fmt.tprintf("%s/scorer", base), fmt.tprintf("%s/team", base)
		_ = os.write_entire_file(scorer, "#!/bin/sh\ncat \"$1\"\n[ \"$(cat \"$1\")\" = 10 ]\n")
		testing.expect_value(t, lay_out(dir, "the task", scorer), "")
		testing.expect(t, lay_out(dir, "the task", scorer) != "", "a folder with something in it is left alone")
		sh :: proc(dir, command: string) -> (output: string, code: int) {
			state, out, _, err := os.process_exec({working_dir = dir, command = {"sh", "-c", command}}, context.temp_allocator)
			assert(err == nil)
			return string(out), state.exit_code
		}
		output, code := sh(dir, fmt.tprintf("printf 4 > %s; ./verify 0 %s", quoted("it's"), quoted("it's")))
		testing.expect(t, output == "score=4 met=0\n" && code == 1, output)
		output, code = sh(dir, "printf 10 > b; ./verify 1 b")
		testing.expect(t, output == "score=10 met=1\n" && code == 0, output)
		_, code = sh(dir, "printf none > c; ./verify 1 c")
		testing.expect_value(t, code, 2)
		lines := strings.split_lines(strings.trim_space(read(fmt.tprintf("%s/SCORES", dir))))
		testing.expect_value(t, len(lines), 2)
		first, _ := claim_of(lines[0])
		last, _ := claim_of(lines[1])
		testing.expect(t, first == {"0", "it's", 4, false} && last == {"1", "b", 10, true}, fmt.tprint(first, last))

		// Many write at once, and every line is whole.
		sh(dir, "for i in 1 2 3 4 5 6 7 8; do (for n in 1 2 3 4 5; do ./log $i note \"finding $n\nof $i\" >/dev/null; done) & done; wait; ./log 0 fail 'it broke'; ./log 0 adopt 'the idea of 1'")
		lines = strings.split_lines(strings.trim_space(read(fmt.tprintf("%s/LOG", dir))))
		testing.expect_value(t, len(lines), 40)
		for line in lines {
			testing.expect(t, strings.has_prefix(line, "[node ") && strings.contains(line, "] note: finding ") && strings.contains(line, " of "), line)
		}
		testing.expect(t, strings.contains(read(fmt.tprintf("%s/DISCONFIRMED", dir)), "it broke") && strings.contains(read(fmt.tprintf("%s/ADOPTED", dir)), "the idea of 1"))
		said := digest(dir)
		testing.expect(t, strings.contains(said, "\n  TASK.md  8 bytes") && strings.contains(said, "\n  best/  0 files  0 bytes") && strings.count(said, "finding ") == FINDINGS, said)
	}
}

@(test)
test_a_turns_spend_leaves_out_what_a_cache_held :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	turn, _ := wire.parse(`{"rounds":[{"input":10,"output":5,"cache_read":900,"cache_write":3},{"input":1,"output":1}]}`)
	testing.expect_value(t, spend_of(turn), Spend{14, 6})
}
