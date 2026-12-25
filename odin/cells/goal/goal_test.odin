package goal

import "core:slice"
import "core:strings"
import "core:testing"

@(test)
test_options_stand_ahead_of_the_words :: proc(t: ^testing.T) {
	Case :: struct {
		text: string,
		want: Request,
	}
	for c in ([]Case {
			{"make the tests pass", {"make the tests pass", "", 0, 0, .None}},
			{`check "just test" make them pass`, {"make them pass", "just test", 0, 0, .None}},
			{`check "just test"`, {"", "just test", 0, 0, .None}},
			{`turns 3  ways 2 check 'grep "a b" x' it holds`, {"it holds", `grep "a b" x`, 3, 2, .None}},
			{`check "grep \"a\\.b\" x" y`, {"y", `grep "a\\.b" x`, 0, 0, .None}},
			{"check the docs", {"check the docs", "", 0, 0, .None}},
			{"turns are taken in order", {"turns are taken in order", "", 0, 0, .None}},
			{"stop the leak within turns 3", {"stop the leak within turns 3", "", 0, 0, .None}},
			{"turns 2 a\nb", {"a\nb", "", 2, 0, .None}},
			{`measure "./bench.sh" lower turns 12 make parsing faster`, {"make parsing faster", "./bench.sh", 12, 0, .Lower}},
			{`measure 'wc -l <a' higher more lines`, {"more lines", "wc -l <a", 0, 0, .Higher}},
			{"measure the river", {"measure the river", "", 0, 0, .None}},
		}) {
		got, problem := parse_request(c.text)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, got, c.want)
	}
	for text in ([]string{"turns 0 x", "ways 9 x", `check "just test`, `check "" x`, "--check just test", "turns 2 --k 3 x", `measure "a" x`, `measure "a" lower`, `measure "a" lower turns 51 x`, `ways 2 measure "a" lower x`, `check "a" measure "b" lower x`}) {
		_, problem := parse_request(text)
		testing.expectf(t, problem != "", "%s was taken", text)
	}
}

@(test)
test_only_a_first_line_that_says_met_is_met :: proc(t: ^testing.T) {
	Case :: struct {
		answer: string,
		met:    bool,
		detail: string,
	}
	for c in ([]Case {
			{"MET\nall 9 pass", true, "all 9 pass"},
			{"\n**MET**\n\n- a\n- b\n", true, "- a\n- b"},
			{"met: it runs", true, "it runs"},
			{"MET", true, "no evidence given"},
			{"MET—it runs", true, "—it runs"},
			{"NOT MET\nMET would need more", false, "MET would need more"},
			{"Not met. 2 fail", false, "2 fail"},
			{"METRICS look fine", false, "the judge answered no MET or NOT MET line: METRICS look fine"},
			{"It is\nMET", false, "the judge answered no MET or NOT MET line: It is MET"},
			{"", false, "the judge answered no MET or NOT MET line: nothing"},
		}) {
		met, detail := verdict(c.answer)
		testing.expect_value(t, met, c.met)
		testing.expect_value(t, detail, c.detail)
	}
}

@(test)
test_a_picker_names_one_it_was_shown :: proc(t: ^testing.T) {
	for c in ([][3]string {
			{"PICK B\nsmaller", "CB", "B"},
			{"**Pick attempt c**: tidy", "CB", "C"},
			{"PICK A", "CB", ""},
			{"PICK Best is B", "CB", ""},
			{"B", "CB", ""},
			{"", "CB", ""},
		}) {
		letter, why := picked(c[0], c[1])
		testing.expect_value(t, letter, c[2])
		testing.expect(t, why != "")
	}
}

@(test)
test_the_end_of_a_text_begins_with_a_whole_character :: proc(t: ^testing.T) {
	testing.expect_value(t, tail("aéb", 2), "...b")
	testing.expect_value(t, tail("ab", 2), "ab")
}

@(test)
test_the_last_number_of_a_line_is_read :: proc(t: ^testing.T) {
	Case :: struct {
		line: string,
		want: f64,
	}
	for c in ([]Case {
			{"1.2e3 ms", 1200},
			{"-4", -4},
			{"p99: 12.5ms", 12.5},
			{"12.5 ms at p99", 12.5},
			{"runs 3, mean 0.25s", 0.25},
			{"took 1,204,000 ns", 1204000},
			{"a-7", 7},
			{"x = -.5", -0.5},
			{"+3E-2s", 0.03},
			{"\x1b[32m790\x1b[0m", 790},
			{"5e", 5},
		}) {
		got, found := last_number(c.line)
		testing.expectf(t, found && got == c.want, "%q gave %v", c.line, got)
	}
	for line in ([]string{"", "p99", "no number.", "-", "1e999"}) {
		got, found := last_number(line)
		testing.expectf(t, !found, "%q gave %v", line, got)
	}
	for c in ([]Case{{"1204", 1204}, {"0.3", 0.1 + 0.2}, {"-12.5", -12.5}, {"0", 0}, {"1234567", 1234567}, {"1204.37", 1204.371}, {"2.000e-06", 2e-6}}) {
		testing.expect_value(t, number_text(c.want), c.line)
	}
}

@(test)
test_a_gain_is_more_than_the_noise :: proc(t: ^testing.T) {
	g := Goal{aim = .Lower, started = true, start = 1204, best = 800, noise = 5, turns = 12}
	testing.expect(t, is_better(&g, 794.9) && !is_better(&g, 795) && !is_better(&g, 900))
	g.aim = .Higher
	testing.expect(t, is_better(&g, 806) && !is_better(&g, 805))
	g.tries.allocator = context.temp_allocator
	append(&g.tries, Try{what = "cache the table", from = 1204, to = 800, fate = .Kept})
	for _ in 0 ..< 4 {
		append(&g.tries, Try{what = "unroll", from = 800, to = 803, fate = .Back})
	}
	append(&g.tries, Try{what = "cheat", fate = .Void, why = "the measure itself was changed"})
	testing.expect_value(t, is_over(&g), "")
	append(&g.tries, Try{what = "again", from = 800, to = 800, fate = .Back, left = "a.txt"})
	testing.expect_value(t, is_over(&g), "5 tries in a row gained nothing")
	said := tries_text(&g)
	testing.expect(t, strings.has_prefix(said, "\n#1 · cache the table · 1204 -> 800 · kept\n#2 · unroll · 800 -> 803 · put back\n"), said)
	testing.expect(t, strings.has_suffix(said, "\n#6 · cheat · the measure itself was changed · put back\n#7 · again · 800 -> 800 · put back, but not a.txt, which changed meanwhile"), said)
	testing.expect_value(t, row_text(&g), "goal · 800 from 1204 · try 8 of 12")
	g.stuck = true
	testing.expect_value(t, outcome(&g), "measured 1204 -> 800 (higher is better) in 7 tries; what the last try changed is still in the folder")
}

@(test)
test_what_was_ignored_is_not_the_try_s_to_take_away :: proc(t: ^testing.T) {
	ignored := read_ignored("a/b/\x00a/b/z.o\x00nm/\x00secret\x00")
	testing.expect(t, slice.equal(ignored, []string{"a/b/z.o", "nm/", "secret"}))
	testing.expect(t, was_ignored(ignored, "nm/x/f") && was_ignored(ignored, "secret") && !was_ignored(ignored, "a/b/new") && !was_ignored(ignored, "secrets"))
	made := read_changes(":000000 100644 00 s1 A\x00secret\x00:100644 000000 f1 00 D\x00x\x00:000000 100644 00 n1 A\x00x/in/n\x00")
	script, left := back_script(made, made, ignored, "")
	testing.expect(t, len(left) == 0)
	testing.expect_value(t, script, "bad=0\nrm -f './x/in/n' || bad=1\nrmdir -p './x/in' 2>/dev/null\ngit cat-file --filters --path='x' f1 >'./x' || bad=1\nchmod -x './x' || bad=1\nexit $bad\n")
}

@(test)
test_only_what_the_try_left_is_put_back :: proc(t: ^testing.T) {
	made := read_changes(":100644 100644 a1 a2 M\x00in/a\x00:000000 100644 00 b2 A\x00in/b's\x00:100755 000000 c1 00 D\x00in/c\x00:100644 100644 d1 d2 M\x00in/d\x00:100644 100644 e1 e2 M\x00in/e\x00")
	testing.expect_value(t, len(made), 5)
	// d is somebody else's by now, and e is back.
	since := read_changes(":100644 100644 a1 a2 M\x00in/a\x00:000000 100644 00 b2 A\x00in/b's\x00:100755 000000 c1 00 D\x00in/c\x00:100644 100644 d1 d3 M\x00in/d\x00")
	script, left := back_script(made, since, nil, "in/")
	testing.expect(t, slice.equal(left, []string{"d"}))
	testing.expect_value(t, script, `bad=0
rm -f './in/b'\''s' || bad=1
git cat-file --filters --path='in/a' a1 >'./in/a' || bad=1
mkdir -p './in' || bad=1
git cat-file --filters --path='in/c' c1 >'./in/c' || bad=1
chmod +x './in/c' || bad=1
exit $bad
`)
	testing.expect(t, slice.contains(named_files(`sh ./bench.sh <data/in`, "/top", "part/"), "part/bench.sh"))
	testing.expect(t, slice.contains(named_files(`cd x && "./b.sh"`, "/top", ""), "x/b.sh"))
	testing.expect(t, slice.contains(named_files(`/top/b.sh`, "/top", "part/"), "b.sh"))
}
