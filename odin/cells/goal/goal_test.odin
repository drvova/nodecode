package goal

import "core:testing"

@(test)
test_options_stand_ahead_of_the_words :: proc(t: ^testing.T) {
	Case :: struct {
		text: string,
		want: Request,
	}
	for c in ([]Case {
			{"make the tests pass", {"make the tests pass", "", 0, 0}},
			{`check "just test" make them pass`, {"make them pass", "just test", 0, 0}},
			{`check "just test"`, {"", "just test", 0, 0}},
			{`turns 3  ways 2 check 'grep "a b" x' it holds`, {"it holds", `grep "a b" x`, 3, 2}},
			{`check "grep \"a\\.b\" x" y`, {"y", `grep "a\\.b" x`, 0, 0}},
			{"check the docs", {"check the docs", "", 0, 0}},
			{"turns are taken in order", {"turns are taken in order", "", 0, 0}},
			{"stop the leak within turns 3", {"stop the leak within turns 3", "", 0, 0}},
			{"turns 2 a\nb", {"a\nb", "", 2, 0}},
		}) {
		got, problem := parse_request(c.text)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, got, c.want)
	}
	for text in ([]string{"turns 0 x", "ways 9 x", `check "just test`, `check "" x`, "--check just test", "turns 2 --k 3 x"}) {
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
test_cuts_fall_between_characters :: proc(t: ^testing.T) {
	testing.expect_value(t, clipped("aéb", 2), "a...")
	testing.expect_value(t, tail("aéb", 2), "...b")
	testing.expect_value(t, tail("ab", 2), "ab")
	testing.expect_value(t, quoted("it's"), `'it'\''s'`)
}
