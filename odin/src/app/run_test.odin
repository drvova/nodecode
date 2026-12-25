package main

import "../gateway"
import "core:strings"
import "core:testing"

@(test)
the_words_behind_run_are_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	defer free_all(context.temp_allocator)
	f, problem := run_flags({"fix", "-m", "a/b/c", "it", "--effort", "low", "--seconds", "9", "--json", "--", "-m", "--json"})
	testing.expect(t, problem == "" && f.provider == "a" && f.model == "b/c" && f.effort == "low" && f.seconds == 9 && f.json)
	testing.expect_value(t, strings.join(f.words, " "), "fix it -m --json")
	f, problem = run_flags({"what", "is", "-"})
	testing.expect(t, problem == "" && len(f.words) == 3)
	for wrong in ([][]string{{"-m"}, {"-m", "nameless"}, {"-m", "/x"}, {"--seconds", "0"}, {"--seconds", "soon"}, {"--color"}, {"--session", "s-a", "--ephemeral"}, {"-e", ""}}) {
		_, problem = run_flags(wrong)
		testing.expectf(t, problem != "", "%v is taken", wrong)
	}
}

@(test)
what_was_used_up_is_told_from_a_failure :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	testing.expect(t, gateway.is_limit("this session has spent $1 of the $1 allowed; raise it with /settings limits, then /retry"))
	testing.expect(t, gateway.is_limit("a/b refused: slow down; limit reached until 14:20"))
	testing.expect(t, gateway.is_limit("a/b refused: You exceeded your current quota"))
	testing.expect(t, gateway.is_limit("Usage limit reached for 5 hour"))
	testing.expect(t, !gateway.is_limit("a/b: too many requests, limit your speed"))
}
