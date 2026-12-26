package main

import "../commands"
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

@(test)
the_command_line_is_read_and_refused :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	defer free_all(context.temp_allocator)
	l, problem := launch_of({"-p", "work", "rpc", "s-1", "--cursor", "7"})
	testing.expect(t, problem == "" && l.command == .rpc && l.given.value[.profile] == "work" && l.given.value[.cursor] == "7" && len(l.rest) == 1)
	// What reads its words itself gets them all, a profile of the same name as a command too.
	l, problem = launch_of({"-p", "run", "import", "--yes", "-p"})
	testing.expect(t, problem == "" && l.command == .import_ && l.given.value[.profile] == "run" && len(l.rest) == 2)
	l, problem = launch_of({"-c", "--line"})
	testing.expect(t, problem == "" && l.command == nil && l.given.flags == {.last, .line})
	for wrong in ([][]string {
		{"undo"}, {"nothing"}, {"-x"}, {"--cursor"}, {"rpc", "--cursor", "1"}, {"forget"}, {"add", "a", "b"}, {"rollback"},
		{"cells", "a", "on", "x"}, {"layer", "--yes"}, {"web", "--line"}, {"-c", "sessions"}, {"-c", "--ephemeral"},
		{"rpc", "s-1", "--ephemeral"}, {"serve", "--ephemeral"}, {"resume", "--ephemeral"}, {"--yes", "import"}, {"--line", "run", "x"},
		{"-p", "a", "-p", "b"},
	}) {
		_, problem = launch_of(wrong)
		testing.expectf(t, problem != "", "%v is taken", wrong)
	}
	for right in ([][]string{{"cells", "port", "a", "b"}, {"serve", "--while-used", "--ephemeral"}, {"--ephemeral", "run", "x"}, {"resume", "s-1", "--line"}, {"--version"}, {"add", "nc://x", "--yes"}, {"help", "run"}, {"help", "x", "y"}}) {
		_, problem = launch_of(right)
		testing.expectf(t, problem == "", "%v: %s", right, problem)
	}
}

// What a list tells of can be done, and what can be done is told of.
@(test)
each_command_has_who_does_it :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	for c, name in commands.COMMANDS {
		testing.expectf(t, (WORDS[name] != nil) == (c.word.about != "" || c.word.own), "%v as a word", name)
	}
	said := usage()
	for piece in ([]string{"  resume [ID]     go on", "-m, --model PROVIDER/MODEL", "/clear (also /new)", "/resume ID", "/settings", "--continue"}) {
		testing.expectf(t, strings.contains(said, piece), "%q is not in the usage", piece)
	}
	for piece in ([]string{"while-used", "  /profiles", "/quit "}) {
		testing.expectf(t, !strings.contains(said, piece), "%q is in the usage", piece)
	}
}
