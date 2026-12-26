package commands

import "core:strings"
import "core:testing"

@(test)
each_name_is_said_what_it_does :: proc(t: ^testing.T) {
	for c, name in COMMANDS {
		if first, is_other := c.of.?; is_other {
			testing.expectf(t, COMMANDS[first].of == nil && COMMANDS[first].about != "", "%v", name)
		} else {
			testing.expectf(t, c.about != "" || c.word.about != "", "%v says nothing", name)
		}
		testing.expectf(t, c.about != "" || c.offers.from == .Unknown, "%v offers words of no slash command", name)
		testing.expectf(t, c.word.least <= c.word.most && !(c.word.own && c.word.most > 0), "%v", name)
		again, known := named(name_of(name))
		testing.expect(t, known && again == name && !strings.contains(name_of(name), "_"))
	}
	_, known := slash_named("/serve")
	testing.expect(t, !known)
	name, _ := slash_named("/context")
	testing.expect_value(t, name, Name.context_)
}

@(test)
a_flag_is_read_and_told_where_it_goes :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	given: Given
	i := 0
	problem, known := flag_at(&given, {"-m", "a/b"}, &i)
	testing.expect(t, known && problem == "" && i == 1 && given.value[.model] == "a/b" && given.flags == {.model})
	i = 0
	_, known = flag_at(&given, {"-x"}, &i)
	testing.expect(t, !known && i == 0)
	i = 0
	problem, _ = flag_at(&given, {"--cursor"}, &i)
	testing.expect_value(t, problem, "--cursor needs a value")
	i = 0
	problem, _ = flag_at(&given, {"-p", "one", "-p", "two"}, &i)
	i = 2
	problem, _ = flag_at(&given, {"-p", "one", "-p", "two"}, &i)
	testing.expect_value(t, problem, "-p names a second profile, two; a launch runs one")

	testing.expect_value(t, misplaced(.add, {.yes, .profile}), "")
	testing.expect_value(t, misplaced(.web, {.yes}), "--yes goes with add or import")
	testing.expect_value(t, misplaced(nil, {.print}), "--print goes with web")
	testing.expect_value(t, misplaced(.layer, {.ephemeral}), "--ephemeral goes with the shell, run or rpc")
	testing.expect_value(t, misplaced(.sessions, {.line}), "--line goes with the shell or resume")
}
