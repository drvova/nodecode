package nc

import "core:strings"
import "core:testing"

@(test)
test_pieces :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Case :: struct {
		text:   string,
		limit:  int,
		pieces: []string,
	}
	for c in ([]Case {
			{"short", 10, {"short"}},
			{" \n", 10, {}},
			{"one two three four", 14, {"one two ", "three four"}},
			{"first line\n\nsecond line", 20, {"first line", "second line"}},
			// A character beyond the basic plane counts as two.
			{"\U0001F600\U0001F600\U0001F600", 5, {"\U0001F600", "\U0001F600\U0001F600"}},
			{"```sh\necho 1\necho 2\necho 3\n```\nend", 20, {"```sh\necho 1\n```", "```sh\necho 2\n```", "```sh\necho 3\n```\nend"}},
		}) {
		testing.expect_value(t, strings.join(pieces(c.text, c.limit), "|"), strings.join(c.pieces, "|"))
	}
}
