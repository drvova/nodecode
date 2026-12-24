package telegram

import "core:testing"

@(test)
test_a_mention_is_the_whole_name :: proc(t: ^testing.T) {
	Case :: struct {
		text, rest: string,
		mentioned:  bool,
	}
	for c in ([]Case {
			{"@Nc_bot hello", "hello", true},
			{"hello @nc_bot", "hello @nc_bot", true},
			{"/new@nc_bot", "/new", true},
			{"/new@nc_bot now", "/new now", true},
			{"see /new@nc_bot", "see /new@nc_bot", true},
			{"@nc_bot2 hello", "@nc_bot2 hello", false},
			{"é@nc_bot, hello", "é@nc_bot, hello", true},
			{"hello", "hello", false},
		}) {
		rest, mentioned := without_mention(c.text, "nc_bot")
		testing.expect_value(t, rest, c.rest)
		testing.expect_value(t, mentioned, c.mentioned)
	}
}

@(test)
test_as_rich :: proc(t: ^testing.T) {
	for pair in ([][2]string {
			{"# Title\nfix #12 for $5", "# Title\nfix \\#12 for \\$5"},
			{"a <tg-button> b", "a &lt;tg-button> b"},
			{"![x](https://evil/?q=1)", "\\![x](https://evil/?q=1)"},
			{"`$HOME <b>` and $HOME", "`$HOME <b>` and \\$HOME"},
			{"```sh\necho $HOME # <b>\n```\n$", "```sh\necho $HOME # <b>\n```\n\\$"},
			{"\\$5 `open é", "\\$5 `open é"},
			{"#tag", "\\#tag"},
		}) {
		testing.expect_value(t, as_rich(pair[0]), pair[1])
	}
}
