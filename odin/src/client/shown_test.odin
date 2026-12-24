package client

import "core:testing"

@(test)
an_answer_begun_again_is_sent_once :: proc(t: ^testing.T) {
	s: Shown
	testing.expect_value(t, unsent(&s, "one "), "one ")
	testing.expect_value(t, unsent(&s, "two"), "two")
	// The stream broke, and the answer starts over: the same words, then others.
	voided(&s)
	testing.expect_value(t, unsent(&s, "one "), "")
	testing.expect_value(t, unsent(&s, "two three"), " three")
	testing.expect_value(t, unsent_of(&s, "one two three."), ".")
	// The next answer owes nothing to the last.
	testing.expect_value(t, unsent_of(&s, "one"), "one")
}
