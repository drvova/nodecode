package client

import "core:testing"

@(test)
an_answer_begun_again_is_sent_once :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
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

@(test)
a_prompt_is_lost_only_with_the_gateway_it_went_to :: proc(t: ^testing.T) {
	link := Link{connection = 1, lost = true}
	defer delete(link.sent)
	link.sent["before"], link.sent["after"], link.sent["refused"] = 1, 2, 0
	ready := Event{kind = .Ready, again = true, connection = 2}
	testing.expect(t, untaken(&link, ready, "before") && untaken(&link, ready, "refused"))
	testing.expect(t, !untaken(&link, ready, "after") && !untaken(&link, ready, "not sent yet"))
	testing.expect(t, !untaken(&link, {kind = .Busy, again = true, connection = 2}, "before"))
}
