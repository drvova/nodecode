package discord

import "core:testing"

@(test)
test_moment :: proc(t: ^testing.T) {
	// The example of Discord's own reference.
	testing.expect_value(t, moment("175928847299117063"), 1462015105)
	testing.expect_value(t, moment("none"), 0)
}
