package context_rule

import "core:strings"
import "core:testing"

@(test)
test_the_rule_stands_once_behind_the_prompt :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	once := with_the_rule("You are.")
	testing.expect(t, strings.has_prefix(once, "You are.\n\n"))
	testing.expect_value(t, strings.count(once, RULE), 1)
	testing.expect_value(t, with_the_rule(once), once)
}

@(test)
test_the_rule_is_small_and_names_this_ports_calls :: proc(t: ^testing.T) {
	testing.expect(t, len(RULE) <= 1000)
	for call in ([]string{"nc.window()", "nc.window_drop(", "keep = {", "note = ", "nc.recall_entry("}) {
		testing.expectf(t, strings.contains(RULE, call), "%s is not in it", call)
	}
	// An edit pays only over the rounds that follow it.
	testing.expect(t, strings.contains(RULE, "while substantial work remains") && strings.contains(RULE, "not as the turn ends"))
}
