package gateway

import "../commands"
import "core:testing"

@(test)
each_command_is_carried_out :: proc(t: ^testing.T) {
	for how, ask in OBEYS {
		testing.expectf(t, (how.run != nil) == (ask != .set_session_subscriptions), "%v", ask)
	}
	for how, name in SLASHES {
		testing.expectf(t, how.run == nil || how.keeps == nil, "%v is done in two ways", name)
		testing.expectf(t, !takes(name) || commands.slash_about(name) != "", "%v is no slash command", name)
	}
}
