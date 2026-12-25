#+build windows
package programs

import "core:testing"

@(test)
the_system_is_asked_to_stay_awake_and_let_go :: proc(t: ^testing.T) {
	ask_awake(true)
	testing.expect(t, .System_Required in ask_awake(false))
	testing.expect(t, .System_Required not_in ask_awake(false))
}
