#+build linux
package websearch

import "core:os"
import "core:testing"

@(test)
test_no_converter_is_told_apart :: proc(t: ^testing.T) {
	state, _, _, err := os.process_exec({command = {"/bin/sh", "-c", PDF_TO_TEXT}, env = {"PATH=/nowhere"}}, context.temp_allocator)
	testing.expect(t, err == nil)
	testing.expect_value(t, state.exit_code, NO_CONVERTER)
}
