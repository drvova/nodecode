package service

import "core:strings"
import "core:testing"

@(test)
test_other_home_has_its_own_unit :: proc(t: ^testing.T) {
	one := strings.clone(name_for("/srv/one"), context.temp_allocator)
	testing.expect(t, strings.has_prefix(one, "nodecode-odin-gateway-") && len(one) == len("nodecode-odin-gateway-") + 8)
	testing.expect(t, one != name_for("/srv/two"))
	text := unit_text("/srv/one", "/bin/x")
	testing.expect(t, strings.contains(text, "NODECODE_HOME") && strings.contains(text, "/srv/one"))
}
