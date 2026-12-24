package service

import "core:strings"
import "core:testing"

@(test)
test_unit_words :: proc(t: ^testing.T) {
	testing.expect_value(t, quoted(`/a b/100%/"x"/$y`, true), `"/a b/100%%/\"x\"/$$y"`)
	testing.expect_value(t, quoted("A=$y"), `"A=$y"`)
}

@(test)
test_other_home_has_its_own_unit :: proc(t: ^testing.T) {
	one := strings.clone(name_for("/srv/one"), context.temp_allocator)
	testing.expect(t, strings.has_prefix(one, "nodecode-odin-gateway-") && len(one) == len("nodecode-odin-gateway-") + 8)
	testing.expect(t, one != name_for("/srv/two"))
	testing.expect(t, strings.contains(unit_text("/srv/one", "/bin/x"), `Environment="NODECODE_HOME=/srv/one"`))
}
