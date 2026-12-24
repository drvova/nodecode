package service

import "core:testing"

@(test)
test_unit_words :: proc(t: ^testing.T) {
	testing.expect_value(t, quoted(`/a b/100%/"x"/$y`, true), `"/a b/100%%/\"x\"/$$y"`)
	testing.expect_value(t, quoted("A=$y"), `"A=$y"`)
}
