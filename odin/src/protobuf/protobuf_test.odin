package protobuf

import "core:strings"
import "core:testing"

@(test)
a_message_is_written_and_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	// The encoding guide's examples: 150 in field 1, and "testing" in field 2.
	b := strings.builder_make()
	put_number(&b, 1, 150)
	put_text(&b, 2, "testing")
	testing.expect_value(t, strings.to_string(b), "\x08\x96\x01\x12\x07testing")

	rest := strings.concatenate({strings.to_string(b), "\x1d\x01\x00\x00\x00"})
	f, ok := next(&rest)
	testing.expect(t, ok && f.number == 1 && f.value == 150)
	f, ok = next(&rest)
	testing.expect(t, ok && f.number == 2 && f.bytes == "testing")
	f, ok = next(&rest)
	testing.expect(t, ok && f.number == 3 && f.kind == .Fixed32 && f.value == 1 && rest == "")
	for wrong in ([]string{"\x12\x07test", "\x08", "\x00\x01", "\x0b", "\x08\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01"}) {
		rest = wrong
		_, ok = next(&rest)
		testing.expect(t, !ok && rest == wrong, wrong)
	}
}
