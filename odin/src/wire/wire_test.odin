package wire

import "core:strings"
import "core:testing"

@(test)
a_wrong_type_reads_as_nothing :: proc(t: ^testing.T) {
	v, ok := parse(`{"a": {"b": "x", "n": 3, "z": null, "f": 2.5}, "l": [1, 2]}`, false, context.temp_allocator)
	testing.expect(t, ok)
	testing.expect_value(t, str(v, "a", "b"), "x")
	testing.expect_value(t, str(v, "a", "n"), "")
	testing.expect_value(t, str(v, "a", "z"), "")
	testing.expect_value(t, str(v, "l", "b"), "")
	testing.expect_value(t, len(array(v, "l")), 2)
	testing.expect_value(t, len(array(v, "a")), 0)
	n, found := integer(v, "a", "n")
	testing.expect(t, found && n == 3)
	_, found = integer(v, "a", "f")
	testing.expect(t, !found)
}

@(test)
comments_are_read_only_when_relaxed :: proc(t: ^testing.T) {
	text := "{\n  // the key\n  \"a\": \"http://x\", /* two */\n}"
	v, ok := parse(text, true, context.temp_allocator)
	testing.expect(t, ok)
	testing.expect_value(t, str(v, "a"), "http://x")
	_, ok = parse(text, false, context.temp_allocator)
	testing.expect(t, !ok)
}

@(test)
any_bytes_come_back_as_they_went_out :: proc(t: ^testing.T) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	str_member(&b, "k", "q\" \\ \n\t\r\x01\x7f é 😀")
	str_member(&b, "bad", "a\xffb")
	strings.write_byte(&b, '}')
	v, ok := parse(strings.to_string(b), false, context.temp_allocator)
	testing.expect(t, ok, strings.to_string(b))
	testing.expect_value(t, str(v, "k"), "q\" \\ \n\t\r\x01\x7f é 😀")
	testing.expect_value(t, str(v, "bad"), "a\ufffdb")
}
