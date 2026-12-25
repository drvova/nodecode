package http

import "core:encoding/hex"
import "core:strings"
import "core:testing"

// The examples of RFC 7541, C.3.1 and C.4.1, but for the one field of each that
// needs a table; and a text whose codes are long.
@(test)
headers_are_read_as_the_rfc_has_them :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for block in ([]string{"828684410f7777772e6578616d706c652e636f6d", "828684418cf1e3c2e5f23a6ba0ab90f4ff"}) {
		bytes, _ := hex.decode(transmute([]byte)block)
		headers: [dynamic]Header
		ok := read_fields(bytes, &headers)
		testing.expect(t, ok && len(headers) == 4, block)
		testing.expect(t, headers[0] == {":method", "GET"} && headers[1] == {":scheme", "http"} && headers[2] == {":path", "/"} && headers[3] == {":authority", "www.example.com"}, block)
	}
	for wrong in ([]string{"be", "80", "3fe11f", "418c", "0f", "41817f0a"}) {
		bytes, _ := hex.decode(transmute([]byte)wrong)
		headers: [dynamic]Header
		testing.expect(t, !read_fields(bytes, &headers), wrong)
	}
	b := strings.builder_make()
	long := strings.repeat("a value longer than one byte can count ", 20)
	write_field(&b, "name", long)
	headers: [dynamic]Header
	testing.expect(t, read_fields(b.buf[:], &headers) && headers[0] == {"name", long})
}
