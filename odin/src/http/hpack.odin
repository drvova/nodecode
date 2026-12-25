package http

import "core:strings"

// HPACK (RFC 7541), as far as a client needs that tells its peer to keep no table:
// every header is then one of the fixed list or written out.

// The fixed list, which is counted from one.
@(private, rodata)
HPACK_FIXED := [61]Header{
	{":authority", ""},
	{":method", "GET"},
	{":method", "POST"},
	{":path", "/"},
	{":path", "/index.html"},
	{":scheme", "http"},
	{":scheme", "https"},
	{":status", "200"},
	{":status", "204"},
	{":status", "206"},
	{":status", "304"},
	{":status", "400"},
	{":status", "404"},
	{":status", "500"},
	{"accept-charset", ""},
	{"accept-encoding", "gzip, deflate"},
	{"accept-language", ""},
	{"accept-ranges", ""},
	{"accept", ""},
	{"access-control-allow-origin", ""},
	{"age", ""},
	{"allow", ""},
	{"authorization", ""},
	{"cache-control", ""},
	{"content-disposition", ""},
	{"content-encoding", ""},
	{"content-language", ""},
	{"content-length", ""},
	{"content-location", ""},
	{"content-range", ""},
	{"content-type", ""},
	{"cookie", ""},
	{"date", ""},
	{"etag", ""},
	{"expect", ""},
	{"expires", ""},
	{"from", ""},
	{"host", ""},
	{"if-match", ""},
	{"if-modified-since", ""},
	{"if-none-match", ""},
	{"if-range", ""},
	{"if-unmodified-since", ""},
	{"last-modified", ""},
	{"link", ""},
	{"location", ""},
	{"max-forwards", ""},
	{"proxy-authenticate", ""},
	{"proxy-authorization", ""},
	{"range", ""},
	{"referer", ""},
	{"refresh", ""},
	{"retry-after", ""},
	{"server", ""},
	{"set-cookie", ""},
	{"strict-transport-security", ""},
	{"transfer-encoding", ""},
	{"user-agent", ""},
	{"vary", ""},
	{"via", ""},
	{"www-authenticate", ""},
}

// How many bits the code of each byte has, and that of the end. The codes
// themselves follow: of one length they count up, from where the shorter ones end.
@(private, rodata)
HUFFMAN_BITS := [257]u8{
	13, 23, 28, 28, 28, 28, 28, 28, 28, 24, 30, 28, 28, 30, 28, 28,
	28, 28, 28, 28, 28, 28, 30, 28, 28, 28, 28, 28, 28, 28, 28, 28,
	6, 10, 10, 12, 13, 6, 8, 11, 10, 10, 8, 11, 8, 6, 6, 6,
	5, 5, 5, 6, 6, 6, 6, 6, 6, 6, 7, 8, 15, 6, 12, 10,
	13, 6, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7,
	7, 7, 7, 7, 7, 7, 7, 7, 8, 7, 8, 13, 19, 13, 14, 6,
	15, 5, 6, 5, 6, 5, 6, 6, 6, 5, 7, 7, 6, 6, 6, 5,
	6, 7, 6, 5, 5, 6, 7, 7, 7, 7, 7, 15, 11, 14, 13, 28,
	20, 22, 20, 20, 22, 22, 22, 23, 22, 23, 23, 23, 23, 23, 24, 23,
	24, 24, 22, 23, 24, 23, 23, 23, 23, 21, 22, 23, 22, 23, 23, 24,
	22, 21, 20, 22, 22, 23, 23, 21, 23, 22, 22, 24, 21, 22, 23, 23,
	21, 21, 22, 21, 23, 22, 23, 23, 20, 22, 22, 22, 23, 22, 22, 23,
	26, 26, 20, 19, 22, 23, 22, 25, 26, 26, 26, 27, 27, 26, 24, 25,
	19, 21, 26, 27, 27, 26, 27, 24, 21, 21, 26, 26, 28, 27, 27, 27,
	20, 24, 20, 21, 22, 21, 21, 23, 22, 22, 25, 25, 24, 24, 26, 23,
	26, 27, 26, 26, 27, 27, 27, 27, 27, 28, 27, 27, 27, 27, 27, 26,
	30,
}

@(private)
write_count :: proc(b: ^strings.Builder, first: u8, bits: uint, n: int) {
	most := 1 << bits - 1
	if n < most {
		strings.write_byte(b, first | u8(n))
		return
	}
	strings.write_byte(b, first | u8(most))
	rest := n - most
	for rest >= 128 {
		strings.write_byte(b, u8(rest & 127) | 128)
		rest >>= 7
	}
	strings.write_byte(b, u8(rest))
}

// write_field writes a header out, marked as one that nobody on the way may keep:
// a key may be in it.
@(private)
write_field :: proc(b: ^strings.Builder, name, value: string) {
	strings.write_byte(b, 0x10)
	write_count(b, 0, 7, len(name))
	strings.write_string(b, name)
	write_count(b, 0, 7, len(value))
	strings.write_string(b, value)
}

@(private)
read_count :: proc(rest: ^[]byte, bits: uint) -> (n: int, ok: bool) {
	if len(rest) == 0 {
		return
	}
	most := 1 << bits - 1
	n = int(rest[0]) & most
	rest^ = rest[1:]
	if n < most {
		return n, true
	}
	for shift := uint(0); shift <= 21; shift += 7 {
		if len(rest) == 0 {
			return
		}
		c := rest[0]
		rest^ = rest[1:]
		n += int(c & 127) << shift
		if c < 128 {
			return n, true
		}
	}
	return
}

@(private)
read_words :: proc(rest: ^[]byte) -> (text: string, ok: bool) {
	if len(rest) == 0 {
		return
	}
	packed := rest[0] & 128 != 0
	n := read_count(rest, 7) or_return
	if n > len(rest) {
		return
	}
	held := rest[:n]
	rest^ = rest[n:]
	if packed {
		return unpacked(held)
	}
	return strings.clone(string(held)), true
}

// unpacked is a text out of its Huffman codes.
@(private)
unpacked :: proc(held: []byte) -> (text: string, ok: bool) {
	b := strings.builder_make()
	// The code so far, and the first one of its length.
	code, length, first := 0, u8(0), 0
	for c in held {
		for bit := 7; bit >= 0; bit -= 1 {
			code = code << 1 | int(c >> uint(bit)) & 1
			length += 1
			count := 0
			for bits in HUFFMAN_BITS {
				count += int(bits == length)
			}
			first <<= 1
			if code - first < count {
				place := code - first
				for bits, symbol in HUFFMAN_BITS {
					if bits != length {
						continue
					}
					if place == 0 {
						if symbol == 256 {
							strings.builder_destroy(&b)
							return
						}
						strings.write_byte(&b, u8(symbol))
						break
					}
					place -= 1
				}
				code, length, first = 0, 0, 0
				continue
			}
			if length == 30 {
				strings.builder_destroy(&b)
				return
			}
			first += count
		}
	}
	// What is left fills the last byte, with ones alone.
	if length > 7 || code != 1 << length - 1 {
		strings.builder_destroy(&b)
		return
	}
	return strings.to_string(b), true
}

// read_fields reads a block of headers.
@(private)
read_fields :: proc(block: []byte, headers: ^[dynamic]Header) -> bool {
	rest := block
	for len(rest) > 0 {
		c := rest[0]
		field: Header
		ok: bool
		switch {
		case c & 0x80 != 0:
			n := read_count(&rest, 7) or_return
			if n < 1 || n > len(HPACK_FIXED) {
				return false
			}
			field = {strings.clone(HPACK_FIXED[n - 1].name), strings.clone(HPACK_FIXED[n - 1].value)}
		case c & 0xe0 == 0x20:
			// The table's size, which was told to be nothing.
			if n := read_count(&rest, 5) or_return; n != 0 {
				return false
			}
			continue
		case:
			n := read_count(&rest, 6 if c & 0x40 != 0 else 4) or_return
			if n > len(HPACK_FIXED) {
				return false
			}
			if n > 0 {
				field.name = strings.clone(HPACK_FIXED[n - 1].name)
			} else {
				field.name = read_words(&rest) or_return
			}
			field.value, ok = read_words(&rest)
			if !ok {
				return false
			}
		}
		append(headers, field)
	}
	return true
}
