// protobuf writes and reads messages of Protocol Buffers field by field. There is no
// schema at run time: who calls it knows the numbers from the .proto file.
package protobuf

import "core:encoding/endian"
import "core:strings"

Kind :: enum u8 {
	Varint  = 0,
	Fixed64 = 1,
	// A text, bytes, a message, or numbers in a row.
	Bytes   = 2,
	Fixed32 = 5,
}

put_varint :: proc(b: ^strings.Builder, value: u64) {
	rest := value
	for rest >= 128 {
		strings.write_byte(b, u8(rest) | 128)
		rest >>= 7
	}
	strings.write_byte(b, u8(rest))
}

@(private)
put_tag :: proc(b: ^strings.Builder, number: int, kind: Kind) {
	put_varint(b, u64(number) << 3 | u64(kind))
}

// put_number is for an integer, a truth and an enum.
put_number :: proc(b: ^strings.Builder, number: int, value: u64) {
	put_tag(b, number, .Varint)
	put_varint(b, value)
}

// put_text is for a text, bytes, and a message that was written before.
put_text :: proc(b: ^strings.Builder, number: int, text: string) {
	put_tag(b, number, .Bytes)
	put_varint(b, u64(len(text)))
	strings.write_string(b, text)
}

Field :: struct {
	number: int,
	kind:   Kind,
	value:  u64,
	// Of Bytes; it lies in the message.
	bytes:  string,
}

// next reads the message's next field. ok is false at its end, and where it is no
// message: rest is then not empty.
next :: proc(rest: ^string) -> (f: Field, ok: bool) {
	left := rest^
	tag := read_varint(&left) or_return
	f.number, f.kind = int(tag >> 3), Kind(tag & 7)
	if f.number == 0 {
		return
	}
	switch f.kind {
	case .Varint:
		f.value = read_varint(&left) or_return
	case .Fixed64, .Fixed32:
		size := 8 if f.kind == .Fixed64 else 4
		if len(left) < size {
			return
		}
		held := transmute([]byte)left
		f.value = endian.unchecked_get_u64le(held) if size == 8 else u64(endian.unchecked_get_u32le(held))
		left = left[size:]
	case .Bytes:
		size := read_varint(&left) or_return
		if size > u64(len(left)) {
			return
		}
		f.bytes, left = left[:size], left[size:]
	case:
		return
	}
	rest^ = left
	return f, true
}

@(private)
read_varint :: proc(rest: ^string) -> (value: u64, ok: bool) {
	for i in 0 ..< min(len(rest), 10) {
		value |= u64(rest[i] & 127) << uint(7 * i)
		if rest[i] < 128 {
			rest^ = rest[i + 1:]
			return value, true
		}
	}
	return
}
