// wire reads and writes the JSON that peers and people produce.
//
// Reading is lenient, as src/lib/json.lisp's is: a field that is absent, null
// or of another type reads as the zero value, never as an error. Writing keeps
// the order it is given, because a provider's prompt cache matches bytes.
package wire

import "core:encoding/json"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:unicode/utf8"

Value :: json.Value

// parse reads JSON, or with comments and trailing commas when `relaxed`.
parse :: proc(text: string, relaxed := false, allocator := context.allocator) -> (value: Value, ok: bool) {
	err: json.Error
	value, err = json.parse_string(text, .JSON5 if relaxed else .JSON, true, allocator)
	return value, err == .None
}

// at walks object members by name. Anything missing on the way is nil.
at :: proc(value: Value, path: ..string) -> Value {
	here := value
	for key in path {
		object, is_object := here.(json.Object)
		if !is_object {
			return nil
		}
		here = object[key] or_else nil
	}
	return here
}

str :: proc(value: Value, path: ..string) -> string {
	return at(value, ..path).(json.String) or_else ""
}

// yes is whether a value is true, and not only there.
yes :: proc(value: Value, path: ..string) -> bool {
	return at(value, ..path).(json.Boolean) or_else false
}

integer :: proc(value: Value, path: ..string) -> (number: int, found: bool) #optional_ok {
	#partial switch v in at(value, ..path) {
	case json.Integer:
		return int(v), true
	case json.Float:
		if v == f64(int(v)) {
			return int(v), true
		}
	}
	return 0, false
}

number :: proc(value: Value, path: ..string) -> f64 {
	#partial switch v in at(value, ..path) {
	case json.Integer:
		return f64(v)
	case json.Float:
		return v
	}
	return 0
}

// given is an object's member, or when it has none, or null, the JSON of usual.
given :: proc(value: Value, key: string, usual := "") -> (member: Value, found: bool) {
	member = at(value, key)
	if _, is_null := member.(json.Null); member == nil || is_null {
		if usual == "" {
			return nil, false
		}
		return parse(usual)
	}
	return member, true
}

array :: proc(value: Value, path: ..string) -> []Value {
	return (at(value, ..path).(json.Array) or_else nil)[:]
}

object :: proc(value: Value, path: ..string) -> json.Object {
	return at(value, ..path).(json.Object) or_else nil
}

// is_object tells {} from what is no object. object reads both as nothing.
is_object :: proc(value: Value, path: ..string) -> (ok: bool) {
	_, ok = at(value, ..path).(json.Object)
	return
}

// quote writes text as a JSON string. A byte that is not UTF-8 becomes U+FFFD:
// tool output is arbitrary bytes, and one bad byte would refuse the request.
quote :: proc(b: ^strings.Builder, text: string) {
	HEX := "0123456789abcdef"
	strings.write_byte(b, '"')
	rest := text
	for len(rest) > 0 {
		c := rest[0]
		if c < utf8.RUNE_SELF {
			switch c {
			case '"', '\\':
				strings.write_byte(b, '\\')
				strings.write_byte(b, c)
			case '\n':
				strings.write_string(b, `\n`)
			case '\t':
				strings.write_string(b, `\t`)
			case '\r':
				strings.write_string(b, `\r`)
			case 0 ..< 0x20, 0x7f:
				strings.write_string(b, `\u00`)
				strings.write_byte(b, HEX[c >> 4])
				strings.write_byte(b, HEX[c & 15])
			case:
				strings.write_byte(b, c)
			}
			rest = rest[1:]
			continue
		}
		r, size := utf8.decode_rune_in_string(rest)
		// An invalid byte decodes as RUNE_ERROR of width 1.
		strings.write_rune(b, r)
		rest = rest[max(size, 1):]
	}
	strings.write_byte(b, '"')
}

// quoted is a text as a JSON string, in temporary memory.
quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	quote(&b, text)
	return strings.to_string(b)
}

// member writes `"key":`, after a comma unless it opens the object.
member :: proc(b: ^strings.Builder, key: string) {
	comma(b)
	quote(b, key)
	strings.write_byte(b, ':')
}

// comma separates an item from the one before it.
comma :: proc(b: ^strings.Builder) {
	text := strings.to_string(b^)
	if len(text) == 0 {
		return
	}
	switch text[len(text) - 1] {
	case '{', '[', ':', ',':
	case:
		strings.write_byte(b, ',')
	}
}

str_member :: proc(b: ^strings.Builder, key, text: string) {
	member(b, key)
	quote(b, text)
}

raw_member :: proc(b: ^strings.Builder, key, encoded: string) {
	member(b, key)
	strings.write_string(b, encoded)
}

// encode writes a parsed value back as JSON, an object's members by name: the
// order a map gives them in is another one every time.
encode :: proc(b: ^strings.Builder, value: Value) {
	switch v in value {
	case json.Null:
		strings.write_string(b, "null")
	case json.Boolean:
		strings.write_string(b, "true" if v else "false")
	case json.Integer:
		fmt.sbprint(b, v)
	case json.Float:
		fmt.sbprintf(b, "%.17g", v)
	case json.String:
		quote(b, v)
	case json.Array:
		strings.write_byte(b, '[')
		for item in v {
			comma(b)
			encode(b, item)
		}
		strings.write_byte(b, ']')
	case json.Object:
		strings.write_byte(b, '{')
		keys := make([dynamic]string, 0, len(v), context.temp_allocator)
		for key in v {
			append(&keys, key)
		}
		slice.sort(keys[:])
		for key in keys {
			member(b, key)
			encode(b, v[key])
		}
		strings.write_byte(b, '}')
	case nil:
		strings.write_string(b, "null")
	}
}
