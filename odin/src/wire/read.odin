package wire

import "base:intrinsics"
import "base:runtime"
import "core:encoding/json"
import "core:mem"
import "core:reflect"
import "core:strconv"
import "core:strings"
import "core:time"

// read is a JSON value as a type of Odin's: a struct by the names of its fields,
// an enum by its name in small letters, a time.Duration as "30s", a Maybe that is
// nil when there is nothing. What is missing, null or of another type is what the
// tag default:"" of its field says, and else the empty value. The tag json:"" is
// for a key that cannot name a field.
read :: proc($T: typeid, value: Value, allocator := context.allocator) -> (it: T) {
	context.allocator = allocator
	fill({&it, typeid_of(T)}, value)
	return
}

// enum_word is how a value of an enum is written in JSON and in a command: in small
// letters, but as it is where the name begins with one, as pageMap, or is all capitals, as P0.
enum_word :: proc(name: string, allocator := context.temp_allocator) -> string {
	is_small :: proc(c: rune) -> bool { return c >= 'a' && c <= 'z' }
	if name == "" || is_small(rune(name[0])) || strings.index_proc(name, is_small) < 0 {
		return strings.clone(name, allocator)
	}
	return strings.to_lower(name, allocator)
}

// word_of is the word of a value of an enum.
word_of :: proc(value: $E, allocator := context.temp_allocator) -> string where intrinsics.type_is_enum(E) {
	return enum_word(reflect.enum_string(value), allocator)
}

// TIME_WORD is what a time.Duration is to look like, as a pattern.
TIME_WORD :: "^([0-9]+(ms|s|m|h|d))+$"

// duration reads 500ms, 30s, 5m, 1h30m or 2d.
duration :: proc(text: string) -> (length: time.Duration, ok: bool) {
	rest := text
	for rest != "" {
		digits, letters := 0, 0
		for digits < len(rest) && rest[digits] >= '0' && rest[digits] <= '9' {
			digits += 1
		}
		for digits + letters < len(rest) && rest[digits + letters] >= 'a' {
			letters += 1
		}
		number := strconv.parse_i64_of_base(rest[:digits], 10) or_return
		unit: time.Duration
		switch rest[digits:][:letters] {
		case "ms":
			unit = time.Millisecond
		case "s":
			unit = time.Second
		case "m":
			unit = time.Minute
		case "h":
			unit = time.Hour
		case "d":
			unit = 24 * time.Hour
		case:
			return 0, false
		}
		if digits > 18 || number > i64(max(time.Duration) - length) / i64(unit) {
			return 0, false
		}
		length += unit * time.Duration(number)
		rest = rest[digits + letters:]
	}
	return length, text != ""
}

@(private)
fill :: proc(to: any, value: Value) {
	info := runtime.type_info_base(type_info_of(to.id))
	if _, is_null := value.(json.Null); value == nil || is_null {
		// One without a member still has their defaults.
		if _, is_struct := info.variant.(^runtime.Type_Info_Struct); !is_struct {
			return
		}
	}
	switch to.id {
	case Value:
		(^Value)(to.data)^ = value
		return
	case json.Object:
		(^json.Object)(to.data)^ = value.(json.Object) or_else nil
		return
	case json.Array:
		(^json.Array)(to.data)^ = value.(json.Array) or_else nil
		return
	case time.Duration:
		(^time.Duration)(to.data)^, _ = duration(value.(string) or_else "")
		return
	}
	#partial switch v in info.variant {
	case ^runtime.Type_Info_String:
		(^string)(to.data)^ = value.(string) or_else ""
	case ^runtime.Type_Info_Boolean:
		(^bool)(to.data)^ = value.(bool) or_else false
	case ^runtime.Type_Info_Integer:
		put_integer(to, i64(integer(value)))
	case ^runtime.Type_Info_Float:
		n := number(value)
		if info.size == size_of(f64) {
			(^f64)(to.data)^ = n
		} else {
			(^f32)(to.data)^ = f32(n)
		}
	case ^runtime.Type_Info_Enum:
		said := value.(string) or_else ""
		for name, i in v.names {
			if strings.equal_fold(name, said) {
				put_integer({to.data, v.base.id}, i64(v.values[i]))
			}
		}
	case ^runtime.Type_Info_Union:
		// A Maybe: its one variant.
		if len(v.variants) == 1 {
			fill({to.data, v.variants[0].id}, value)
			reflect.set_union_variant_raw_tag(to, 1)
		}
	case ^runtime.Type_Info_Slice:
		items := array(value)
		if len(items) == 0 {
			return
		}
		data, err := mem.alloc(len(items) * v.elem_size, v.elem.align)
		if err != nil {
			return
		}
		for item, i in items {
			fill({rawptr(uintptr(data) + uintptr(i * v.elem_size)), v.elem.id}, item)
		}
		(^runtime.Raw_Slice)(to.data)^ = {data, len(items)}
	case ^runtime.Type_Info_Struct:
		for i in 0 ..< v.field_count {
			tag := reflect.Struct_Tag(v.tags[i])
			key := reflect.struct_tag_get(tag, "json")
			field := any{rawptr(uintptr(to.data) + v.offsets[i]), v.types[i].id}
			member, found := given(value, key if key != "" else v.names[i])
			if !found {
				usual, has_usual := reflect.struct_tag_lookup(tag, "default")
				if !has_usual {
					continue
				}
				member = usual_value(usual, is_text(v.types[i]))
			}
			fill(field, member)
		}
	}
}

// usual_value is what a default:"" tag says: of a text the text, else JSON, in
// which a text may stand in single quotes.
usual_value :: proc(tag: string, text: bool, allocator := context.allocator) -> Value {
	said, _, err := strconv.unquote_string(strings.concatenate({`"`, tag, `"`}, allocator), allocator)
	if err != nil {
		said = tag
	}
	if text {
		return said
	}
	value, _ := parse(said, true, allocator)
	return value
}

@(private)
is_text :: proc(info: ^runtime.Type_Info) -> bool {
	if info.id == time.Duration {
		return true
	}
	#partial switch v in runtime.type_info_base(info).variant {
	case ^runtime.Type_Info_String, ^runtime.Type_Info_Enum:
		return true
	case ^runtime.Type_Info_Union:
		return len(v.variants) == 1 && is_text(v.variants[0])
	}
	return false
}

@(private)
put_integer :: proc(to: any, n: i64) {
	switch type_info_of(to.id).size {
	case 1:
		(^i8)(to.data)^ = i8(n)
	case 2:
		(^i16)(to.data)^ = i16(n)
	case 4:
		(^i32)(to.data)^ = i32(n)
	case 8:
		(^i64)(to.data)^ = n
	}
}
