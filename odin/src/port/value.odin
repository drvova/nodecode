package port

import "../wire"
import "core:fmt"
import "core:strconv"
import "core:strings"

// Value is what a form that only builds data comes to.
Value :: union {
	Nil,
	bool,
	i64,
	f64,
	string,
	Keyword,
	[]Value,
	Object,
}

// The empty list, and false.
Nil :: struct {}
Keyword :: struct {
	name: string,
}

Member :: struct {
	key:   string,
	value: Value,
}

// In the order its author wrote it: that is how a model reads a tool's.
Object :: distinct [dynamic]Member

put :: proc(o: ^Object, key: string, value: Value) {
	append((^[dynamic]Member)(o), Member{key, value})
}

at :: proc(o: Object, key: string) -> (value: Value, found: bool) {
	for m in o {
		if m.key == key {
			return m.value, true
		}
	}
	return
}

// Names is the forms the cell's variables were given.
Names :: map[string]Form

@(private)
MAX_DEPTH :: 24

// valued works out a form that is data, or builds some with the few functions
// cells build it with. ok is false for any other.
valued :: proc(names: Names, form: Form, depth := 0) -> (value: Value, ok: bool) {
	if depth > MAX_DEPTH {
		return
	}
	switch form.kind {
	case .Text:
		return form.text, true
	case .Number:
		if n, is_whole := strconv.parse_i64(form.text, 10); is_whole {
			return n, true
		}
		return strconv.parse_f64(form.text)
	case .Character:
		return
	case .Symbol:
		switch form.text {
		case "nil":
			return Nil{}, true
		case "t":
			return true, true
		}
		if form.text[0] == ':' {
			return Keyword{form.text[1:]}, true
		}
		given := names[bare(form.text)] or_return
		return valued(names, given, depth + 1)
	case .Marked:
		switch form.text {
		case "'", "#(":
			return quoted(form.items[0])
		}
		return
	case .List:
	}
	name := bare(head(form))
	arguments := form.items[1:] if len(form.items) > 0 else nil
	switch name {
	case "json-object", "make-json-object":
		object: Object
		for i := 0; i + 1 < len(arguments); {
			member := valued(names, arguments[i], depth + 1) or_return
			present := true
			if word, is_word := member.(Keyword); is_word {
				if word.name == "when" {
					// :when TEST KEY VALUE
					if i + 3 >= len(arguments) {
						return
					}
					test := valued(names, arguments[i + 1], depth + 1) or_return
					_, absent := test.(Nil)
					present = !absent
					i += 2
				} else if word.name == "opt" {
					i += 1
				} else {
					return
				}
				member = valued(names, arguments[i], depth + 1) or_return
			}
			text := member.(string) or_return
			said := valued(names, arguments[i + 1], depth + 1) or_return
			if present {
				put(&object, text, said)
			}
			i += 2
		}
		return object, true
	case "list", "vector":
		items := make([]Value, len(arguments))
		for argument, i in arguments {
			items[i] = valued(names, argument, depth + 1) or_return
		}
		return items, true
	case "coerce", "copy-list", "copy-seq":
		if len(arguments) > 0 {
			return valued(names, arguments[0], depth + 1)
		}
	case "concatenate", "strcat", "str":
		b := strings.builder_make()
		for argument, i in arguments {
			if name == "concatenate" && i == 0 {
				continue
			}
			piece := valued(names, argument, depth + 1) or_return
			strings.write_string(&b, piece.(string) or_return)
		}
		return strings.to_string(b), true
	case "format":
		if len(arguments) < 2 || arguments[0].text != "nil" {
			return
		}
		control := valued(names, arguments[1], depth + 1) or_return
		return formatted(names, control.(string) or_return, arguments[2:], depth)
	}
	return
}

@(private)
quoted :: proc(form: Form) -> (value: Value, ok: bool) {
	switch form.kind {
	case .Symbol:
		if form.text == "nil" || form.text[0] == ':' || form.text == "t" {
			return valued(nil, form)
		}
		return
	case .Text, .Number:
		return valued(nil, form)
	case .Character, .Marked:
		return
	case .List:
	}
	if len(form.items) == 0 {
		return Nil{}, true
	}
	items := make([]Value, len(form.items))
	for item, i in form.items {
		items[i] = quoted(item) or_return
	}
	return items, true
}

// formatted does the directives that only put text in its place.
@(private)
formatted :: proc(names: Names, control: string, arguments: []Form, depth: int) -> (value: Value, ok: bool) {
	b := strings.builder_make()
	next := 0
	for i := 0; i < len(control); i += 1 {
		if control[i] != '~' {
			strings.write_byte(&b, control[i])
			continue
		}
		i += 1
		if i >= len(control) {
			return
		}
		switch control[i] {
		case '%':
			strings.write_byte(&b, '\n')
		case '~':
			strings.write_byte(&b, '~')
		case '\n':
			for i + 1 < len(control) && strings.is_ascii_space(rune(control[i + 1])) {
				i += 1
			}
		case 'a', 'A', 'd', 'D':
			if next >= len(arguments) {
				return
			}
			#partial switch v in valued(names, arguments[next], depth + 1) or_return {
			case string:
				strings.write_string(&b, v)
			case i64:
				fmt.sbprint(&b, v)
			case:
				return
			}
			next += 1
		case:
			return
		}
	}
	return strings.to_string(b), true
}

// write_json writes a value over lines, but for what fits on one.
write_json :: proc(b: ^strings.Builder, value: Value, indent := 0) {
	LINE :: 110
	one := strings.builder_make(context.temp_allocator)
	write_line(&one, value)
	if strings.builder_len(one) + 2 * indent <= LINE {
		strings.write_string(b, strings.to_string(one))
		return
	}
	step :: proc(b: ^strings.Builder, indent: int) {
		strings.write_byte(b, '\n')
		for _ in 0 ..< indent {
			strings.write_string(b, "  ")
		}
	}
	#partial switch v in value {
	case Object:
		strings.write_byte(b, '{')
		for m, i in v {
			strings.write_string(b, "," if i > 0 else "")
			step(b, indent + 1)
			wire.quote(b, m.key)
			strings.write_string(b, ": ")
			write_json(b, m.value, indent + 1)
		}
		step(b, indent)
		strings.write_byte(b, '}')
	case []Value:
		strings.write_byte(b, '[')
		for item, i in v {
			strings.write_string(b, "," if i > 0 else "")
			step(b, indent + 1)
			write_json(b, item, indent + 1)
		}
		step(b, indent)
		strings.write_byte(b, ']')
	case:
		strings.write_string(b, strings.to_string(one))
	}
}

@(private)
write_line :: proc(b: ^strings.Builder, value: Value) {
	switch v in value {
	case Nil:
		// Where a list is meant, the caller says so.
		strings.write_string(b, "false")
	case bool:
		strings.write_string(b, "true" if v else "false")
	case i64:
		fmt.sbprint(b, v)
	case f64:
		fmt.sbprintf(b, "%.17g", v)
	case string:
		wire.quote(b, v)
	case Keyword:
		wire.quote(b, v.name)
	case []Value:
		strings.write_byte(b, '[')
		for item, i in v {
			strings.write_string(b, ", " if i > 0 else "")
			write_line(b, item)
		}
		strings.write_byte(b, ']')
	case Object:
		strings.write_byte(b, '{')
		for m, i in v {
			strings.write_string(b, ", " if i > 0 else "")
			wire.quote(b, m.key)
			strings.write_string(b, ": ")
			write_line(b, m.value)
		}
		strings.write_byte(b, '}')
	}
}
