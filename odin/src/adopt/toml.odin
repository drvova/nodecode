package adopt

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:strings"

// TOML as the tree JSON would give. A time is the text it is written as. There
// is no reading on past a mistake: TOML gives a reader no place to begin again.

@(private = "file")
Reader :: struct {
	text:    string,
	at:      int,
	problem: string,
}

@(private = "file")
MAX_NESTED :: 32

@(private)
read_toml :: proc(text: string) -> (value: wire.Value, problem: string) {
	r := Reader {
		text = text,
	}
	root := make(json.Object)
	table := &root
	for r.problem == "" {
		skip(&r, " \t\r\n")
		if r.at == len(r.text) {
			return root, ""
		}
		if r.text[r.at] != '[' {
			read_pair(&r, table, 0)
			end_line(&r)
			continue
		}
		listed := strings.has_prefix(r.text[r.at:], "[[")
		r.at += 2 if listed else 1
		keys := read_keys(&r)
		if !strings.has_prefix(r.text[r.at:], "]]" if listed else "]") {
			fail(&r, "a table's name is not closed")
			break
		}
		r.at += 2 if listed else 1
		table = &root
		for key, i in keys {
			if listed && i == len(keys) - 1 {
				if key not_in table {
					table[key] = make(json.Array)
				}
				if rows, ok := &(&table[key]).(json.Array); ok {
					append(rows, make(json.Object))
				}
			}
			if table = within(&r, table, key); table == nil {
				break
			}
		}
		end_line(&r)
	}
	return nil, r.problem
}

@(private = "file")
fail :: proc(r: ^Reader, format: string, args: ..any) {
	if r.problem == "" {
		line := strings.count(r.text[:min(r.at, len(r.text))], "\n") + 1
		r.problem = fmt.aprintf("line %d: %s", line, fmt.tprintf(format, ..args))
	}
}

// skip passes over blanks and, where a line may end, comments.
@(private = "file")
skip :: proc(r: ^Reader, blanks: string) {
	for r.at < len(r.text) {
		if r.text[r.at] == '#' {
			for r.at < len(r.text) && r.text[r.at] != '\n' {
				r.at += 1
			}
		} else if strings.index_byte(blanks, r.text[r.at]) < 0 {
			return
		} else {
			r.at += 1
		}
	}
}

@(private = "file")
end_line :: proc(r: ^Reader) {
	skip(r, " \t\r")
	if r.at < len(r.text) && r.text[r.at] != '\n' {
		fail(r, "unexpected %q", r.text[r.at:r.at + 1])
	}
}

// within is the table a key leads to: the last of a list of them, or a new one.
@(private = "file")
within :: proc(r: ^Reader, table: ^json.Object, key: string) -> ^json.Object {
	if key not_in table {
		table[key] = make(json.Object)
	}
	#partial switch &value in &table[key] {
	case json.Object:
		return &value
	case json.Array:
		if len(value) > 0 {
			if last, ok := &value[len(value) - 1].(json.Object); ok {
				return last
			}
		}
	}
	fail(r, "%s is no table", key)
	return nil
}

@(private = "file")
read_keys :: proc(r: ^Reader) -> []string {
	keys := make([dynamic]string, context.temp_allocator)
	for r.problem == "" {
		for r.at < len(r.text) && (r.text[r.at] == ' ' || r.text[r.at] == '\t') {
			r.at += 1
		}
		start := r.at
		if r.at < len(r.text) && (r.text[r.at] == '"' || r.text[r.at] == '\'') {
			append(&keys, read_text(r))
		} else {
			for r.at < len(r.text) {
				switch r.text[r.at] {
				case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '-', '_':
					r.at += 1
					continue
				}
				break
			}
			if r.at == start {
				fail(r, "a key is expected")
				break
			}
			append(&keys, strings.clone(r.text[start:r.at]))
		}
		for r.at < len(r.text) && (r.text[r.at] == ' ' || r.text[r.at] == '\t') {
			r.at += 1
		}
		if r.at == len(r.text) || r.text[r.at] != '.' {
			break
		}
		r.at += 1
	}
	return keys[:]
}

@(private = "file")
read_pair :: proc(r: ^Reader, table: ^json.Object, depth: int) {
	keys := read_keys(r)
	if r.problem == "" && (r.at == len(r.text) || r.text[r.at] != '=') {
		fail(r, "not a `key = value` line")
	}
	if r.problem != "" {
		return
	}
	r.at += 1
	table := table
	for key in keys[:len(keys) - 1] {
		if table = within(r, table, key); table == nil {
			return
		}
	}
	last := keys[len(keys) - 1]
	if last in table {
		fail(r, "%s is set twice", last)
		return
	}
	table[last] = read_value(r, depth)
}

@(private = "file")
read_value :: proc(r: ^Reader, depth: int) -> wire.Value {
	for r.at < len(r.text) && (r.text[r.at] == ' ' || r.text[r.at] == '\t') {
		r.at += 1
	}
	if r.at == len(r.text) {
		fail(r, "a value is expected")
		return nil
	}
	if depth == MAX_NESTED {
		fail(r, "nested too deep")
		return nil
	}
	switch r.text[r.at] {
	case '"', '\'':
		return json.String(read_text(r))
	case '[':
		r.at += 1
		items := make(json.Array)
		for r.problem == "" {
			skip(r, " \t\r\n")
			if take(r, ']') {
				return items
			}
			append(&items, read_value(r, depth + 1))
			skip(r, " \t\r\n")
			if !take(r, ',') && !(r.at < len(r.text) && r.text[r.at] == ']') {
				fail(r, "a list is not closed")
			}
		}
		return nil
	case '{':
		r.at += 1
		object := make(json.Object)
		for r.problem == "" {
			skip(r, " \t\r\n")
			if take(r, '}') {
				return object
			}
			read_pair(r, &object, depth + 1)
			skip(r, " \t\r\n")
			if !take(r, ',') && !(r.at < len(r.text) && r.text[r.at] == '}') {
				fail(r, "a table is not closed")
			}
		}
		return nil
	}
	start := r.at
	for r.at < len(r.text) && strings.index_byte(",]}#\r\n", r.text[r.at]) < 0 {
		r.at += 1
	}
	text := strings.trim_space(r.text[start:r.at])
	switch text {
	case "":
		fail(r, "a value is expected")
		return nil
	case "true":
		return json.Boolean(true)
	case "false":
		return json.Boolean(false)
	}
	return number_or_text(text)
}

@(private = "file")
take :: proc(r: ^Reader, c: byte) -> bool {
	if r.at < len(r.text) && r.text[r.at] == c {
		r.at += 1
		return true
	}
	return false
}

@(private = "file")
read_text :: proc(r: ^Reader) -> string {
	quote := r.text[r.at]
	three := `"""` if quote == '"' else "'''"
	long := strings.has_prefix(r.text[r.at:], three)
	r.at += 3 if long else 1
	if long && strings.has_prefix(r.text[r.at:], "\r\n") {
		r.at += 2
	} else if long && strings.has_prefix(r.text[r.at:], "\n") {
		r.at += 1
	}
	start := r.at
	for r.at < len(r.text) {
		c := r.text[r.at]
		switch {
		case c == '\\' && quote == '"':
			r.at += 1
		case c == '\n' && !long:
			fail(r, "a text is not closed")
			return ""
		case c == quote && (!long || strings.has_prefix(r.text[r.at:], three)):
			text := r.text[start:r.at]
			r.at += 3 if long else 1
			if quote == '\'' {
				return strings.clone(text)
			}
			return unescaped(joined(text) if long else text)
		}
		r.at += 1
	}
	fail(r, "a text is not closed")
	return ""
}

// joined drops each line end that a backslash hides, and the blanks after it.
@(private = "file")
joined :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	rest := text
	for {
		at := strings.index(rest, "\\\n")
		if at < 0 {
			break
		}
		strings.write_string(&b, rest[:at])
		rest = strings.trim_left(rest[at + 2:], " \t\r\n")
	}
	strings.write_string(&b, rest)
	return strings.to_string(b)
}
