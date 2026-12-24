package adopt

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:strconv"
import "core:strings"

// The block style of YAML that settings files are written in, and the flow
// forms a hand edit adds, as the tree JSON would give. Anchors, tags, aliases
// and directives are refused rather than guessed at.

@(private = "file")
Line :: struct {
	indent, number: int,
	// What follows the indent, without a comment.
	text:           string,
}

@(private = "file")
Reader :: struct {
	lines:      [dynamic]Line,
	raw:        []string,
	at:         int,
	problem:    string,
	// What is wrong is wrong with the whole document.
	unreadable: bool,
	refused:    [dynamic]string,
}

@(private = "file")
MAX_FLOW :: 32

// read_yaml reads a document. A section at its top that does not read costs
// itself alone, and is named in refused. What is refused is never quoted: it may
// be a key.
@(private)
read_yaml :: proc(text: string) -> (value: wire.Value, refused: []string, problem: string) {
	r := Reader {
		raw = strings.split_lines(text),
	}
	for line, i in r.raw {
		content := strings.trim_right(without_comment(line), " \t")
		trimmed := strings.trim_left(content, " ")
		if trimmed == "" || trimmed == "---" || trimmed == "..." {
			continue
		}
		if trimmed[0] == '%' {
			return nil, nil, fmt.aprintf("line %d: directives are not read", i + 1)
		}
		append(&r.lines, Line{len(content) - len(trimmed), i + 1, trimmed})
	}
	if len(r.lines) == 0 {
		return json.Object{}, nil, ""
	}
	if is_item(r.lines[0].text) {
		value = read_items(&r, r.lines[0].indent)
		if r.problem == "" && r.at < len(r.lines) {
			fail(&r, r.lines[r.at].number, "it does not belong where it is indented to")
		}
	} else {
		value = read_members(&r, r.lines[0].indent, true)
	}
	return value, r.refused[:], r.problem
}

@(private = "file")
fail :: proc(r: ^Reader, line: int, format: string, args: ..any) {
	if r.problem == "" {
		r.problem = fmt.aprintf("line %d: %s", line, fmt.tprintf(format, ..args))
	}
}

// past_quoted is where a quoted piece at the start of text ends, or its length
// when nothing closes it.
@(private = "file")
past_quoted :: proc(text: string) -> (end: int, closed: bool) {
	quote := text[0]
	for i := 1; i < len(text); i += 1 {
		switch {
		case quote == '"' && text[i] == '\\':
			i += 1
		case text[i] == quote && quote == '\'' && i + 1 < len(text) && text[i + 1] == quote:
			i += 1
		case text[i] == quote:
			return i + 1, true
		}
	}
	return len(text), false
}

@(private = "file")
is_quoted :: proc(text: string) -> bool {
	return text != "" && (text[0] == '"' || text[0] == '\'')
}

@(private = "file")
is_flow :: proc(text: string) -> bool {
	return text != "" && (text[0] == '[' || text[0] == '{')
}

@(private = "file")
is_item :: proc(text: string) -> bool {
	return text == "-" || strings.has_prefix(text, "- ")
}

@(private = "file")
without_comment :: proc(line: string) -> string {
	for i := 0; i < len(line); i += 1 {
		starts := i == 0 || strings.index_byte(" \t[{,", line[i - 1]) >= 0
		switch line[i] {
		case '#':
			if i == 0 || line[i - 1] == ' ' || line[i - 1] == '\t' {
				return line[:i]
			}
		case '"', '\'':
			if starts {
				length, _ := past_quoted(line[i:])
				i += length - 1
			}
		}
	}
	return line
}

// key_of splits a `key: rest` line. The colon is the first with a blank or
// nothing after it, so an address never splits.
@(private = "file")
key_of :: proc(text: string) -> (key, rest: string, ok: bool) {
	from := 0
	if is_quoted(text) {
		from, _ = past_quoted(text)
	}
	for i in from ..< len(text) {
		if text[i] == ':' && (i + 1 == len(text) || text[i + 1] == ' ' || text[i + 1] == '\t') {
			key = strings.trim_space(text[:i])
			if is_quoted(key) {
				key = unquoted(key)
			}
			return key, strings.trim_space(text[i + 1:]), true
		}
	}
	return
}

@(private = "file")
read_node :: proc(r: ^Reader, indent: int) -> wire.Value {
	if is_item(r.lines[r.at].text) {
		return read_items(r, indent)
	}
	return read_members(r, indent, false)
}

@(private = "file")
read_members :: proc(r: ^Reader, indent: int, whole: bool) -> wire.Value {
	object := make(json.Object)
	for r.at < len(r.lines) {
		line := r.lines[r.at]
		if line.indent != indent || is_item(line.text) {
			if !whole {
				break
			}
			fail(r, line.number, "it does not belong where it is indented to")
		}
		start := r.at
		key, rest, ok := key_of(line.text)
		switch {
		case r.problem != "":
		case !ok:
			fail(r, line.number, "not a `key: value` line")
		case key != "" && strings.index_byte("&*!", key[0]) >= 0:
			fail(r, line.number, "anchors and tags are not read")
			r.unreadable = true
		case:
			r.at += 1
			if value := read_value(r, line, indent, rest); r.problem == "" {
				object[key] = value
			}
		}
		if r.problem == "" {
			continue
		}
		if r.unreadable || !whole {
			return nil
		}
		append(&r.refused, fmt.aprintf("%s was left out: %s", key if ok && !is_key_shaped(key) else "a line", r.problem))
		r.problem = ""
		r.at = start + 1
		for r.at < len(r.lines) && r.lines[r.at].indent > indent {
			r.at += 1
		}
	}
	return object
}

@(private = "file")
read_items :: proc(r: ^Reader, indent: int) -> wire.Value {
	items := make(json.Array)
	for r.at < len(r.lines) && r.problem == "" {
		line := r.lines[r.at]
		if line.indent != indent || !is_item(line.text) {
			break
		}
		rest := strings.trim_space(line.text[1:])
		_, _, pair := key_of(rest)
		if pair && !is_flow(rest) {
			// A mapping whose first line is the item's own.
			deeper := indent + len(line.text) - len(rest)
			r.lines[r.at] = {deeper, line.number, rest}
			append(&items, read_members(r, deeper, false))
			continue
		}
		r.at += 1
		append(&items, read_value(r, line, indent, rest, true))
	}
	return items
}

// read_value is what follows a `key:` or a `-`: on the line, or in the block
// below it. A list may stand at its key's own column.
@(private = "file")
read_value :: proc(r: ^Reader, line: Line, indent: int, rest: string, item := false) -> wire.Value {
	if rest == "" {
		if r.at < len(r.lines) {
			next := r.lines[r.at]
			if next.indent > indent || (!item && next.indent == indent && is_item(next.text)) {
				return read_node(r, next.indent)
			}
		}
		return nil
	}
	if (rest[0] == '|' || rest[0] == '>') && strings.trim_left(rest[1:], "+-0123456789") == "" {
		return read_block(r, line, indent, rest)
	}
	if strings.index_byte("&*!", rest[0]) >= 0 {
		fail(r, line.number, "anchors and tags are not read")
		r.unreadable = true
		return nil
	}
	return scalar(r, line.number, folded(r, indent, rest), 0)
}

// folded is a value with the lines it runs on over. A quoted one ends at its
// quote and any other at the first line that is no deeper.
@(private = "file")
folded :: proc(r: ^Reader, indent: int, text: string) -> string {
	open := false
	if is_quoted(text) {
		_, closed := past_quoted(text)
		if closed {
			return text
		}
		open = true
	} else if is_flow(text) && balanced(text) {
		return text
	}
	flow := is_flow(text)
	b := strings.builder_make()
	strings.write_string(&b, text)
	for r.at < len(r.lines) {
		next := r.lines[r.at]
		if !open && !flow && next.indent <= indent {
			break
		}
		strings.write_byte(&b, ' ')
		strings.write_string(&b, next.text)
		r.at += 1
		if open {
			if _, closed := past_quoted(strings.to_string(b)); closed {
				break
			}
		} else if flow && balanced(strings.to_string(b)) {
			break
		}
	}
	return strings.to_string(b)
}

@(private = "file")
balanced :: proc(text: string) -> bool {
	depth := 0
	for i := 0; i < len(text); i += 1 {
		switch text[i] {
		case '"', '\'':
			length, _ := past_quoted(text[i:])
			i += length - 1
		case '[', '{':
			depth += 1
		case ']', '}':
			depth -= 1
		}
	}
	return depth <= 0
}

@(private = "file")
read_block :: proc(r: ^Reader, line: Line, indent: int, header: string) -> wire.Value {
	lines := make([dynamic]string, context.temp_allocator)
	column := -1
	last := line.number
	for text, i in r.raw[line.number:] {
		bare := strings.trim_left(text, " ")
		if strings.trim_space(text) == "" {
			append(&lines, "")
			continue
		}
		if len(text) - len(bare) <= indent {
			break
		}
		if column < 0 {
			column = len(text) - len(bare)
		}
		append(&lines, text[min(column, len(text) - len(bare)):])
		last = line.number + i + 1
	}
	for r.at < len(r.lines) && r.lines[r.at].number <= last {
		r.at += 1
	}
	for len(lines) > 0 && lines[len(lines) - 1] == "" {
		pop(&lines)
	}
	text: string
	if header[0] == '|' {
		text = strings.join(lines[:], "\n")
	} else {
		b := strings.builder_make()
		for piece, i in lines {
			if piece == "" {
				strings.write_byte(&b, '\n')
			} else {
				if i > 0 && lines[i - 1] != "" {
					strings.write_byte(&b, ' ')
				}
				strings.write_string(&b, piece)
			}
		}
		text = strings.to_string(b)
	}
	if strings.index_byte(header, '-') < 0 {
		text = strings.concatenate({text, "\n"})
	}
	return json.String(text)
}

@(private = "file")
unquoted :: proc(text: string) -> string {
	end, closed := past_quoted(text)
	inner := text[1:end - 1 if closed else end]
	if text[0] == '\'' {
		single, _ := strings.replace_all(inner, "''", "'")
		return single
	}
	return unescaped(inner)
}

// unescaped reads the escapes YAML and TOML share with JSON.
@(private)
unescaped :: proc(text: string) -> string {
	if strings.index_byte(text, '\\') < 0 {
		return strings.clone(text)
	}
	b := strings.builder_make()
	for i := 0; i < len(text); i += 1 {
		if text[i] != '\\' || i + 1 == len(text) {
			strings.write_byte(&b, text[i])
			continue
		}
		i += 1
		digits := 0
		switch text[i] {
		case 'n':
			strings.write_byte(&b, '\n')
		case 't':
			strings.write_byte(&b, '\t')
		case 'r':
			strings.write_byte(&b, '\r')
		case 'b':
			strings.write_byte(&b, '\b')
		case 'f':
			strings.write_byte(&b, '\f')
		case 'x':
			digits = 2
		case 'u':
			digits = 4
		case 'U':
			digits = 8
		case:
			strings.write_byte(&b, text[i])
		}
		if digits > 0 && i + digits < len(text) {
			code, _ := strconv.parse_int(text[i + 1:i + 1 + digits], 16)
			strings.write_rune(&b, rune(code))
			i += digits
		}
	}
	return strings.to_string(b)
}

@(private = "file")
scalar :: proc(r: ^Reader, line: int, said: string, depth: int) -> wire.Value {
	text := strings.trim_space(said)
	switch text {
	case "", "~", "null", "Null", "NULL":
		return nil
	case "true", "True", "TRUE":
		return json.Boolean(true)
	case "false", "False", "FALSE":
		return json.Boolean(false)
	}
	if is_quoted(text) {
		return json.String(unquoted(text))
	}
	if !is_flow(text) {
		return number_or_text(text)
	}
	if depth == MAX_FLOW {
		fail(r, line, "nested too deep")
		return nil
	}
	pieces := flow_pieces(text)
	if text[0] == '[' {
		items := make(json.Array)
		for piece in pieces {
			append(&items, scalar(r, line, piece, depth + 1))
		}
		return items
	}
	object := make(json.Object)
	for piece in pieces {
		key, rest, ok := key_of(piece)
		if !ok {
			fail(r, line, "not a `key: value` pair")
			return nil
		}
		object[key] = scalar(r, line, rest, depth + 1)
	}
	return object
}

@(private = "file")
flow_pieces :: proc(text: string) -> []string {
	pieces := make([dynamic]string, context.temp_allocator)
	add :: proc(pieces: ^[dynamic]string, piece: string) {
		if trimmed := strings.trim_space(piece); trimmed != "" {
			append(pieces, trimmed)
		}
	}
	depth, start := 0, 1
	for i := 0; i < len(text); i += 1 {
		switch text[i] {
		case '"', '\'':
			length, _ := past_quoted(text[i:])
			i += length - 1
		case '[', '{':
			depth += 1
		case ']', '}':
			depth -= 1
			if depth == 0 {
				add(&pieces, text[start:i])
				return pieces[:]
			}
		case ',':
			if depth == 1 {
				add(&pieces, text[start:i])
				start = i + 1
			}
		}
	}
	add(&pieces, text[start:])
	return pieces[:]
}

@(private)
number_or_text :: proc(text: string) -> wire.Value {
	first := strings.trim_left(text, "+-")
	if first != "" && (first[0] == '.' || (first[0] >= '0' && first[0] <= '9')) {
		if whole, ok := strconv.parse_i64(text); ok {
			return json.Integer(whole)
		}
		if real, ok := strconv.parse_f64(text); ok {
			return json.Float(real)
		}
	}
	return json.String(strings.clone(text))
}
