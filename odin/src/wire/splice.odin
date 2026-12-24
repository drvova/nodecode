package wire

import "core:strings"

// A person's settings are edited in place: everything set and remove do not
// name stays as it was written, comments and spacing included.

@(private)
Member :: struct {
	key:                    string,
	at, value, end:         int,
	// Past its comma, or end when it has none.
	past:                   int,
}

// set gives the member at `path` a value, encoded as JSON, making the objects
// on the way. It fails when something on the way is there and is no object.
set :: proc(text: string, value: string, path: ..string, allocator := context.allocator) -> (edited: string, ok: bool) {
	open := blank(text, 0)
	if open == len(text) {
		return strings.concatenate({text, "{", nested(value, path), "}\n"}, allocator), true
	}
	for key, depth in path {
		members := members_of(text, open) or_return
		found, is_there := last_named(members, key)
		if !is_there {
			member := nested(value, path[depth:])
			if len(members) == 0 {
				return strings.concatenate({text[:open + 1], member, text[open + 1:]}, allocator), true
			}
			last := members[len(members) - 1]
			between := lead(text, last.at)
			if last.past > last.end {
				return strings.concatenate({text[:last.past], between, member, text[last.past:]}, allocator), true
			}
			return strings.concatenate({text[:last.end], ",", between, member, text[last.end:]}, allocator), true
		}
		if depth == len(path) - 1 {
			return strings.concatenate({text[:found.value], value, text[found.end:]}, allocator), true
		}
		open = found.value
	}
	return "", false
}

// remove takes the member at `path` out. Nothing there is no failure.
remove :: proc(text: string, path: ..string, allocator := context.allocator) -> (edited: string, ok: bool) {
	open := blank(text, 0)
	if open == len(text) {
		return strings.clone(text, allocator), true
	}
	for key, depth in path {
		members := members_of(text, open) or_return
		found, is_there := last_named(members, key)
		if !is_there {
			return strings.clone(text, allocator), true
		}
		if depth < len(path) - 1 {
			open = found.value
			continue
		}
		from, to := found.at, found.past
		if members[len(members) - 1].at == found.at && len(members) > 1 {
			// The comma that leads to the last member goes with it.
			from = members[len(members) - 2].end
			if found.past > found.end {
				from = members[len(members) - 2].past
			}
		} else {
			to += len(text[to:]) - len(strings.trim_left_space(text[to:]))
		}
		return strings.concatenate({text[:from], text[to:]}, allocator), true
	}
	return "", false
}

@(private)
last_named :: proc(members: []Member, key: string) -> (found: Member, ok: bool) {
	for m in members {
		if m.key == key {
			found, ok = m, true
		}
	}
	return
}

@(private)
nested :: proc(value: string, path: []string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for key, i in path {
		if i > 0 {
			strings.write_byte(&b, '{')
		}
		quote(&b, key)
		strings.write_string(&b, ": ")
	}
	strings.write_string(&b, value)
	for _ in 1 ..< len(path) {
		strings.write_byte(&b, '}')
	}
	return strings.to_string(b)
}

// lead is what puts a new member the way the one at `at` is: on a line of its
// own with the same indent, or behind it on its line.
@(private)
lead :: proc(text: string, at: int) -> string {
	line := strings.last_index_byte(text[:at], '\n')
	if line < 0 || strings.trim_space(text[line:at]) != "" {
		return " "
	}
	return text[line:at]
}

@(private)
members_of :: proc(text: string, open: int) -> (members: []Member, ok: bool) {
	if open >= len(text) || text[open] != '{' {
		return
	}
	found := make([dynamic]Member, context.temp_allocator)
	i := open + 1
	for {
		i = blank(text, i)
		if i >= len(text) {
			return
		}
		if text[i] == '}' {
			return found[:], true
		}
		m := Member{at = i}
		i = past_value(text, i) or_return
		m.key = strings.trim(text[m.at:i], `"'`)
		i = blank(text, i)
		if i >= len(text) || text[i] != ':' {
			return
		}
		m.value = blank(text, i + 1)
		m.end = past_value(text, m.value) or_return
		m.past = m.end
		i = blank(text, m.end)
		if i < len(text) && text[i] == ',' {
			i += 1
			m.past = i
		}
		append(&found, m)
	}
}

// blank is the first index from i on that is neither space nor comment.
@(private)
blank :: proc(text: string, i: int) -> int {
	i := i
	for i < len(text) {
		switch {
		case strings.has_prefix(text[i:], "//"):
			line := strings.index_byte(text[i:], '\n')
			i = len(text) if line < 0 else i + line
		case strings.has_prefix(text[i:], "/*"):
			end := strings.index(text[i:], "*/")
			i = len(text) if end < 0 else i + end + 2
		case text[i] == ' ', text[i] == '\t', text[i] == '\r', text[i] == '\n':
			i += 1
		case:
			return i
		}
	}
	return i
}

// past_value is where the value, or key, that begins at i ends.
@(private)
past_value :: proc(text: string, i: int) -> (end: int, ok: bool) {
	i := i
	depth := 0
	for i < len(text) {
		switch text[i] {
		case '"', '\'':
			mark := text[i]
			for i += 1; i < len(text) && text[i] != mark; i += 1 {
				if text[i] == '\\' {
					i += 1
				}
			}
			i += 1
		case '{', '[':
			depth += 1
			i += 1
		case '}', ']':
			depth -= 1
			i += 1
		case:
			if depth > 0 {
				next := blank(text, i)
				i = max(next, i + 1)
				continue
			}
			from := i
			for i < len(text) && !strings.contains_rune(" \t\r\n,:}]/", rune(text[i])) {
				i += 1
			}
			return i, i > from
		}
		if depth <= 0 {
			return i, depth == 0 && i <= len(text)
		}
	}
	return
}
