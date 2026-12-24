// port reads a cell of the Lisp build and writes what can be written of its Odin
// one: what it declares, its constants, and the procedures nodecode calls. It
// translates no function: those it lists, with their source, for whoever does.
package port

import "core:strconv"
import "core:strings"

Kind :: enum {
	List,
	Text,
	Symbol,
	Number,
	// 'x, #'x, `x and ,x: items holds x, and text the mark.
	Marked,
	Character,
}

// Form is a piece of source as the Lisp reader would see it. Symbols are in small
// letters, and text is as it reads, with its escapes undone.
Form :: struct {
	kind:       Kind,
	text:       string,
	items:      []Form,
	start, end: int,
}

@(private)
Reader :: struct {
	text: string,
	at:   int,
}

// read is every form of a file, or where it stops making sense.
read :: proc(text: string) -> (forms: []Form, problem_at: int, ok: bool) {
	r := Reader{text = text}
	found := make([dynamic]Form)
	for skip(&r) {
		form, whole := read_form(&r)
		if !whole {
			return nil, r.at, false
		}
		append(&found, form)
	}
	return found[:], 0, true
}

// skip passes blanks and comments. false is the end.
@(private)
skip :: proc(r: ^Reader) -> bool {
	for r.at < len(r.text) {
		switch {
		case strings.is_ascii_space(rune(r.text[r.at])):
			r.at += 1
		case r.text[r.at] == ';':
			for r.at < len(r.text) && r.text[r.at] != '\n' {
				r.at += 1
			}
		case strings.has_prefix(r.text[r.at:], "#|"):
			depth := 0
			for r.at < len(r.text) {
				if strings.has_prefix(r.text[r.at:], "#|") {
					depth += 1
					r.at += 2
				} else if strings.has_prefix(r.text[r.at:], "|#") {
					depth -= 1
					r.at += 2
					if depth == 0 {
						break
					}
				} else {
					r.at += 1
				}
			}
		case:
			return true
		}
	}
	return false
}

@(private)
read_form :: proc(r: ^Reader) -> (form: Form, ok: bool) {
	if !skip(r) {
		return {}, false
	}
	start := r.at
	form = read_rest(r) or_return
	form.start, form.end = start, r.at
	return form, true
}

@(private)
read_rest :: proc(r: ^Reader) -> (form: Form, ok: bool) {
	start := r.at
	rest := r.text[r.at:]
	for mark in ([]string{"#'", "#.", "#+", "#-", "#(", "'", "`", ",@", ","}) {
		if !strings.has_prefix(rest, mark) {
			continue
		}
		form.kind, form.text = .Marked, mark
		// A vector's parenthesis is its list's.
		r.at += len(mark) if mark != "#(" else 1
		items := make([]Form, 2 if mark == "#+" || mark == "#-" else 1)
		for &item in items {
			item = read_form(r) or_return
		}
		form.items = items
		return form, true
	}
	switch {
	case rest[0] == '(':
		r.at += 1
		items := make([dynamic]Form)
		for {
			if !skip(r) {
				return {}, false
			}
			if r.text[r.at] == ')' {
				r.at += 1
				break
			}
			append(&items, read_form(r) or_return)
		}
		form.items = items[:]
	case rest[0] == ')':
		return {}, false
	case rest[0] == '"':
		b := strings.builder_make()
		r.at += 1
		for {
			if r.at >= len(r.text) {
				return {}, false
			}
			c := r.text[r.at]
			r.at += 1
			if c == '"' {
				break
			}
			if c == '\\' && r.at < len(r.text) {
				c = r.text[r.at]
				r.at += 1
			}
			strings.write_byte(&b, c)
		}
		form.kind, form.text = .Text, strings.to_string(b)
	case strings.has_prefix(rest, `#\`):
		r.at += min(3, len(rest))
		for r.at < len(r.text) && !ends_symbol(r.text[r.at]) {
			r.at += 1
		}
		form.kind, form.text = .Character, r.text[start + 2:r.at]
	case:
		for r.at < len(r.text) {
			if r.text[r.at] == '|' {
				close := strings.index_byte(r.text[r.at + 1:], '|')
				if close < 0 {
					return {}, false
				}
				r.at += close + 2
				continue
			}
			if ends_symbol(r.text[r.at]) {
				break
			}
			r.at += 2 if r.text[r.at] == '\\' && r.at + 1 < len(r.text) else 1
		}
		if r.at == start {
			return {}, false
		}
		form.kind, form.text = .Symbol, strings.to_lower(r.text[start:r.at])
		if _, is_number := strconv.parse_f64(form.text); is_number && form.text[0] != 'n' && form.text[0] != 'i' && form.text[len(form.text) - 1] != '.' {
			form.kind = .Number
		}
	}
	return form, true
}

@(private)
ends_symbol :: proc(c: byte) -> bool {
	switch c {
	case ' ', '\t', '\n', '\r', '\f', '(', ')', '"', ';', '\'', '`', ',':
		return true
	}
	return false
}

// bare is a symbol without its package.
bare :: proc(symbol: string) -> string {
	return symbol[strings.last_index_byte(symbol, ':') + 1:]
}

// head is the symbol a list begins with.
head :: proc(form: Form) -> string {
	if form.kind == .List && len(form.items) > 0 && form.items[0].kind == .Symbol {
		return form.items[0].text
	}
	return ""
}

// key is what follows a keyword in a list, from an item on.
key :: proc(form: Form, name: string, from: int) -> (value: Form, found: bool) {
	for i := from; i + 1 < len(form.items); i += 1 {
		if form.items[i].kind == .Symbol && form.items[i].text == name {
			return form.items[i + 1], true
		}
	}
	return
}
