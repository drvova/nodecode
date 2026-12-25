package organism

import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:unicode/utf8"

// How an edit finds its old text in a file, and what it says when it cannot.

// The nearest place is looked for in no longer file, and for no longer old text.
@(private = "file")
SEARCHED_BYTES :: 1_000_000
@(private = "file")
SEARCHED_LINES :: 400
@(private = "file")
SHOWN_LINES :: 12
// Of several places that fit, those that are named.
@(private = "file")
PLACES_NAMED :: 5

// replaced is a text with the one occurrence of old exchanged for new. Where old
// is there but for its line endings, or for its indentation and what blanks its
// lines end in, `but_for` names that, and the new text is made to fit likewise.
// Never does it take another word, sign or inner blank for the same.
@(private)
replaced :: proc(text, old, new: string) -> (edited: string, line: int, but_for: string, problem: string) {
	runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD()
	missing :: "the old text is not in the file"
	if old == "" {
		return "", 0, "", strings.clone("the old text occurs 0 times, not once")
	}
	if at := places(text, old); len(at) == 1 {
		return spliced(text, at[0], at[0] + len(old), new), line_at(text, at[0]), "", ""
	} else if len(at) > 1 {
		return "", 0, "", several("", text, at)
	}
	breaks, returns := strings.count(text, "\n"), strings.count(text, "\r\n")
	if !utf8.valid_string(text) || returns > 0 && returns < breaks {
		return "", 0, "", strings.clone(missing)
	}
	crlf := returns > 0
	ended :: proc(text: string, crlf: bool) -> string {
		plain, _ := strings.replace_all(text, "\r\n", "\n", context.temp_allocator)
		if crlf {
			plain, _ = strings.replace_all(plain, "\n", "\r\n", context.temp_allocator)
		}
		return plain
	}
	old_here, new_here := ended(old, crlf), ended(new, crlf)
	if old_here != old {
		if at := places(text, old_here); len(at) == 1 {
			return spliced(text, at[0], at[0] + len(old_here), new_here), line_at(text, at[0]), "its line endings", ""
		} else if len(at) > 1 {
			return "", 0, "", several("but for its line endings, ", text, at)
		}
	}

	lines, wanted := strings.split(text, "\n", context.temp_allocator), strings.split(old_here, "\n", context.temp_allocator)
	whole := wanted[len(wanted) - 1] == ""
	if whole {
		wanted = wanted[:len(wanted) - 1]
	}
	if lines[len(lines) - 1] == "" {
		lines = lines[:len(lines) - 1]
	}
	fits := make([dynamic]int, context.temp_allocator)
	starts := make([dynamic]int, context.temp_allocator)
	fit: Shift
	at := 0
	for i in 0 ..= len(lines) - len(wanted) {
		if shift, same := shifted(lines[i:][:len(wanted)], wanted); same {
			append(&fits, i)
			append(&starts, at)
			fit = shift
		}
		if i < len(lines) {
			at += len(lines[i]) + 1
		}
	}
	if len(fits) > 1 {
		return "", 0, "", several("but for blanks, ", text, starts[:])
	}
	if len(fits) == 1 {
		first := fits[0]
		end := starts[0] + len(wanted) - 1
		for l in lines[first:][:len(wanted)] {
			end += len(l)
		}
		// A last line without an end stays without one, and one whose end the old
		// text left out keeps it.
		if whole && end < len(text) {
			end += 1
		} else if whole {
			new_here = strings.trim_suffix(strings.trim_suffix(new_here, "\n"), "\r")
		} else if crlf && end < len(text) {
			end -= 1
		}
		moved, can := move(new_here, fit)
		if !can {
			return "", 0, "", fmt.aprintf("the old text stands at line %d with less indentation, and a line of the new text has not that much to take away; read the file again", first + 1)
		}
		return spliced(text, starts[0], end, moved), first + 1, "its indentation" if fit.by != "" else "blanks at line ends", ""
	}

	if len(text) > SEARCHED_BYTES || len(wanted) > SEARCHED_LINES {
		return "", 0, "", strings.clone(missing)
	}
	// Its lines are shown cut, so what they hide is hidden first. Where a hidden
	// one takes several lines, their numbers would be wrong.
	if safe := hidden(text); raw_data(safe) != raw_data(text) {
		if strings.count(safe, "\n") != breaks {
			return "", 0, "", strings.clone(missing)
		}
		lines = strings.split(safe, "\n", context.temp_allocator)[:len(lines)]
	}
	near, like := nearest(lines, wanted)
	if !like {
		return "", 0, "", fmt.aprintf("%s, and nothing in it is like the old text; read the file again", missing)
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s. The nearest place, line %d:", missing, max(near, 0) + 1)
	// From a little ahead of the first line that differs.
	from := max(near, 0)
	for from < len(lines) && from - near < len(wanted) && strings.trim_space(lines[from]) == strings.trim_space(wanted[from - near]) {
		from += 1
	}
	from = max(from - 3, 0)
	for l, i in lines[from:min(from + SHOWN_LINES, len(lines))] {
		fmt.sbprintf(&b, "\n%d: %s", from + i + 1, cut(strings.trim_right(l, "\r"), DIFF_COLUMNS))
	}
	return "", 0, "", strings.to_string(b)
}

@(private = "file")
spliced :: proc(text: string, from, to: int, new: string) -> string {
	return strings.concatenate({text[:from], new, text[to:]})
}

@(private = "file")
line_at :: proc(text: string, at: int) -> int {
	return strings.count(text[:at], "\n") + 1
}

@(private = "file")
places :: proc(text, old: string) -> []int {
	found := make([dynamic]int, context.temp_allocator)
	for at := 0; at <= len(text); {
		next := strings.index(text[at:], old)
		if next < 0 {
			break
		}
		append(&found, at + next)
		at += next + len(old)
	}
	return found[:]
}

@(private = "file")
several :: proc(but_for, text: string, at: []int) -> string {
	b := strings.builder_make()
	fmt.sbprintf(&b, "%sthe old text occurs %d times, %sat lines ", but_for, len(at), "first " if len(at) > PLACES_NAMED else "")
	named := at[:min(len(at), PLACES_NAMED)]
	for each, i in named {
		fmt.sbprintf(&b, "%s%d", "" if i == 0 else " and " if i == len(named) - 1 else ", ", line_at(text, each))
	}
	strings.write_string(&b, "; include more of what is around it")
	return strings.to_string(b)
}

@(private = "file")
BLANKS :: " \t\r"

// Shift is the blanks that every line of a block has more, or less, in the file.
@(private = "file")
Shift :: struct {
	by:   string,
	less: bool,
}

// shifted says whether lines are the wanted ones but for one shift of all that
// are not blank, and for the blanks they end in.
@(private = "file")
shifted :: proc(lines, wanted: []string) -> (shift: Shift, same: bool) {
	known := false
	for w, i in wanted {
		line, want := strings.trim_right(lines[i], BLANKS), strings.trim_right(w, BLANKS)
		if line == "" || want == "" {
			if line != want {
				return
			}
			continue
		}
		if !known {
			known = true
			switch {
			case strings.has_suffix(line, want):
				shift = {line[:len(line) - len(want)], false}
			case strings.has_suffix(want, line):
				shift = {want[:len(want) - len(line)], true}
			case:
				return
			}
			if strings.trim_left(shift.by, BLANKS) != "" {
				return
			}
		}
		long, short := want if shift.less else line, line if shift.less else want
		if !(strings.has_prefix(long, shift.by) && long[len(shift.by):] == short) {
			return
		}
	}
	return shift, known
}

// move gives every line that is not blank the shift.
@(private = "file")
move :: proc(text: string, shift: Shift) -> (moved: string, can: bool) {
	if shift.by == "" {
		return text, true
	}
	b := strings.builder_make(context.temp_allocator)
	rest := text
	for len(rest) > 0 {
		end := strings.index_byte(rest, '\n') + 1
		if end == 0 {
			end = len(rest)
		}
		line := rest[:end]
		rest = rest[end:]
		if strings.trim_space(line) != "" {
			if !shift.less {
				strings.write_string(&b, shift.by)
			} else if strings.has_prefix(line, shift.by) {
				line = line[len(shift.by):]
			} else {
				return "", false
			}
		}
		strings.write_string(&b, line)
	}
	return strings.to_string(b), true
}

// nearest is where most lines stand as they do in the wanted ones, blanks around
// them aside; among equals where the longer ones do. It may be ahead of the first.
@(private = "file")
nearest :: proc(lines, wanted: []string) -> (at: int, like: bool) {
	where_in := make(map[string][dynamic]int, context.temp_allocator)
	for w, i in wanted {
		if key := strings.trim_space(w); key != "" {
			if key not_in where_in {
				where_in[key] = make([dynamic]int, context.temp_allocator)
			}
			append(&where_in[key], i)
		}
	}
	equal := make([][2]int, len(lines) + len(wanted), context.temp_allocator)
	for l, i in lines {
		key := strings.trim_space(l)
		if key == "" {
			continue
		}
		for j in where_in[key] {
			equal[i - j + len(wanted)] += {1, len(key)}
		}
	}
	best := 0
	for e, i in equal {
		if e[0] > equal[best][0] || e[0] == equal[best][0] && e[1] > equal[best][1] {
			best = i
		}
	}
	return best - len(wanted), equal[best][0] > 0
}
