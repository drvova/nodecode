package check

import "core:fmt"
import "core:strings"
import "nodecode:cell"

// What a check's output says that it did not say before. A problem is a line, and
// is the same one with other numbers where a tool puts lines, columns and times.

// Known is how often each problem was said, by the line without those numbers.
Known :: map[string]int

LINE :: 300

// problems is the lines of what a check that failed printed.
problems :: proc(said: string) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	rest := said
	for each in strings.split_lines_iterator(&rest) {
		if line := strings.trim_right_space(each); line != "" {
			append(&found, line)
		}
	}
	if len(found) == 0 {
		append(&found, "it failed and printed nothing")
	}
	return found[:]
}

// fresh is those of the lines that are not known, or not so often.
fresh :: proc(lines: []string, known: Known) -> []string {
	left := make(Known, context.temp_allocator)
	for key, times in known {
		left[key] = times
	}
	found := make([dynamic]string, context.temp_allocator)
	for line in lines {
		if key := unnumbered(line); left[key] > 0 {
			left[key] -= 1
		} else {
			append(&found, line)
		}
	}
	return found[:]
}

counted :: proc(lines: []string) -> Known {
	known := make(Known, context.temp_allocator)
	for line in lines {
		known[unnumbered(line)] += 1
	}
	return known
}

// listed is at most so many of the lines, and how many more there are.
listed :: proc(lines: []string, most: int) -> string {
	b := strings.builder_make(context.temp_allocator)
	for line in lines[:min(len(lines), most)] {
		fmt.sbprintf(&b, "\n%s", cell.clip(line, LINE))
	}
	if len(lines) > most {
		fmt.sbprintf(&b, "\nand %d more", len(lines) - most)
	}
	return strings.to_string(b)
}

// unnumbered is a line with a # for each number that says where, or how long:
// one the line begins with, one behind a colon, a bracket or "line", what is
// joined to such a one by a comma or a dash, and one with a unit of time.
unnumbered :: proc(line: string) -> string {
	digit :: proc(text: string, at: int) -> bool {
		return at < len(text) && text[at] >= '0' && text[at] <= '9'
	}
	timed :: proc(rest: string) -> bool {
		for unit in ([]string{"s", "ms", "ns", "µs"}) {
			if strings.has_prefix(rest, unit) {
				after := rest[len(unit):]
				return after == "" || !(after[0] >= 'a' && after[0] <= 'z' || after[0] >= 'A' && after[0] <= 'Z' || after[0] == '_')
			}
		}
		return false
	}
	b := strings.builder_make(context.temp_allocator)
	// Where the last number ended that was taken out.
	out := -1
	for i := 0; i < len(line); {
		if !digit(line, i) {
			strings.write_byte(&b, line[i])
			i += 1
			continue
		}
		from := i
		for digit(line, i) {
			i += 1
		}
		if i < len(line) && line[i] == '.' && digit(line, i + 1) {
			i += 1
			for digit(line, i) {
				i += 1
			}
		}
		before := line[:from]
		joined := from > 0 && out == from - 1 && (line[from - 1] == ',' || line[from - 1] == '-')
		if strings.trim_space(before) == "" || strings.has_suffix(before, ":") || strings.has_suffix(before, "(") || strings.has_suffix(before, "[") || strings.has_suffix(before, "line ") || joined || timed(line[i:]) {
			strings.write_byte(&b, '#')
			out = i
		} else {
			strings.write_string(&b, line[from:i])
		}
	}
	return strings.to_string(b)
}
