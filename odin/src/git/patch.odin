package git

import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:unicode/utf8"

// Difference is what became of a file between two states git knows.
Difference :: struct {
	path:           string,
	// What it was called, where it was renamed.
	was:            string,
	// As git has it: A, D, M, R, T, U.
	status:         byte,
	// Its contents before and after, as git names them; empty where it was not
	// there, or git has not looked yet.
	before, after:  string,
	added, removed: int,
	// Another repository inside this one, of which only the commit is told.
	module:         bool,
	binary:         bool,
	// Hunks as organism.line_diff writes them, cut to what was asked for.
	diff:           string,
	// Its patch was read, and to the end.
	whole:          bool,
}

// PATCH is what a diff command needs for read_patches to read it, whatever the
// repository or the person has set.
PATCH :: []string{"--raw", "-z", "--no-abbrev", "--no-ext-diff", "--no-textconv", "--no-color", "--submodule=short", "--inter-hunk-context=0"}

// read_patches reads what a diff command with PATCH and -p wrote: the list of
// files, then a patch for each, in the same order. Of each it keeps so many
// lines and so many bytes of a line. cut says that the end of the output is missing.
read_patches :: proc(output: string, lines, columns: int, cut := false) -> []Difference {
	found := make([dynamic]Difference)
	rest := output
	for strings.has_prefix(rest, ":") {
		append(&found, read_raw(&rest) or_break)
	}
	rest = strings.trim_prefix(rest, "\x00")
	for &d in found {
		if d.status == 'U' {
			// It has a line that says so, and no patch.
			continue
		}
		b := strings.builder_make()
		kept := 0
		// What was a file and is a link, or so, has a patch for each.
		for _ in 0 ..< (2 if d.status == 'T' else 1) {
			if !read_patch(&d, &b, &rest, &kept, lines, columns) {
				d.whole = false
				break
			}
			d.whole = rest != "" || !cut
		}
		d.diff = strings.to_string(b)
	}
	return found[:]
}

// read_raw takes an entry off a list of changed files:
// :100644 100644 ID ID M NUL path NUL, and for one renamed the new path NUL.
read_raw :: proc(rest: ^string) -> (d: Difference, ok: bool) {
	head := strings.split_iterator(rest, "\x00") or_return
	fields := strings.fields(head, context.temp_allocator)
	if len(fields) != 5 {
		return
	}
	known :: proc(id: string) -> string {
		return "" if strings.trim_left(id, "0") == "" else id
	}
	d.before, d.after, d.status = known(fields[2]), known(fields[3]), fields[4][0]
	d.module = strings.has_suffix(fields[0], "160000") || fields[1] == "160000"
	d.path = strings.split_iterator(rest, "\x00") or_return
	if d.status == 'R' || d.status == 'C' {
		d.was = d.path
		d.path = strings.split_iterator(rest, "\x00") or_return
	}
	return d, true
}

@(private)
read_patch :: proc(d: ^Difference, b: ^strings.Builder, rest: ^string, kept: ^int, lines, columns: int) -> bool {
	START :: "diff --git "
	for !strings.has_prefix(rest^, START) {
		if rest^ == "" {
			return false
		}
		next_line(rest)
	}
	next_line(rest)
	for rest^ != "" && !strings.has_prefix(rest^, START) {
		line := next_line(rest)
		if strings.has_prefix(line, "Binary files ") {
			d.binary = true
		}
		left, right, before, after := read_hunk(line) or_continue
		if kept^ < lines {
			fmt.sbprintf(b, "@@ -%d +%d @@\n", left, right)
		}
		// By their number: a line may look like the beginning of the next file.
		for before > 0 || after > 0 {
			if rest^ == "" {
				return false
			}
			text := next_line(rest)
			sign := text[0] if text != "" else ' '
			switch sign {
			case '+':
				after -= 1
				d.added += 1
			case '-':
				before -= 1
				d.removed += 1
			case '\\':
				continue
			case:
				before, after = before - 1, after - 1
			}
			if kept^ < lines {
				strings.write_byte(b, sign)
				strings.write_string(b, clipped(strings.trim_suffix(text[min(1, len(text)):], "\r"), columns))
				strings.write_byte(b, '\n')
			}
			kept^ += 1
		}
	}
	return true
}

// next_line takes a line, without its end but with a carriage return.
@(private)
next_line :: proc(rest: ^string) -> string {
	line, _, more := strings.partition(rest^, "\n")
	rest^ = more
	return line
}

// read_hunk reads @@ -12,3 +12,4 @@: where it begins on either side, and how
// many lines each has.
@(private)
read_hunk :: proc(line: string) -> (left, right, before, after: int, ok: bool) {
	if !strings.has_prefix(line, "@@ -") {
		return
	}
	fields := strings.fields(line, context.temp_allocator)
	if len(fields) < 4 || fields[2][0] != '+' {
		return
	}
	span :: proc(text: string) -> (from, count: int) {
		first, comma, second := strings.partition(text, ",")
		from, _ = strconv.parse_int(first, 10)
		count, _ = strconv.parse_int(second, 10)
		return from, count if comma != "" else 1
	}
	left, before = span(fields[1][1:])
	right, after = span(fields[2][1:])
	return left, right, before, after, true
}

// clipped keeps at most so many bytes, and no part of a character.
@(private)
clipped :: proc(text: string, most: int) -> string {
	end := min(len(text), most)
	for end < len(text) && end > 0 && !utf8.rune_start(text[end]) {
		end -= 1
	}
	return text[:end]
}
