package tui

import "core:strings"
import "core:unicode"

Span :: struct {
	text:  string,
	style: Style,
}

// Line is one row of the screen, as wide as it was laid out for.
Line :: struct {
	spans:  []Span,
	// It goes on the line before: a copy joins the two again.
	soft:   bool,
	// And the break was within a word.
	glued:  bool,
	// The whole row's, where it is set.
	bg:     Color,
	// How many of its first columns are no words of it: a copy leaves them.
	gutter: int,
	// Shown at the right end.
	aside:  string,
	// Of a heading its rank, from 1, and its words.
	rank:   int,
	title:  string,
	// A click on its aside copies this.
	source: string,
}

@(private)
Piece :: struct {
	text:  string,
	style: Style,
	width: int,
}

// wrap lays spans out in lines of a width, broken between words where it can.
// A newline breaks too. The first line begins with `first`, the others with
// `rest`. The first leaves `short` columns free.
wrap :: proc(spans: []Span, width: int, first: []Span = nil, rest: []Span = nil, short := 0) -> []Line {
	lines := make([dynamic]Line)
	row := make([dynamic]Piece, context.temp_allocator)
	used, space := 0, -1
	soft, glued := false, false
	room := max(width - max(spans_width(first), spans_width(rest)), 4)

	end :: proc(lines: ^[dynamic]Line, pieces: []Piece, head: []Span, soft, glued: bool) {
		append(lines, Line{spans = joined(head, pieces), soft = soft, glued = glued})
	}
	for span in spans {
		text := span.text
		for part, i in strings.split(text, "\n", context.temp_allocator) {
			if i > 0 {
				end(&lines, row[:], first if len(lines) == 0 else rest, soft, glued)
				clear(&row)
				used, space, soft, glued = 0, -1, false, false
			}
			it := glyphs(part)
			for glyph, wide in next_glyph(&it) {
				if used + wide > (max(room - short, 4) if len(lines) == 0 else room) {
					if glyph == " " {
						// It is the break itself.
						end(&lines, row[:], first if len(lines) == 0 else rest, soft, glued)
						clear(&row)
						used, space, soft, glued = 0, -1, true, false
						continue
					}
					at := space + 1 if space >= 0 else len(row)
					kept := row[:at]
					for len(kept) > 0 && kept[len(kept) - 1].text == " " && space >= 0 {
						kept = kept[:len(kept) - 1]
					}
					end(&lines, kept, first if len(lines) == 0 else rest, soft, glued)
					remove_range(&row, 0, at)
					used, space, soft, glued = 0, -1, true, space < 0
					for piece in row {
						used += piece.width
					}
				}
				if glyph == " " {
					space = len(row)
				}
				append(&row, Piece{glyph, span.style, wide})
				used += wide
			}
		}
	}
	end(&lines, row[:], first if len(lines) == 0 else rest, soft, glued)
	return lines[:]
}

// wrap_code is wrap for a line of code. What goes on below stands further in than the
// line does, as it would pass for a line of its own; that much is no part of the text.
wrap_code :: proc(spans: []Span, width: int, first: []Span = nil, rest: []Span = nil) -> []Line {
	text := plain_text({spans = spans})
	hang := min(len(text) - len(strings.trim_left(text, " ")) + 2, width / 3)
	base := spans_width(first)
	// The first line has the room that the others lose.
	made := wrap(spans, width, first, with(rest, {strings.repeat(" ", hang), {}}), short = -hang)
	for &line, i in made {
		line.gutter = base if i == 0 else base + hang
	}
	return made
}

@(private)
joined :: proc(head: []Span, pieces: []Piece) -> []Span {
	spans := make([dynamic]Span)
	append(&spans, ..head)
	b := strings.builder_make()
	for piece, i in pieces {
		strings.write_string(&b, piece.text)
		if i + 1 == len(pieces) || pieces[i + 1].style != piece.style {
			append(&spans, Span{strings.to_string(b), piece.style})
			b = strings.builder_make()
		}
	}
	return spans[:]
}

spans_width :: proc(spans: []Span) -> (width: int) {
	for span in spans {
		width += width_of(span.text)
	}
	return
}

// one is a line of a single style.
one :: proc(text: string, style: Style) -> []Span {
	spans := make([]Span, 1)
	spans[0] = {text, style}
	return spans
}

plain_text :: proc(line: Line) -> string {
	b := strings.builder_make(context.temp_allocator)
	for span in line.spans {
		strings.write_string(&b, span.text)
	}
	return strings.to_string(b)
}

// columns is the part of a text between two columns.
columns :: proc(text: string, from, to: int) -> string {
	b := strings.builder_make(context.temp_allocator)
	at := 0
	it := glyphs(text)
	for glyph, width in next_glyph(&it) {
		if at >= from && at < to {
			strings.write_string(&b, glyph)
		}
		at += width
	}
	return strings.to_string(b)
}

// tabs has every tab reach the next column of eight, and drops what would steer
// the terminal but for line ends.
tabs :: proc(text: string, stop := 8) -> string {
	if !strings.contains_any(text, "\t\r\x1b") {
		return text
	}
	b := strings.builder_make(context.temp_allocator)
	column := 0
	for r in uncolored(text) {
		switch r {
		case '\n':
			strings.write_byte(&b, '\n')
			column = 0
		case '\t':
			for {
				strings.write_byte(&b, ' ')
				column += 1
				if column % stop == 0 {
					break
				}
			}
		case:
			strings.write_rune(&b, r)
			column += 1
		}
	}
	return strings.to_string(b)
}

// uncolored is a program's output without its escape sequences; a line it wrote
// over with a carriage return shows as it was left.
uncolored :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	line := 0
	for i := 0; i < len(text); i += 1 {
		switch text[i] {
		case 0x1b:
			if i + 1 < len(text) && text[i + 1] == '[' {
				for i += 2; i < len(text) && (text[i] < 0x40 || text[i] > 0x7e); i += 1 {
				}
			} else if i + 1 < len(text) && text[i + 1] == ']' {
				for i += 2; i < len(text) && text[i] != 0x07 && !(text[i] == '\\' && text[i - 1] == 0x1b); i += 1 {
				}
			} else {
				i += 1
			}
		case '\r':
			if i + 1 < len(text) && text[i + 1] != '\n' && text[i + 1] != '\r' {
				resize_to(&b, line)
			}
		case '\n':
			strings.write_byte(&b, '\n')
			line = strings.builder_len(b)
		case:
			strings.write_byte(&b, text[i])
		}
	}
	return strings.to_string(b)
}

@(private)
resize_to :: proc(b: ^strings.Builder, length: int) {
	resize_dynamic_array(&b.buf, length)
}

// one_line is a text on one line, without a sign that a terminal obeys.
@(private)
one_line :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for word in strings.fields(uncolored(text), context.temp_allocator) {
		if strings.builder_len(b) > 0 {
			strings.write_byte(&b, ' ')
		}
		for r in word {
			if !unicode.is_control(r) {
				strings.write_rune(&b, r)
			}
		}
	}
	return strings.to_string(b)
}
