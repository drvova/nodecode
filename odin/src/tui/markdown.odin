package tui

import "core:fmt"
import "core:strings"
import "core:unicode"

// markdown lays an answer out on lines of a width, the gutter before its words
// among it. It takes what models write: headings, lists, quotes, fenced code,
// tables and the inline marks. What it does not know shows as it was written,
// and a line break is one. `short` is what the first line leaves free at its
// end. The lines are context.allocator's.
markdown :: proc(text: string, width: int, p: ^Palette, short := 0) -> []Line {
	lines := make([dynamic]Line)
	source := strings.split(tabs(strings.trim_right_space(text), 4), "\n", context.temp_allocator)
	// Code is copied with its tabs, unless what was dropped from the text had lines.
	written := strings.split(strings.trim_right_space(text), "\n", context.temp_allocator)
	if len(written) != len(source) {
		written = source
	}
	blank :: proc(lines: ^[dynamic]Line) {
		if n := len(lines); n > 0 && len(lines[n - 1].spans) > 0 {
			append(lines, Line{})
		}
	}
	// What is as wide as the screen has no room beside it.
	whole :: proc(lines: ^[dynamic]Line, short: int) {
		if len(lines) == 0 && short > 0 {
			append(lines, Line{})
		}
	}
	body := p[.Foreground]
	room := width - 1
	for i := 0; i < len(source); {
		line := source[i]
		bare := strings.trim_space(line)
		indent := len(line) - len(strings.trim_left_space(line))
		free := short if len(lines) == 0 else 0
		switch {
		case bare == "":
			append(&lines, Line{})
			i += 1

		case fence_of(bare) != "":
			fence := fence_of(bare)
			language, _, _ := strings.partition(strings.trim_space(bare[len(fence):]), " ")
			first := i + 1
			i = first
			for i < len(source) && !(strings.has_prefix(strings.trim_space(source[i]), fence) && strings.trim_left(strings.trim_space(source[i]), fence[:1]) == "") {
				i += 1
			}
			blank(&lines)
			whole(&lines, short)
			label := len(lines)
			// A diagram is drawn when it is over, if it can be.
			if i == len(source) || language != "mermaid" || !diagram(&lines, source[first:i], width, p) {
				code_block(&lines, source[first:i], indent, strings.to_lower(language, context.temp_allocator), width, i < len(source), p)
			}
			if i > first {
				lines[label].aside, lines[label].source = COPY, unindented(written[first:i], indent)
			}
			i += 1
			if i < len(source) && strings.trim_space(source[i]) != "" {
				blank(&lines)
			}

		case heading_of(bare) > 0:
			level, at := heading_of(bare), len(lines)
			said := strings.trim_space(bare[level:])
			if closed := strings.trim_right(said, "#"); closed == "" || strings.has_suffix(closed, " ") {
				said = strings.trim_space(closed)
			}
			if level < 3 {
				style := p[.Heading]
				style.underline = level == 1
				for made in wrap(inline(said, style, p), room, edge(p), one(" ▌ ", p[.Subheading]), free) {
					append(&lines, banded(made, max(int), p[.Title_Band if level == 1 else .Heading_Band].bg, width, p))
				}
			} else {
				style := p[.Subheading]
				style.bold = level == 3
				append(&lines, ..wrap(inline(said, style, p), room, one("   ", {}), one("   ", {}), free))
			}
			lines[at].rank, lines[at].title = level, unmarked(said, p)
			i += 1

		case is_rule(bare):
			whole(&lines, short)
			append(&lines, Line{spans = with(one("   ", {}), {strings.repeat("─", max(width - INDENT - 1, 1)), p[.Rule]}), gutter = INDENT})
			i += 1

		case bare[0] == '>':
			bars := 0
			for bare != "" && bare[0] == '>' {
				bars += 1
				bare = strings.trim_prefix(bare[1:], " ")
			}
			head := with(one("   ", {}), {strings.repeat("▌ ", bars), p[.Bar]})
			for made in wrap(inline(bare, p[.Muted], p), room, head, head, free) {
				quoted := made
				quoted.gutter = INDENT + 2 * bars
				append(&lines, quoted)
			}
			i += 1

		case strings.contains(bare, "|") && i + 1 < len(source) && is_table_rule(source[i + 1]):
			first := i
			for i < len(source) && strings.contains(source[i], "|") {
				i += 1
			}
			whole(&lines, short)
			table(&lines, source[first:i], width, p)

		case:
			mark, skip := item_of(bare, indent)
			first, rest := one("   ", {}), one("   ", {})
			style := body
			lead := 0
			if mark != "" {
				numbered := mark[0] >= '0' && mark[0] <= '9'
				lane := INDENT + indent
				if numbered {
					// Its last digit and dot stand where a bullet would, whatever
					// the numbers of the list are wide.
					lane += widest_number(source, i, indent) - len(mark) - 1
				}
				tone := p[.List_Mark]
				if mark == DONE {
					tone, style = p[.Rule], p[.Muted]
				}
				first = with(one(strings.repeat(" ", lane), {}), {mark, tone})
				first = with(first, {" ", {}})
				rest = one(strings.repeat(" ", spans_width(first)), {})
			} else if strong := opening(bare); strong > 0 {
				first, rest = edge(p), edge(p)
				lead = strong
			}
			spans := inline(strings.trim_suffix(bare[skip:], "\\") if i + 1 < len(source) else bare[skip:], style, p)
			until := 0
			if lead > 0 {
				// The words it opens on are its heading.
				for &span in spans {
					if span.style.bg != p[.Chip].bg {
						break
					}
					span.style.fg, span.style.bg = p[.Heading].fg, {}
					until += width_of(span.text)
				}
			}
			for made, n in wrap(spans, room, first, rest, free) {
				append(&lines, banded(made, INDENT + until, p[.Heading_Band].bg, width, p) if lead > 0 && n == 0 else made)
			}
			i += 1
		}
	}
	for len(lines) > 0 && len(lines[len(lines) - 1].spans) == 0 {
		pop(&lines)
	}
	return lines[:]
}

@(private)
edge :: proc(p: ^Palette) -> []Span {
	return one(" ▌ ", p[.Subheading])
}

// banded puts a line on a band that begins at the gutter, is whole under its
// words up to column `solid`, and goes out into the canvas after that.
@(private)
banded :: proc(line: Line, solid: int, band: Color, width: int, p: ^Palette) -> Line {
	FADE :: 36
	spans := make([dynamic]Span)
	at := 0
	canvas := p[.Canvas].bg
	last := min(solid, spans_width(line.spans))
	ground :: proc(at, last: int, band, canvas: Color) -> Color {
		return band if at < last else blend(band, canvas, 100 - (at - last + 1) * 100 / (FADE + 1)) if at < last + FADE else {}
	}
	for span in line.spans {
		if at + width_of(span.text) <= last && at > 0 {
			style := span.style
			style.bg = band
			append(&spans, Span{span.text, style})
			at += width_of(span.text)
			continue
		}
		it := glyphs(span.text)
		for glyph, wide in next_glyph(&it) {
			style := span.style
			if at > 0 && !style.bg.set {
				style.bg = ground(at, last, band, canvas)
			}
			append(&spans, Span{glyph, style})
			at += wide
		}
	}
	for ; at < min(last + FADE, width); at += 1 {
		append(&spans, Span{" ", {bg = ground(at, last, band, canvas)}})
	}
	made := line
	made.spans = spans[:]
	return made
}

// opening is how long the strong run is that a paragraph begins with.
@(private)
opening :: proc(bare: string) -> int {
	if !strings.has_prefix(bare, "**") || strings.has_prefix(bare, "***") {
		return 0
	}
	return max(closing(bare, 0, 2), 0)
}

@(private)
widest_number :: proc(source: []string, i, indent: int) -> (widest: int) {
	number :: proc(line: string, indent: int) -> (width: int, item: bool) {
		mark, _ := item_of(strings.trim_space(line), 0)
		if mark == "" || mark[0] < '0' || mark[0] > '9' {
			return
		}
		return len(mark) if len(line) - len(strings.trim_left_space(line)) == indent else 0, true
	}
	for at := i; at >= 0; at -= 1 {
		width := number(source[at], indent) or_break
		widest = max(widest, width)
	}
	for at := i; at < len(source); at += 1 {
		width := number(source[at], indent) or_break
		widest = max(widest, width)
	}
	return
}

@(private)
with :: proc(head: []Span, span: Span) -> []Span {
	spans := make([]Span, len(head) + 1)
	copy(spans, head)
	spans[len(head)] = span
	return spans
}

// fence_of is the marks that open a code block, or nothing.
@(private)
fence_of :: proc(bare: string) -> string {
	for mark in ([]string{"`", "~"}) {
		size := 0
		for size < len(bare) && bare[size] == mark[0] {
			size += 1
		}
		if size >= 3 && !(mark == "`" && strings.contains(bare[size:], "`")) {
			return bare[:size]
		}
	}
	return ""
}

@(private)
heading_of :: proc(bare: string) -> (level: int) {
	for level < len(bare) && bare[level] == '#' {
		level += 1
	}
	return level if level <= 6 && level < len(bare) && bare[level] == ' ' else 0
}

@(private)
is_rule :: proc(bare: string) -> bool {
	marks := 0
	for i in 0 ..< len(bare) {
		if bare[i] == ' ' {
			continue
		}
		if bare[i] != bare[0] || (bare[0] != '-' && bare[0] != '*' && bare[0] != '_') {
			return false
		}
		marks += 1
	}
	return marks >= 3
}

@(private)
is_table_rule :: proc(line: string) -> bool {
	bare := strings.trim_space(line)
	return strings.contains(bare, "-") && strings.contains(bare, "|") && strings.trim_left(bare, "|:- ") == ""
}

@(private)
DONE :: "▣"

// item_of is a list item's mark as it is shown, and how much of the line it takes.
@(private)
item_of :: proc(bare: string, indent: int) -> (mark: string, skip: int) {
	if len(bare) >= 2 && (bare[0] == '-' || bare[0] == '*' || bare[0] == '+') && bare[1] == ' ' {
		mark, skip = "•" if indent < 2 else "◦", 2
		if len(bare) >= 6 && bare[2] == '[' && bare[4:6] == "] " {
			mark, skip = "□" if bare[3] == ' ' else DONE, 6
		}
		return
	}
	digits := 0
	for digits < len(bare) && bare[digits] >= '0' && bare[digits] <= '9' {
		digits += 1
	}
	if digits > 0 && digits < 10 && digits + 1 < len(bare) && (bare[digits] == '.' || bare[digits] == ')') && bare[digits + 1] == ' ' {
		return bare[:digits + 1], digits + 2
	}
	return
}

// code_block stands on a ground of its own, with an edge: the language, the
// code, and when it is over a blank.
@(private)
code_block :: proc(lines: ^[dynamic]Line, source: []string, indent: int, language: string, width: int, over: bool, p: ^Palette) {
	head := with(one("   ", {}), {"▌ ", p[.Bar]})
	rest := with(with(one("   ", {}), {"▌", p[.Bar]}), {"↦", p[.Muted]})
	row :: proc(lines: ^[dynamic]Line, line: Line, p: ^Palette) {
		made := line
		made.bg, made.from, made.gutter = p[.Slab].bg, INDENT, INDENT + 2
		append(lines, made)
	}
	row(lines, {spans = with(head, {strings.clone(language), p[.Muted]})}, p)
	comment := false
	for text in source {
		// What the fence itself is moved in by is not the code's.
		skip := 0
		for skip < indent && skip < len(text) && text[skip] == ' ' {
			skip += 1
		}
		for line in wrap(colored(text[skip:], language, p, &comment), width - 1, head, rest) {
			row(lines, line, p)
		}
	}
	if over {
		row(lines, {spans = head}, p)
	}
}

// It ends a column before the ground does.
@(private)
COPY :: "copy "

// unindented is code as it was written, but for what its fence is moved in by.
@(private)
unindented :: proc(source: []string, indent: int) -> string {
	b := strings.builder_make()
	for text, i in source {
		if i > 0 {
			strings.write_byte(&b, '\n')
		}
		skip := 0
		for skip < indent && skip < len(text) && text[skip] == ' ' {
			skip += 1
		}
		strings.write_string(&b, text[skip:])
	}
	return strings.to_string(b)
}

// unmarked is a line's words without the marks within it.
@(private)
unmarked :: proc(text: string, p: ^Palette) -> string {
	b := strings.builder_make()
	for span in inline(text, {}, p) {
		strings.write_string(&b, span.text)
	}
	return strings.to_string(b)
}

// inline reads the marks within a paragraph. The spans are the temp allocator's
// and point into text.
@(private)
inline :: proc(text: string, base: Style, p: ^Palette) -> []Span {
	spans := make([dynamic]Span, context.temp_allocator)
	marks(&spans, text, base, p)
	return spans[:]
}

@(private)
marks :: proc(spans: ^[dynamic]Span, text: string, base: Style, p: ^Palette) {
	from := 0
	flush_to :: proc(spans: ^[dynamic]Span, text: string, style: Style) {
		if text != "" {
			append(spans, Span{text, style})
		}
	}
	for i := 0; i < len(text); {
		c := text[i]
		switch c {
		case '\\':
			if i + 1 < len(text) && strings.contains_rune("\\`*_{}[]()#+-.!|~<>", rune(text[i + 1])) {
				flush_to(spans, text[from:i], base)
				from = i + 1
				i += 2
				continue
			}
		case '`':
			size := 1
			for i + size < len(text) && text[i + size] == '`' {
				size += 1
			}
			if end := strings.index(text[i + size:], text[i:][:size]); end >= 0 {
				flush_to(spans, text[from:i], base)
				code := text[i + size:][:end]
				code_spans(spans, strings.trim_space(code) if size > 1 else code, base, p)
				i += end + 2 * size
				from = i
				continue
			}
			i += size
			continue
		case '*', '_', '~':
			size := 1
			for size < 3 && i + size < len(text) && text[i + size] == c {
				size += 1
			}
			if c == '~' && size != 2 {
				i += size
				continue
			}
			end := closing(text, i, size)
			if end < 0 {
				i += size
				continue
			}
			flush_to(spans, text[from:i], base)
			style := base
			if c == '~' {
				style.struck = true
			} else {
				if size >= 2 {
					style.bold, style.fg, style.bg = true, p[.Inline_Strong].fg, p[.Chip].bg
				}
				style.italic |= size != 2
			}
			marks(spans, text[i + size:end], style, p)
			i = end + size
			from = i
			continue
		case '[', '!':
			at := i + 1 if c == '!' else i
			if name, address, size := link_of(text[at:]); size > 0 {
				flush_to(spans, text[from:i], base)
				style := base
				style.fg, style.underline = p[.Link].fg, true
				style.link = link_to(address)
				marks(spans, name, style, p)
				i = at + size
				from = i
				continue
			}
		case 'h', '<':
			at := i + 1 if c == '<' else i
			if strings.has_prefix(text[at:], "https://") || strings.has_prefix(text[at:], "http://") {
				end := at
				for end < len(text) && !strings.contains_rune(" \n<>\"`|", rune(text[end])) {
					end += 1
				}
				whole := end
				if c == '<' {
					if end == len(text) || text[end] != '>' {
						i += 1
						continue
					}
					whole += 1
				} else {
					for end > at && strings.contains_rune(".,;:!?)*_'", rune(text[end - 1])) && !(text[end - 1] == ')' && strings.contains(text[at:end], "(")) {
						end -= 1
					}
					whole = end
				}
				flush_to(spans, text[from:i], base)
				style := base
				style.fg, style.underline = p[.Link].fg, true
				style.link = link_to(text[at:end])
				flush_to(spans, text[at:end], style)
				i = whole
				from = i
				continue
			}
		}
		i += 1
	}
	flush_to(spans, text[from:], base)
}

// code_spans has what a reader looks for in a code run stand out: of a path its
// last part, of a name all but its package and its signs. An id is quiet.
@(private)
code_spans :: proc(spans: ^[dynamic]Span, code: string, base: Style, p: ^Palette) {
	bright, quiet := base, base
	bright.fg, quiet.fg = p[.Inline_Code].fg, p[.Code_Quiet].fg
	hex := len(code) >= 7
	for i in 0 ..< len(code) {
		hex &= code[i] >= '0' && code[i] <= '9' || code[i] >= 'a' && code[i] <= 'f'
	}
	if hex {
		append(spans, Span{code, quiet})
		return
	}
	if cut := strings.last_index_byte(strings.trim_suffix(code, "/"), '/'); cut > 0 && !strings.contains(code, " ") {
		bright.fg = p[.Code_Path].fg
		append(spans, Span{code[:cut + 1], quiet}, Span{code[cut + 1:], bright})
		return
	}
	from := 0
	if at := strings.last_index(code, "::"); at > 0 {
		from = at + 2
		append(spans, Span{code[:from], quiet})
	}
	for i in from ..< len(code) {
		style := quiet if strings.index_byte("*+{},", code[i]) >= 0 else bright
		if n := len(spans); i > from && spans[n - 1].style == style {
			spans[n - 1].text = code[i - len(spans[n - 1].text):i + 1]
		} else {
			append(spans, Span{code[i:i + 1], style})
		}
	}
}

// closing is where the emphasis that opens at i ends, or -1. A mark beside a
// blank is no mark, and an underscore within a word is part of it.
@(private)
closing :: proc(text: string, i, size: int) -> int {
	mark := text[i:][:size]
	word :: proc(text: string, at: int) -> bool {
		return at >= 0 && at < len(text) && (text[at] >= 0x80 || unicode.is_alpha(rune(text[at])) || unicode.is_digit(rune(text[at])))
	}
	start := i + size
	if start >= len(text) || text[start] == ' ' || text[start] == '\n' || (mark[0] == '_' && word(text, i - 1)) {
		return -1
	}
	at := start
	for at < len(text) {
		if text[at] == '`' {
			// Marks within code are not marks.
			if end := strings.index_byte(text[at + 1:], '`'); end >= 0 {
				at += end + 2
				continue
			}
		}
		if text[at] != mark[0] {
			at += 1
			continue
		}
		run := 1
		for at + run < len(text) && text[at + run] == mark[0] {
			run += 1
		}
		if run >= size && (run == size || size == 3 || run == 3) && at > start && text[at - 1] != ' ' && !(mark[0] == '_' && word(text, at + run)) {
			return at + run - size
		}
		at += run
	}
	return -1
}

@(private)
link_of :: proc(text: string) -> (name, address: string, size: int) {
	if len(text) == 0 || text[0] != '[' {
		return
	}
	depth := 0
	for i in 0 ..< len(text) {
		switch text[i] {
		case '[':
			depth += 1
		case ']':
			depth -= 1
		}
		if depth == 0 {
			if i + 1 >= len(text) || text[i + 1] != '(' {
				return
			}
			open := 0
			for j in i + 1 ..< len(text) {
				switch text[j] {
				case '(':
					open += 1
				case ')':
					open -= 1
				case '\n':
					return
				}
				if open == 0 {
					address, _, _ = strings.partition(strings.trim_space(text[i + 2:j]), " ")
					return text[1:i], strings.trim(address, "<>"), j + 1
				}
			}
			return
		}
	}
	return
}

// table lays rows out in columns, each as wide as its widest cell. One that is
// too wide for that is told as records instead, a name and a value on a line.
@(private)
table :: proc(lines: ^[dynamic]Line, source: []string, width: int, p: ^Palette) {
	GAP :: " │ "
	rows := make([dynamic][][]Span, context.temp_allocator)
	columns := len(cells_of(source[0]))
	widths := make([]int, columns, context.temp_allocator)
	for line, i in source {
		if i == 1 {
			continue
		}
		cells := make([][]Span, columns, context.temp_allocator)
		for cell, n in cells_of(line) {
			if n < columns {
				cells[n] = inline(cell, p[.Heading] if i == 0 else p[.Foreground], p)
				widths[n] = max(widths[n], spans_width(cells[n]))
			}
		}
		append(&rows, cells)
	}
	total := 1 + 3 * columns
	names := 0
	for w, i in widths {
		total += w
		names = max(names, spans_width(rows[0][i]))
	}
	if total > width - INDENT - 1 {
		names = min(names, max(width - INDENT - 14, 4))
		for row, r in rows[1:] {
			if r > 0 {
				append(lines, Line{spans = with(one("   ", {}), {strings.repeat("─", max(width - INDENT - 1, 1)), p[.Rule]}), gutter = INDENT})
			}
			for cell, i in row {
				name := plain_text({spans = rows[0][i]})
				label := p[.Foreground]
				label.bold = true
				shown := fitted(name, names)
				first := with(one("    ", {}), {strings.clone(shown), label})
				first = with(first, {strings.repeat(" ", names - width_of(shown) + 2), {}})
				append(lines, ..wrap(cell, width - 1, first, one(strings.repeat(" ", names + 6), {})))
			}
		}
		return
	}
	sides := cells_of(source[1])
	for row, r in rows {
		spans := make([dynamic]Span)
		append(&spans, Span{"   ", {}})
		for w, i in widths {
			pad := w - spans_width(row[i])
			side := sides[i] if i < len(sides) else ""
			before := 0
			if strings.has_suffix(side, ":") {
				before = pad / 2 if strings.has_prefix(side, ":") else pad
			}
			if i > 0 {
				append(&spans, Span{GAP, p[.Rule]})
			}
			append(&spans, Span{strings.repeat(" ", before), {}})
			for span in row[i] {
				append(&spans, Span{strings.clone(span.text), span.style})
			}
			append(&spans, Span{strings.repeat(" ", pad - before), {}})
		}
		if r == 0 {
			for &span in spans[1:] {
				span.style.bg = p[.Heading_Band].bg
			}
		}
		append(lines, Line{spans = spans[:]})
	}
}

@(private)
cells_of :: proc(line: string) -> []string {
	cells := make([dynamic]string, context.temp_allocator)
	bare := strings.trim_space(line)
	bare = strings.trim_prefix(bare, "|")
	if strings.has_suffix(bare, "|") && !strings.has_suffix(bare, "\\|") {
		bare = bare[:len(bare) - 1]
	}
	from := 0
	code := false
	for i in 0 ..= len(bare) {
		if i < len(bare) && bare[i] == '`' {
			code = !code
		}
		if i == len(bare) || bare[i] == '|' && !code && (i == 0 || bare[i - 1] != '\\') {
			append(&cells, strings.trim_space(bare[from:i]))
			from = i + 1
		}
	}
	return cells[:]
}

@(private)
KEYWORDS :: " and as async await bool break case catch class const continue context def defer delete do elif else end enum except export extends extern false finally fn for foreign from func function go goto if impl import in int interface is lambda let match mut new nil none None not null or package pass private proc protected pub public raise return self static string struct super switch then this throw trait true True False try type typeof union use using var void when where while with yield "

// colored tells code's words apart, in the way most languages share: strings,
// numbers, comments and the usual keywords. `comment` carries an open block
// comment on to the next line. The spans are the temp allocator's.
@(private)
colored :: proc(line, language: string, p: ^Palette, comment: ^bool) -> []Span {
	base := p[.Foreground]
	if language == "" || language == "text" || language == "txt" || language == "markdown" || language == "md" {
		spans := make([]Span, 1, context.temp_allocator)
		spans[0] = {line, base}
		return spans
	}
	if language == "diff" || language == "patch" {
		style := base
		switch {
		case strings.has_prefix(line, "@@"), strings.has_prefix(line, "+++"), strings.has_prefix(line, "---"):
			style = p[.Muted]
		case strings.has_prefix(line, "+"):
			style = p[.Added]
		case strings.has_prefix(line, "-"):
			style = p[.Removed]
		}
		spans := make([]Span, 1, context.temp_allocator)
		spans[0] = {line, style}
		return spans
	}
	hashes := false
	for name in ([]string{"sh", "bash", "zsh", "shell", "console", "python", "py", "ruby", "rb", "yaml", "yml", "toml", "make", "makefile", "dockerfile", "perl", "r", "ini", "conf"}) {
		hashes |= language == name
	}
	dashes := language == "sql" || language == "lua" || language == "haskell"
	lisp := language == "lisp" || language == "clojure" || language == "scheme" || language == "elisp"
	spans := make([dynamic]Span, context.temp_allocator)
	for i := 0; i < len(line); {
		rest := line[i:]
		c := rest[0]
		size := 1
		style := base
		switch {
		case comment^:
			style = p[.Comment]
			if end := strings.index(rest, "*/"); end >= 0 {
				size, comment^ = end + 2, false
			} else {
				size = len(rest)
			}
		case strings.has_prefix(rest, "/*") && !hashes:
			comment^ = true
			continue
		case !hashes && strings.has_prefix(rest, "//"), hashes && c == '#' && (i == 0 || line[i - 1] == ' '), dashes && strings.has_prefix(rest, "--"), lisp && c == ';':
			style, size = p[.Comment], len(rest)
		case c == '"' || c == '`' || c == '\'' && !lisp:
			for size < len(rest) && rest[size] != c {
				size += 2 if rest[size] == '\\' else 1
			}
			size = min(size + 1, len(rest))
			style = p[.Quoted]
		case c >= '0' && c <= '9':
			for size < len(rest) && (rest[size] == '.' || rest[size] == '_' || rest[size] < 0x80 && (unicode.is_alpha(rune(rest[size])) || unicode.is_digit(rune(rest[size])))) {
				size += 1
			}
			style = p[.Number]
		case c == '_' || c >= 0x80 || unicode.is_alpha(rune(c)):
			for size < len(rest) && (rest[size] == '_' || rest[size] >= 0x80 || unicode.is_alpha(rune(rest[size])) || unicode.is_digit(rune(rest[size]))) {
				size += 1
			}
			switch {
			case strings.contains(KEYWORDS, fmt.tprintf(" %s ", rest[:size])):
				style = p[.Keyword]
			case c >= 'A' && c <= 'Z':
				style = p[.Type]
			case strings.has_prefix(strings.trim_left_space(rest[size:]), "("):
				style = p[.Function]
			}
		case strings.index_byte("()[]{},;:.", c) >= 0:
			style = p[.Punctuation]
		}
		if n := len(spans); n > 0 && spans[n - 1].style == style {
			// Side by side in the line, so one slice covers both.
			spans[n - 1].text = line[i - len(spans[n - 1].text):i + size]
		} else {
			append(&spans, Span{rest[:size], style})
		}
		i += size
	}
	return spans[:]
}
