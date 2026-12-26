package tui

import "core:fmt"
import "core:strings"
import "core:unicode"

// markdown lays an answer out on lines of a width, the margin before its words
// among it. It takes what models write: headings, lists, quotes, fenced code,
// tables and the inline marks. What it does not know shows as it was written,
// and a line break is one. Code has no margin, so that the terminal's own
// selection takes it as it is. `short` is what the first line leaves free at
// its end. The lines are context.allocator's.
markdown :: proc(text: string, width: int, p: ^Palette, short := 0) -> []Line {
	lines := make([dynamic]Line)
	source := strings.split(tabs(strings.trim_right_space(text), 4), "\n", context.temp_allocator)
	// Code is copied with its tabs, unless what was dropped from the text had lines.
	written := strings.split(strings.trim_right_space(text), "\n", context.temp_allocator)
	if len(written) != len(source) {
		written = source
	}
	blocks(&lines, source, written, one(strings.repeat(" ", INDENT), {}), width, p, short)
	return lines[:]
}

// Bullet is an item of a list that is open: how far in it was written, how far in its
// words are shown, and what its mark is by.
@(private)
Bullet :: struct {
	indent, hang: int,
	sign:         u8,
	number:       int,
}

// blocks lays the blocks of an answer out, or those within a quote, each line
// after `left`. One row is between two, however many were written, and none
// within a list.
@(private)
blocks :: proc(lines: ^[dynamic]Line, source, written: []string, left: []Span, width: int, p: ^Palette, short := 0) {
	// What is as wide as the screen has no room beside it.
	whole :: proc(lines: ^[dynamic]Line, short: int) {
		if len(lines) == 0 && short > 0 {
			append(lines, Line{})
		}
	}
	begun, gutter := len(lines), spans_width(left)
	room := width - 1
	items := make([dynamic]Bullet, context.temp_allocator)
	// The last line was words, and a blank one came since.
	words, gap := false, false
	for i := 0; i < len(source); {
		bare := strings.trim_space(source[i])
		if bare == "" {
			gap = true
			i += 1
			continue
		}
		indent := len(source[i]) - len(strings.trim_left_space(source[i]))
		fence, level, ruled := fence_of(bare), heading_of(bare), is_rule(bare)
		tabled := strings.contains(bare, "|") && i + 1 < len(source) && is_table_rule(source[i + 1])
		item: Bullet
		skip := 0
		if !ruled {
			item, skip = item_of(bare)
			item.indent = indent
		}
		plain := fence == "" && level == 0 && !ruled && bare[0] != '>' && !tabled && skip == 0

		// Words right under an item are its own, wherever they begin.
		before: Bullet
		if !plain || gap || !words {
			for len(items) > 0 && items[len(items) - 1].indent >= indent {
				before = pop(&items)
			}
		}
		more := skip > 0 && before.sign == item.sign
		joins := len(items) > 0 || more || words && !gap && before.sign == 0 && (plain || skip > 0)
		if len(lines) > begun && !joins {
			append(lines, Line{spans = left, gutter = gutter} if gutter > INDENT else Line{})
		}
		words, gap = plain || skip > 0, false
		free := short if len(lines) == 0 else 0
		at := len(lines)
		head := left
		if len(items) > 0 {
			head = with(left, {strings.repeat(" ", items[len(items) - 1].hang), {}})
		}

		switch {
		case fence != "":
			language, _, _ := strings.partition(strings.trim_space(bare[len(fence):]), " ")
			first := i + 1
			i = first
			for i < len(source) && !(strings.has_prefix(strings.trim_space(source[i]), fence) && strings.trim_left(strings.trim_space(source[i]), fence[:1]) == "") {
				i += 1
			}
			whole(lines, short)
			at = len(lines)
			// A diagram is drawn when it is over, if it can be.
			if i == len(source) || language != "mermaid" || !diagram(lines, source[first:i], head, width, p) {
				code_block(lines, source[first:i], indent, language, width, p)
			}
			if i > first {
				lines[at].aside, lines[at].source = COPY, unindented(written[first:i], indent)
			}
			i += 1

		case level > 0:
			said := strings.trim_space(bare[level:])
			if closed := strings.trim_right(said, "#"); closed == "" || strings.has_suffix(closed, " ") {
				said = strings.trim_space(closed)
			}
			append(lines, ..wrap(inline(said, heading_style(level, p), p), room, head, head, free))
			lines[at].rank, lines[at].title = level, unmarked(said, p)
			i += 1

		case ruled:
			WIDEST :: 80
			whole(lines, short)
			append(lines, Line{spans = with(head, {strings.repeat("─", clamp(room - spans_width(head), 1, WIDEST)), p[.Rule]})})
			i += 1

		case bare[0] == '>':
			NARROWEST :: 12
			// So many quotes in one another that no words would fit are one.
			all := width - spans_width(head) < NARROWEST
			first := i
			for i < len(source) && strings.has_prefix(strings.trim_space(source[i]), ">") {
				i += 1
			}
			quiet := p^
			quiet[.Foreground] = p[.Muted]
			quiet[.Foreground].italic = true
			blocks(lines, unquoted(source[first:i], all), unquoted(written[first:i], all), with(head, {"▏ ", p[.Rule]}), width, &quiet, short)

		case tabled:
			first := i
			for i < len(source) && strings.contains(source[i], "|") {
				i += 1
			}
			whole(lines, short)
			table(lines, source[first:i], head, width, p)

		case:
			first, rest := head, head
			said := bare[skip:]
			if skip > 0 {
				if more {
					item.number = before.number + 1
				}
				mark := "• " if len(items) == 0 else "◦ "
				if item.sign == '.' || item.sign == ')' {
					mark = fmt.aprintf("%d. ", item.number)
				}
				first = with(with(left, {strings.repeat(" ", 2 * len(items)), {}}), {mark, p[.List_Mark]})
				if len(said) >= 4 && said[0] == '[' && said[2:4] == "] " {
					first = with(first, {"[ ] " if said[1] == ' ' else "[x] ", p[.Foreground]})
					said = said[4:]
				}
				item.hang = spans_width(first) - gutter
				rest = with(left, {strings.repeat(" ", item.hang), {}})
				append(&items, item)
			}
			said = strings.trim_suffix(said, "\\") if i + 1 < len(source) else said
			append(lines, ..wrap(inline(said, p[.Foreground], p), room, first, rest, free))
			i += 1
		}
		if fence == "" && bare[0] != '>' {
			for &line in lines[at:] {
				line.gutter = gutter
			}
		}
	}
}

// heading_style tells the ranks apart without their colours too.
@(private)
heading_style :: proc(level: int, p: ^Palette) -> Style {
	style := Style{fg = p[.Inline_Strong if level == 1 else .Heading if level == 2 else .Subheading].fg}
	style.bold = level <= 3 || level == 5
	style.italic = level == 3 || level == 4 || level == 6
	style.underline = level == 1
	if level > 4 {
		style.fg = blend(style.fg, p[.Canvas].bg, 80)
	}
	return style
}

// unquoted is the lines of a quote without its mark, or without all of them.
@(private)
unquoted :: proc(source: []string, all: bool) -> []string {
	lines := make([]string, len(source), context.temp_allocator)
	for line, i in source {
		bare := strings.trim_left_space(line)
		for {
			bare = strings.trim_prefix(bare[1:], " ")
			if !all || !strings.has_prefix(strings.trim_left_space(bare), ">") {
				break
			}
			bare = strings.trim_left_space(bare)
		}
		lines[i] = bare
	}
	return lines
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

// item_of reads a list item's mark, and says how much of the line it takes.
@(private)
item_of :: proc(bare: string) -> (item: Bullet, skip: int) {
	if len(bare) >= 2 && (bare[0] == '-' || bare[0] == '*' || bare[0] == '+') && bare[1] == ' ' {
		return {sign = bare[0]}, 2
	}
	digits, number := 0, 0
	for digits < min(len(bare), 10) && bare[digits] >= '0' && bare[digits] <= '9' {
		number = number * 10 + int(bare[digits] - '0')
		digits += 1
	}
	if digits > 0 && digits < 10 && digits + 1 < len(bare) && (bare[digits] == '.' || bare[digits] == ')') && bare[digits + 1] == ' ' {
		return {sign = bare[digits], number = number}, digits + 2
	}
	return
}

// code_block is code as it was written, along a rail that names its language.
// The rail is not copied with it.
@(private)
code_block :: proc(lines: ^[dynamic]Line, source: []string, indent: int, language: string, width: int, p: ^Palette) {
	RAIL :: 2
	head := make([]Span, 2)
	head[0], head[1] = {"┌ ", p[.Rule]}, {strings.clone(fitted(language, max(width - RAIL - len(COPY) - 2, 1))), p[.Muted]}
	append(lines, Line{spans = head, gutter = RAIL})
	comment := false
	known := strings.to_lower(language, context.temp_allocator)
	is_diff := known == "diff" || known == "patch"
	for text in source {
		// What the fence itself is moved in by is not the code's.
		skip := 0
		for skip < indent && skip < len(text) && text[skip] == ' ' {
			skip += 1
		}
		for line in wrap_code(colored(text[skip:], known, p, &comment), max(width - RAIL, 1)) {
			line := line
			spans := make([]Span, len(line.spans) + 1)
			spans[0] = {"│ ", p[.Rule]}
			copy(spans[1:], line.spans)
			line.spans = spans
			line.gutter += RAIL
			if code := text[skip:]; is_diff && !strings.has_prefix(code, "+++") && !strings.has_prefix(code, "---") {
				line.bg = tint(p, .Added) if strings.has_prefix(code, "+") else tint(p, .Removed) if strings.has_prefix(code, "-") else {}
			}
			append(lines, line)
		}
	}
	append(lines, Line{spans = one("└", p[.Rule]), gutter = RAIL})
}

@(private)
COPY :: "copy"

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
		// The address behind a link's words is none of them.
		if span.style.fg.set && span.style.fg == p[.Address].fg && !span.style.underline {
			continue
		}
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
				style := base
				style.fg = p[.Inline_Code].fg
				flush_to(spans, strings.trim_space(code) if size > 1 else code, style)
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
				style.fg = p[.Inline_Strong].fg
				style.bold |= size >= 2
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
				if name != strings.trim_prefix(address, "mailto:") {
					style = base
					style.fg, style.link = p[.Address].fg, link_to(address)
					append(spans, Span{" ", base}, Span{fmt.tprintf("(%s)", address), style})
				}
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

// table draws rows as a grid, each column as wide as its widest cell or, where
// that is too wide, as its longest word and a share of what is left. Where the
// words have no room either it is told as records, a name and a value on a line.
@(private)
table :: proc(lines: ^[dynamic]Line, source: []string, head: []Span, width: int, p: ^Palette) {
	// wrap makes no line shorter than the first. A word longer than the last is broken.
	SHORTEST, LONGEST :: 4, 30
	rows := make([dynamic][][]Span, context.temp_allocator)
	columns := len(cells_of(source[0]))
	widths := make([]int, columns, context.temp_allocator)
	least := make([]int, columns, context.temp_allocator)
	for line, i in source {
		if i == 1 {
			continue
		}
		cells := make([][]Span, columns, context.temp_allocator)
		for cell, n in cells_of(line) {
			if n < columns {
				cells[n] = inline(cell, p[.Heading] if i == 0 else p[.Foreground], p)
				widths[n] = max(widths[n], spans_width(cells[n]))
				for word in strings.fields(plain_text({spans = cells[n]}), context.temp_allocator) {
					least[n] = max(least[n], min(width_of(word), LONGEST))
				}
			}
		}
		append(&rows, cells)
	}
	room := width - 1 - spans_width(head)
	free := room - 3 * (columns - 1)
	names, wanted := 0, 0
	for w, i in widths {
		least[i] = min(w, max(least[i], SHORTEST))
		free -= least[i]
		wanted += w - least[i]
		names = max(names, spans_width(rows[0][i]))
	}
	if free < 0 {
		names = min(names, max(room - 12, 4))
		for row, r in rows[1:] {
			if r > 0 {
				append(lines, Line{spans = with(head, {strings.repeat("─", max(room, 1)), p[.Rule]})})
			}
			for cell, i in row {
				label := p[.Foreground]
				label.bold = true
				shown := fitted(plain_text({spans = rows[0][i]}), names)
				first := with(head, {strings.clone(shown), label})
				first = with(first, {strings.repeat(" ", names - width_of(shown) + 2), {}})
				append(lines, ..wrap(cell, width - 1, first, with(head, {strings.repeat(" ", names + 2), {}})))
			}
		}
		return
	}
	if free < wanted {
		left := free
		for &w, i in widths {
			more := (w - least[i]) * free / wanted
			w, least[i] = least[i] + more, w
			left -= more
		}
		for &w, i in widths {
			if left > 0 && w < least[i] {
				w += 1
				left -= 1
			}
		}
	}

	grid := Style{fg = p[.Rule].fg}
	b := strings.builder_make()
	for w, i in widths {
		if i > 0 {
			strings.write_string(&b, "┼─")
		}
		for _ in 0 ..= w {
			strings.write_string(&b, "─")
		}
	}
	rule := with(head, {strings.to_string(b)[:strings.builder_len(b) - len("─")], grid})
	// Rows of more than one line are told apart by a rule, as the heads always are.
	laid := make([dynamic][][]Line, context.temp_allocator)
	tall := false
	for row in rows {
		cells := make([][]Line, columns, context.temp_allocator)
		for w, i in widths {
			cells[i] = wrap(row[i], max(w, SHORTEST))
			tall ||= len(cells[i]) > 1
		}
		append(&laid, cells)
	}
	sides := cells_of(source[1])
	for cells, r in laid {
		if r == 1 || r > 1 && tall {
			append(lines, Line{spans = rule})
		}
		most := 0
		for cell in cells {
			most = max(most, len(cell))
		}
		for n in 0 ..< most {
			spans := make([dynamic]Span)
			append(&spans, ..head)
			for w, i in widths {
				said := cells[i][n].spans if n < len(cells[i]) else nil
				pad := w - spans_width(said)
				side := sides[i] if i < len(sides) else ""
				before := 0
				if strings.has_suffix(side, ":") {
					before = pad / 2 if strings.has_prefix(side, ":") else pad
				}
				if i > 0 {
					append(&spans, Span{" │ ", grid})
				}
				append(&spans, Span{strings.repeat(" ", before), {}})
				append(&spans, ..said)
				if i < columns - 1 {
					append(&spans, Span{strings.repeat(" ", pad - before), {}})
				}
			}
			append(lines, Line{spans = spans[:]})
		}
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
KEYWORDS :: " and as async await bool break case catch class const continue context def defer delete do elif else end enum except export extends extern finally fn for foreign from func function go goto if impl import in int interface is lambda let match mut new not or package pass private proc protected pub public raise return self static string struct super switch then this throw trait try type typeof union use using var void when where while with yield "
@(private)
CONSTANTS :: " true false nil null none None True False undefined "

// put_in adds a piece of a line to its spans.
@(private)
put_in :: proc(spans: ^[dynamic]Span, line: string, i, size: int, style: Style) {
	if n := len(spans); n > 0 && spans[n - 1].style == style {
		// Side by side in the line, so one slice covers both.
		spans[n - 1].text = line[i - len(spans[n - 1].text):i + size]
	} else if size > 0 {
		append(spans, Span{line[i:][:size], style})
	}
}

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
		case strings.has_prefix(line, "@@"):
			style = p[.Accent]
		case strings.has_prefix(line, "+++"), strings.has_prefix(line, "---"):
			style = p[.Muted]
			style.bold = true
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
	shell := false
	for name in ([]string{"sh", "bash", "zsh", "shell", "console"}) {
		shell |= language == name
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
			// Its marks are not what it says.
			size = min(size + 1, len(rest))
			put_in(&spans, line, i, 1, p[.Punctuation])
			if size == 1 {
				break
			}
			closed := int(rest[size - 1] == c)
			if size > 1 + closed {
				put_in(&spans, line, i + 1, size - 1 - closed, p[.Quoted])
			}
			i, size = i + size - closed, closed
			style = p[.Punctuation]
		case c >= '0' && c <= '9':
			for size < len(rest) && (rest[size] == '.' || rest[size] == '_' || rest[size] < 0x80 && (unicode.is_alpha(rune(rest[size])) || unicode.is_digit(rune(rest[size])))) {
				size += 1
			}
			style = p[.Number]
		case c == '_' || c >= 0x80 || unicode.is_alpha(rune(c)):
			for size < len(rest) && (rest[size] == '_' || rest[size] >= 0x80 || unicode.is_alpha(rune(rest[size])) || unicode.is_digit(rune(rest[size]))) {
				size += 1
			}
			word := fmt.tprintf(" %s ", rest[:size])
			ahead, after := strings.trim_right_space(line[:i]), strings.trim_left_space(rest[size:])
			switch {
			case strings.contains(KEYWORDS, word):
				style = p[.Keyword]
			case strings.contains(CONSTANTS, word):
				style = p[.Number]
			case shell && !strings.has_prefix(after, "=") && (ahead == "" || ahead == "$" || strings.index_byte("|&;", ahead[len(ahead) - 1]) >= 0):
				// It is a command, whatever signs are in its name.
				end := strings.index_any(rest, " ;|&)")
				size = end if end > 0 else len(rest)
				style = p[.Function]
			case c >= 'A' && c <= 'Z' && !strings.has_suffix(ahead, "."):
				style = p[.Type]
			case strings.has_prefix(after, "("), strings.has_prefix(after, ":: proc"):
				style = p[.Function]
			}
		case strings.index_byte("()[]{},;:.", c) >= 0:
			style = p[.Punctuation]
		}
		put_in(&spans, line, i, size, style)
		i += size
	}
	return spans[:]
}
