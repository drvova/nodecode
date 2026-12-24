package tui

import "core:fmt"
import "core:strings"
import "core:unicode"

// markdown lays an answer out. It takes what models write: headings, lists,
// quotes, fenced code, tables and the inline marks. What it does not know
// shows as it was written. The lines are context.allocator's.
markdown :: proc(text: string, width: int, p: ^Palette) -> []Line {
	lines := make([dynamic]Line)
	source := strings.split(tabs(text, 4), "\n", context.temp_allocator)
	blocks(&lines, source, width, p, nil)
	for len(lines) > 0 && len(lines[len(lines) - 1].spans) == 0 {
		pop(&lines)
	}
	return lines[:]
}

@(private)
blocks :: proc(lines: ^[dynamic]Line, source: []string, width: int, p: ^Palette, head: []Span) {
	body := p[.Foreground]
	blank :: proc(lines: ^[dynamic]Line, head: []Span) {
		if n := len(lines); n > 0 && len(lines[n - 1].spans) > len(head) {
			append(lines, Line{spans = head})
		}
	}
	i := 0
	for i < len(source) {
		line := source[i]
		bare := strings.trim_space(line)
		indent := len(line) - len(strings.trim_left_space(line))
		switch {
		case bare == "":
			blank(lines, head)
			i += 1

		case fence_of(bare) != "":
			fence := fence_of(bare)
			language := strings.trim_space(strings.trim_left(bare, fence[:1]))
			first := i + 1
			i = first
			for i < len(source) && !(strings.has_prefix(strings.trim_space(source[i]), fence) && strings.trim_space(strings.trim_left(strings.trim_space(source[i]), fence[:1])) == "") {
				i += 1
			}
			blank(lines, head)
			code_block(lines, source[first:i], indent, language, width, p, head)
			i += 1
			if i < len(source) {
				blank(lines, head)
			}

		case heading_of(bare) > 0:
			level := heading_of(bare)
			blank(lines, head)
			style := p[.Title] if level < 3 else p[.Strong]
			style.underline = level == 1
			append(lines, ..wrap(inline(strings.trim_space(strings.trim_right(bare[level:], "#")), style, p), width, head, head))
			i += 1
			if i < len(source) {
				blank(lines, head)
			}

		case is_rule(bare):
			blank(lines, head)
			append(lines, Line{spans = with(head, {strings.repeat("─", max(width - spans_width(head), 1)), p[.Muted]})})
			i += 1

		case bare[0] == '>':
			inner := make([dynamic]string, context.temp_allocator)
			for i < len(source) && strings.has_prefix(strings.trim_space(source[i]), ">") {
				said := strings.trim_space(source[i])[1:]
				append(&inner, strings.trim_prefix(said, " "))
				i += 1
			}
			blocks(lines, inner[:], width, p, with(head, {"│ ", p[.Muted]}))

		case strings.contains(bare, "|") && i + 1 < len(source) && is_table_rule(source[i + 1]):
			first := i
			for i < len(source) && strings.contains(source[i], "|") {
				i += 1
			}
			blank(lines, head)
			table(lines, source[first:i], width, p, head)
			if i < len(source) {
				blank(lines, head)
			}

		case:
			mark, skip := item_of(bare)
			said := make([dynamic]string, context.temp_allocator)
			append(&said, bare[skip:])
			broken := strings.has_suffix(line, "  ") || strings.has_suffix(line, "\\")
			i += 1
			// Lines that only go on are one paragraph.
			for i < len(source) && !begins_block(source, i) {
				next := source[i]
				last := &said[len(said) - 1]
				if broken {
					last^ = strings.trim_suffix(last^, "\\")
					append(&said, strings.trim_space(next))
				} else {
					last^ = fmt.tprintf("%s %s", strings.trim_right_space(last^), strings.trim_space(next))
				}
				broken = strings.has_suffix(next, "  ") || strings.has_suffix(next, "\\")
				i += 1
			}
			first, rest := head, head
			if mark != "" {
				depth := strings.repeat("  ", min(indent / 2, 8))
				lead := fmt.aprintf("%s%s ", depth, mark)
				first = with(head, {lead, p[.Muted]})
				rest = with(head, {strings.repeat(" ", width_of(lead)), {}})
			}
			append(lines, ..wrap(inline(strings.join(said[:], "\n", context.temp_allocator), body, p), width, first, rest))
		}
	}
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

// item_of is a list item's mark as it is shown, and how much of the line it takes.
@(private)
item_of :: proc(bare: string) -> (mark: string, skip: int) {
	if len(bare) >= 2 && (bare[0] == '-' || bare[0] == '*' || bare[0] == '+') && bare[1] == ' ' {
		mark, skip = "•", 2
		if len(bare) >= 6 && bare[2] == '[' && bare[4:6] == "] " {
			mark, skip = "☐" if bare[3] == ' ' else "☑", 6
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

@(private)
begins_block :: proc(source: []string, i: int) -> bool {
	bare := strings.trim_space(source[i])
	if bare == "" || bare[0] == '>' || fence_of(bare) != "" || heading_of(bare) > 0 || is_rule(bare) {
		return true
	}
	mark, _ := item_of(bare)
	return mark != "" || strings.contains(bare, "|") && i + 1 < len(source) && is_table_rule(source[i + 1])
}

@(private)
code_block :: proc(lines: ^[dynamic]Line, source: []string, indent: int, language: string, width: int, p: ^Palette, head: []Span) {
	ground := p[.System_Block].bg
	inset := with(head, {" ", {}})
	comment := false
	for text in source {
		// What the fence itself is moved in by is not the code's.
		skip := 0
		for skip < indent && skip < len(text) && text[skip] == ' ' {
			skip += 1
		}
		for line in wrap(colored(text[skip:], language, p, &comment), width - 1, inset, inset) {
			painted := line
			painted.bg = ground
			append(lines, painted)
		}
	}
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
				style := base
				style.fg = p[.Code].fg
				code := text[i + size:][:end]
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
				if size >= 2 {
					style.bold, style.fg = true, p[.Strong].fg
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
				marks(spans, name, style, p)
				if address != name && !strings.has_prefix(address, "#") {
					flush_to(spans, fmt.tprintf(" (%s)", address), {fg = p[.Muted].fg, bg = base.bg})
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

// table lays rows out in columns, each as wide as its widest cell while they all
// fit; else the wide ones give way, and their cells wrap.
@(private)
table :: proc(lines: ^[dynamic]Line, source: []string, width: int, p: ^Palette, head: []Span) {
	rows := make([dynamic][][]Span, context.temp_allocator)
	count := 0
	for line, i in source {
		if i == 1 {
			continue
		}
		cells := make([dynamic][]Span, context.temp_allocator)
		style := p[.Title] if i == 0 else p[.Foreground]
		for cell in cells_of(line) {
			append(&cells, inline(cell, style, p))
		}
		count = max(count, len(cells))
		append(&rows, cells[:])
	}
	widths := make([]int, count, context.temp_allocator)
	for row in rows {
		for cell, i in row {
			widths[i] = max(widths[i], spans_width(cell), 1)
		}
	}
	GAP :: 3
	room := width - spans_width(head) - GAP * (count - 1)
	for {
		total, widest := 0, 0
		for w, i in widths {
			total += w
			if w > widths[widest] {
				widest = i
			}
		}
		if total <= room || widths[widest] <= 4 {
			break
		}
		widths[widest] -= 1
	}
	for row, r in rows {
		laid := make([][]Line, count, context.temp_allocator)
		tall := 1
		for cell, i in row {
			laid[i] = wrap(cell, widths[i])
			tall = max(tall, len(laid[i]))
		}
		for t in 0 ..< tall {
			spans := make([dynamic]Span)
			append(&spans, ..head)
			for w, i in widths {
				used := 0
				if t < len(laid[i]) {
					append(&spans, ..laid[i][t].spans)
					used = spans_width(laid[i][t].spans)
				}
				if i + 1 < count {
					append(&spans, Span{strings.repeat(" ", max(w - used, 0)), {}}, Span{" │ ", p[.Muted]})
				}
			}
			append(lines, Line{spans = spans[:]})
		}
		if r == 0 {
			rule := strings.builder_make()
			for w, i in widths {
				strings.write_string(&rule, "─┼─" if i > 0 else "")
				for _ in 0 ..< w {
					strings.write_string(&rule, "─")
				}
			}
			append(lines, Line{spans = with(head, {strings.to_string(rule), p[.Muted]})})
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
KEYWORDS :: " and as async await bool break case catch class const continue context defer delete do elif else end enum except export extends extern false finally fn for foreign from func function go goto if impl import in int interface is lambda let match mut new nil none None not null or package pass private proc protected pub public raise return self static string struct super switch then this throw trait true True False try type typeof union use using var void when where while with yield "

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
		case strings.has_prefix(line, "+"):
			style = p[.Success]
		case strings.has_prefix(line, "-"):
			style = p[.Danger]
		case strings.has_prefix(line, "@@"):
			style = p[.Thought]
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
			if strings.contains(KEYWORDS, fmt.tprintf(" %s ", rest[:size])) {
				style = p[.Keyword]
			}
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
