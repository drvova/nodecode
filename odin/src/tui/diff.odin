package tui

import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"

// How a diff looks, on a card of the conversation and in /review: its lines in
// one column, or what was beside what is.

@(private)
Diff_Layout :: enum {
	// Side by side where the window is wide enough for it.
	Auto,
	Stacked,
	Side_By_Side,
}

@(private)
DIFF_LAYOUT :: "diff_layout"

// DIFF_LAYOUTS is how the config says them: see gateway.own_sections.
@(private)
DIFF_LAYOUTS := [Diff_Layout]string{.Auto = "auto", .Stacked = "stacked", .Side_By_Side = "side_by_side"}

// SPLIT is how many columns part the two sides.
@(private)
SPLIT :: 3

// Fewer columns than these on a side are too few: to choose it unasked, and at all.
@(private)
SIDE_ROOMY, SIDE_LEAST :: 55, 30

// use_layout has diffs laid out in the way that has this name.
@(private)
use_layout :: proc(app: ^App, name: string) {
	for known, layout in DIFF_LAYOUTS {
		if known == name && layout != app.diffs {
			app.diffs = layout
			app.look += 1
		}
	}
}

// side_of is how wide each side is, or 0 where the diff is stacked.
@(private)
side_of :: proc(layout: Diff_Layout, width: int) -> int {
	side := (width - SPLIT) / 2
	least := SIDE_LEAST if layout == .Side_By_Side else SIDE_ROOMY
	return side if layout != .Stacked && side >= least else 0
}

// Pair is what stands on one row of the two sides: places in the diff's lines,
// or -1 where a side has none. An unchanged line, and one that tells of a gap,
// is the same on both.
@(private)
Pair :: [2]int

// pair_up has the lines that went beside those that came in their place, the
// first by the first.
@(private)
pair_up :: proc(lines: []Diff_Line) -> []Pair {
	pairs := make([dynamic]Pair, 0, len(lines), context.temp_allocator)
	for i := 0; i < len(lines); {
		if lines[i].sign != '-' && lines[i].sign != '+' {
			append(&pairs, Pair{i, i})
			i += 1
			continue
		}
		came := i
		for came < len(lines) && lines[came].sign == '-' {
			came += 1
		}
		end := came
		for end < len(lines) && lines[end].sign == '+' {
			end += 1
		}
		for n in 0 ..< max(came - i, end - came) {
			append(&pairs, Pair{i + n if i + n < came else -1, came + n if came + n < end else -1})
		}
		i = end
	}
	return pairs[:]
}

// as_was is an unchanged line with the number it had.
@(private)
as_was :: proc(line: Diff_Line) -> Diff_Line {
	line := line
	line.number = line.was if line.sign == ' ' else line.number
	return line
}

// abreast has the rows of two sides on the same rows. Either may be none.
@(private)
abreast :: proc(left, right: []Line, side: int) -> []Line {
	put_side :: proc(spans: ^[dynamic]Span, line: Line, side: int) {
		for span in line.spans {
			span := span
			span.style.bg = span.style.bg if span.style.bg.set else line.bg
			append(spans, span)
		}
		if room := side - spans_width(line.spans); room > 0 {
			append(spans, Span{strings.repeat(" ", room), {bg = line.bg}})
		}
	}
	rows := make([]Line, max(len(left), len(right)))
	for &row, i in rows {
		spans := make([dynamic]Span)
		put_side(&spans, left[i] if i < len(left) else {}, side)
		append(&spans, Span{strings.repeat(" ", SPLIT), {}})
		put_side(&spans, right[i] if i < len(right) else {}, side)
		row.spans = spans[:]
	}
	return rows
}

// lay_pair is a row of the two sides on a card.
@(private)
lay_pair :: proc(lines: []Diff_Line, pair: Pair, p: ^Palette, side: int, language: string, digits: int) -> []Line {
	if pair[0] == pair[1] && lines[pair[0]].sign == 0 {
		return lay_diff_line(lines[pair[0]], p, side, language, digits)
	}
	left, right: []Line
	if pair[0] >= 0 {
		left = lay_diff_line(as_was(lines[pair[0]]), p, side, language, digits)
	}
	if pair[1] >= 0 {
		right = lay_diff_line(lines[pair[1]], p, side, language, digits)
	}
	return abreast(left, right, side)
}

// Diff_Line is a line of a diff: the one it was or is now, and which parts of it
// the line it changed places with has not.
@(private)
Diff_Line :: struct {
	// 0 is where lines between were left out, and the number how many.
	sign:    u8,
	number:  int,
	// The number an unchanged one had.
	was:     int,
	text:    string,
	changed: [][2]int,
	// Of a new file, or one that is only read, where a ground under every line would tell nothing.
	fresh:   bool,
}

// diff_lines reads what organism.line_diff wrote. The texts point into it, and
// what is told of the changed parts lasts as long as the context's allocator has it.
@(private)
diff_lines :: proc(diff: string) -> []Diff_Line {
	if diff == "" {
		return nil
	}
	texts := strings.split(strings.trim_suffix(diff, "\n"), "\n", context.temp_allocator)
	lines := make([dynamic]Diff_Line, 0, len(texts), context.temp_allocator)
	left, right := 0, 0
	for text, i in texts {
		if strings.has_prefix(text, "@@ ") {
			fields := strings.fields(text, context.temp_allocator)
			before := right
			left, _ = strconv.parse_int(strings.trim_prefix(fields[1], "-"), 10)
			right, _ = strconv.parse_int(strings.trim_prefix(fields[2], "+"), 10)
			if i > 0 {
				append(&lines, Diff_Line{number = right - before})
			}
			continue
		}
		made := Diff_Line{sign = text[0], number = left if text[0] == '-' else right, text = text[1:], was = left}
		left += int(made.sign != '+')
		right += int(made.sign != '-')
		made.changed = differs(texts, i)
		append(&lines, made)
	}
	return lines[:]
}

// lay_diff_line numbers a line and marks what changed in it. `digits` is how
// wide its number is.
@(private)
lay_diff_line :: proc(line: Diff_Line, p: ^Palette, width: int, language := "", digits := 6) -> []Line {
	muted := Style{fg = p[.Muted].fg}
	gutter := digits + 3
	if line.sign == 0 {
		made := make([]Line, 1)
		said := fmt.aprintf("%*s   %d unchanged line%s", digits, "⋮", line.number, "" if line.number == 1 else "s")
		made[0] = {spans = one(said, muted), gutter = gutter}
		return made
	}
	tone := Tone.Added if line.sign == '+' else .Removed if line.sign == '-' else .Muted
	sign := Style{fg = p[tone].fg, bold = line.sign != ' '}
	first := with(one(fmt.aprintf("%*d ", digits, line.number), muted), {"− " if line.sign == '-' else "+ " if line.sign == '+' else "  ", sign})
	body := make([dynamic]Span, context.temp_allocator)
	ground: Color
	if line.sign == ' ' {
		comment := false
		for span in colored(tabs(line.text, TAB), language, p, &comment) {
			append(&body, Span{span.text, muted if span.style == p[.Foreground] && !line.fresh else span.style})
		}
	} else {
		ground = {} if line.fresh else tint(p, tone)
		first[0].style.fg = legible(muted.fg, p[.Foreground].fg, ground)
		first[1].style.fg = legible(sign.fg, p[.Foreground].fg, ground)
		paint_changed(&body, line, language, p, tone)
	}
	made := wrap(body[:], width, first, one(strings.repeat(" ", gutter), {}))
	for &row in made {
		row.gutter, row.bg = gutter, ground
	}
	return made
}

@(private)
TAB :: 4

// tint is the ground of a line that was added or removed: little enough that
// code keeps its colours on it.
@(private)
tint :: proc(p: ^Palette, tone: Tone) -> Color {
	return blend(p[tone].fg, p[.Canvas].bg, 13)
}

// paint_changed has a line in its language's colours, and the parts that changed
// in it on a stronger ground.
@(private)
paint_changed :: proc(body: ^[dynamic]Span, line: Diff_Line, language: string, p: ^Palette, tone: Tone) {
	STRONG :: 36
	ground, strong := Color{} if line.fresh else tint(p, tone), blend(p[tone].fg, p[.Canvas].bg, STRONG)
	text := tabs(line.text, TAB)
	// Where the parts are, now that the line's tabs are blanks.
	changed := make([][2]int, len(line.changed), context.temp_allocator)
	for part, i in line.changed {
		changed[i] = {len(tabs(line.text[:part[0]], TAB)), len(tabs(line.text[:part[1]], TAB))}
	}
	comment := false
	at, next := 0, 0
	for span in colored(text, language, p, &comment) {
		end := at + len(span.text)
		for at < end {
			for next < len(changed) && changed[next][1] <= at {
				next += 1
			}
			upto, under := end, ground
			if next < len(changed) {
				if part := changed[next]; at < part[0] {
					upto = min(end, part[0])
				} else {
					upto, under = min(end, part[1]), strong
				}
			}
			style := span.style
			style.fg = legible(style.fg, p[.Foreground].fg, under)
			style.bg = under if under == strong else {}
			append(body, Span{text[at:upto], style})
			at = upto
		}
	}
}

// differs is which parts of a diff's line are not in the one it took the place
// of, or that took its, word by word. Lines go in pairs where as many came as
// went. Two that share too little are no pair, and nothing of them is marked.
@(private)
differs :: proc(texts: []string, at: int) -> [][2]int {
	MOST :: 200
	sign := texts[at][0]
	if sign == ' ' {
		return nil
	}
	run :: proc(texts: []string, at: int, sign: u8, by: int) -> (n: int) {
		for i := at; n <= MOST && i >= 0 && i < len(texts) && len(texts[i]) > 0 && texts[i][0] == sign; i += by {
			n += 1
		}
		return
	}
	first := at - run(texts, at, sign, -1) + 1
	size := run(texts, first, sign, 1)
	other := first + size if sign == '-' else first - size
	// Of so many lines that went for as many others no two are the same one.
	if size > MOST {
		return nil
	}
	if other < 0 || run(texts, other, '+' if sign == '-' else '-', 1) != size {
		return nil
	}
	if sign == '+' && run(texts, first - 1, '-', -1) != size {
		return nil
	}
	words_of :: proc(text: string) -> [][2]int {
		words := make([dynamic][2]int, context.temp_allocator)
		for i := 0; i < len(text); {
			// A character beyond ASCII is of a word, and so never cut.
			part :: proc(c: u8) -> bool {
				return c == '_' || c >= 0x80 || c >= '0' && c <= '9' || c | 0x20 >= 'a' && c | 0x20 <= 'z'
			}
			end := i + 1
			for part(text[i]) && end < len(text) && part(text[end]) {
				end += 1
			}
			append(&words, [2]int{i, end})
			i = end
		}
		return words[:]
	}
	runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD(ignore = context.allocator == context.temp_allocator)
	own, its := texts[at][1:], texts[other + at - first][1:]
	a, b := words_of(own), words_of(its)
	if len(a) > MOST || len(b) > MOST {
		return nil
	}
	// longest[i][j] is the most words a[i:] and b[j:] share in order.
	wide := len(b) + 1
	longest := make([]i32, (len(a) + 1) * wide, context.temp_allocator)
	#reverse for x, m in a {
		#reverse for y, n in b {
			same := own[x[0]:x[1]] == its[y[0]:y[1]]
			longest[m * wide + n] = longest[(m + 1) * wide + n + 1] + 1 if same else max(longest[(m + 1) * wide + n], longest[m * wide + n + 1])
		}
	}
	changed := make([dynamic][2]int)
	shared := 0
	j := 0
	for word, i in a {
		for j < len(b) && longest[i * wide + j] == longest[i * wide + j + 1] {
			j += 1
		}
		if j < len(b) && own[word[0]:word[1]] == its[b[j][0]:b[j][1]] {
			shared += len(strings.trim_space(own[word[0]:word[1]]))
			j += 1
		} else if last := len(changed) - 1; last >= 0 && changed[last][1] == word[0] {
			changed[last][1] = word[1]
		} else {
			append(&changed, word)
		}
	}
	if shared * 4 < max(len(strings.trim_space(own)), len(strings.trim_space(its))) {
		return nil
	}
	return changed[:]
}
