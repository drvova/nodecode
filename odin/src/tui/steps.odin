package tui

import "../wire"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:time"

// What a call did, as the host kept it: see organism.stepped.

Step_Kind :: enum {
	Read,
	Edited,
	Created,
	Ran,
}

Step :: struct {
	kind:           Step_Kind,
	// The file, or the command's first line.
	what, diff:     string,
	added, removed: int,
	exit_code:      int,
	took:           time.Duration,
}

// Work is what a turn's calls come to.
@(private)
Work :: struct {
	calls, failed: int,
	did:           [Step_Kind]int,
}

@(private)
count :: proc(work: ^Work, row: ^Row) {
	work.calls += 1
	work.failed += int(row.failed)
	for step in row.steps {
		work.did[step.kind] += 1
	}
}

@(private)
said_of :: proc(work: Work) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%d step%s", work.calls, "" if work.calls == 1 else "s")
	for name, kind in ([Step_Kind]string{.Read = "read", .Edited = "edit", .Created = "new file", .Ran = "command"}) {
		if n := work.did[kind]; n > 0 {
			fmt.sbprintf(&b, " · %d %s%s", n, name, "" if n == 1 else "s")
		}
	}
	return strings.to_string(b)
}

@(private)
read_steps :: proc(row: ^Row, text: string) {
	forget_steps(row)
	if text == "" {
		return
	}
	list, _ := wire.parse(text, false, context.temp_allocator)
	for entry in wire.array(list) {
		step := Step{
			added = wire.integer(entry, "added"), removed = wire.integer(entry, "removed"),
			exit_code = wire.integer(entry, "exit"), took = time.Duration(wire.integer(entry, "ms")) * time.Millisecond,
		}
		switch wire.str(entry, "kind") {
		case "read":
			step.kind = .Read
		case "edited":
			step.kind = .Edited
		case "created":
			step.kind = .Created
		case "ran":
			step.kind = .Ran
		case "more":
			row.unlisted = wire.integer(entry, "count")
			continue
		case:
			continue
		}
		step.what, step.diff = strings.clone(wire.str(entry, "what")), strings.clone(wire.str(entry, "diff"))
		append(&row.steps, step)
	}
}

@(private)
forget_steps :: proc(row: ^Row) {
	for step in row.steps {
		delete(step.what)
		delete(step.diff)
	}
	delete(row.steps)
	row.steps, row.unlisted = nil, 0
}

@(private)
changed_files :: proc(row: ^Row) -> bool {
	for step in row.steps {
		if step.kind == .Edited || step.kind == .Created {
			return true
		}
	}
	return false
}

// headed tells whether a call has a line of its own. One that says nothing but
// its code goes by what it did.
@(private)
headed :: proc(row: ^Row) -> bool {
	return row.noted || row.failed || row.cut || len(row.steps) == 0
}

@(private)
begins_with_note :: proc(arguments: string) -> bool {
	asked, _ := wire.parse(arguments, false, context.temp_allocator)
	for key in ([]string{"run", "define"}) {
		if source := strings.trim_space(wire.str(asked, key)); source != "" {
			return strings.has_prefix(source, "//")
		}
	}
	return false
}

// reason_of is the line of a failed call's result that says why.
@(private)
reason_of :: proc(row: ^Row) -> string {
	if !row.failed {
		return ""
	}
	text := row.result
	if at := strings.last_index(text, "\nERROR"); at >= 0 {
		text = text[at + 1:]
	}
	text = strings.trim_prefix(text, "ERROR: ")
	line, _, rest := strings.partition(text, "\n")
	if strings.has_suffix(line, ":") && strings.trim_space(rest) != "" {
		line, _, _ = strings.partition(strings.trim_space(rest), "\n")
	}
	return strings.trim_space(tabs(line))
}

// lay_steps lists what a call did, a file's changes on a card of their own.
// The first has the call's mark where the call has no line itself.
@(private)
lay_steps :: proc(row: ^Row, p: ^Palette, lines: ^[dynamic]Line, width: int, whole, named: bool) {
	LISTED, CHANGES :: 6, 10
	listed, left := 0, row.unlisted
	for step, i in row.steps {
		card := step.kind == .Edited || step.kind == .Created
		if !card {
			listed += 1
			if listed > LISTED && !whole {
				left += 1
				continue
			}
		}
		ground := p[.Card].bg if card else Color{}
		on :: proc(style: Style, ground: Color) -> Style {
			style := style
			style.bg = ground
			return style
		}
		verbs := [Step_Kind]string{.Read = "Read ", .Edited = "Edited ", .Created = "Created ", .Ran = "Ran "}
		verb := p[.Foreground]
		verb.bold = true
		spans := with(one("   " if named || i > 0 else " ✓ ", on(p[.Success], ground)), {verbs[step.kind], on(verb, ground)})
		tail := ""
		took := ""
		if step.took >= time.Second {
			took = fmt.aprintf(" · %s", span_of(step.took))
		}
		if step.exit_code != 0 {
			tail = fmt.aprintf(" exit %d", step.exit_code)
		}
		counts := width_of(tail) + width_of(took) + (14 if card else 0)
		// The row keeps its lines, and what fitted cuts is the frame's.
		what := strings.clone(fitted(tabs(step.what), max(width - spans_width(spans) - counts - 1, 8)))
		spans = with(spans, {what, on(p[.Foreground if card else .Muted], ground)})
		if tail != "" {
			spans = with(spans, {tail, on(p[.Danger], ground)})
		}
		if took != "" {
			spans = with(spans, {took, on(p[.Muted], ground)})
		}
		if step.added > 0 {
			spans = with(spans, {fmt.aprintf(" +%d", step.added), on(p[.Added], ground)})
		}
		if step.removed > 0 {
			spans = with(spans, {fmt.aprintf(" −%d", step.removed), on(p[.Removed], ground)})
		}
		if card && i > 0 {
			append(lines, Line{})
		}
		append(lines, Line{spans = spans, bg = ground})
		if card {
			lay_diff(step.diff, p, lines, width, max(int) if whole else CHANGES)
		}
	}
	if left > 0 {
		append(lines, Line{spans = one(fmt.aprintf("   +%d more", left), p[.Muted])})
	}
}

// lay_diff numbers a diff's lines and marks what differs in those that took
// another's place. Its form is organism.line_diff's.
@(private)
lay_diff :: proc(diff: string, p: ^Palette, lines: ^[dynamic]Line, width, most: int) {
	if diff == "" {
		return
	}
	texts := strings.split(strings.trim_suffix(diff, "\n"), "\n", context.temp_allocator)
	left, right := 0, 0
	shown := 0
	for text, i in texts {
		if strings.has_prefix(text, "@@ ") {
			fields := strings.fields(text, context.temp_allocator)
			left, _ = strconv.parse_int(strings.trim_prefix(fields[1], "-"), 10)
			right, _ = strconv.parse_int(strings.trim_prefix(fields[2], "+"), 10)
			if i > 0 && shown < most {
				append(lines, Line{spans = one("      ⋮", {fg = p[.Muted].fg, bg = p[.Card].bg}), bg = p[.Card].bg})
			}
			continue
		}
		sign := text[0]
		number := left if sign == '-' else right
		left += int(sign != '+')
		right += int(sign != '-')
		shown += 1
		if shown > most {
			continue
		}
		ground, word := p[.Card], p[.Card]
		mark := Style{fg = p[.Muted].fg}
		switch sign {
		case '+':
			ground, word, mark.fg = p[.Card_Added], p[.Word_Added], p[.Added].fg
		case '-':
			ground, word, mark.fg = p[.Card_Removed], p[.Word_Removed], p[.Removed].fg
		}
		mark.bg = ground.bg
		quiet := Style{fg = p[.Muted].fg, bg = ground.bg}
		first := with(one(fmt.aprintf(" %5d ", number), quiet), {fmt.aprintf("%s ", "−" if sign == '-' else text[:1]), mark})
		rest := one(strings.repeat(" ", spans_width(first)), ground)
		body := make([]Span, 3)
		from, to := differs(texts, i)
		body[0], body[1], body[2] = {tabs(text[1:][:from], 4), ground}, {tabs(text[1:][from:to], 4), word}, {tabs(text[1:][to:], 4), ground}
		for line in wrap(body, width - 1, first, rest) {
			made := line
			made.bg, made.gutter = ground.bg, spans_width(first)
			append(lines, made)
		}
	}
	if shown > most {
		append(lines, Line{spans = one(fmt.aprintf("       +%d lines (click to expand)", shown - most), {fg = p[.Muted].fg, bg = p[.Card].bg}), bg = p[.Card].bg})
	}
}

// differs is which bytes of a diff's line are not in the one it took the place
// of, or that took its. Lines go in pairs where as many came as went. Two that
// share too little are no pair, and nothing of them is marked.
@(private)
differs :: proc(texts: []string, at: int) -> (from, to: int) {
	sign := texts[at][0]
	if sign == ' ' {
		return
	}
	run :: proc(texts: []string, at: int, sign: u8, by: int) -> (n: int) {
		for i := at; i >= 0 && i < len(texts) && len(texts[i]) > 0 && texts[i][0] == sign; i += by {
			n += 1
		}
		return
	}
	first := at - run(texts, at, sign, -1) + 1
	size := run(texts, first, sign, 1)
	other := first + size if sign == '-' else first - size
	if other < 0 || run(texts, other, '+' if sign == '-' else '-', 1) != size {
		return
	}
	if sign == '+' && run(texts, first - 1, '-', -1) != size {
		return
	}
	own, its := texts[at][1:], texts[other + at - first][1:]
	head, tail := 0, 0
	for head < min(len(own), len(its)) && own[head] == its[head] {
		head += 1
	}
	for tail < min(len(own), len(its)) - head && own[len(own) - 1 - tail] == its[len(its) - 1 - tail] {
		tail += 1
	}
	shared := strings.trim_space(own[:head])
	if (len(shared) + tail) * 4 < max(len(own), len(its)) {
		return
	}
	from, to = head, len(own) - tail
	// Not within a character.
	for from > 0 && from < len(own) && own[from] & 0xC0 == 0x80 {
		from -= 1
	}
	for to < len(own) && own[to] & 0xC0 == 0x80 {
		to += 1
	}
	return
}
