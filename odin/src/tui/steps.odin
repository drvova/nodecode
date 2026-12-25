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
	// The person: what took is how long they did.
	Asked,
	// The plan as it stood then: `what` is a line for each step, `done` how many are.
	Planned,
}

Step :: struct {
	kind:           Step_Kind,
	// The file, or the command's first line.
	what, diff:     string,
	added, removed: int,
	exit_code:      int,
	done:           int,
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
	for name, kind in ([Step_Kind]string{.Read = "read", .Edited = "edit", .Created = "new file", .Ran = "command", .Asked = "question", .Planned = ""}) {
		if n := work.did[kind]; n > 0 && name != "" {
			fmt.sbprintf(&b, " · %d %s%s", n, name, "" if n == 1 else "s")
		}
	}
	return strings.to_string(b)
}

@(private)
read_steps :: proc(t: ^Transcript, row: ^Row, text: string) {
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
		case "asked":
			step.kind = .Asked
		case "plan":
			take_plan(t, entry)
			if len(t.plan.steps) > 0 {
				append(&row.steps, Step{kind = .Planned, what = strings.join(t.plan.steps[:], "\n"), done = t.plan.done})
			}
			continue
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

// waited is how long a call had the person think.
@(private)
waited :: proc(row: ^Row) -> (took: time.Duration) {
	for step in row.steps {
		took += step.took if step.kind == .Asked else 0
	}
	return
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

// A card is a frame that is being laid out.
@(private)
Card :: struct {
	lines: ^[dynamic]Line,
	width: int,
	rule:  Style,
	bg:    Color,
}

@(private)
card_edge :: proc(card: Card, at: Edge, label: []Span = nil) {
	append(card.lines, frame_edge(at, card.width, card.rule, label, card.bg))
}

@(private)
card_rows :: proc(card: Card, made: []Line) {
	for line in made {
		append(card.lines, frame_row(line, card.width, card.rule, card.bg))
	}
}

// apart leaves a row between what is there and what comes.
@(private)
apart :: proc(lines: ^[dynamic]Line) {
	if len(lines) > 0 {
		append(lines, Line{})
	}
}

// left_out says how many lines are not shown, and how to have them.
@(private)
left_out :: proc(t: ^Transcript, n: int, which := "more", hinted := true) -> []Line {
	made := make([]Line, 1)
	hint := fmt.tprintf(" ⟦%s: Expand⟧", t.expand) if hinted && t.expand != "" else ""
	made[0] = {spans = one(fmt.aprintf("… %d %s line%s%s", n, which, "" if n == 1 else "s", hint), t.palette[.Muted])}
	return made
}

// lay_call shows what a call did in the order it did it: what it read, the
// files it changed and the plan each by themselves, and the call in a frame
// where its first command was, or at the end. One that says nothing but its
// code, and ran nothing, goes by what it did.
@(private)
lay_call :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	whole := t.developer != row.turned
	framed := whole || row.noted || row.failed || row.cut || len(row.steps) == 0
	ran, changed := false, false
	for step, i in row.steps {
		switch step.kind {
		case .Read:
			if i == 0 || row.steps[i - 1].kind != .Read {
				lay_reads(t, row.steps[i:], lines, width, whole)
			}
		case .Edited, .Created:
			if !changed && !row.failed {
				changed, row.marked = true, len(lines)
			}
			lay_file(t, step, lines, width, whole)
		case .Planned:
			lay_todo(t, step, lines, width, whole)
		case .Asked:
			apart(lines)
			head := with(one(" ✓ ", t.palette[.Success]), {"Ask ", bold(t.palette[.Foreground])})
			said := make([]Span, 2)
			said[0] = {tabs(step.what), t.palette[.Foreground]}
			said[1] = {fmt.tprintf("  %s", span_of(step.took)), t.palette[.Muted]}
			append(lines, ..wrap(said, width - 1, head, one("   ", {})))
		case .Ran:
			if !ran {
				lay_run(t, row, lines, width, whole)
			}
			ran = true
		}
	}
	if framed && !ran {
		lay_run(t, row, lines, width, whole)
	}
	if row.unlisted > 0 {
		apart(lines)
		append(lines, Line{spans = one(fmt.aprintf(" … %d more steps", row.unlisted), t.palette[.Muted])})
	}
}

@(private)
bold :: proc(style: Style) -> Style {
	style := style
	style.bold = true
	return style
}

// lay_reads has the files read one after another: a row for one, a tree for
// more.
@(private)
lay_reads :: proc(t: ^Transcript, steps: []Step, lines: ^[dynamic]Line, width: int, whole: bool) {
	LISTED :: 8
	p := &t.palette
	apart(lines)
	count := 0
	for count < len(steps) && steps[count].kind == .Read {
		count += 1
	}
	place :: proc(head: []Span, path: string, width: int, p: ^Palette) -> Line {
		// The row keeps its lines, and what tail_of cuts is the frame's.
		name := strings.clone(tail_of(one_line(path), width - spans_width(head) - 1))
		at := strings.last_index_byte(name, '/') + 1
		return {spans = with(with(head, {name[:at], p[.Muted]}), {name[at:], p[.Tool]}), gutter = spans_width(head)}
	}
	if count == 1 {
		append(lines, place(with(one(" ✓ ", p[.Success]), {"Read ", bold(p[.Foreground])}), steps[0].what, width, p))
		return
	}
	append(lines, Line{spans = with(with(one(" ✓ ", p[.Success]), {"Read", bold(p[.Foreground])}), {fmt.aprintf(" (%d)", count), p[.Muted]})})
	shown := count if whole || count <= LISTED + 1 else LISTED
	for step, i in steps[:shown] {
		append(lines, place(one("   └─ " if i == count - 1 else "   ├─ ", p[.Muted]), step.what, width, p))
	}
	if shown < count {
		append(lines, Line{spans = one(fmt.aprintf("   └─ … %d more", count - shown), p[.Muted])})
	}
}

// lay_file is a file's changes on a card, or what was written of a new one.
@(private)
lay_file :: proc(t: ^Transcript, step: Step, lines: ^[dynamic]Line, width: int, whole: bool) {
	CHANGED, WRITTEN :: 40, 6
	p := &t.palette
	apart(lines)
	card := Card{lines, width, {fg = p[.Border].fg}, p[.Band].bg}
	fresh := step.kind == .Created
	muted := Style{fg = p[.Muted].fg}

	tail := make([dynamic]Span)
	if fresh {
		append(&tail, Span{fmt.aprintf(" · %d line%s", step.added, "" if step.added == 1 else "s"), muted})
	} else if step.added + step.removed > 0 {
		append(&tail, Span{" ⟦", muted})
		if step.added > 0 {
			append(&tail, Span{fmt.aprintf("+%d", step.added), {fg = p[.Added].fg}})
		}
		if step.added > 0 && step.removed > 0 {
			append(&tail, Span{"/", muted})
		}
		if step.removed > 0 {
			append(&tail, Span{fmt.aprintf("-%d", step.removed), {fg = p[.Removed].fg}})
		}
		append(&tail, Span{"⟧", muted})
	}
	accent := Style{fg = p[.Accent].fg}
	head := with(one("✎ Write" if fresh else "✎ Edit", accent), {": ", {fg = p[.Foreground].fg}})
	room := width - LEAD - 5 - spans_width(head) - spans_width(tail[:])
	label := make([dynamic]Span)
	append(&label, ..head)
	append(&label, Span{strings.clone(tail_of(one_line(step.what), max(room, 8))), accent})
	append(&label, ..tail[:])
	card_edge(card, .Top, label[:])

	diff := diff_lines(step.diff)
	language := step.what[strings.last_index_byte(step.what, '.') + 1:]
	digits := 3
	counted := 0
	for line in diff {
		digits = max(digits, len(fmt.tprint(line.number)) + 1)
		counted += int(line.sign == '+' || line.sign == '-')
	}
	// Those the log has not.
	lost := max(step.added + step.removed - counted, 0)
	made := make([dynamic]Line)
	most := max(int) if whole else WRITTEN if fresh else CHANGED
	shown, last := 0, 0
	for line in diff {
		if shown == most {
			break
		}
		shown += 1
		if fresh {
			number := one(fmt.aprintf("%*d ", digits, line.number), muted)
			comment := false
			append(&made, ..wrap(colored(tabs(line.text, 3), language, p, &comment), width - FRAMED, number, one(strings.repeat(" ", digits + 1), {})))
			for &row in made {
				row.gutter = digits + 1
			}
			continue
		}
		append(&made, ..lay_diff_line(line, p, width - FRAMED, language, digits, line.number == last))
		last = line.number
	}
	card_rows(card, made[:])
	if left := len(diff) - shown + lost; left > 0 {
		card_rows(card, left_out(t, left, hinted = !whole))
	}
	card_edge(card, .Bottom)
}

// lay_run is the frame of a call: its code where that is asked for or nothing
// else tells of it, the commands it ran, and what it printed.
@(private)
lay_run :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int, whole: bool) {
	WINDOW :: 20
	p := &t.palette
	apart(lines)
	if row.failed {
		row.marked = len(lines)
	}
	tone := Tone.Accent if !row.done else .Danger if row.failed && !row.cut else .Muted
	card := Card{lines, width, {fg = p[tone].fg}, {}}
	inner := width - FRAMED
	card_edge(card, .Top, one(strings.clone(one_line(row.title)), p[.Muted]) if row.noted else nil)

	code := make([dynamic]Line)
	if whole || len(row.steps) == 0 {
		asked, _ := wire.parse(strings.to_string(row.text), false, context.temp_allocator)
		titled := false
		// The title is of the first of these that there is.
		for key in ([]string{"run", "define"}) {
			source := strings.trim_space(wire.str(asked, key))
			if source != "" && !titled {
				titled = true
				if strings.has_prefix(source, "//") {
					_, _, rest := strings.partition(source, "\n")
					source = strings.trim_right_space(rest)
				}
			}
			if source == "" {
				continue
			}
			comment := false
			for text in strings.split(tabs(source, 4), "\n", context.temp_allocator) {
				append(&code, ..wrap(colored(text, "odin", p, &comment), inner))
			}
		}
		for key, value in wire.object(asked, "strings") {
			append(&code, Line{spans = one(fmt.aprintf("%s: %d characters", key, strings.rune_count(value.(string) or_else "")), p[.Muted])})
		}
	}
	if from := len(code) - WINDOW; from > 0 && !whole {
		card_rows(card, left_out(t, from, "earlier"))
		card_rows(card, code[from:])
	} else {
		card_rows(card, code[:])
	}

	exit_code, first := 0, true
	for step in row.steps {
		if step.kind != .Ran {
			continue
		}
		if first && len(code) > 0 {
			card_edge(card, .Divider, one("Commands", p[.Foreground]))
		}
		first = false
		comment := false
		said := make([dynamic]Span, context.temp_allocator)
		append(&said, ..colored(tabs(step.what), "sh", p, &comment))
		if step.took >= time.Second {
			append(&said, Span{fmt.tprintf("  %s", span_of(step.took)), p[.Muted]})
		}
		if step.exit_code != 0 {
			exit_code = step.exit_code
			append(&said, Span{fmt.tprintf("  exit %d", step.exit_code), p[.Danger]})
		}
		made := wrap(said[:], inner, one("× " if step.exit_code != 0 else "$ ", p[.Danger if step.exit_code != 0 else .Muted]), one("  ", {}))
		for &line in made {
			line.gutter = 2
		}
		card_rows(card, made)
	}

	if output := strings.trim_space(row.result); output != "" && output != "[done, nothing printed]" {
		card_edge(card, .Divider, one("Output", p[.Foreground]))
		made := make([dynamic]Line)
		// Where it says why it failed, which is shown whatever else is.
		why := -1
		for text in strings.split(tabs(output), "\n", context.temp_allocator) {
			if row.failed && strings.has_prefix(text, "ERROR") {
				why = len(made)
			}
			append(&made, ..wrap(one(text, p[.Danger if why >= 0 else .Muted]), inner))
		}
		from, to := 0, len(made)
		if !whole {
			from = max(to - WINDOW, 0)
			if why >= 0 {
				from = min(from, why)
			}
			to = min(from + WINDOW, to)
		}
		if from > 0 {
			card_rows(card, left_out(t, from, "earlier"))
		}
		card_rows(card, made[from:to])
		if to < len(made) {
			card_rows(card, left_out(t, len(made) - to, hinted = from == 0))
		}
	}

	foot := make([dynamic]Span)
	took := row.took if row.done else time.tick_since(row.began)
	if took >= 100 * time.Millisecond {
		append(&foot, Span{fmt.aprintf("⏱ %s", span_of(took)), p[.Muted]})
	}
	end: Span
	switch {
	case !row.done:
		end = {"running", p[.Muted]}
	case row.cut:
		end = {"■ stopped", p[.Muted]}
	case row.failed:
		end = {fmt.aprintf("✘ %d", exit_code) if exit_code != 0 else "✘ failed", p[.Danger]}
	}
	if end.text != "" {
		if len(foot) > 0 {
			append(&foot, Span{" · ", p[.Muted]})
		}
		append(&foot, end)
	}
	card_edge(card, .Bottom, foot[:])
}

// Diff_Line is a line of a diff: the one it was or is now, and which parts of it
// the line it changed places with has not.
@(private)
Diff_Line :: struct {
	// 0 is where lines between were left out.
	sign:    u8,
	number:  int,
	text:    string,
	changed: [][2]int,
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
			left, _ = strconv.parse_int(strings.trim_prefix(fields[1], "-"), 10)
			right, _ = strconv.parse_int(strings.trim_prefix(fields[2], "+"), 10)
			if i > 0 {
				append(&lines, Diff_Line{})
			}
			continue
		}
		made := Diff_Line{sign = text[0], number = left if text[0] == '-' else right, text = text[1:]}
		left += int(made.sign != '+')
		right += int(made.sign != '-')
		made.changed = differs(texts, i)
		append(&lines, made)
	}
	return lines[:]
}

// lay_diff_line numbers a line and marks what changed in it. `digits` is how
// wide its number is with the sign; a line `again` of the one before has none.
@(private)
lay_diff_line :: proc(line: Diff_Line, p: ^Palette, width: int, language := "", digits := 6, again := false) -> []Line {
	TAB :: 3
	muted := Style{fg = p[.Muted].fg}
	if line.sign == 0 {
		made := make([]Line, 1)
		made[0] = {spans = one(fmt.aprintf("%*s", digits + 1, "…"), muted)}
		made[0].gutter = digits + 1
		return made
	}
	style := p[.Added if line.sign == '+' else .Removed if line.sign == '-' else .Muted]
	style.bg = {}
	label := "" if again else fmt.tprint(line.number)
	if line.sign != ' ' {
		label = fmt.tprintf("%c%s", line.sign, label)
	}
	first := one(fmt.aprintf("%*s│", digits, label), style)
	rest := one(fmt.aprintf("%*s│", digits, ""), style)
	body := make([dynamic]Span, context.temp_allocator)
	indent := 0
	if line.sign == ' ' {
		comment := false
		for span in colored(tabs(line.text, TAB), language, p, &comment) {
			append(&body, Span{span.text, muted if span.style == p[.Foreground] else span.style})
		}
	} else {
		// What a changed line begins with is seen, so that it can be told what of it changed.
		at := 0
		b := strings.builder_make(context.temp_allocator)
		for ; at < len(line.text) && (line.text[at] == '\t' || line.text[at] == ' '); at += 1 {
			strings.write_string(&b, " → " if line.text[at] == '\t' else "·")
			indent += TAB if line.text[at] == '\t' else 1
		}
		append(&body, Span{strings.to_string(b), muted})
		put_part :: proc(body: ^[dynamic]Span, text: string, style: Style) {
			if text != "" {
				append(body, Span{tabs(text, TAB), style})
			}
		}
		word := Style{fg = p[.Canvas].bg, bg = style.fg}
		for part in line.changed {
			from, to := max(part[0], at), max(part[1], at)
			put_part(&body, line.text[at:from], style)
			put_part(&body, line.text[from:to], word)
			at = to
		}
		put_part(&body, line.text[at:], style)
	}
	made := wrap(body[:], width, first, rest)
	for &row, i in made {
		row.gutter = digits + 1
		row.marked = indent if i == 0 else 0
	}
	return made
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
		for i := at; i >= 0 && i < len(texts) && len(texts[i]) > 0 && texts[i][0] == sign; i += by {
			n += 1
		}
		return
	}
	first := at - run(texts, at, sign, -1) + 1
	size := run(texts, first, sign, 1)
	other := first + size if sign == '-' else first - size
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
