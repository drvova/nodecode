package tui

import "../engine"
import "../wire"
import "core:fmt"
import "core:slice"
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
	// Of the last that failed.
	why:           string,
}

@(private)
count :: proc(work: ^Work, row: ^Row) {
	work.calls += 1
	work.failed += int(row.failed)
	if row.why != "" {
		work.why = row.why
	}
	for step in row.steps {
		work.did[step.kind] += 1
	}
}

// told_steps is how many calls another program made, which are told only among
// its thoughts.
@(private)
told_steps :: proc(thought: string) -> (count: int) {
	rest := thought
	for line in strings.split_lines_iterator(&rest) {
		count += int(strings.has_prefix(line, engine.STEP))
	}
	return
}

@(private)
steps_of :: proc(work: Work) -> string {
	return fmt.tprintf("%d step%s", work.calls, "" if work.calls == 1 else "s")
}

@(private)
said_of :: proc(work: Work) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, steps_of(work))
	for name, kind in ([Step_Kind]string{.Read = "read", .Edited = "edit", .Created = "new file", .Ran = "command", .Asked = "question", .Planned = ""}) {
		if n := work.did[kind]; n > 0 && name != "" {
			fmt.sbprintf(&b, " · %d %s%s", n, name, "" if n == 1 else "s")
		}
	}
	return strings.to_string(b)
}

// TELLING is the columns below which why a call failed would tell nothing.
@(private)
TELLING :: 14

// error_line is which line of what a failed call gave says why, or -1: the last
// one that begins so, for its own output may have such lines before.
@(private)
error_line :: proc(texts: []string) -> int {
	#reverse for text, i in texts {
		if strings.has_prefix(text, "ERROR") {
			return i
		}
	}
	return -1
}

// why_of is that line without its beginning. Where it only leads up to what a
// compiler or a traceback says, it is the first line of that which names an error.
@(private)
why_of :: proc(output: string) -> string {
	texts := strings.split(output, "\n", context.temp_allocator)
	at := error_line(texts)
	if at < 0 {
		return ""
	}
	why := strings.trim_space(strings.trim_left(texts[at][len("ERROR"):], ":, "))
	if strings.has_suffix(why, ":") {
		below := ""
		for text in texts[at + 1:] {
			// What stands further in is code, or where it is.
			if strings.trim_space(text) == "" || text[0] == ' ' || text[0] == '\t' {
				continue
			}
			if strings.contains(text, "rror: ") {
				below = text
				break
			}
			below = below if below != "" else text
		}
		why = below if below != "" else why[:len(why) - 1]
	}
	// Where in the code of the call it was is told on its card.
	if strings.has_prefix(why, "run.odin(") {
		if _, _, rest := strings.partition(why, ") "); rest != "" {
			why = rest
		}
	}
	return one_line(strings.trim_prefix(why, "Error: "))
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

// A card is a block that is being laid out: an edge at its left, whose colour
// says how it stands, and what it holds beside that.
@(private)
Card :: struct {
	lines: ^[dynamic]Line,
	width: int,
	edge:  Style,
}

// EDGED is what the edge takes of the width, with the column at the right that
// nothing stands in.
@(private)
EDGED :: 3

@(private)
card_rows :: proc(card: Card, made: []Line) {
	for line in made {
		line := line
		line.spans = slice.concatenate([][]Span{one("│ ", card.edge), line.spans})
		line.gutter += 2
		append(card.lines, line)
	}
}

// card_head is what a card says of itself, or of a part of it.
@(private)
card_head :: proc(card: Card, said: []Span) {
	card_rows(card, wrap(said, card.width - EDGED, nil, one("  ", {})))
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
	hint := fmt.tprintf(" · %s shows all", t.expand) if hinted && t.expand != "" else ""
	made[0] = {spans = one(fmt.aprintf("… %d %s line%s%s", n, which, "" if n == 1 else "s", hint), t.palette[.Muted])}
	return made
}

// lay_call shows what a call did in the order it did it: what it read, the
// files it changed and the plan each by themselves, and the call on a card
// where its first command was, or at the end. One that says nothing but its
// code, and ran nothing, goes by what it did.
@(private)
lay_call :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	whole := t.developer != row.turned
	framed := whole || row.noted || row.failed || row.cut || len(row.steps) == 0
	ran := false
	for step, i in row.steps {
		switch step.kind {
		case .Read:
			if i == 0 || row.steps[i - 1].kind != .Read {
				lay_reads(t, row.steps[i:], lines, width, whole)
			}
		case .Edited, .Created:
			lay_file(t, step, lines, width, whole)
		case .Planned:
			lay_todo(t, step, lines, width, whole)
		case .Asked:
			apart(lines)
			head := with(one(" ✓ ", t.palette[.Success]), {"Asked ", bold(t.palette[.Foreground])})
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

// lay_reads has the files read one after another: a row for one, a list
// for more.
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
		// The row keeps its lines, and what tail_of cuts is the temp allocator's.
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
	for step in steps[:shown] {
		append(lines, place(one("   ", {}), step.what, width, p))
	}
	if shown < count {
		append(lines, Line{spans = one(fmt.aprintf("   … %d more", count - shown), p[.Muted])})
	}
}

// lay_file is a file's changes on a card, or what was written of a new one.
@(private)
lay_file :: proc(t: ^Transcript, step: Step, lines: ^[dynamic]Line, width: int, whole: bool) {
	CHANGED, WRITTEN :: 40, 6
	p := &t.palette
	apart(lines)
	card := Card{lines, width, p[.Border]}
	fresh := step.kind == .Created
	muted := Style{fg = p[.Muted].fg}

	tail := make([dynamic]Span)
	if step.added > 0 {
		append(&tail, Span{fmt.aprintf(" +%d", step.added), {fg = p[.Added].fg}})
	}
	if step.removed > 0 {
		append(&tail, Span{fmt.aprintf(" −%d", step.removed), {fg = p[.Removed].fg}})
	}
	head := with(one("✓ ", p[.Success]), {"Created " if fresh else "Edited ", bold(p[.Foreground])})
	room := width - EDGED - spans_width(head) - spans_width(tail[:])
	head = with(head, {strings.clone(tail_of(one_line(step.what), max(room, 8))), p[.Tool]})
	card_head(card, slice.concatenate([][]Span{head, tail[:]}))

	diff := diff_lines(step.diff)
	language := step.what[strings.last_index_byte(step.what, '.') + 1:]
	digits := 3
	counted := 0
	for line in diff {
		digits = max(digits, len(fmt.tprint(line.number)) + 1) if line.sign != 0 else digits
		counted += int(line.sign == '+' || line.sign == '-')
	}
	// Those the log has not.
	lost := max(step.added + step.removed - counted, 0)
	made := make([dynamic]Line)
	most := max(int) if whole else WRITTEN if fresh else CHANGED
	shown := 0
	for line in diff {
		if shown == most {
			break
		}
		shown += 1
		if fresh {
			number := one(fmt.aprintf("%*d ", digits, line.number), muted)
			comment := false
			append(&made, ..wrap(colored(tabs(line.text, 4), language, p, &comment), width - EDGED, number, one(strings.repeat(" ", digits + 1), {})))
			for &row in made {
				row.gutter = digits + 1
			}
			continue
		}
		append(&made, ..lay_diff_line(line, p, width - EDGED, language, digits))
	}
	card_rows(card, made[:])
	if left := len(diff) - shown + lost; left > 0 {
		card_rows(card, left_out(t, left, hinted = !whole))
	}
}

// lay_run is the card of a call: its code where that is asked for or nothing
// else tells of it, the commands it ran, and what it printed.
@(private)
lay_run :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int, whole: bool) {
	WINDOW :: 20
	p := &t.palette
	apart(lines)
	tone := Tone.Accent if !row.done else .Danger if row.failed && !row.cut else .Muted
	card := Card{lines, width, {fg = p[tone].fg}}
	inner := width - EDGED
	head := one("● " if !row.done else "■ " if row.cut else "✕ " if row.failed else "✓ ", p[.Success if tone == .Muted && !row.cut else tone])
	head = with(head, {strings.clone(one_line(row.title)) if row.noted else "Code", bold(p[.Foreground])})
	if !row.done || row.cut || row.failed {
		head = with(head, {" running" if !row.done else " stopped" if row.cut else " failed", p[tone]})
	}
	if took := row.took if row.done else time.tick_since(row.began); took >= 100 * time.Millisecond {
		head = with(head, {fmt.aprintf(" · %s", span_of(took)), p[.Muted]})
	}
	card_head(card, head)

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

	first := true
	for step in row.steps {
		if step.kind != .Ran {
			continue
		}
		if first && len(code) > 0 {
			card_rows(card, []Line{{}})
		}
		first = false
		comment := false
		said := make([dynamic]Span, context.temp_allocator)
		append(&said, ..colored(tabs(step.what), "sh", p, &comment))
		if step.took >= time.Second {
			append(&said, Span{fmt.tprintf("  %s", span_of(step.took)), p[.Muted]})
		}
		if step.exit_code != 0 {
			append(&said, Span{fmt.tprintf("  exit %d", step.exit_code), p[.Danger]})
		}
		made := wrap(said[:], inner, one("✕ " if step.exit_code != 0 else "$ ", p[.Danger if step.exit_code != 0 else .Muted]), one("  ", {}))
		for &line in made {
			line.gutter = 2
		}
		card_rows(card, made)
	}

	if output := strings.trim_space(row.result); output != "" && output != "[done, nothing printed]" {
		card_rows(card, []Line{{}})
		made := make([dynamic]Line)
		// Where it says why it failed, which is shown whatever else is.
		why := -1
		texts := strings.split(tabs(output), "\n", context.temp_allocator)
		telling := error_line(texts) if row.failed else -1
		for text, i in texts {
			if i == telling {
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
}

// Diff_Line is a line of a diff: the one it was or is now, and which parts of it
// the line it changed places with has not.
@(private)
Diff_Line :: struct {
	// 0 is where lines between were left out, and the number how many.
	sign:    u8,
	number:  int,
	text:    string,
	changed: [][2]int,
	// Of a new file, where a ground under every line would tell nothing.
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
		made := Diff_Line{sign = text[0], number = left if text[0] == '-' else right, text = text[1:]}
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
			append(&body, Span{span.text, muted if span.style == p[.Foreground] else span.style})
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
