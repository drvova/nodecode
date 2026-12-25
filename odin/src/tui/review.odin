package tui

import "core:fmt"
import "core:mem/virtual"
import "core:strings"

// /review: what the session's turns changed, file by file and in the order it
// was done, as the host saw it. /plan: the steps of the plan. A comment stands under its line, and all of
// them go to the composer when the sheet closes, however it does.

@(private)
Review_Kind :: enum {
	File,
	// One edit of it, headed by what was asked.
	Change,
	Code,
	// Lines left out, or not kept.
	Gap,
	// One of a plan's; its text is that step's.
	Step,
}

@(private)
Review_Line :: struct {
	kind:           Review_Kind,
	file, turn:     int,
	code:           Diff_Line,
	text:           string,
	added, removed: int,
	note:           string,
}

@(private)
Review :: struct {
	using sheet: Sheet,
	files:       []string,
	lines:       []Review_Line,
	// Every change of the session, or those of the last turn that made any.
	whole:       bool,
	last_turn:   int,
	// The line stood on, by its place.
	chosen:      int,
	// The look is the comment on it.
	writing:     bool,
	// It is of the plan.
	plan:        bool,
}

@(private)
open_review :: proc(app: ^App, path := "") {
	close_dialog(app)
	v := new(Review)
	read_review(v, app.transcript.rows[:])
	if len(v.lines) == 0 {
		virtual.arena_destroy(&v.memory)
		free(v)
		notice(app, "nothing was changed in this session")
		return
	}
	app.dialog.kind, app.dialog.review = .Review, v
	stand_on_line(v, 0, 1)
	for line, i in v.lines {
		if path != "" && line.kind == .File && line.text == path {
			v.whole, v.chosen, v.top = true, i, i
		}
	}
}

@(private)
open_plan :: proc(app: ^App, step := 0) {
	close_dialog(app)
	if len(app.plan.steps) == 0 {
		notice(app, "there is no plan; ask for one")
		return
	}
	v := new(Review)
	context.allocator = virtual.arena_allocator(&v.memory)
	v.plan, v.whole = true, true
	v.lines = make([]Review_Line, len(app.plan.steps))
	for text, i in app.plan.steps {
		v.lines[i] = {kind = .Step, text = strings.clone(text)}
	}
	v.chosen = clamp(step, 0, len(v.lines) - 1)
	app.dialog.kind, app.dialog.review = .Review, v
}

@(private)
read_review :: proc(v: ^Review, rows: []^Row) {
	context.allocator = virtual.arena_allocator(&v.memory)
	Edit :: struct {
		step: Step,
		turn: int,
		asked: string,
	}
	files := make([dynamic]string)
	edits := make([dynamic][dynamic]Edit, context.temp_allocator)
	turn, asked := 0, ""
	for row in rows {
		if row.kind == .User {
			turn += 1
			asked = strings.clone(one_line(strings.to_string(row.text)))
		}
		if row.kind != .Call {
			continue
		}
		for step in row.steps {
			if step.kind != .Edited && step.kind != .Created {
				continue
			}
			at := -1
			for file, i in files {
				at = i if file == step.what else at
			}
			if at < 0 {
				at = len(files)
				append(&files, strings.clone(step.what))
				append(&edits, make([dynamic]Edit, context.temp_allocator))
			}
			append(&edits[at], Edit{step, turn, asked})
			v.last_turn = turn
		}
	}
	lines := make([dynamic]Review_Line)
	for file, i in files {
		// A file's own line goes with the last change of it.
		append(&lines, Review_Line{kind = .File, file = i, turn = edits[i][len(edits[i]) - 1].turn, text = file})
		for edit in edits[i] {
			about := Review_Line{kind = .Change, file = i, turn = edit.turn, added = edit.step.added, removed = edit.step.removed}
			about.text = edit.asked if edit.step.kind == .Edited else fmt.aprintf("new file · %s", edit.asked) if edit.asked != "" else "new file"
			append(&lines, about)
			kept := 0
			for code in diff_lines(strings.clone(edit.step.diff)) {
				append(&lines, Review_Line{kind = .Code if code.sign != 0 else .Gap, file = i, turn = edit.turn, code = code})
				kept += int(code.sign == '+' || code.sign == '-')
			}
			if left := edit.step.added + edit.step.removed - kept; left > 0 {
				append(&lines, Review_Line{kind = .Gap, file = i, turn = edit.turn, text = fmt.aprintf("%d more changed line%s: the log keeps the first of a long change", left, "" if left == 1 else "s")})
			}
		}
	}
	v.files, v.lines = files[:], lines[:]
}

// close_review leaves the comments in the composer, under what was typed there.
@(private)
close_review :: proc(app: ^App) {
	v := app.dialog.review
	if draft := review_draft(v); draft != "" {
		e := &app.editor
		e.at = len(e.text)
		if len(e.text) > 0 {
			insert(e, "\n\n")
		}
		insert(e, draft)
		changed(app)
		app.quiet = true
	}
	for line in v.lines {
		delete(line.note)
	}
	virtual.arena_destroy(&v.memory)
	free(v)
	app.dialog.review = nil
}

// review_draft is the comments as the model is to read them, or nothing.
@(private)
review_draft :: proc(v: ^Review) -> string {
	b := strings.builder_make(context.temp_allocator)
	for line, i in v.lines {
		if line.note == "" {
			continue
		}
		strings.write_string(&b, ("My comments on your plan:\n" if v.plan else "My comments on your changes:\n") if strings.builder_len(b) == 0 else "\n")
		if v.plan {
			fmt.sbprintf(&b, "- step %d, `%s`: %s", i + 1, line.text, line.note)
			continue
		}
		file := v.files[line.file]
		if line.kind == .File {
			fmt.sbprintf(&b, "- %s: %s", file, line.note)
			continue
		}
		// The number of a line that is gone is the one it had.
		fmt.sbprintf(&b, "- %s:%d%s `%s`: %s", file, line.code.number, " (removed)" if line.code.sign == '-' else "", strings.trim_space(line.code.text), line.note)
	}
	return strings.to_string(b)
}

@(private)
in_review :: proc(v: ^Review, line: Review_Line) -> bool {
	return v.whole || line.turn == v.last_turn
}

// stand_on_line stands on the first line at or past a place that can be
// commented on, going by a step. Without one it stays.
@(private)
stand_on_line :: proc(v: ^Review, from, step: int) -> bool {
	for at := from; at >= 0 && at < len(v.lines); at += step {
		if line := v.lines[at]; (line.kind == .File || line.kind == .Code || line.kind == .Step) && in_review(v, line) {
			v.chosen = at
			return true
		}
	}
	return false
}

@(private)
review_move :: proc(app: ^App, by: int) {
	v := app.dialog.review
	if v.writing {
		return
	}
	step := 1 if by > 0 else -1
	for _ in 0 ..< min(abs(by), len(v.lines)) {
		if !stand_on_line(v, v.chosen + step, step) {
			break
		}
	}
}

// review_file goes to the file before or after. Before, that is first the top
// of the one stood in.
@(private)
review_file :: proc(v: ^Review, step: int) {
	for at := v.chosen + step; at >= 0 && at < len(v.lines); at += step {
		if v.lines[at].kind == .File && in_review(v, v.lines[at]) {
			v.chosen = at
			return
		}
	}
}

@(private)
review_scope :: proc(v: ^Review, whole: bool) {
	if v.plan {
		return
	}
	v.whole = whole
	if !in_review(v, v.lines[v.chosen]) {
		stand_on_line(v, 0, 1)
	}
}

@(private)
write_note :: proc(app: ^App) {
	v := app.dialog.review
	v.writing = true
	set_text(&app.dialog.look, v.lines[v.chosen].note)
}

@(private)
review_key :: proc(app: ^App, key: Key) {
	v := app.dialog.review
	if v.writing {
		#partial switch key.code {
		case .Enter:
			keep(&v.lines[v.chosen].note, strings.trim_space(said(&app.dialog.look)))
			fallthrough
		case .Escape:
			v.writing = false
			empty(&app.dialog.look)
		case .Up, .Down, .Tab:
		case:
			edit(&app.dialog.look, key)
		}
		return
	}
	page := max(app.dialog.rows - 2, 1)
	#partial switch key.code {
	case .Escape:
		close_dialog(app)
	case .Enter:
		write_note(app)
	case .Delete, .Backspace:
		keep(&v.lines[v.chosen].note, "")
	case .Tab:
		review_scope(v, !v.whole)
	case .Up:
		review_move(app, -1)
	case .Down:
		review_move(app, 1)
	case .Left:
		review_file(v, -1)
	case .Right:
		review_file(v, 1)
	case .Page_Up:
		review_move(app, -page)
	case .Page_Down:
		review_move(app, page)
	case .Home:
		stand_on_line(v, 0, 1)
	case .End:
		stand_on_line(v, len(v.lines) - 1, -1)
	case .Rune:
		if is(&app.keys, key, .Review) {
			close_dialog(app)
		}
	}
}

// review_click is a click on a tab, a file, or a line: again, it comments.
@(private)
review_click :: proc(app: ^App, r: Region) {
	v := app.dialog.review
	if v.writing {
		return
	}
	#partial switch r.target {
	case .Tab:
		review_scope(v, r.n == 1)
	case .Option:
		v.chosen = r.n
	case .Dialog_Row:
		if v.chosen == r.n {
			write_note(app)
		} else {
			v.chosen = r.n
		}
	}
}

// Tally is what of a file is in view, or of them all.
@(private)
Tally :: struct {
	files, added, removed, notes: int,
}

@(private)
tally :: proc(v: ^Review, whole: bool, file := -1) -> (t: Tally) {
	for line in v.lines {
		if !whole && line.turn != v.last_turn || file >= 0 && line.file != file {
			continue
		}
		t.files += int(line.kind == .File)
		t.added += line.added
		t.removed += line.removed
		t.notes += int(line.note != "")
	}
	return
}

@(private)
counted :: proc(p: ^Palette, added, removed: int) -> []Span {
	spans := make([dynamic]Span, context.temp_allocator)
	if added > 0 {
		append(&spans, Span{fmt.tprintf(" +%d", added), {fg = p[.Added].fg}})
	}
	if removed > 0 {
		append(&spans, Span{fmt.tprintf(" −%d", removed), {fg = p[.Removed].fg}})
	}
	return spans[:]
}

@(private)
draw_review :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	context.allocator = context.temp_allocator
	b: Box
	rail: int
	if v.plan {
		b, rail = draw_sheet_ground(app, 96, max(len(v.lines) + 15, 22))
	} else {
		b, rail = draw_sheet_ground(app, 180, 70, proc(width: int) -> int {return 32 if width >= 100 else 0})
	}
	if rail > 0 {
		draw_review_files(app, b, rail)
	}
	pad := 2
	x := b.x + rail + pad
	end := b.x + b.width - pad
	at := x
	if v.plan {
		at = put(s, at, b.title, "Plan", p[.Title])
		put(s, at, b.title, fmt.tprintf(" · %d of %d done", app.plan.done, len(app.plan.steps)), {fg = p[.Muted].fg}, end)
	}
	for name, i in ([2]string{"Last turn", "Whole session"}) {
		if v.plan {
			break
		}
		text := fmt.tprintf(" %s  %d ", name, tally(v, i == 1).files)
		from := at
		at = put(s, at, b.title, text, p[.Tab if v.whole == (i == 1) else .Key_Chip], end)
		append(&app.view.regions, Region{from, b.title, at - from, 1, .Tab, i, {}})
		at += 1
	}
	sum := tally(v, v.whole)
	if spans := counted(p, sum.added, sum.removed); at + spans_width(spans) < end {
		draw_spans(app, end - spans_width(spans), b.title, end, spans)
	}

	y := b.title + 2
	foot := 4 if v.writing else 1
	rows := max(b.keys - foot - y, 1)
	app.dialog.rows = rows
	draw_review_lines(app, x, y, end - x, rows)

	if v.writing {
		line := v.lines[v.chosen]
		place := fmt.tprintf("step %d", v.chosen + 1) if v.plan else v.files[line.file] if line.kind == .File else fmt.tprintf("%s:%d", v.files[line.file], line.code.number)
		put(s, x, b.keys - 3, fitted(fmt.tprintf("Comment on %s", place), end - x), {fg = p[.Dialog_Accent].fg})
		draw_search(app, x + 1, b.keys - 2, end - x - 2, "What should be otherwise?" if v.plan else "What should change here?")
		draw_keys(app, x, b.keys, end, {{"enter", "keep it"}, {"esc", "back"}})
		return
	}
	s.cursor_x, s.cursor_y = -1, -1
	keys := make([dynamic][2]string)
	append(&keys, [2]string{"enter", "comment" if v.lines[v.chosen].note == "" else "change comment"})
	append(&keys, [2]string{"esc", "close" if sum.notes == 0 && tally(v, true).notes == 0 else "comments to the message"})
	if v.lines[v.chosen].note != "" {
		append(&keys, [2]string{"del", "drop it"})
	}
	if v.plan {
		append(&keys, [2]string{"↑↓", "step"})
	} else {
		append(&keys, [2]string{"↑↓", "line"}, [2]string{"←→", "file"}, [2]string{"tab", "last turn" if v.whole else "whole session"})
	}
	draw_keys(app, x, b.keys, end, keys[:])
}

@(private)
draw_review_files :: proc(app: ^App, b: Box, rail: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	x, end := b.x + 2, b.x + rail - 1
	put(s, x, b.title, "Changes", p[.Title])
	y := b.title + 2
	rows := b.keys - y
	seen := make([dynamic]int, context.temp_allocator)
	at := 0
	for line, i in v.lines {
		if line.kind == .File && in_review(v, line) {
			at = len(seen) if line.file <= v.lines[v.chosen].file else at
			append(&seen, i)
		}
	}
	top := clamp(at - rows / 2, 0, max(len(seen) - rows, 0))
	for n, i in seen[top:min(top + rows, len(seen))] {
		line := v.lines[n]
		here := line.file == v.lines[v.chosen].file
		if here {
			fill(s, b.x, y + i, rail, 1, p[.Sheet_Focus].bg)
			put(s, b.x, y + i, "▌", {fg = p[.Dialog_Accent].fg})
		}
		sum := tally(v, v.whole, line.file)
		spans := counted(p, sum.added, sum.removed)
		if sum.notes > 0 {
			spans = with(spans, {fmt.tprintf(" ✎%d", sum.notes), {fg = p[.Dialog_Accent].fg}})
		}
		tail := end - spans_width(spans)
		put(s, x, y + i, tail_of(line.text, tail - x), {fg = p[.Foreground if here else .Chrome].fg, bold = here}, tail)
		draw_spans(app, tail, y + i, end, spans)
		append(&app.view.regions, Region{b.x, y + i, rail, 1, .Option, n, {}})
	}
	draw_more(app, end, y, rows, top, len(seen))
}

// review_rows is a line as it is drawn. Only the one stood on is told whole:
// each of the others has one row, and one for its comment.
@(private)
review_rows :: proc(app: ^App, n, width: int) -> []Line {
	p, v := &app.palette, app.dialog.review
	context.allocator = context.temp_allocator
	line := v.lines[n]
	here := n == v.chosen
	rows := make([dynamic]Line)
	muted := Style{fg = p[.Muted].fg}
	switch line.kind {
	case .File:
		if n > 0 {
			append(&rows, Line{})
		}
		append(&rows, Line{spans = one(tail_of(line.text, width - 2), {fg = p[.Dialog_Accent if here else .Title].fg, bold = true})})
	case .Change:
		spans := counted(p, line.added, line.removed)
		append(&rows, Line{spans = with(spans, {fitted(fmt.tprintf("  %s", line.text), width - spans_width(spans) - 1), muted})})
	case .Gap:
		if line.text == "" {
			append(&rows, ..lay_diff_line(line.code, p, width))
		} else {
			append(&rows, Line{spans = one(fitted(fmt.tprintf("       … %s", line.text), width - 1), muted)})
		}
	case .Step:
		mark, tone, text := plan_mark(app, n)
		head := with(one(fmt.tprintf("  %s ", mark), {fg = p[tone].fg}), {fmt.tprintf("%2d  ", n + 1), muted})
		append(&rows, ..wrap(one(tabs(line.text), {fg = p[text].fg, bold = here}), width - 1, head, one(strings.repeat(" ", spans_width(head)), {})))
	case .Code:
		made := lay_diff_line(line.code, p, width)
		if !here && len(made) > 1 {
			made[0].spans = with(made[0].spans, {"…", {fg = p[.Muted].fg, bg = made[0].bg}})
			made = made[:1]
		} else if here {
			made[0].spans[0].style.fg, made[0].spans[0].style.bold = p[.Dialog_Accent].fg, true
		}
		append(&rows, ..made)
	}
	if line.note != "" {
		style := Style{fg = p[.Foreground].fg, bg = p[.Sheet_Ask].bg}
		head := one("     ✎  ", {fg = p[.Dialog_Accent].fg, bg = p[.Sheet_Ask].bg})
		made := wrap(one(tabs(line.note), style), width - 1, head, one("        ", style))
		for &row in made {
			row.bg = p[.Sheet_Ask].bg
		}
		append(&rows, ..(made if here else made[:1]))
	}
	return rows[:]
}

@(private)
draw_review_lines :: proc(app: ^App, x, y, width, rows: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	// The heading over the one stood on comes with it, where that is near.
	v.top = min(v.top, max(v.chosen - 2, 0))
	taken := 0
	for n := v.chosen; n >= v.top; n -= 1 {
		if !in_review(v, v.lines[n]) {
			continue
		}
		if taken += len(review_rows(app, n, width)); taken > rows && n < v.chosen {
			v.top = n + 1
			break
		}
	}
	row, shown := 0, v.top
	for n in v.top ..< len(v.lines) {
		if !in_review(v, v.lines[n]) {
			continue
		}
		made := review_rows(app, n, width)
		// A file at the top needs no room over it.
		if row == 0 && len(made) > 1 && v.lines[n].kind == .File && len(made[0].spans) == 0 {
			made = made[1:]
		}
		if row >= rows {
			break
		}
		from := row
		for line in made {
			if row >= rows {
				break
			}
			if line.bg.set {
				fill(s, x, y + row, width, 1, line.bg)
			}
			draw_spans(app, x, y + row, x + width, line.spans)
			row += 1
		}
		if n == v.chosen {
			for i in from ..< row {
				put(s, x - 1, y + i, "▌", {fg = p[.Dialog_Accent].fg})
			}
		}
		if kind := v.lines[n].kind; kind == .File || kind == .Code || kind == .Step {
			append(&app.view.regions, Region{x - 1, y + from, width + 1, row - from, .Dialog_Row, n, {}})
		}
		shown = n
	}
	draw_more(app, x + width, y, rows, v.top, v.top + rows + int(shown < len(v.lines) - 1))
}
