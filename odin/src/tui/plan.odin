package tui

import "../wire"
import "core:fmt"
import "core:strings"

// Plan is what the model says is to be done, and how far that has come. A
// finished one goes with the next prompt. An unfinished one is kept for the
// model to go on with, and is out of the way once PASSED prompts said nothing
// of it: the first may only steer it.
Plan :: struct {
	steps:   [dynamic]string,
	done:    int,
	prompts: int,
	shown:   bool,
}

@(private)
PASSED :: 2

// take_plan is told a plan's step, as organism.planned writes it. Without
// lines it is about the plan there is.
@(private)
take_plan :: proc(t: ^Transcript, entry: wire.Value) {
	if what := wire.str(entry, "what"); what != "" {
		forget_plan(t)
		for line in strings.split(what, "\n", context.temp_allocator) {
			append(&t.plan.steps, strings.clone(line))
		}
	}
	t.plan.done = clamp(wire.integer(entry, "done"), 0, len(t.plan.steps))
	t.plan.shown, t.plan.prompts = len(t.plan.steps) > 0, 0
}

@(private)
forget_plan :: proc(t: ^Transcript) {
	for step in t.plan.steps {
		delete(step)
	}
	clear(&t.plan.steps)
	t.plan.done, t.plan.prompts, t.plan.shown = 0, 0, false
}

// prompted is for a new prompt, which the plan may have nothing to do with.
@(private)
prompted :: proc(t: ^Transcript) {
	if t.plan.done == len(t.plan.steps) {
		forget_plan(t)
	}
	t.plan.prompts += 1
	if t.plan.prompts >= PASSED {
		t.plan.shown = false
	}
}

// todo_item is a step as omp lists it: done, under way or to come.
@(private)
todo_item :: proc(p: ^Palette, text: string, step, done, width: int) -> Span {
	// The row keeps its lines, and what fitted cuts is the frame's.
	said := strings.clone(fitted(fmt.tprintf("%s %s", "▣" if step < done else "☐", text), width))
	switch {
	case step < done:
		return {said, {fg = p[.Success].fg, struck = true}}
	case step == done:
		return {said, {fg = p[.Accent].fg, bold = true}}
	}
	return {said, {fg = p[.Muted].fg}}
}

// todo_window is which steps are listed where there is room for so many rows:
// the last that is done, and what is left. `more` are to come after those, and
// take a row to say so.
@(private)
todo_window :: proc(count, done, room: int) -> (first, end, more: int) {
	first = max(done - 1, 0) if done < count else max(count - room, 0)
	if room == 1 {
		first = min(done, count - 1)
	}
	end = min(first + room, count)
	if end < count && room > 1 {
		end -= 1
		more = count - end
	}
	return
}

// lay_todo is a change of the plan, as it stood then.
@(private)
lay_todo :: proc(t: ^Transcript, step: Step, lines: ^[dynamic]Line, width: int, whole: bool) {
	LISTED :: 9
	p := &t.palette
	apart(lines)
	card := Card{lines, width, {fg = p[.Border].fg}, {}}
	steps := strings.split(step.what, "\n", context.temp_allocator)
	head := with(one("☑ Todo", {fg = p[.Accent].fg}), {fmt.aprintf(" %d task%s", len(steps), "" if len(steps) == 1 else "s"), p[.Muted]})
	card_edge(card, .Top, head)
	first, end, more := todo_window(len(steps), step.done, LISTED)
	if whole {
		first, end, more = 0, len(steps), 0
	}
	made := make([dynamic]Line)
	for text, i in steps[first:end] {
		last := first + i == end - 1 && more == 0
		item := one("", {})
		item[0] = todo_item(p, text, first + i, step.done, max(int))
		listed := wrap(item, width - FRAMED, one("└─ " if last else "├─ ", p[.Muted]), one("     " if last else "│    ", p[.Muted]))
		for &line in listed {
			line.gutter = 5
		}
		append(&made, ..listed)
	}
	if more > 0 {
		append(&made, Line{spans = one(fmt.aprintf("└─ … %d more", more), p[.Muted])})
	}
	card_rows(card, made[:])
	card_edge(card, .Bottom)
}

// todo_lines is the plan as it stands over the prompt, on at most a third of
// the window's rows, or on one where that is too few for a tree. The rule at its
// side fills with what is done. It is the temp allocator's.
todo_lines :: proc(app: ^App, width: int) -> []Line {
	context.allocator = context.temp_allocator
	p, plan := &app.palette, &app.plan
	count := len(plan.steps)
	if !plan.shown || count == 0 {
		return nil
	}
	accent, muted := Style{fg = p[.Accent].fg}, Style{fg = p[.Muted].fg}
	title := one(" TODO", bold(accent))
	far := fmt.tprintf("%d/%d", plan.done, count)
	lines := make([dynamic]Line)
	room := app.screen.height / 3 - 3
	if room < 1 {
		spans := with(title, {fmt.tprintf(" %s · ", far), muted})
		now := min(plan.done, count - 1)
		append(&lines, Line{spans = with(spans, todo_item(p, plan.steps[now], now, plan.done, width - 1 - spans_width(spans)))})
		return lines[:]
	}
	append(&lines, Line{spans = title})
	first, end, more := todo_window(count, plan.done, room)
	TAIL :: "└─────"
	rows := end - first + int(more > 0)
	path := 1 + rows + width_of(TAIL)
	filled := clamp(plan.done * path / count, 1 if plan.done > 0 else 0, path if plan.done == count else path - 1)
	append(&lines, Line{spans = with(with(one("  ├─ ", accent if filled > 0 else muted), {"Tasks", bold(accent)}), {fmt.tprintf(" · %s", far), muted})})
	for i in 0 ..< rows {
		spans := with(one("  │  ", accent if i + 1 < filled else muted), {"└─ " if i == rows - 1 else "├─ ", muted})
		if first + i < end {
			spans = with(spans, todo_item(p, plan.steps[first + i], first + i, plan.done, width - 9))
		} else {
			spans = with(spans, {fmt.tprintf("… %d more", more), muted})
		}
		append(&lines, Line{spans = spans})
	}
	tail := max(filled - 1 - rows, 0)
	append(&lines, Line{spans = with(one(fmt.tprintf("  %s", columns(TAIL, 0, tail)), accent), {columns(TAIL, tail, 6), muted})})
	return lines[:]
}

@(private)
plan_mark :: proc(app: ^App, step: int) -> (mark: string, tone, text: Tone) {
	switch {
	case step < app.plan.done:
		return "✓", .Success, .Muted
	case step == app.plan.done:
		return "▸", .User if app.busy else .Muted, .Foreground
	}
	return "○", .Muted, .Chrome
}

// draw_plan_line is the plan where it has one row: what is under way, and how
// far that is.
@(private)
draw_plan_line :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	plan := &app.plan
	over := plan.done == len(plan.steps)
	end := x + width
	at := put(s, x, y, "✓" if over else "▸", p[.Success if over else .User if app.busy else .Muted], end)
	at = put(s, at, y, fmt.tprintf(" Plan %d of %d", min(plan.done + 1, len(plan.steps)), len(plan.steps)), p[.Muted], end)
	put(s, at, y, fitted(fmt.tprintf(" · %s", "done" if over else plan.steps[plan.done]), end - at), p[.Muted if over else .Foreground], end)
	append(&app.view.regions, Region{x, y, width, 1, .Plan, 0, {}})
}

// PANEL is the columns of the panel beside a conversation, where the window has
// them to spare.
@(private)
PANEL :: 38
@(private)
PANELLED :: 124

@(private)
has_panel :: proc(app: ^App) -> bool {
	return app.screen.width >= PANELLED && app.screen.height >= AIRY && !app.panel_hidden && !at_home(app)
}

// draw_panel says how full the context is, how far the plan has come, and what
// was changed. The first two keep their place whatever the last grows to.
@(private)
draw_panel :: proc(app: ^App, x, height: int) {
	s, p := &app.screen, &app.palette
	context.allocator = context.temp_allocator
	fill(s, x, 0, s.width - x, height, p[.Sheet_Rail].bg)
	left, end := x + 2, s.width - 2
	muted := Style{fg = p[.Muted].fg}
	heading :: proc(app: ^App, x, y, end: int, name: string, tail: []Span) {
		put(&app.screen, x, y, name, app.palette[.Title], end)
		draw_spans(app, end - spans_width(tail), y, end, tail)
	}

	y := 1
	tail := one(short_count(app.tokens), muted)
	if app.window > 0 {
		tail = one(fmt.tprintf("%s of %s", short_count(app.tokens), short_count(app.window)), muted)
	}
	heading(app, left, y, end, "Context", tail)
	y += 1
	if app.window > 0 {
		full := min(app.tokens * 100 / app.window, 999)
		color := p[.Danger if full >= 85 else .Warn if full >= 75 else .Success].fg
		wide := end - left
		filled := clamp(app.tokens * wide / app.window, 1 if app.tokens > 0 else 0, wide)
		put(s, left, y, strings.repeat("━", filled), {fg = color})
		put(s, left + filled, y, strings.repeat("─", wide - filled), {fg = p[.Muted].fg})
		y += 1
		said := fmt.tprintf("%d%% full", full)
		if full >= 75 {
			said = fmt.tprintf("%s, %s", said, "evicts next request" if full >= 85 else fmt.tprintf("evicts at %s", short_count(app.window * 85 / 100)))
		}
		put(s, left, y, said, {fg = color} if full >= 75 else muted, end)
	}
	if u := app.usage; u.cache_read > 0 {
		cache := fmt.tprintf("cache %s", hit_rate(u))
		put(s, end - width_of(cache), y, cache, muted)
	}
	y += 2

	if app.plan.shown && y + 4 < height {
		plan := &app.plan
		heading(app, left, y, end, "Plan", one(fmt.tprintf("%d of %d done", plan.done, len(plan.steps)), muted))
		append(&app.view.regions, Region{x, y, s.width - x, 1, .Plan, 0, {}})
		y += 1
		// What is under way is told whole, and is always in view.
		most := max((height - y) * 2 / 3, 3)
		first := clamp(plan.done - most / 2, 0, max(len(plan.steps) - most + 1, 0))
		last := min(y + most, height - 1)
		if first > 0 {
			put(s, left, y, fmt.tprintf("✓ %d before", first), muted)
			y += 1
		}
		for step, i in plan.steps[first:] {
			n := first + i
			mark, tone, text := plan_mark(app, n)
			style := Style{fg = p[text].fg, bold = n == plan.done}
			made := wrap(one(tabs(step), style), end - left, one(fmt.tprintf("%s ", mark), {fg = p[tone].fg}), one("  ", {}))
			if n != plan.done {
				made[0].spans = with(one(fmt.tprintf("%s ", mark), {fg = p[tone].fg}), {fitted(step, end - left - 2), style})
				made = made[:1]
			}
			if y + len(made) >= last && n < len(plan.steps) - 1 {
				put(s, left, y, fmt.tprintf("○ %d more", len(plan.steps) - n), muted)
				y += 1
				break
			}
			for line in made {
				if y < height {
					draw_spans(app, left, y, end, line.spans)
					append(&app.view.regions, Region{x, y, s.width - x, 1, .Plan, n, {}})
				}
				y += 1
			}
		}
		y += 1
	}

	files := files_of(&app.transcript)
	if len(files) == 0 || y + 2 > height {
		return
	}
	added, removed := 0, 0
	for file in files {
		added, removed = added + file.added, removed + file.removed
	}
	heading(app, left, y, end, "Changed", counted(p, added, removed))
	append(&app.view.regions, Region{x, y, s.width - x, 1, .Changed, 0, {}})
	y += 1
	room := height - 1 - y
	for file, i in files {
		if i == room - 1 && len(files) > room {
			put(s, left, y + i, fmt.tprintf("%d more", len(files) - i), muted)
			append(&app.view.regions, Region{x, y + i, s.width - x, 1, .Changed, i, {}})
			break
		}
		counts := counted(p, file.added, file.removed)
		at := end - spans_width(counts)
		put(s, left, y + i, tail_of(file.path, at - left), {fg = p[.Chrome].fg}, at)
		draw_spans(app, at, y + i, end, counts)
		append(&app.view.regions, Region{x, y + i, s.width - x, 1, .Changed, i, {}})
	}
}

@(private)
turn_panel :: proc(app: ^App) {
	if app.screen.width < PANELLED || app.screen.height < AIRY {
		notice(app, fmt.tprintf("the panel needs a window of %d by %d", PANELLED, AIRY))
		return
	}
	app.panel_hidden = !app.panel_hidden
}
