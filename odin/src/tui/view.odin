package tui

import "../home"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

// What a click does, where it is no more than a row of something.
@(private)
Target :: enum {
	None,
	Suggestion,
	Dialog_Row,
	Press,
	Models,
	Effort,
	Sessions,
	Scrollbar,
}

@(private)
Region :: struct {
	x, y, width, height: int,
	target:              Target,
	n:                   int,
	key:                 Key,
}

@(private)
Spot :: struct {
	// A line of the transcript, and a column.
	line, column: int,
}

// View is where things stand, as last drawn.
View :: struct {
	// The transcript's place, and how many lines it has.
	x, y, width, height, total: int,
	first:                      int,
	draft_width:                int,
	regions:                    [dynamic]Region,

	// The mouse went down at `from`, and is or was at `to`.
	pressed, selected:          bool,
	from, to:                   Spot,
	bar:                        bool,
}

@(private)
SPINNER := []string{"⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"}

@(private)
draw :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, &app.view
	clear(&v.regions)
	clear_screen(s, p[.Background].bg)
	width, height := s.width, s.height
	roomy := height >= 20
	margin := 2 if width >= 60 else 0
	x, inner := margin, width - 2 * margin

	header := 1 if roomy else 0
	draw_header(app, x + 1, header, inner - 1)
	top := header + (2 if roomy else 1)

	bottom := height
	if height >= 12 {
		bottom -= 2 if roomy else 1
		draw_footer(app, x + 1, bottom, inner - 1)
		if app.status != "" {
			bottom -= 1
			put(s, x + 1, bottom, fitted(app.status, inner - 2), p[.Muted])
		}
		bottom -= 1 if roomy else 0
	}
	// The line above the composer: what the turn does, and what there is to say.
	lane: int
	if app.dialog.kind != .None {
		lane = draw_dialog(app, x, top, inner, bottom) - 1
	} else {
		lane = draw_composer(app, x, top, inner, bottom, roomy) - 1
	}
	for i := len(app.queue) - 1; i >= 0 && lane > top + 3; i -= 1 {
		queued := app.queue[i]
		text, _, _ := strings.partition(queued.text, "\n")
		at := put(s, x + 1, lane, "↳ ", p[.Muted])
		at = put(s, at, lane, "steers  " if queued.steer else "next  ", p[.Strong])
		put(s, at, lane, fitted(text, x + inner - at - 1), p[.Muted])
		lane -= 1
	}
	draw_lane(app, x + 1, lane, inner - 2)
	draw_transcript(app, x, top, inner, max(lane - top - (1 if roomy else 0), 1))
	if app.dialog.kind == .None {
		draw_suggestions(app, x, top, inner, lane + 1 + len(app.queue))
	}
}

@(private)
draw_header :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	parts := make([dynamic]string, context.temp_allocator)
	if app.window > 0 {
		append(&parts, fmt.tprintf("%.1f%%/%s", f64(app.tokens) * 100 / f64(app.window), short_count(app.window)))
		if app.tokens * 100 >= app.window * 75 {
			at := app.window * 85 / 100
			append(&parts, fmt.tprintf("evicts at %s", short_count(at)) if app.tokens < at else "evicts next request")
		}
	} else if app.tokens > 0 {
		append(&parts, fmt.tprintf("ctx %s", short_count(app.tokens)))
	}
	u := app.usage
	input := u.input + u.cache_read + u.cache_write
	if input > 0 {
		cache := fmt.tprintf("cache %.1f%%", f64(u.cache_read) * 100 / f64(input))
		if app.developer {
			append(&parts, fmt.tprintf("↑ %s (%s)", short_count(input), cache), fmt.tprintf("↓ %s", short_count(u.output)))
		} else {
			append(&parts, cache)
		}
	}
	right := strings.join(parts[:], " · ", context.temp_allocator)
	if width_of(right) > width / 2 {
		right = ""
	}
	room := width - width_of(right) - 2
	put(s, x + width - width_of(right), y, right, p[.Muted])
	title := app.title if len(app.rows) > 0 else ""
	at := put(s, x, y, fitted(title, room), p[.Session_Title])
	if app.developer {
		put(s, at, y, fmt.tprintf("%s%s", " · " if title != "" else "", app.session), p[.Muted], x + room)
	}
}

@(private)
short_count :: proc(n: int) -> string {
	switch {
	case n < 1000:
		return fmt.tprint(n)
	case n < 100_000:
		return fmt.tprintf("%.1fk", f64(n) / 1000)
	case n < 1_000_000:
		return fmt.tprintf("%dk", n / 1000)
	}
	return fmt.tprintf("%.1fM", f64(n) / 1_000_000)
}

@(private)
draw_footer :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	if app.lost {
		put(s, x, y, "disconnected", p[.Danger])
		return
	}
	at := put(s, x, y, fmt.tprintf("%s %s", app.provider, app.model), p[.Success], x + width)
	append(&app.view.regions, Region{x, y, at - x, 1, .Models, 0, {}})
	if app.effort != "" {
		from := at + 1
		at = put(s, at, y, fmt.tprintf(" (%s)", app.effort), p[.Muted], x + width)
		append(&app.view.regions, Region{from, y, at - from, 1, .Effort, 0, {}})
	}
	at = put(s, at, y, " · ", p[.Muted], x + width)
	from := at
	at = put(s, at, y, "← sessions", p[.Chrome], x + width)
	append(&app.view.regions, Region{from, y, at - from, 1, .Sessions, 0, {}})

	folder := short_path(app.where_)
	right := fmt.tprintf("%s · %s", home.name_of(app.home.root) if home.name_of(app.home.root) != "" else app.home.root, folder)
	if at + 2 + width_of(right) > x + width {
		right = folder
	}
	if at + 2 + width_of(right) <= x + width {
		put(s, x + width - width_of(right), y, right, p[.Muted])
	}
}

// draw_lane shows the turn that runs, or how the last one ended badly, and at
// the right what there is to say.
@(private)
draw_lane :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	room := width
	if app.toast != "" {
		toast := p[.Toast]
		if app.toast_bad {
			toast.fg = p[.Danger].fg
		}
		text := fmt.tprintf(" %s ", fitted(app.toast, width - 2))
		put(s, x + width - width_of(text), y, text, toast)
		room -= width_of(text) + 2
	} else if len(app.questions) > 0 && app.dialog.kind != .Question {
		text := " a question waits: /questions "
		put(s, x + width - width_of(text), y, text, p[.Toast])
		room -= width_of(text) + 2
	}
	now := time.tick_now()
	if !app.busy {
		if app.outcome == .Failed || app.outcome == .Interrupted {
			put(s, x, y, fmt.tprintf("%s · %s", "failed" if app.outcome == .Failed else "interrupted", span_of(app.lasted)), p[.Danger] if app.outcome == .Failed else p[.Muted], x + room)
		}
		return
	}
	frame := int(time.tick_diff(app.began, now) / SPIN) % len(SPINNER)
	at := put(s, x, y, SPINNER[max(frame, 0)], p[.Strong], x + room)
	verb := "stopping" if app.stopping else app.activity if app.activity != "" else "waiting on the model"
	tail := fmt.tprintf(" · %s", span_of(time.tick_diff(app.began, now)))
	if quiet := time.tick_diff(app.heard, now); quiet > 5 * time.Second {
		tail = fmt.tprintf("%s · quiet %s", tail, span_of(quiet))
	}
	if app.window > 0 && app.tokens * 100 >= app.window * 75 {
		tail = fmt.tprintf("%s · ctx %d%%", tail, app.tokens * 100 / app.window)
	}
	STOP :: 11
	at = put(s, at + 1, y, fitted(verb, room - width_of(tail) - STOP - 2), p[.Chrome], x + room)
	at = put(s, at, y, tail, p[.Muted], x + room)
	if !app.stopping && at + STOP <= x + room {
		chip(app, at + 2, y, {code = .Escape}, "stop")
	}
}

// chip is a key that can be clicked, and what it does.
@(private)
chip :: proc(app: ^App, x, y: int, key: Key, does: string) -> int {
	s, p := &app.screen, &app.palette
	at := put(s, x, y, fmt.tprintf(" %s ", chord_of(key)), p[.Key_Chip])
	at = put(s, at, y, fmt.tprintf(" %s", does), p[.Muted])
	append(&app.view.regions, Region{x, y, at - x, 1, .Press, 0, key})
	return at + 2
}

@(private)
draw_transcript :: proc(app: ^App, x, y, width, height: int) {
	s, p, v := &app.screen, &app.palette, &app.view
	placed, total := lay_out(&app.transcript, width, app.busy)
	v.total = total
	v.x, v.y, v.width, v.height = x, y, width, height
	last := max(total - height, 0)
	if app.follow || app.top > last {
		app.top = last
	}
	v.first = app.top
	if len(app.rows) == 0 && app.entered {
		draw_home(app, x, y, width, height)
		return
	}
	for part in placed {
		if part.y + len(part.lines) <= app.top || part.y >= app.top + height {
			continue
		}
		for text_line, i in part.lines {
			row := part.y + i - app.top
			if row < 0 || row >= height {
				continue
			}
			if text_line.bg.set {
				fill(s, x, y + row, width, 1, text_line.bg)
			}
			at := x
			for span in text_line.spans {
				at = put(s, at, y + row, span.text, span.style, x + width)
			}
			if text_line.aside != "" {
				put(s, x + width - 1 - width_of(text_line.aside), y + row, text_line.aside, p[.Muted])
			}
		}
	}
	if v.selected {
		from, to := ordered(v.from, v.to)
		for row in 0 ..< height {
			at := row + app.top
			if at < from.line || at > to.line {
				continue
			}
			for column in (from.column if at == from.line else 0) ..< (to.column if at == to.line else width) {
				if column < width {
					cell := &s.cells[(y + row) * s.width + x + column]
					cell.style.fg, cell.style.bg = p[.Selection].fg, p[.Selection].bg
				}
			}
		}
	}
	if total > height {
		size := max(height * height / total, 1)
		at := (height - size) * app.top / max(last, 1)
		fill(s, s.width - 1, y + at, 1, size, p[.Thumb].bg)
		append(&v.regions, Region{s.width - 1, y, 1, height, .Scrollbar, 0, {}})
	}
}

@(private)
draw_home :: proc(app: ^App, x, y, width, height: int) {
	s, p := &app.screen, &app.palette
	at := y + max(height / 3 - 3, 0)
	put(s, x + 3, at, fmt.tprintf("Nodecode %s", app.version), p[.Title], x + width)
	put(s, x + 3, at + 1, short_path(app.where_), p[.Muted], x + width)
	for pair, i in ([][2]string{{"/", "commands"}, {"@", "files"}, {"!", "a command run here"}, {"?", "keys"}, {"←", "sessions"}}) {
		if at + 3 + i >= y + height {
			break
		}
		put(s, x + 3, at + 3 + i, pair[0], p[.Strong])
		put(s, x + 6, at + 3 + i, pair[1], p[.Muted], x + width)
	}
}

// draw_composer draws up from the bottom, and answers its first row.
@(private)
draw_composer :: proc(app: ^App, x, top, width, bottom: int, roomy: bool) -> int {
	s, p := &app.screen, &app.palette
	e := &app.editor
	text := said(e)
	steers := app.running != "" && len(text) > 0
	box := p[.Composer_Steer if steers else .Composer]
	pad := 1 if roomy else 0
	inner := width - 6
	app.view.draft_width = inner
	rows := flow(text, inner)
	at := row_of(rows, e.at)
	shown := min(len(rows), max((bottom - top) / 3, 1))
	first := clamp(at - shown + 1, 0, len(rows) - shown)
	if at < first {
		first = at
	}
	y := bottom - shown - 2 * pad
	fill(s, x, y, width, shown + 2 * pad, box.bg)
	for row, i in rows[first:first + shown] {
		put(s, x + 3, y + pad + i, text[row.from:row.to], box, x + width)
	}
	if len(text) == 0 {
		hint := "Ask, or / for commands"
		if app.running != "" {
			hint = "Steer the turn"
		} else if app.outcome == .Completed {
			hint = fmt.tprintf("Completed in %s", span_of(app.lasted))
		}
		put(s, x + 3, y + pad, hint, p[.Muted], x + width - 1)
	}
	if steers && roomy {
		keys := x + 3
		if key := app.keys.actions[.Submit]; len(key) > 0 {
			keys = chip(app, keys, bottom - 1, key[0], "steer")
		}
		if key := app.keys.actions[.Submit_Turn_Queue]; len(key) > 0 {
			chip(app, keys, bottom - 1, key[0], "queue")
		}
	}
	s.cursor_x = min(x + 3 + width_of(text[rows[at].from:e.at]), s.width - 1)
	s.cursor_y = y + pad + at - first
	return y
}

@(private)
draw_suggestions :: proc(app: ^App, x, top, width, bottom: int) {
	s, p := &app.screen, &app.palette
	found := suggestions(app)
	if len(found.list) == 0 {
		return
	}
	app.chosen = clamp(app.chosen, 0, len(found.list) - 1)
	shown := min(len(found.list), 8, bottom - top)
	first := clamp(app.chosen - shown / 2, 0, len(found.list) - shown)
	y := bottom - shown
	names := 0
	for item in found.list[first:][:max(shown, 0)] {
		names = max(names, width_of(item.text))
	}
	names = min(names, width - 4)
	for item, i in found.list[first:][:max(shown, 0)] {
		chosen := first + i == app.chosen
		fill(s, x, y + i, width, 1, p[.Panel_Lift].bg if chosen else p[.System_Block].bg)
		put(s, x + 3, y + i, fitted(item.text, names), p[.Dialog_Accent] if chosen else p[.Foreground])
		put(s, x + 5 + names, y + i, fitted(item.about, width - names - 7), p[.Muted])
		append(&app.view.regions, Region{x, y + i, width, 1, .Suggestion, first + i, {}})
	}
}

@(private)
draw_dialog :: proc(app: ^App, x, top, width, bottom: int) -> int {
	s, p := &app.screen, &app.palette
	d := &app.dialog
	panel := p[.Composer]
	most := bottom - top - 2 if d.full else max((bottom - top) / 2, 6)
	CHROME :: 4

	lines: []string
	shown: []int
	title := DIALOG_TITLES[d.kind]
	if d.kind == .Local {
		sync.lock(&d.local.lock)
		lines = d.local.lines[:]
		title = fmt.tprintf("! %s · %s", d.local.command, local_state(d.local))
	} else {
		shown = fitting(d)
	}
	told: []Line
	if d.kind == .Question {
		title = fmt.tprintf("%s · %s", d.title, span_of(max(time.tick_diff(time.tick_now(), d.expires), 0)))
		if d.session != "" && d.session != app.session {
			title = fmt.tprintf("%s · session %s", title, d.session)
		}
		if d.detail != "" {
			context.allocator = context.temp_allocator
			told = wrap(one(tabs(strings.trim_space(d.detail)), p[.Foreground]), width - 6)
			// What is to be allowed is to be read whole, as far as there is room.
			if room := max(bottom - top - CHROME - len(d.items) - 2, 3); len(told) > room {
				told = told[:room]
				told[room - 1] = {spans = one("… the rest does not fit here", p[.Danger])}
			}
		}
	}
	defer if d.kind == .Local {
		sync.unlock(&d.local.lock)
	}
	count := len(lines) if d.kind == .Local else len(shown)
	d.rows = clamp(count, 1, max(most - CHROME, 1))
	if d.full {
		d.rows = max(most - CHROME, 1)
	}
	y := max(bottom - d.rows - CHROME - len(told), 0)
	fill(s, x, y, width, bottom - y, panel.bg)

	at := put(s, x + 3, y + 1, fitted(title, width - 6), p[.Title])
	if d.naming != "" {
		at = put(s, at, y + 1, " · new name: ", p[.Muted], x + width)
	} else if d.kind != .Local {
		at += 2
	}
	if d.kind == .Question {
		s.cursor_x, s.cursor_y = x + 1, y + 2 + len(told) + d.at
	} else if d.kind != .Local {
		put(s, at, y + 1, said(&d.look), panel, x + width - 2)
		if len(d.look.text) == 0 {
			put(s, at, y + 1, "type to look", p[.Muted], x + width - 2)
		}
		s.cursor_x, s.cursor_y = min(at + width_of(said(&d.look)[:d.look.at]), x + width - 1), y + 1
	}

	if d.kind == .Local {
		// top counts from the end here, which it follows at 0.
		d.top = clamp(d.top, 0, max(count - d.rows, 0))
		from := max(count - d.rows - d.top, 0)
		for text, i in lines[from:min(from + d.rows, count)] {
			put(s, x + 3, y + 2 + i, text, p[.Foreground], x + width - 1)
		}
		hints := x + 3
		if d.local.ended {
			hints = chip(app, hints, bottom - 1, {code = .Enter}, "to the composer")
		} else {
			hints = chip(app, hints, bottom - 1, {.Rune, 'x', {.Ctrl}}, "stop")
		}
		chip(app, hints, bottom - 1, {code = .Escape}, "close")
		return y
	}

	for line, i in told {
		to := x + 3
		for span in line.spans {
			to = put(s, to, y + 2 + i, span.text, span.style)
		}
	}
	d.at = clamp(d.at, 0, max(count - 1, 0))
	if d.at < d.top {
		d.top = d.at
	}
	d.top = clamp(max(d.top, d.at - d.rows + 1), 0, max(count - d.rows, 0))
	if count == 0 {
		put(s, x + 3, y + 2, "reading" if d.loading else "nothing like that", p[.Muted], x + width)
	}
	for n, i in shown[d.top:min(d.top + d.rows, count)] {
		item := d.items[n]
		chosen := d.top + i == d.at
		row := y + 2 + len(told) + i
		if chosen {
			fill(s, x, row, width, 1, p[.Panel_Lift].bg)
		}
		put(s, x + 1, row, "•" if item.here else "", p[.Success])
		about := item.about
		if d.kind == .Help {
			// The key first, then all of what it does.
			put(s, x + 3, row, fitted(item.label, 30), p[.Dialog_Accent] if chosen else p[.Foreground])
			put(s, x + 35, row, fitted(about, width - 37), p[.Muted])
		} else {
			about = fitted(about, width / 2)
			indent := 2 * item.depth
			put(s, x + 3 + indent, row, fitted(item.label, width - 6 - indent - width_of(about)), p[.Dialog_Accent] if chosen else p[.Foreground])
			put(s, x + width - 2 - width_of(about), row, about, p[.Muted])
		}
		append(&app.view.regions, Region{x, row, width, 1, .Dialog_Row, d.top + i, {}})
	}
	hints := chip(app, x + 3, bottom - 1, {code = .Enter}, "name it" if d.naming != "" else "on or off" if d.kind == .Cells else "choose")
	if d.kind == .Sessions && d.naming == "" {
		if key := app.keys.actions[.Rename]; len(key) > 0 {
			hints = chip(app, hints, bottom - 1, key[0], "rename")
		}
	}
	if key := app.keys.actions[.Toggle_Dialog_Fullscreen]; len(key) > 0 {
		hints = chip(app, hints, bottom - 1, key[0], "height")
	}
	chip(app, hints, bottom - 1, {code = .Escape}, "later" if d.kind == .Question else "close")
	if count > d.rows {
		place := fmt.tprintf("%d of %d", d.at + 1, count)
		put(s, x + width - 2 - width_of(place), y + 1, place, p[.Muted])
	}
	return y
}

@(private)
ordered :: proc(a, b: Spot) -> (Spot, Spot) {
	if b.line < a.line || b.line == a.line && b.column < a.column {
		return b, a
	}
	return a, b
}

// selection is the text selected, with rows that one line was broken into joined.
@(private)
selection :: proc(app: ^App) -> string {
	from, to := ordered(app.view.from, app.view.to)
	b := strings.builder_make(context.temp_allocator)
	placed, _ := lay_out(&app.transcript, app.view.width, app.busy)
	wrote := -1
	for part in placed {
		for text_line, i in part.lines {
			at := part.y + i
			if at < from.line || at > to.line {
				continue
			}
			start := from.column if at == from.line else 0
			// What only moves the text in is not its own.
			if start < INDENT && strings.trim_space(columns(plain_text(text_line), start, INDENT)) == "" {
				start = INDENT
			}
			text := columns(plain_text(text_line), start, to.column if at == to.line else max(int))
			if wrote >= 0 && text_line.soft {
				if !text_line.glued {
					strings.write_byte(&b, ' ')
				}
				text = strings.trim_left_space(text)
			} else if wrote >= 0 {
				for _ in wrote ..< at {
					strings.write_byte(&b, '\n')
				}
			}
			strings.write_string(&b, strings.trim_right_space(text))
			wrote = at
		}
	}
	return strings.to_string(b)
}

@(private)
copy_selection :: proc(app: ^App) {
	if text := selection(app) if app.view.selected else ""; text != "" {
		copy_text(text)
		notice(app, "copied")
	}
}

@(private)
on_mouse :: proc(app: ^App, m: Mouse) {
	WHEEL :: 3
	v := &app.view
	spot := Spot{v.first + clamp(m.y - v.y, 0, v.height - 1), clamp(m.x - v.x, 0, v.width)}
	inside := m.x >= v.x && m.x < v.x + v.width && m.y >= v.y && m.y < v.y + v.height
	switch m.kind {
	case .Wheel_Up, .Wheel_Down:
		by := -1 if m.kind == .Wheel_Up else 1
		if app.dialog.kind != .None && !inside {
			if app.dialog.kind == .Local {
				dialog_move(app, by * WHEEL)
			} else if app.dialog.at + by >= 0 && app.dialog.at + by < len(fitting(&app.dialog)) {
				dialog_move(app, by)
			}
			return
		}
		scroll(app, by * WHEEL)
	case .Press:
		v.selected, v.pressed, v.bar = false, false, false
		#reverse for r in v.regions {
			if m.x >= r.x && m.x < r.x + r.width && m.y >= r.y && m.y < r.y + r.height {
				on_click(app, r, m)
				return
			}
		}
		if inside {
			v.pressed, v.from, v.to = true, spot, spot
		}
	case .Drag:
		if v.bar {
			drag_bar(app, m.y)
		} else if v.pressed {
			// At an edge the text comes to the mouse.
			if m.y < v.y {
				scroll(app, -1)
			} else if m.y >= v.y + v.height {
				scroll(app, 1)
			}
			v.to = spot
			v.selected = v.to != v.from
		}
	case .Release:
		if v.selected {
			copy_selection(app)
		} else if v.pressed {
			open_row(app, v.from.line)
		}
		v.pressed, v.bar = false, false
	}
}

@(private)
drag_bar :: proc(app: ^App, y: int) {
	v := &app.view
	last := max(v.total - v.height, 0)
	app.top = clamp((y - v.y) * last / max(v.height - 1, 1), 0, last)
	app.follow = app.top == last
}

@(private)
on_click :: proc(app: ^App, r: Region, m: Mouse) {
	switch r.target {
	case .Suggestion:
		if found := suggestions(app); r.n < len(found.list) {
			app.chosen = r.n
			accept(app, found, found.command)
		}
	case .Dialog_Row:
		app.dialog.at = r.n
		dialog_choose(app)
	case .Press:
		on_key(app, r.key)
	case .Models:
		open_dialog(app, .Models)
	case .Effort:
		open_dialog(app, .Effort)
	case .Sessions:
		open_dialog(app, .Sessions)
	case .Scrollbar:
		app.view.bar = true
		drag_bar(app, m.y)
	case .None:
	}
}

// open_row shows more of what was clicked, or less.
@(private)
open_row :: proc(app: ^App, at: int) {
	placed, _ := lay_out(&app.transcript, app.view.width, app.busy)
	for part in placed {
		if at < part.y || at >= part.y + len(part.lines) {
			continue
		}
		row := part.row
		if part.fold {
			row.unfolded = !row.unfolded
		} else if row.kind == .Call || row.kind == .Thought {
			switch row.detail {
			case .Usual:
				row.detail = .Whole if row.kind == .Call || !app.developer else .Title
			case .Whole:
				row.detail = .Title if app.developer else .Usual
			case .Title:
				row.detail = .Usual
			}
		} else {
			return
		}
		// What was clicked stays where it is.
		app.top, app.follow = app.view.first, false
		_, total := lay_out(&app.transcript, app.view.width, app.busy)
		if total - app.view.height <= app.top {
			app.follow = true
		}
		return
	}
}
