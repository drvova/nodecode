package tui

import "core:fmt"
import "core:strings"

// Scroll bars, and what the mouse does with them. A list keeps the row stood on
// in view, so it scrolls itself as it is drawn: the mouse only says where to.

// What scrolls.
@(private)
Scrolled :: enum {
	None,
	Transcript,
	Suggestions,
	Dialog,
	Providers,
	Review_Files,
	Review_Lines,
	Selves,
	Settings_Rail,
	Settings_Page,
}

// Bar is a scroll bar as last drawn. The wheel scrolls it over all of its rows
// from `left` on.
@(private)
Bar :: struct {
	of:                 Scrolled,
	left, x, y, rows:   int,
	// Which of so many lines is the first in view.
	first, count:       int,
	// The thumb's first row, and how many it has.
	at, size:           int,
}

// Rail is where a list stands that need not show the one stood on until another
// is.
@(private)
Rail :: struct {
	top, stood: int,
}

// draw_scroll shows which part of a list is in view, where not all of it is. It
// has no track, and nothing else is an upright line at a list's side: either
// would look like a second one.
@(private)
draw_scroll :: proc(app: ^App, of: Scrolled, left, x, y, rows, first, count: int) {
	if count <= rows || rows < 1 {
		return
	}
	v := &app.view
	bar := Bar{of = of, left = left, x = x, y = y, rows = rows, first = min(first, count - rows), count = count}
	bar.size = max(rows * rows / count, 1)
	bar.at = (rows - bar.size) * bar.first / (count - rows)
	append(&v.bars, bar)
	over := region_at(v, v.at.x, v.at.y)
	on_tick := over >= 0 && v.regions[over].target == .Tick
	lit := v.held == of || v.held == .None && !v.pressed && !on_tick && on_bar(bar, v.at.x, v.at.y)
	for row in bar.at ..< bar.at + bar.size {
		put(&app.screen, x, y + row, "▐", {fg = app.palette[.Foreground if lit else .Muted].fg})
	}
}

// on_bar is whether a place is on a bar: the column beside it is its too, as one
// is little to hit.
@(private)
on_bar :: proc(b: Bar, x, y: int) -> bool {
	return x >= b.x - 1 && x <= b.x && y >= b.y && y < b.y + b.rows
}

// grab takes hold of a bar's thumb, which comes to where there was none.
@(private)
grab :: proc(app: ^App, b: Bar, y: int) {
	v := &app.view
	v.held = b.of
	v.grip = y - b.y - b.at
	if v.grip < 0 || v.grip >= b.size {
		v.grip = b.size / 2
		drag_bar(app, y)
	}
}

@(private)
drag_bar :: proc(app: ^App, y: int) {
	v := &app.view
	for &b in v.bars {
		if room := b.rows - b.size; b.of == v.held && room > 0 {
			scroll_to(app, &b, (clamp(y - v.grip - b.y, 0, room) * (b.count - b.rows) + room / 2) / room)
		}
	}
}

// scroll_to has a list begin with that line when it is next drawn. What comes
// before then goes on from there.
@(private)
scroll_to :: proc(app: ^App, b: ^Bar, first: int) {
	last := b.count - b.rows
	to := clamp(first, 0, last)
	if b.of == .Transcript {
		app.top, app.follow = to, to == last
	} else if !is_answering(app) {
		app.view.pull = {b.of, to}
	} else {
		return
	}
	b.first = to
}

// is_answering is whether a page waits for what is typed or for a yes, and is to
// stand still.
@(private)
is_answering :: proc(app: ^App) -> bool {
	d := &app.dialog
	#partial switch d.kind {
	case .Review:
		return d.review.writing
	case .Generations:
		return d.selves.asking != 0
	case .Settings:
		return d.settings.editing || d.settings.saving
	}
	return false
}

// pulled is where the mouse wants a list to begin, told once.
@(private)
pulled :: proc(app: ^App, of: Scrolled) -> (first: int, ok: bool) {
	v := &app.view
	if v.pull.of != of {
		return
	}
	v.pull.of = .None
	return v.pull.first, true
}

// rail_top is the first shown of a rail.
@(private)
rail_top :: proc(app: ^App, of: Scrolled, rail: ^Rail, stood, rows, count: int) -> int {
	if first, ok := pulled(app, of); ok {
		rail.top = first
	} else if rail.stood != stood {
		rail.top = clamp(rail.top, stood - rows + 1, stood)
	}
	rail.stood = stood
	rail.top = clamp(rail.top, 0, max(count - rows, 0))
	return rail.top
}

// Ticks are at the scroll bar's side, one for each prompt, and tell how its
// turn went. More than would leave the column readable are thinned to those of
// turns that changed something or came to no end. A single one leads nowhere,
// and is not drawn.

@(private)
Tick :: struct {
	row:     ^Row,
	line:    int,
	changed: int,
	ended:   bool,
}

@(private)
ticks_of :: proc(app: ^App, placed: []Placed) -> []Tick {
	ticks := make([dynamic]Tick, context.temp_allocator)
	for part in placed {
		if part.row == nil {
			continue
		} else if part.row.kind == .User {
			append(&ticks, Tick{row = part.row, line = part.y})
		} else if len(ticks) > 0 {
			tick := &ticks[len(ticks) - 1]
			tick.changed = max(tick.changed, part.row.changed)
			tick.ended |= part.row.kind == .Ended
		}
	}
	return ticks[:]
}

@(private)
draw_ticks :: proc(app: ^App, ticks: []Tick, x, y, height, total: int) {
	if len(ticks) < 2 {
		return
	}
	p, v := &app.palette, &app.view
	weight :: proc(tick: Tick) -> int {
		return 3 if tick.ended else 2 if tick.changed > 0 else 1
	}
	shown := make([]int, height, context.temp_allocator)
	for tick, n in ticks {
		if weight(tick) == 1 && len(ticks) * 2 > height {
			continue
		}
		row := min(tick.line * height / total, height - 1)
		if shown[row] == 0 || weight(tick) > weight(ticks[shown[row] - 1]) {
			shown[row] = n + 1
		}
	}
	SIGNS := [?]string{"", "─", "━", "✕"}
	TONES := [?]Tone{.Muted, .Muted, .Added, .Danger}
	for n, row in shown {
		if n == 0 {
			continue
		}
		tick := ticks[n - 1]
		how := weight(tick)
		on := v.at == {x, y + row}
		put(&app.screen, x, y + row, SIGNS[how], {fg = p[.Foreground if on else TONES[how]].fg, bold = how == 3})
		append(&v.regions, Region{x, y + row, 1, 1, .Tick, tick.line, {}})
	}
}

// draw_tick says beside a tick whose it is, and in words what its sign means.
@(private)
draw_tick :: proc(app: ^App, r: Region) {
	s, p, v := &app.screen, &app.palette, &app.view
	placed, _ := placed_all(app, v.width)
	for tick in ticks_of(app, placed) {
		if tick.line != r.n {
			continue
		}
		how := " · did not finish" if tick.ended else ""
		if tick.changed > 0 {
			how = fmt.tprintf("%s · changed %d file%s", how, tick.changed, "" if tick.changed == 1 else "s")
		}
		if tick.row.clock != "" {
			how = fmt.tprintf("%s · %s", how, tick.row.clock)
		}
		text, _, _ := strings.partition(strings.trim_space(strings.to_string(tick.row.text)), "\n")
		text = fitted(tabs(text), max(min(v.width / 2, 48), 8))
		wide := min(width_of(text) + width_of(how) + 2, r.x)
		at := r.x - wide
		if at > 0 && s.cells[r.y * s.width + at].width == 0 {
			// Half of a sign would be left.
			fill(s, at - 1, r.y, 1, 1, s.cells[r.y * s.width + at].style.bg)
		}
		fill(s, at, r.y, wide, 1, p[.Selection].bg)
		put(s, put(s, at + 1, r.y, text, {fg = p[.Foreground].fg}, r.x), r.y, how, {fg = p[.Selection].fg}, r.x)
		return
	}
}

// pointed_at is what the mouse is over, by its place among what was drawn last.
@(private)
pointed_at :: proc(v: ^View) -> int {
	n := region_at(v, v.at.x, v.at.y)
	if n >= 0 && v.regions[n].target == .Tick {
		return n
	}
	for b, i in v.bars {
		if on_bar(b, v.at.x, v.at.y) {
			return -2 - i
		}
	}
	return n
}

// point_at follows the mouse. It tells whether that shows.
@(private)
point_at :: proc(app: ^App, m: Mouse) -> bool {
	v := &app.view
	was := pointed_at(v)
	v.at = {m.x, m.y}
	return pointed_at(v) != was
}

// draw_pointed lights up what a click would act on.
@(private)
draw_pointed :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, &app.view
	n := pointed_at(v)
	if n < 0 || v.pressed || v.held != .None {
		return
	}
	r := v.regions[n]
	#partial switch r.target {
	case .None, .Draft, .Glint:
		return
	case .Tick:
		draw_tick(app, r)
		return
	}
	for y in max(r.y, 0) ..< min(r.y + r.height, s.height) {
		for x in max(r.x, 0) ..< min(r.x + r.width, s.width) {
			style := &s.cells[y * s.width + x].style
			if style.bg == p[.Raised].bg || style.bg == p[.User_Block].bg {
				style.bg = p[.Selection].bg
			} else if style.bg == p[.Background].bg {
				style.bg = p[.Raised].bg
			}
		}
	}
}
