package tui

import "core:fmt"
import "core:strings"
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
	// How full the context is.
	Context,
	// What the session cost.
	Spend,
	Sessions,
	Pinned,
	// One beside the scroll bar.
	Tick,
	// A row of the transcript that opens.
	Open,
	// What was told last.
	Toast,
	// The word on a code block that copies it.
	Copy,
	// One of the last sessions, on the first screen.
	Recent,
	Menu,
	Question,
	Glint,
	Fact,
	// A way to a model.
	Way,
	// Work beside this session's, and the session that a fork is of.
	Lead,
	Parent,
	Plan,
	Tab,
	// One of a setting's.
	Option,
	// The end of the transcript, from further up.
	End,
	// A row of what is being typed.
	Draft,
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
	// How many rows the transcript had when its end was last on the screen.
	seen:                       int,
	draft_width:                int,
	regions:                    [dynamic]Region,

	// The mouse went down at `from`, and is or was at `to`.
	pressed, selected:          bool,
	from, to:                   Spot,

	// The scroll bars. One is held by the mouse, so many rows down its thumb, and
	// a list is wanted to begin with that line.
	bars:                       [dynamic]Bar,
	held:                       Scrolled,
	grip:                       int,
	pull:                       struct {
		of:    Scrolled,
		first: int,
	},
	// Where the mouse is.
	at:                         [2]int,
	// What was drawn is to be drawn again at once.
	again:                      bool,

	// Where /find has its look, which of them it stands on, and the line the
	// search goes up from.
	found:                      [dynamic]Place,
	at_found, sought:           int,
	// How many the other viewport has, where this one has none.
	folded:                     int,
}

// Below this many rows there is no welcome, and the prompt is one line.
@(private)
ROOMY :: 12
// From this many on there is room to spare.
@(private)
AIRY :: 24
// And from this many columns, room beside a list.
@(private)
WIDE :: 100
// And from this many, room for the ticks.
@(private)
TICKED :: 60
// How many rows a list has at least that has one of it beside it.
@(private)
PREVIEWED :: 20

@(private)
draw :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, &app.view
	clear(&v.regions)
	clear(&v.bars)
	v.again = false
	clear_screen(s, p[.Background].bg)
	defer if len(app.tags) > 0 {
		draw_tags(app)
	} else {
		draw_pointed(app)
	}
	// The last column is the scroll bar's, and with room the one before the ticks'.
	width, roomy := max(s.width - (2 if s.width >= TICKED else 1), 1), s.height >= ROOMY
	switch {
	case is_sheet(app.dialog.kind):
		draw_transcript(app, 0, 0, width, s.height)
		// None of it is to be seen.
		clear(&v.regions)
		clear(&v.bars)
		draw_sheet(app)
	case app.dialog.kind == .Find:
		seek(app, width)
		draw_conversation(app, width, draw_find(app, s.height, roomy))
	case app.dialog.kind != .None:
		draw_conversation(app, width, draw_dialog(app, 0, s.height, roomy))
	case:
		draw_shell(app, width)
	}
}

// hit_rate is the share of what was sent that the provider had kept, finer
// where it nears the whole.
@(private)
hit_rate :: proc(u: Usage) -> string {
	all := u.input + u.cache_read + u.cache_write
	hundredths := min((u.cache_read * 10000 + all / 2) / max(all, 1), 10000)
	tenths := (hundredths + 5) / 10
	if tenths >= 990 {
		return fmt.tprintf("%d.%02d%%", hundredths / 100, hundredths % 100)
	}
	return fmt.tprintf("%d.%d%%", tenths / 10, tenths % 10)
}

@(private)
short_count :: proc(n: int) -> string {
	unit, sign := 1000, "k"
	if n < 1000 {
		return fmt.tprint(n)
	} else if n >= 999_950 {
		unit, sign = 1_000_000, "M"
	}
	tenths := (n * 10 + unit / 2) / unit
	return fmt.tprintf("%d.%d%s", tenths / 10, tenths % 10, sign) if tenths % 10 > 0 else fmt.tprintf("%d%s", tenths / 10, sign)
}

// placed_all is what scrolls: the welcome, and under it what was said.
@(private)
placed_all :: proc(app: ^App, width: int) -> (placed: []Placed, total: int) {
	app.expand = key_of(app, "/details")
	placed, total = lay_out(&app.transcript, width, app.busy)
	begun := welcome(app, width)
	above := len(begun.lines)
	if above == 0 {
		return
	}
	all := make([]Placed, len(placed) + 1, context.temp_allocator)
	all[0].lines = begun.lines[:]
	for part, i in placed {
		all[i + 1] = part
		all[i + 1].y += above + 1
	}
	return all, above + (total + 1 if len(placed) > 0 else 0)
}

@(private)
draw_line :: proc(app: ^App, line: Line, x, y, width: int) {
	s := &app.screen
	if line.bg.set {
		fill(s, x, y, width, 1, line.bg)
	}
	at := x
	for span in line.spans {
		at = put(s, at, y, span.text, span.style, x + width)
	}
	if line.aside != "" {
		put(s, x + width - 1 - width_of(line.aside), y, line.aside, app.palette[.Muted])
	}
}

@(private)
draw_transcript :: proc(app: ^App, x, y, width, most: int) -> int {
	s, p, v := &app.screen, &app.palette, &app.view
	if most <= 0 {
		// What opened over it has every row.
		v.height = 0
		return 0
	}
	placed, total := placed_all(app, width)
	height := clamp(total, 0, most)
	v.total = total
	v.x, v.y, v.width, v.height = x, y, width, height
	last := max(total - height, 0)
	if app.follow || app.top > last {
		app.top = last
	}
	v.first = app.top
	if app.top == last && !is_sheet(app.dialog.kind) {
		v.seen = len(app.rows)
	}
	if app.dialog.kind == .None {
		for r in welcome(app, width).regions {
			r := r
			r.x, r.y = r.x + x, r.y + y - app.top
			if r.y >= y && r.y < y + height {
				append(&v.regions, r)
			}
		}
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
			draw_line(app, text_line, x, y + row, width)
			if opens(part) {
				append(&v.regions, Region{x, y + row, width, 1, .Open, part.y + i, {}})
			}
			if text_line.source != "" {
				wide := width_of(text_line.aside)
				append(&v.regions, Region{x + width - 1 - wide, y + row, wide, 1, .Copy, part.y + i, {}})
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
	} else if app.dialog.kind == .Find {
		draw_found(app)
	} else {
		draw_pinned(app, placed, x, y, width, height)
		if app.top < last && app.dialog.kind == .None && len(app.tags) == 0 {
			draw_below(app, x, y + height - 1, width)
		}
	}
	if total > height {
		if x + width < s.width - 1 {
			draw_ticks(app, ticks_of(app, placed), x + width, y, height, total)
		}
		draw_scroll(app, .Transcript, x, s.width - 1, y, height, app.top, total)
	}
	return y + height
}

// unseen is how many rows came since the end was last on the screen. An answer
// is one however long it grows, and what a turn took is none.
@(private)
unseen :: proc(app: ^App) -> (count: int) {
	for row in app.rows[min(app.view.seen, len(app.rows)):] {
		count += int(row.kind != .Closed)
	}
	return
}

// draw_below says at the right of a row that the transcript goes on under it,
// and the key that goes to its end while that would.
@(private)
draw_below :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	said, key := " ↓ below", ""
	if count := unseen(app); count > 0 {
		said = fmt.tprintf(" ↓ %d new", count)
	}
	if chord := chord_for(&app.keys, .Scroll_End); chord != "" && len(app.editor.text) == 0 {
		key = fmt.tprintf(" · %s", titled(chord))
	}
	if 3 * (width_of(said) + width_of(key) + 1) > width {
		key = ""
	}
	wide := min(width_of(said) + width_of(key) + 1, width)
	at := x + width - wide
	if at > x && s.cells[y * s.width + at].width == 0 {
		// Half of a sign would be left.
		fill(s, at - 1, y, 1, 1, s.cells[y * s.width + at].style.bg)
	}
	fill(s, at, y, wide, 1, p[.Raised].bg)
	put(s, put(s, at, y, said, {fg = p[.Accent].fg}, x + width), y, key, {fg = p[.Muted].fg}, x + width)
	append(&app.view.regions, Region{at, y, wide, 1, .End, 0, {}})
}

// PINNED is the rows that stay over what is read: the prompt, and the heading.
@(private)
PINNED :: 2

// draw_pinned keeps on the screen the first line of the prompt whose answer is
// being read, and under it the headings above what is read. It lets go once the
// next prompt comes up to it.
@(private)
draw_pinned :: proc(app: ^App, placed: []Placed, x, y, width, height: int) {
	s, p := &app.screen, &app.palette
	prompt: ^Placed
	next := max(int)
	for &part in placed {
		if part.row == nil || part.row.kind != .User {
			continue
		}
		if part.y >= app.top {
			next = part.y
			break
		}
		prompt = &part
	}
	if prompt == nil || height < 10 {
		return
	}
	if next <= app.top + PINNED {
		return
	}
	text := strings.trim_space(strings.to_string(prompt.row.text))
	first, _, _ := strings.partition(text, "\n")
	aside := prompt.row.clock
	if rest := strings.count(text, "\n"); rest > 0 {
		aside = fmt.tprintf("+%d line%s%s%s", rest, "" if rest == 1 else "s", " · " if aside != "" else "", aside)
	}
	block := p[.User_Block]
	edge := Span{"▌ ", {fg = p[.Success].fg, bg = block.bg}}
	spans := []Span{edge, {fitted(tabs(first), max(width - 4 - width_of(aside), 1)), block}}
	draw_line(app, {spans = spans, bg = block.bg, aside = aside}, x, y, width)
	// The row under it hides what is there: that line's heading may stand on it.
	under := y + PINNED - 1
	fill(s, x, under, width, 1, p[.Background].bg)
	append(&app.view.regions, Region{x, y, width, PINNED, .Pinned, prompt.y, {}})
	if path := headings_at(placed, app.top + PINNED - 1); len(path) > 0 {
		at := x + INDENT
		end := x + width - 1
		last := path[len(path) - 1]
		for above in path[:len(path) - 1] {
			// Those above it go first where there is no room.
			if at + width_of(above.title) + 3 + width_of(last.title) > end {
				continue
			}
			at = put(s, put(s, at, under, above.title, p[.Muted]), under, " › ", p[.Rule])
		}
		put(s, at, under, fitted(last.title, end - at), p[.Subheading])
		append(&app.view.regions, Region{x, under, width, 1, .Pinned, max(last.y - PINNED + 1, 0), {}})
	}
}

@(private)
Heading :: struct {
	title:   string,
	rank, y: int,
}

// headings_at is the heading a line of an answer stands under, and those that
// one stands under, the highest first.
@(private)
headings_at :: proc(placed: []Placed, at: int) -> []Heading {
	path := make([dynamic]Heading, context.temp_allocator)
	for part in placed {
		if at < part.y || at >= part.y + len(part.lines) || part.row == nil || part.row.kind != .Answer {
			continue
		}
		for text_line, i in part.lines[:at - part.y + 1] {
			if text_line.rank == 0 {
				continue
			}
			for len(path) > 0 && path[len(path) - 1].rank >= text_line.rank {
				pop(&path)
			}
			append(&path, Heading{text_line.title, text_line.rank, part.y + i})
		}
	}
	return path[:]
}

// NO_KEYS is /models where no provider has a key.
@(private)
NO_KEYS :: "No key found. /login takes one for any provider"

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
	placed, _ := placed_all(app, app.view.width)
	wrote := -1
	for part in placed {
		for text_line, i in part.lines {
			at := part.y + i
			if at < from.line || at > to.line {
				continue
			}
			start := from.column if at == from.line else 0
			// What only moves the text in is not its own. An answer's code may begin
			// with blanks that are.
			start = max(start, text_line.gutter)
			if (part.row == nil || part.row.kind != .Answer) && start < INDENT && strings.trim_space(columns(plain_text(text_line), start, INDENT)) == "" {
				start = INDENT
			}
			end := to.column if at == to.line else max(int)
			text := columns(plain_text(text_line), start, max(end, start))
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
	if len(app.tags) > 0 {
		close_tags(app)
	}
	spot := Spot{v.first + clamp(m.y - v.y, 0, max(v.height - 1, 0)), clamp(m.x - v.x, 0, v.width)}
	v.at = {m.x, m.y}
	inside := m.x >= v.x && m.x < v.x + v.width && m.y >= v.y && m.y < v.y + v.height
	switch m.kind {
	case .Wheel_Up, .Wheel_Down:
		by := -1 if m.kind == .Wheel_Up else 1
		for &b in v.bars {
			if m.x >= b.left && m.x <= b.x && m.y >= b.y && m.y < b.y + b.rows {
				scroll_to(app, &b, b.first + by * WHEEL)
				return
			}
		}
		if is_sheet(app.dialog.kind) {
			sheet_wheel(app, by)
			return
		}
		if app.dialog.kind == .Question && app.dialog.fits > 0 {
			app.dialog.read += by * WHEEL
			return
		}
		if n := region_at(v, m.x, m.y); n >= 0 && v.regions[n].target == .Suggestion {
			app.chosen += by
			return
		}
		if app.dialog.kind != .None && !inside {
			if app.dialog.kind == .Local || app.dialog.kind == .Exec || app.dialog.kind == .Beside {
				dialog_move(app, by * WHEEL)
			} else if app.dialog.at + by >= 0 && app.dialog.at + by < len(fitting(&app.dialog)) {
				dialog_move(app, by)
			}
			return
		}
		scroll(app, by * WHEEL)
	case .Press:
		v.selected, v.pressed, v.held = false, false, .None
		n := pointed_at(v)
		if n < -1 {
			grab(app, v.bars[-2 - n], m.y)
			return
		}
		// What opens does so when the mouse comes up: its text can be selected.
		if n >= 0 && v.regions[n].target != .Open {
			on_click(app, v.regions[n], m)
			return
		}
		if inside && !is_sheet(app.dialog.kind) {
			v.pressed, v.from, v.to = true, spot, spot
		}
	case .Drag:
		if v.held != .None {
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
			if link := link_at(app, m.x, m.y); link != 0 {
				go_to(app, links[link - 1])
			} else {
				open_row(app, v.from.line)
			}
		}
		v.pressed, v.held = false, .None
	case .Move:
	}
}

// link_at is which address a place on the screen leads to, 0 for none.
@(private)
link_at :: proc(app: ^App, x, y: int) -> int {
	s := &app.screen
	if x < 0 || x >= s.width || y < 0 || y >= s.height {
		return 0
	}
	return s.cells[y * s.width + x].style.link
}

@(private)
on_click :: proc(app: ^App, r: Region, m: Mouse) {
	if app.dialog.kind == .Settings {
		settings_click(app, r)
		return
	} else if app.dialog.kind == .Generations {
		selves_click(app, r)
		return
	} else if app.dialog.kind == .Review {
		review_click(app, r)
		return
	}
	switch r.target {
	case .Suggestion:
		if found := suggestions(app); r.n < len(found.list) {
			app.chosen = r.n
			accept(app, found, found.command && !found.guessed)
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
	case .Context:
		open_dialog(app, .Context)
	case .Spend:
		open_usage(app, .Session)
	case .Sessions:
		open_dialog(app, .Sessions)
	case .Menu:
		open_dialog(app, .Menu)
	case .Question:
		open_dialog(app, .Question)
	case .Toast:
		keep(&app.toast, "")
	case .Open:
		open_row(app, r.n)
	case .Pinned, .Tick:
		app.follow, app.top = false, r.n
	case .End:
		app.follow = true
	case .Copy:
		placed, _ := placed_all(app, app.view.width)
		for part in placed {
			if r.n >= part.y && r.n < part.y + len(part.lines) {
				copy_text(part.lines[r.n - part.y].source)
				notice(app, "copied the code")
			}
		}
	case .Recent:
		if r.n < len(app.recent) {
			switch_to(app, app.recent[r.n].id)
		}
	case .Lead:
		if r.n < len(app.leads) {
			switch_to(app, app.leads[r.n].session)
		}
	case .Parent:
		switch_to(app, app.parent)
	case .Glint:
		app.home_since = time.tick_now()
	case .Way:
		line(app, WAYS[r.n].command)
	case .Fact:
		FACTS := [?]string{"/cells", "/generations"}
		line(app, FACTS[r.n])
	case .Plan:
		open_plan(app, r.n)
	case .Tab:
		dialog_tab(app, r.n)
	case .Draft:
		point(&app.editor, app.view.draft_width, r.n + m.y - r.y, m.x - r.x)
	case .Option, .None:
	}
}

// opens is whether a click on a row does something.
@(private)
opens :: proc(part: Placed) -> bool {
	row := part.row
	return part.fold || row != nil && (row.kind == .Closed && row.changed > 0 || row.kind == .Call || row.kind == .Thought || row.kind == .Errand)
}

// open_row shows more of what was clicked, or less.
@(private)
open_row :: proc(app: ^App, at: int) {
	placed, _ := placed_all(app, app.view.width)
	for part in placed {
		if at < part.y || at >= part.y + len(part.lines) {
			continue
		}
		row := part.row
		if !opens(part) {
			return
		} else if part.fold {
			row.unfolded = !row.unfolded
		} else if row.kind == .Closed {
			open_review(app)
			return
		} else {
			row.turned = !row.turned
		}
		// What was clicked stays where it is.
		app.top, app.follow = app.view.first, false
		_, total := placed_all(app, app.view.width)
		if total - app.view.height <= app.top {
			app.follow = true
		}
		return
	}
}
