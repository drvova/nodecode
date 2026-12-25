package tui

import "core:mem/virtual"
import "core:strings"

// What opens over the conversation or under it stands in one frame, oh-my-pi's:
// as wide as the window, on its own ground, with the title in the edge and the
// keys that act in the last row. A sheet has the whole screen; the other
// dialogs stand at the bottom, as tall as they need.

// Sheet is what a page has: /generations, /settings and /review. What it shows
// is its own, in one arena that goes with it. Typing searches the first two.
@(private)
Sheet :: struct {
	memory: virtual.Arena,
	// Its first line in view.
	top:    int,
}

@(private)
is_page :: proc(kind: Dialog_Kind) -> bool {
	return kind == .Generations || kind == .Settings || kind == .Review
}

@(private)
is_sheet :: proc(kind: Dialog_Kind) -> bool {
	#partial switch kind {
	case .Sessions, .Models, .Help, .Context, .Usage:
		return true
	}
	return is_page(kind)
}

// The row stood on.
@(private)
CHOSEN :: "❯"

// Box is what a frame has room for, over the row of its keys.
@(private)
Box :: struct {
	x, y, width, height: int,
	keys:                int,
}

// draw_box clears its rows and lays the frame. A rule parts the keys from what
// is over them, where there is room.
@(private)
draw_box :: proc(app: ^App, y, height: int, title: string, ruled: bool) -> (b: Box) {
	s, p := &app.screen, &app.palette
	rule := Style{fg = p[.Border].fg}
	last := y + height - 1
	fill(s, 0, y, s.width, height, p[.Background].bg)
	context.allocator = context.temp_allocator
	draw_line(app, frame_edge(.Top, s.width, rule), 0, y, s.width)
	draw_line(app, frame_edge(.Bottom, s.width, rule), 0, last, s.width)
	put(s, 2, y, strings.concatenate({" ", fitted(title, max(s.width - 6, 1)), " "}), {fg = p[.Accent].fg, bold = true}, s.width - 2)
	for row in y + 1 ..< last {
		put(s, 0, row, "│", rule)
		put(s, s.width - 1, row, "│", rule)
	}
	b = {2, y + 1, max(s.width - 4, 1), height - 3, last - 1}
	if ruled {
		b.height -= 1
		draw_rule(app, b.y + b.height)
	}
	return
}

@(private)
draw_rule :: proc(app: ^App, y: int) {
	draw_line(app, frame_edge(.Divider, app.screen.width, {fg = app.palette[.Border].fg}), 0, y, app.screen.width)
}

// draw_split parts a rail from the rest, from one rule down to another.
@(private)
draw_split :: proc(app: ^App, x, from, to: int) {
	s := &app.screen
	rule := Style{fg = app.palette[.Border].fg}
	for row in from ..= to {
		cell := &s.cells[row * s.width + x]
		if on_rule := string(cell.glyph[:cell.len]) == "─"; on_rule || row != from && row != to {
			put(s, x, row, "┬" if on_rule && row == from else "┴" if on_rule else "│", rule)
		}
	}
}

// draw_scroll shows which part of a list is in view, where not all of it is.
@(private)
draw_scroll :: proc(app: ^App, x, y, rows, first, count: int) {
	if count <= rows || rows < 1 {
		return
	}
	size := max(rows * rows / count, 1)
	at := (rows - size) * min(first, count - rows) / (count - rows)
	for row in 0 ..< rows {
		on := row >= at && row < at + size
		put(&app.screen, x, y + row, "█" if on else "│", {fg = app.palette[.Accent if on else .Border].fg})
	}
}

// draw_tabs draws names side by side, those around the chosen one where they
// have no room together.
@(private)
draw_tabs :: proc(app: ^App, x, y, end: int, names: []string, chosen: int) {
	s, p := &app.screen, &app.palette
	GAP :: 2
	first, wide := chosen, 0
	for name, i in names[:chosen + 1] {
		wide += width_of(name) + 2 + (GAP if i > 0 else 0)
	}
	for first = 0; first < chosen && wide > end - x; first += 1 {
		wide -= width_of(names[first]) + 2 + GAP
	}
	at := x
	for name, i in names[first:] {
		if i > 0 && at + width_of(name) + 2 > end {
			break
		}
		from, on := at, first + i == chosen
		style := Style{fg = p[.Muted].fg}
		if on {
			style = {fg = p[.Selection].fg, bg = p[.Selection].bg, bold = true}
		}
		// Without colours only brackets tell it from the others.
		bare := on && s.profile == .None
		at = put(s, at, y, "[" if bare else " ", style, end)
		at = put(s, at, y, name, style, end)
		at = put(s, at, y, "]" if bare else " ", style, end)
		append(&app.view.regions, Region{from, y, at - from, 1, .Tab, first + i, {}})
		at += GAP
	}
}

// tail_of is the end of a text that fits, with a mark where it was cut.
@(private)
tail_of :: proc(text: string, width: int) -> string {
	if width_of(text) <= width {
		return text
	}
	runes := strings.rune_count(text)
	for from in 1 ..= runes {
		if rest, _ := strings.substring_from(text, from); width_of(rest) < width {
			return strings.concatenate({"…", rest}, context.temp_allocator)
		}
	}
	return "…"
}

// draw_typed is a line that is typed into, around its cursor.
@(private)
draw_typed :: proc(app: ^App, x, y, end: int, field: ^Editor, secret := false) {
	s, p := &app.screen, &app.palette
	shown :: proc(text: string, secret: bool) -> string {
		return strings.repeat("*", strings.rune_count(text), context.temp_allocator) if secret else text
	}
	text := said(field)
	at := put(s, x, y, tail_of(shown(text[:field.at], secret), max(end - x - 1, 1)), {fg = p[.Foreground].fg}, end)
	put(s, at, y, shown(text[field.at:], secret), {fg = p[.Foreground].fg}, end)
	s.cursor_x, s.cursor_y = min(at, max(end - 1, x)), y
}

@(private)
draw_search :: proc(app: ^App, x, y, end: int) {
	at := put(&app.screen, x, y, "> ", {fg = app.palette[.Muted].fg})
	draw_typed(app, at, y, end, &app.dialog.look)
}

// Hint is a key, or several by their signs, and what it does. A click presses
// the one there is.
@(private)
Hint :: struct {
	sign, does: string,
	key:        Key,
}

@(private)
hint :: proc(key: Key, does: string) -> Hint {
	return {sign_of(key), does, key}
}

// sign_of is a key as oh-my-pi writes it: ⏎, Ctrl+X, ⇧⇥.
@(private)
sign_of :: proc(key: Key) -> string {
	sign := ""
	#partial switch key.code {
	case .Enter:
		sign = "⏎"
	case .Escape:
		sign = "⎋"
	case .Tab:
		sign = "⇥"
	case .Backspace:
		sign = "⌫"
	case .Delete:
		sign = "⌦"
	case .Up:
		sign = "↑"
	case .Down:
		sign = "↓"
	case .Left:
		sign = "←"
	case .Right:
		sign = "→"
	case:
		return titled(chord_of(key))
	}
	return strings.concatenate({"Ctrl+" if .Ctrl in key.mods else "", "Alt+" if .Alt in key.mods else "", "⇧" if .Shift in key.mods else "", sign}, context.temp_allocator)
}

// draw_hints names the keys that act, those there is room for, and at the
// right what was just done.
@(private)
draw_hints :: proc(app: ^App, b: Box, hints: []Hint) {
	s, p := &app.screen, &app.palette
	muted := Style{fg = p[.Muted].fg}
	at, end := b.x, b.x + b.width
	if app.toast != "" {
		line, _, _ := strings.partition(app.toast, "\n")
		line = fitted(line, end - at)
		end -= width_of(line)
		put(s, end, b.keys, line, {fg = p[.Danger if app.toast_bad else .Success].fg})
		end -= 2
	}
	wide :: proc(h: Hint) -> int {
		return width_of(h.sign) + 1 + width_of(h.does)
	}
	for h, i in hints {
		apart := 3 if at > b.x else 0
		// The last one, the way out, keeps its room.
		if at + apart + wide(h) + (3 + wide(hints[len(hints) - 1]) if i < len(hints) - 1 else 0) > end {
			continue
		}
		if apart > 0 {
			at = put(s, at, b.keys, " · ", muted)
		}
		from := at
		at = put(s, put(s, at, b.keys, h.sign, muted) + 1, b.keys, h.does, muted)
		if h.key != {} {
			append(&app.view.regions, Region{from, b.keys, at - from, 1, .Press, 0, h.key})
		}
	}
}

// search_key edits what is searched for. took says whether the key was one for that.
@(private)
search_key :: proc(app: ^App, key: Key, space: bool) -> (took: bool) {
	look := &app.dialog.look
	length := len(look.text)
	switch {
	case key.code == .Rune && .Ctrl not_in key.mods && .Alt not_in key.mods:
		if key.r == ' ' && !space {
			return false
		}
		return edit(look, key)
	case key.code == .Backspace, key == {.Rune, 'u', {.Ctrl}}, key == {.Rune, 'w', {.Ctrl}}:
		edit(look, key)
		return length > 0
	}
	return false
}

@(private)
page_key :: proc(app: ^App, key: Key) {
	#partial switch app.dialog.kind {
	case .Review:
		review_key(app, key)
	case .Generations:
		selves_key(app, key)
	case .Settings:
		settings_key(app, key)
	}
}

@(private)
draw_sheet :: proc(app: ^App) {
	clear(&app.view.regions)
	#partial switch app.dialog.kind {
	case .Review:
		draw_review(app)
	case .Generations:
		draw_selves(app)
	case .Settings:
		draw_settings(app)
	case:
		draw_dialog(app, 0, app.screen.height, app.screen.height >= ROOMY)
	}
}

// page_type is a paste.
@(private)
page_type :: proc(app: ^App, text: string) {
	if app.dialog.kind == .Settings && app.dialog.settings.editing {
		insert(&app.dialog.settings.field, text)
		return
	}
	if app.dialog.kind == .Review {
		if app.dialog.review.writing {
			insert(&app.dialog.look, one_line(text))
		}
		return
	}
	insert(&app.dialog.look, text)
	page_searched(app)
}

// page_searched is told that what is searched for is another.
@(private)
page_searched :: proc(app: ^App) {
	if app.dialog.kind == .Generations {
		stand_on_first(app)
	} else {
		app.dialog.settings.hit = 0
		quiet_setting(app)
	}
}

@(private)
sheet_wheel :: proc(app: ^App, by: int) {
	d := &app.dialog
	#partial switch d.kind {
	case .Review:
		review_move(app, by)
	case .Generations:
		selves_move(app, by)
	case .Settings:
		settings_move(app, by)
	case:
		if to := d.at + by; to >= 0 && to < len(fitting(d)) {
			dialog_move(app, by)
		}
	}
}
