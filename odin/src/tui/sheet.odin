package tui

import "core:mem/virtual"
import "core:strings"

// A sheet is a dialog that stands over the whole screen, in a box of its own
// with the rest dimmed behind it: /generations, /settings and /review. Typing
// searches the first two. What it shows is its own, in one arena that goes with it.

@(private)
Sheet :: struct {
	memory: virtual.Arena,
	// Its first line in view.
	top:    int,
}

@(private)
is_sheet :: proc(kind: Dialog_Kind) -> bool {
	return kind == .Generations || kind == .Settings || kind == .Review
}

// Box is the rows between a sheet's edges, and what of them words stand in.
@(private)
Box :: struct {
	x, y, width, height: int,
	// The row of its title, and that of its keys.
	title, keys:         int,
}

// draw_sheet_ground dims what is drawn and lays a sheet of that size over it,
// or all over the screen where there is no room for one. rail is how many
// columns at its left have a ground of their own.
@(private)
draw_sheet_ground :: proc(app: ^App, width, height: int, rail_of: proc(width: int) -> int = nil) -> (b: Box, rail: int) {
	s, p := &app.screen, &app.palette
	bottom := s.height - 3 if s.height >= ROOMY else s.height
	clear(&app.view.regions)
	whole := s.width < 50 || bottom < 16 || app.dialog.full
	if whole {
		b = {width = s.width, height = s.height}
	} else {
		beside := 6 if s.width >= 100 else 4 if s.width >= 70 else 2
		b.width = min(width, s.width - 2 * beside)
		tall := min(height, bottom - 2)
		b.x, b.y = (s.width - b.width) / 2, max((bottom - tall) / 2, 1) + 1
		b.height = tall - 2
		if s.profile == .Truecolor || s.profile == .Ansi256 {
			for &cell in s.cells {
				ground := cell.style.bg if cell.style.bg.set else p[.Canvas].bg
				cell.style.fg = blend(cell.style.fg if cell.style.fg.set else p[.Foreground].fg, ground, 40)
			}
		}
	}
	if rail_of != nil {
		rail = rail_of(b.width)
	}
	for part, i in ([2][2]int{{0, rail}, {rail, b.width - rail}}) {
		ground := p[.Sheet_Rail if i == 0 else .Sheet].bg
		fill(s, b.x + part[0], b.y, part[1], b.height, ground)
		if !whole {
			put(s, b.x + part[0], b.y - 1, strings.repeat("▄", part[1], context.temp_allocator), {fg = ground})
			put(s, b.x + part[0], b.y + b.height, strings.repeat("▀", part[1], context.temp_allocator), {fg = ground})
		}
	}
	tight := b.height < 20
	b.title = b.y + (0 if tight else 1)
	b.keys = b.y + b.height - (1 if tight else 2)
	return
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

// draw_search is the field that typing fills, with the cursor in it.
@(private)
draw_search :: proc(app: ^App, x, y, width: int, asks: string) {
	s, p := &app.screen, &app.palette
	fill(s, x - 1, y, width + 2, 1, p[.Composer].bg)
	look := said(&app.dialog.look)
	if look == "" {
		put(s, x, y, fitted(asks, width), {fg = p[.Muted].fg})
	}
	s.cursor_x = put(s, x, y, tail_of(look, width), {fg = p[.Composer].fg}, x + width + 1)
	s.cursor_y = y
}

// draw_keys names the keys that act, as many as there is room for, and at the
// right what was just done.
@(private)
draw_keys :: proc(app: ^App, x, y, end: int, keys: [][2]string) {
	s, p := &app.screen, &app.palette
	end := end
	if app.toast != "" {
		line, _, _ := strings.partition(app.toast, "\n")
		line = fitted(line, end - x)
		end -= width_of(line)
		put(s, end, y, line, {fg = p[.Danger if app.toast_bad else .Success].fg})
		end -= 2
	}
	at := x
	for key in keys {
		if at + width_of(key[0]) + width_of(key[1]) + 3 > end {
			break
		}
		at = put(s, at, y, " ", p[.Sheet_Chip])
		at = put(s, at, y, key[0], {fg = p[.Title].fg, bg = p[.Sheet_Chip].bg, bold = true})
		at = put(s, at, y, " ", p[.Sheet_Chip])
		at = put(s, at + 1, y, key[1], {fg = p[.Muted].fg}) + 2
	}
}

// draw_more marks the ends of a list that goes on past them.
@(private)
draw_more :: proc(app: ^App, x, y, rows, first, count: int) {
	muted := Style{fg = app.palette[.Muted].fg}
	if first > 0 {
		put(&app.screen, x, y, "▴", muted)
	}
	if first + rows < count {
		put(&app.screen, x, y + rows - 1, "▾", muted)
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
sheet_key :: proc(app: ^App, key: Key) {
	if is(&app.keys, key, .Toggle_Dialog_Fullscreen) {
		app.dialog.full = !app.dialog.full
	} else if app.dialog.kind == .Review {
		review_key(app, key)
	} else if app.dialog.kind == .Generations {
		selves_key(app, key)
	} else {
		settings_key(app, key)
	}
}

@(private)
draw_sheet :: proc(app: ^App) {
	if app.dialog.kind == .Review {
		draw_review(app)
	} else if app.dialog.kind == .Generations {
		draw_selves(app)
	} else {
		draw_settings(app)
	}
}

// sheet_type is a paste.
@(private)
sheet_type :: proc(app: ^App, text: string) {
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
	sheet_searched(app)
}

// sheet_searched is told that what is searched for is another.
@(private)
sheet_searched :: proc(app: ^App) {
	if app.dialog.kind == .Generations {
		stand_on_first(app)
	} else {
		app.dialog.settings.hit = 0
		quiet_setting(app)
	}
}

@(private)
sheet_wheel :: proc(app: ^App, by: int) {
	if app.dialog.kind == .Review {
		review_move(app, by)
	} else if app.dialog.kind == .Generations {
		selves_move(app, by)
	} else {
		settings_move(app, by)
	}
}
