package tui

import "core:fmt"
import "core:unicode"

// /find looks for words in the conversation as it is shown: Standard has a
// command by its name, Developer its code and its output too.

@(private)
Place :: struct {
	from, to: Spot,
}

// seek finds every place the look is at, from the top. A break that was only
// for the width is a blank, or nothing within a word; case makes no difference.
@(private)
seek :: proc(app: ^App, width: int) {
	v := &app.view
	clear(&v.found)
	look := make([dynamic]rune, context.temp_allocator)
	for r in said(&app.dialog.look) {
		append(&look, unicode.to_lower(r))
	}
	if len(look) == 0 {
		return
	}
	Sign :: struct {
		r:    rune,
		spot: Spot,
		wide: int,
	}
	text := make([dynamic]Sign, context.temp_allocator)
	placed, _ := placed_all(app, width)
	for part in placed {
		if part.row == nil {
			// How the turn goes is no part of what was said.
			continue
		}
		clear(&text)
		for text_line, i in part.lines {
			at := Spot{part.y + i, 0}
			begun := true
			if i > 0 && text_line.soft {
				for len(text) > 0 && text[len(text) - 1].r == ' ' {
					pop(&text)
				}
				if !text_line.glued {
					append(&text, Sign{' ', at, 0})
				}
				begun = false
			} else if i > 0 {
				append(&text, Sign{'\n', at, 0})
			}
			for span in text_line.spans {
				it := glyphs(span.text)
				for glyph, wide in next_glyph(&it) {
					begun |= glyph != " "
					if begun && at.column >= text_line.gutter {
						for r in glyph {
							append(&text, Sign{unicode.to_lower(r), at, wide})
						}
					}
					at.column += wide
				}
			}
		}
		search: for i := 0; i + len(look) <= len(text); {
			for r, n in look {
				if text[i + n].r != r {
					i += 1
					continue search
				}
			}
			last := text[i + len(look) - 1]
			append(&v.found, Place{text[i].spot, {last.spot.line, last.spot.column + last.wide}})
			i += len(look)
		}
	}
	v.at_found = clamp(v.at_found, 0, max(len(v.found) - 1, 0))
}

@(private)
open_find :: proc(app: ^App) -> (refused: string) {
	app.view.sought = app.view.first + app.view.height - 1
	clear(&app.view.found)
	return
}

// find_anew is for another look: it stands on the last place above the end of
// what was on the screen when the search began. What Standard has nowhere it
// counts in Developer.
@(private)
find_anew :: proc(app: ^App) {
	v := &app.view
	seek(app, v.width)
	v.folded = 0
	if len(v.found) == 0 && !app.developer {
		app.developer = true
		seek(app, v.width)
		app.developer = false
		v.folded = len(v.found)
		clear(&v.found)
	}
	v.at_found = 0
	for found, i in v.found {
		if found.from.line <= v.sought {
			v.at_found = i
		}
	}
	show_found(app)
}

@(private)
find_next :: proc(app: ^App, by: int) {
	v := &app.view
	seek(app, v.width)
	if len(v.found) > 0 {
		v.at_found = (v.at_found + by + len(v.found)) % len(v.found)
	}
	show_found(app)
}

@(private)
show_found :: proc(app: ^App) {
	v := &app.view
	if v.at_found >= len(v.found) {
		return
	}
	line := v.found[v.at_found].from.line
	app.top, app.follow = v.first, false
	if line <= v.first || line >= v.first + v.height - 1 {
		app.top = max(line - v.height / 3, 0)
	}
}

@(private)
find_key :: proc(app: ^App, key: Key) {
	d, k := &app.dialog, &app.keys
	ctrl := key.mods == {.Ctrl}
	switch {
	case key.code == .Escape:
		close_dialog(app)
	case key.code == .Enter, key.code == .Up, ctrl && key.r == 'p', is(k, key, .Find):
		find_next(app, -1)
	case key.code == .Down, ctrl && key.r == 'n':
		find_next(app, 1)
	case is(k, key, .Page_Up):
		scroll(app, -max(app.view.height - 2, 1))
	case is(k, key, .Page_Down):
		scroll(app, max(app.view.height - 2, 1))
	case is(k, key, .Toggle_Viewport):
		app.developer = !app.developer
		find_anew(app)
	case:
		length := len(d.look.text)
		if edit(&d.look, key) && len(d.look.text) != length {
			find_anew(app)
		}
	}
}

// not_there says how often the words are in what is not shown, and the key that
// shows it. With no room for all, the title goes and then what the key does.
@(private)
not_there :: proc(title: string, folded: int, key: string, width: int) -> string {
	if folded == 0 {
		return fmt.tprintf("%s · not there", title)
	}
	short := fmt.tprintf("not there · %d in outputs", folded)
	if key != "" {
		short = fmt.tprintf("%s · %s", short, key)
	}
	does := " shows them" if key != "" else ""
	for said in ([]string{fmt.tprintf("%s · %s%s", title, short, does), fmt.tprintf("%s%s", short, does)}) {
		if width_of(said) <= width {
			return said
		}
	}
	return short
}

// draw_find stands where the composer does, and answers its first row.
@(private)
draw_find :: proc(app: ^App, width, bottom: int, roomy: bool) -> int {
	seek(app, width)
	d, v := &app.dialog, &app.view
	title := DIALOGS[.Find].title
	if len(v.found) > 0 {
		title = fmt.tprintf("%s · %d of %d", title, v.at_found + 1, len(v.found))
	} else if len(d.look.text) > 0 {
		title = not_there(title, v.folded, app.expand, max(app.screen.width - 4, 1))
	}
	height := 6 if roomy else 4
	y := max(bottom - height, 0)
	b := draw_box(app, y, bottom - y, title, roomy)
	draw_search(app, b.x, b.y, b.x + b.width, DIALOGS[.Find].look)
	hints := make([dynamic]Hint, context.temp_allocator)
	append(&hints, hint({code = .Enter}, "further up"), hint({code = .Down}, "further down"))
	if keys := app.keys.actions[.Toggle_Viewport]; len(keys) > 0 {
		append(&hints, hint(keys[0], "without outputs" if app.developer else "in outputs too"))
	}
	append(&hints, hint({code = .Escape}, "close"))
	draw_hints(app, b, hints[:])
	return y
}

// draw_found marks the places on the screen, the one stood on in the accent.
@(private)
draw_found :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, &app.view
	for found, i in v.found {
		if found.to.line < app.top || found.from.line >= app.top + v.height {
			continue
		}
		mark := p[.Selection]
		if i == v.at_found {
			mark = {fg = p[.Canvas].bg, bg = p[.Accent].fg}
		}
		for line in max(found.from.line, app.top) ..= min(found.to.line, app.top + v.height - 1) {
			from := found.from.column if line == found.from.line else 0
			to := min(found.to.column if line == found.to.line else v.width, v.width)
			row := (v.y + line - app.top) * s.width + v.x
			// What only moves a line in, or is left of it, is not of the words.
			blank :: proc(cell: ^Cell) -> bool {
				return cell.len == 1 && cell.glyph[0] == ' '
			}
			for line > found.from.line && from < to && blank(&s.cells[row + from]) {
				from += 1
			}
			for line < found.to.line && to > from && blank(&s.cells[row + to - 1]) {
				to -= 1
			}
			for column in from ..< to {
				cell := &s.cells[row + column]
				cell.style.fg, cell.style.bg = mark.fg, mark.bg
			}
		}
	}
}

// to_prompt goes to the prompt before what is on the screen, or the one after.
@(private)
to_prompt :: proc(app: ^App, by: int) {
	v := &app.view
	placed, total := placed_all(app, v.width)
	last := max(total - v.height, 0)
	from := last if app.follow else min(app.top, last)
	to := -1
	for part in placed {
		if part.row == nil || part.row.kind != .User {
			continue
		}
		if by < 0 && part.y < from {
			to = part.y
		} else if by > 0 && part.y > from {
			to = part.y
			break
		}
	}
	if by > 0 && (to < 0 || to >= last) {
		app.follow = true
	} else if to >= 0 {
		app.top, app.follow = to, false
	}
}
