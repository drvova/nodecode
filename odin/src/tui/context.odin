package tui

import "../wire"
import "core:fmt"
import "core:strings"

// /context: what fills the model's window, as a field of cells, and what each
// part of it holds.

// The parts of the context that can be looked into, as the organism names them.
@(private)
CONTEXT_PARTS := [?]string{"prompt", "tools", "history"}

// How many lines stand over the first of them.
@(private)
CONTEXT_HEAD :: 2

@(private)
context_title :: proc(app: ^App) -> string {
	return fmt.tprintf("Context · %s", app.model)
}

@(private)
told_context :: proc(app: ^App, width, rows: int, _: bool) -> []Line {
	told := context_lines(app, width)
	return told[:min(len(told), max(rows, 0))]
}

@(private)
choose_part :: proc(app: ^App) {
	open_held(app, app.dialog.at)
}

// open_held lists what a part of the context holds, on the entry that was stood on.
@(private)
open_held :: proc(app: ^App, part: int, stood := 0) {
	close_dialog(app)
	d := &app.dialog
	d.kind, d.within, d.stood, d.loading = .Held, part + 1, stood, true
	send(app, .Held, "list_context", {"of", CONTEXT_PARTS[part]})
}

@(private)
fill_held :: proc(app: ^App, _: Asked, response: wire.Value, title: string) -> bool {
	d := &app.dialog
	if CONTEXT_PARTS[d.within - 1] != wire.str(response, "of") {
		return false
	}
	if wire.str(response, "entry") != "" {
		part, stood := d.within, d.stood
		open_answer(app, fmt.tprintf("Context · %s · %s", CONTEXT_PARTS[part - 1], title), wire.str(response, "text"))
		d.within, d.stood = part, stood
		return true
	}
	clear_items(d)
	for entry in wire.array(response, "entries") {
		offer(d, wire.str(entry, "id"), wire.str(entry, "label"), wire.str(entry, "about")).aside = strings.clone(short_count(wire.integer(entry, "tokens")))
	}
	d.at = clamp(d.stood, 0, max(len(d.items) - 1, 0))
	return true
}

@(private)
held_title :: proc(app: ^App) -> string {
	return fmt.tprintf("Context · %s · %d", CONTEXT_PARTS[app.dialog.within - 1], len(app.dialog.items))
}

@(private)
choose_held :: proc(app: ^App) {
	d := &app.dialog
	shown := fitting(d)
	if d.at >= len(shown) {
		return
	}
	d.stood = shown[d.at]
	item := d.items[d.stood]
	send(app, .Held, "list_context", {"of", CONTEXT_PARTS[d.within - 1]}, {"entry", item.value}, text = item.label)
}

@(private)
back_to_context :: proc(app: ^App) {
	part := app.dialog.within - 1
	open_dialog(app, .Context)
	app.dialog.at = part
}

// context_lines draw the window as a field of cells, each the same share of
// it, with what takes them beside. The cells of the part that is stood on have
// their color, and those of the others step back.
@(private)
context_lines :: proc(app: ^App, width: int) -> []Line {
	COLUMNS, ROWS :: 40, 5
	context.allocator = context.temp_allocator
	p := &app.palette
	muted := p[.Muted]
	whole := app.window if app.window > 0 else max(app.tokens, 1)
	// The parts are estimates, and the whole is what the provider counted.
	tools, past := app.tool_tokens, app.past_tokens
	if over := tools + past; over > app.tokens {
		tools, past = tools * app.tokens / over, past * app.tokens / over
	}
	Part :: struct {
		cell, name: string,
		tokens:     int,
		color:      Color,
	}
	kept := app.window * EVICTS / 100
	parts := [?]Part {
		{"■", "standing prompt", app.tokens - tools - past, p[.Link].fg},
		{"▣", fmt.tprintf("tools · %d", app.tool_count), tools, p[.Tool].fg},
		{"▤", "history", past, p[.Success].fg},
		{"□", "free", max(kept - app.tokens, 0), p[.Border].fg},
		{"·", "never filled", max(whole - max(kept, app.tokens), 0), p[.Border].fg},
	}
	lines := make([dynamic]Line)
	about := fmt.tprintf("%s/%s · window %s", app.provider, app.model, short_count(app.window)) if app.window > 0 else fmt.tprintf("%s/%s · window unknown · set context_window for it in config.jsonc", app.provider, app.model)
	if app.window > 0 {
		about = fmt.tprintf("%s · oldest turns leave at %s", about, short_count(kept))
	}
	append(&lines, Line{spans = one(fitted(about, width), muted)}, Line{})
	columns := COLUMNS if width >= COLUMNS + 38 else 0
	for row in 0 ..< ROWS {
		spans := make([dynamic]Span)
		for column in 0 ..< columns {
			at := (row * COLUMNS + column) * whole / (ROWS * COLUMNS)
			of, upto := parts[len(parts) - 1], 0
			for part in parts {
				upto += part.tokens
				if at < upto {
					of = part
					break
				}
			}
			append(&spans, Span{of.cell, {fg = of.color if of == parts[app.dialog.at] else p[.Muted].fg if at < app.tokens else p[.Border].fg}})
		}
		if row < 3 || app.window > 0 {
			part := parts[row]
			tenths := part.tokens * 1000 / whole
			chosen := row == app.dialog.at
			append(&spans, Span{"   " if columns > 0 else "", {}}, Span{CHOSEN + " " if chosen else "  ", {fg = p[.Accent].fg}}, Span{part.cell, {fg = part.color}}, Span{fmt.tprintf(" %-18s", part.name), {fg = p[.Foreground].fg, bold = chosen}}, Span{fmt.tprintf("%7s  %3d.%d%%", short_count(part.tokens), tenths / 10, tenths % 10), muted})
		}
		append(&lines, Line{spans = spans[:]})
	}
	return lines[:]
}
