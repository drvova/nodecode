package tui

import "../client"
import "core:fmt"
import "core:strings"
import "core:time"

// /btw asks beside the conversation. The question and its answer are the
// dialog's alone, over the turn that goes on, and go with it.

@(private)
BTW :: "/btw "
// And what begins a task that is done beside the turn, in a session of its own.
@(private)
ERRAND :: "/errand "

@(private)
ask_beside :: proc(app: ^App, question: string) {
	if question == "" {
		set_text(&app.editor, BTW)
		changed(app)
		notice(app, "type what to ask beside the conversation")
		return
	}
	close_dialog(app)
	d := &app.dialog
	d.kind, d.loading, d.came = .Beside, true, time.tick_now()
	d.id, d.session, d.title = client.new_command(), strings.clone(app.session), strings.clone(question)
	send(app, .Beside, "slash", {"line", fmt.tprintf("btw %s", question)}, request = d.id)
}

// beside_answered takes an answer, or why there is none, unless its dialog was
// closed meanwhile.
@(private)
beside_answered :: proc(app: ^App, id, text: string, bad := false) {
	d := &app.dialog
	if d.kind != .Beside || d.id != id || !d.loading {
		return
	}
	keep(&d.detail, strings.trim_space(text))
	d.loading, d.bad = false, bad
}

// beside_told is the question, over the answer.
@(private)
beside_told :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	MOST :: 4
	context.allocator = context.temp_allocator
	style := Style{fg = app.palette[.Foreground].fg, bold = true}
	told := make([dynamic]Line)
	append(&told, ..wrap(one(tabs(app.dialog.title), style), width))
	if most := clamp(rows - 1, 1, MOST); len(told) > most {
		resize_dynamic_array(&told, most)
		last := &told[most - 1]
		last.spans = one(fitted(fmt.tprintf("%s …", plain_text(last^)), width), style)
	}
	if roomy && len(told) + 1 < rows {
		append(&told, Line{})
	}
	return told[:]
}

@(private)
beside_lines :: proc(app: ^App, width: int) -> []Line {
	context.allocator = context.temp_allocator
	d, p := &app.dialog, &app.palette
	switch {
	case d.loading:
		spent := time.tick_since(d.came)
		spans := make([]Span, 2)
		spans[0] = {DIVIDING[int(spent / SPIN) % len(DIVIDING)], {fg = p[.Accent].fg}}
		spans[1] = {fmt.tprintf(" answering · %s", brief(spent)), p[.Muted]}
		lines := make([]Line, 1)
		lines[0].spans = spans
		return lines
	case d.bad:
		style := p[.Danger]
		return wrap(one(tabs(fmt.tprintf("No answer: %s", d.detail)), style), width, one("✕ ", style), one("  ", {}))
	}
	lines := markdown(d.detail, width, p)
	for &line in lines {
		if line.source != "" {
			// The word to click is the transcript's; Enter copies all of it here.
			line.aside = ""
		}
	}
	return lines
}

@(private)
beside_move :: proc(app: ^App, by: int) {
	app.dialog.top = clamp(app.dialog.top + by, 0, max(int) / 2)
}

@(private)
copy_beside :: proc(app: ^App) {
	d := &app.dialog
	if !d.loading && !d.bad {
		copy_text(d.detail)
		close_dialog(app)
		notice(app, "copied")
	}
}

@(private)
beside_hints :: proc(app: ^App, over: bool, hints: ^[dynamic]Hint) {
	d := &app.dialog
	if over {
		append(hints, Hint{sign = "↑↓", does = "scroll"})
	}
	if !d.loading && !d.bad {
		append(hints, hint({code = .Enter}, "copy"))
	}
	hint_full(app, over, hints)
	append(hints, hint({code = .Escape}, "stop" if d.loading else "close"))
}

@(private)
close_beside :: proc(app: ^App) {
	if app.dialog.loading {
		// Nobody waits for it any more.
		client.send(app.link, client.command("stop_beside", app.dialog.session))
	}
}
