package tui

import "core:fmt"
import "core:strings"
import "core:time"

// What the organism asks the person. It comes up by itself: see on_questions.

// A question may come up as the person types, whose Enter was not for it.
@(private)
UNSEEN :: time.Second

@(private)
open_question :: proc(app: ^App) -> (refused: string) {
	if len(app.questions) == 0 {
		return "nothing is asked"
	}
	d, q := &app.dialog, app.questions[0]
	d.id, d.session = strings.clone(q.id), strings.clone(q.session)
	d.title, d.detail = strings.clone(q.title), strings.clone(q.detail)
	d.expires, d.came = q.expires, time.tick_now()
	for choice in q.choices {
		offer(d, choice, choice, "")
	}
	return
}

@(private)
question_title :: proc(app: ^App) -> string {
	d := &app.dialog
	title := fmt.tprintf("Question · %s", span_of(max(time.tick_diff(time.tick_now(), d.expires), 0)))
	return fmt.tprintf("%s · session %s", title, d.session) if d.session != "" && d.session != app.session else title
}

@(private)
told_question :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	d, p := &app.dialog, &app.palette
	told := make([dynamic]Line)
	append(&told, ..wrap(one(tabs(strings.trim_space(d.title)), {fg = p[.Foreground].fg, bold = true}), width))
	if d.detail != "" {
		append(&told, ..wrap(one(tabs(strings.trim_space(d.detail)), {fg = p[.Foreground].fg}), width))
	}
	// What is to be allowed is to be read whole, as far as there is room.
	d.fits = 0
	if room := max(rows - len(d.items), 3); len(told) > room {
		d.fits = room - 1
		d.read = clamp(d.read, 0, len(told) - d.fits)
		more := len(told) - d.fits - d.read
		said := Span{fmt.aprintf("… %d more line%s: PgDn reads on", more, "" if more == 1 else "s"), {fg = p[.Danger].fg}} if more > 0 else Span{"That was all of it: PgUp goes back", {fg = p[.Muted].fg}}
		remove_range(&told, 0, d.read)
		resize_dynamic_array(&told, room)
		told[d.fits] = {spans = one(said.text, said.style)}
	}
	if roomy && len(told) + 1 + len(d.items) <= rows {
		append(&told, Line{})
	}
	return told[:]
}

@(private)
question_ahead :: proc(app: ^App, _: Item, n: int, spans: ^[dynamic]Span) {
	append(spans, Span{fmt.tprint(n + 1), {fg = app.palette[.Muted].fg}}, Span{"  ", {}})
}

// Its look is not typed in: a number chooses.
@(private)
question_key :: proc(app: ^App, key: Key) -> bool {
	if n := int(key.r - '1'); key.code == .Rune && key.mods == {} && n >= 0 && n < len(app.dialog.items) {
		app.dialog.at = n
		dialog_choose(app)
	}
	return true
}

@(private)
answer_question :: proc(app: ^App) {
	d := &app.dialog
	if item := stood_item(d); item != nil {
		send(app, .Answer, "answer_question", {"question_id", d.id}, {"answer", item.value}, session = d.session)
		close_dialog(app)
	}
}

@(private)
question_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	append(hints, hint({code = .Enter}, "answer"), Hint{sign = fmt.tprintf("1–%d", len(app.dialog.items)), does = "answer"})
}
