package tui

import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:time"

// The list of sessions, how each stands, and what the one stood on is about.
// And the menu, which has them among the other things to go to.

State :: enum {
	// Nothing was asked in it yet.
	New,
	Working,
	Asking,
	Done,
	Stopped,
	Failed,
}

@(private)
STATES := [State]struct {
	name, mark, word: string,
	tone:             Tone,
} {
	.New     = {"", "·", "new", .Muted},
	.Working = {"working", "●", "working", .User},
	.Asking  = {"asking", "?", "needs you", .User},
	.Done    = {"done", "✓", "done", .Success},
	.Stopped = {"stopped", "■", "stopped", .Muted},
	.Failed  = {"failed", "✕", "failed", .Danger},
}

@(private)
state_of :: proc(name: string) -> State {
	for known, state in STATES {
		if known.name == name {
			return state
		}
	}
	return .New
}

// Preview is what is said of the session stood on. Its texts are its own.
@(private)
Preview :: struct {
	id, folder, prompt, answer, problem: string,
	turns:                               int,
	files:                               [dynamic]Previewed_File,
	// The one that is being read, a string of an item's. One is asked for at a time.
	asked:                               string,
	// Its session went on since.
	stale:                               bool,
}

@(private)
Previewed_File :: struct {
	path:           string,
	added, removed: int,
}

@(private)
forget_preview :: proc(v: ^Preview) {
	for text in ([]string{v.id, v.folder, v.prompt, v.answer, v.problem, v.asked}) {
		delete(text)
	}
	for file in v.files {
		delete(file.path)
	}
	delete(v.files)
	v^ = {}
}

@(private)
PINS :: "Pinned"

@(private)
fill_sessions :: proc(app: ^App, response: wire.Value) {
	d := &app.dialog
	first := d.loading
	stood := ""
	if shown := fitting(d); d.at < len(shown) {
		stood = strings.clone(d.items[shown[d.at]].value, context.temp_allocator)
	}
	clear_items(d)
	for entry in wire.array(response, "sessions") {
		id, folder := wire.str(entry, "id"), wire.str(entry, "working_directory")
		title := wire.str(entry, "title")
		elsewhere := folder != app.where_
		item := offer(d, id, title if title != "" else id, short_path(folder) if elsewhere else "", here = id == app.session)
		item.elsewhere = elsewhere
		item.state = state_of(wire.str(entry, "state"))
		item.aside = fmt.aprintf("%-9s %8s", STATES[item.state].word, age_of(wire.str(entry, "updated_at")))
		pinned := wire.at(entry, "pinned").(bool) or_else false
		item.group = strings.clone(PINS if pinned else day_of(wire.str(entry, "updated_at")))
	}
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {return a.group == PINS && b.group != PINS})
	d.loading = false
	if first {
		d.tab = 0
	}
	d.preview.stale = !first
	for n, i in fitting(d) {
		if first && d.items[n].here || !first && d.items[n].value == stood {
			d.at = i
		}
	}
}

// pulse_sessions reads the list again now and then while it is open, and
// answers how long until the next time, or -1.
@(private)
pulse_sessions :: proc(app: ^App, now: time.Tick) -> time.Duration {
	EVERY :: 2 * time.Second
	d := &app.dialog
	if d.kind != .Sessions || d.loading {
		return -1
	}
	at_work := app.busy || app.elsewhere > 0
	for item in d.items {
		at_work ||= item.state == .Working || item.state == .Asking
	}
	if !at_work {
		return -1
	}
	if left := EVERY - time.tick_diff(d.asked, now); left > 0 {
		return left
	}
	d.asked = now
	if !app.lost {
		send(app, .Sessions, "list_sessions")
	}
	return EVERY
}

// want_preview asks for the session stood on, unless it is there. While one is
// being read another waits: going down a long list asks for few of it.
@(private)
want_preview :: proc(app: ^App, item: Item) {
	v := &app.dialog.preview
	if v.asked != "" || v.id == item.value && !v.stale || app.lost {
		return
	}
	v.asked, v.stale = strings.clone(item.value), false
	send(app, .Preview, "preview_session", session = item.value)
}

@(private)
take_preview :: proc(app: ^App, response: wire.Value) {
	d := &app.dialog
	if d.kind != .Sessions {
		return
	}
	v := &d.preview
	forget_preview(v)
	v.id, v.folder = strings.clone(wire.str(response, "id")), strings.clone(wire.str(response, "folder"))
	v.prompt, v.answer, v.problem = strings.clone(wire.str(response, "prompt")), strings.clone(wire.str(response, "answer")), strings.clone(wire.str(response, "problem"))
	v.turns = wire.integer(response, "turns")
	for file in wire.array(response, "files") {
		append(&v.files, Previewed_File{strings.clone(wire.str(file, "path")), wire.integer(file, "added"), wire.integer(file, "removed")})
	}
}

// refuse_preview puts the reason where the session would be told of, so that it
// is not asked for again at every drawing.
@(private)
refuse_preview :: proc(app: ^App, reason: string) {
	v := &app.dialog.preview
	id := strings.clone(v.asked)
	forget_preview(v)
	v.id, v.problem = id, strings.clone(reason)
}

// draw_preview tells of a session in a panel beside the list.
@(private)
draw_preview :: proc(app: ^App, item: Item, left, y, width, height: int) {
	s, p := &app.screen, &app.palette
	want_preview(app, item)
	fill(s, left, y, width, height, p[.Toast].bg)
	x := left + 2
	inner := width - 4
	muted := Style{fg = p[.Muted].fg}
	row, last := y + 1, y + height - 1
	put(s, x, row, fitted(item.label, inner), {fg = p[.Session_Title].fg})
	row += 1
	v := &app.dialog.preview
	if v.id != item.value {
		put(s, x, row, "Reading…", muted)
		return
	}
	put(s, x, row, fitted(fmt.tprintf("%d turn%s · %s", v.turns, "" if v.turns == 1 else "s", short_path(v.folder)), inner), muted)
	row += 2

	// The files have their rows first: the reply takes what is left.
	FILES, PROMPT :: 4, 3
	files := min(len(v.files), FILES)
	below := 0 if files == 0 else files + 2 + int(len(v.files) > FILES)
	part :: proc(app: ^App, heading, text: string, tone: Tone, x, width, last: int, row: ^int, most: int) {
		s, p := &app.screen, &app.palette
		room := min(last - row^ - 1, most)
		if text == "" || room < 1 {
			return
		}
		context.allocator = context.temp_allocator
		put(s, x, row^, heading, {fg = p[.Muted].fg})
		row^ += 1
		lines := wrap(inline(tabs(strings.trim_space(text)), {fg = p[tone].fg}, p), width - 1)
		for text_line, i in lines[:min(len(lines), room)] {
			at := x
			for span in text_line.spans {
				style := span.style
				style.bg = {}
				at = put(s, at, row^, span.text, style, x + width - 1)
			}
			if i == room - 1 && len(lines) > room {
				put(s, at, row^, "…", {fg = p[.Muted].fg})
			}
			row^ += 1
		}
		row^ += 1
	}
	part(app, "You asked", v.prompt, .Foreground, x, inner, last, &row, PROMPT)
	if v.problem != "" {
		part(app, "What went wrong", v.problem, .Danger, x, inner, last - below, &row, max(int))
	} else {
		part(app, "So far" if item.state == .Working || item.state == .Asking else "Last reply", v.answer, .Foreground, x, inner, last - below, &row, max(int))
	}
	if files == 0 || row + 1 >= last {
		return
	}
	put(s, x, row, "Changed", muted)
	row += 1
	for file, i in v.files {
		if row >= last {
			return
		}
		if i == FILES {
			put(s, x, row, fmt.tprintf("+%d more", len(v.files) - FILES), muted)
			return
		}
		added, removed := fmt.tprintf(" +%d", file.added) if file.added > 0 else "", fmt.tprintf(" −%d", file.removed) if file.removed > 0 else ""
		at := put(s, x, row, fitted(file.path, inner - width_of(added) - width_of(removed)), {fg = p[.Foreground].fg})
		at = put(s, at, row, added, {fg = p[.Added].fg})
		put(s, at, row, removed, {fg = p[.Removed].fg})
		row += 1
	}
}

// fill_menu puts what the gateway lists in the menu, ahead of the themes.
@(private)
fill_menu :: proc(app: ^App, response: wire.Value, what: string) {
	d := &app.dialog
	stood := ""
	if shown := fitting(d); d.at < len(shown) {
		stood = strings.clone(d.items[shown[d.at]].value, context.temp_allocator)
	}
	for entry in wire.array(response, what) {
		item := Item{}
		if what == "sessions" {
			id, title, folder := wire.str(entry, "id"), wire.str(entry, "title"), wire.str(entry, "working_directory")
			if id == app.session || title == "" {
				continue
			}
			state := state_of(wire.str(entry, "state"))
			item = {value = strings.clone(id), label = strings.clone(title), lead = strings.clone("session")}
			item.about = strings.clone(STATES[state].word if folder == app.where_ else fmt.tprintf("%s · %s", STATES[state].word, short_path(folder)))
			item.aside = strings.clone(age_of(wire.str(entry, "updated_at")))
		} else {
			provider, model := wire.str(entry, "provider"), wire.str(entry, "model")
			item = {value = fmt.aprintf("%s/%s", provider, model), label = strings.clone(model), about = strings.clone(provider), lead = strings.clone("  model")}
		}
		append(&d.items, item)
	}
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {
		place :: proc(item: Item) -> int {
			switch strings.trim_space(item.lead) {
			case "command":
				return 0
			case "session":
				return 1
			case "model":
				return 2
			}
			return 3
		}
		return place(a) < place(b)
	})
	d.loading = false
	for n, i in fitting(d) {
		if d.items[n].value == stood && d.at > 0 {
			d.at = i
		}
	}
}

// rank_menu puts those first whose name begins with what is looked for, then
// those that have it in the name.
@(private)
rank_menu :: proc(d: ^Dialog, found: []int, word: string) {
	rank :: proc(item: Item, word: string) -> int {
		name := strings.to_lower(strings.trim_prefix(item.label, "/"), context.temp_allocator)
		switch at := strings.index(name, strings.trim_prefix(word, "/")); at {
		case 0:
			return 0
		case -1:
			return 2
		}
		return 1
	}
	ordered := make([dynamic]int, 0, len(found), context.temp_allocator)
	for wanted in 0 ..= 2 {
		for n in found {
			if rank(d.items[n], word) == wanted {
				append(&ordered, n)
			}
		}
	}
	copy(found, ordered[:])
}
