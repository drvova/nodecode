package tui

import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// A dialog stands where the composer does, over the transcript's end: a list
// that typing filters, or what a local command prints.

Dialog_Kind :: enum {
	None,
	Help,
	History,
	Sessions,
	Tree,
	Models,
	Effort,
	Themes,
	Cells,
	// What the organism asks the person. Its look is not typed in: a number chooses.
	Question,
	Local,
}

Item :: struct {
	// What Enter gives; what is shown; what stands at the right.
	value, label, about: string,
	// The one in use.
	here:                bool,
	depth:               int,
}

Dialog :: struct {
	kind:    Dialog_Kind,
	items:   [dynamic]Item,
	loading: bool,
	look:    Editor,
	at, top: int,
	full:    bool,
	// F2: the look is the new name of this session.
	naming:  string,
	local:   ^Local,
	// How many rows it shows, as last drawn.
	rows:    int,
	// Themes: the one to go back to.
	theme:   string,
	// Question: which, all it says, and when it came up under the person's hands.
	id, session, title, detail: string,
	expires, came: time.Tick,
}

@(private)
DIALOG_TITLES := [Dialog_Kind]string {
	.None     = "",
	.Help     = "Keys and commands",
	.History  = "Prompts",
	.Sessions = "Sessions",
	.Tree     = "Turns",
	.Models   = "Models",
	.Effort   = "Effort",
	.Themes   = "Themes",
	.Cells    = "Cells",
	.Question = "",
	.Local    = "",
}

@(private)
open_dialog :: proc(app: ^App, kind: Dialog_Kind) {
	if app.dialog.kind == kind {
		close_dialog(app)
		return
	}
	close_dialog(app)
	d := &app.dialog
	d.kind = kind
	#partial switch kind {
	case .Help:
		for about, action in ACTIONS {
			chords := make([dynamic]string, context.temp_allocator)
			for key in app.keys.actions[action] {
				append(&chords, chord_of(key))
			}
			if len(chords) > 0 {
				offer(d, "", strings.join(chords[:], ", ", context.temp_allocator), about.about)
			}
		}
		for pair in ([][2]string{
			{"esc", "interrupt the turn; twice when none runs, the session's turns"},
			{"ctrl+c", "clear the composer, then interrupt the turn, then quit"},
			{"left", "with an empty composer, pick a session"},
			{"@", "complete a file's path"},
			{"!command", "run a command here, beside the session"},
		}) {
			offer(d, "", pair[0], pair[1])
		}
		for bound in app.keys.lines {
			offer(d, "", chord_of(bound.key), bound.line)
		}
		for command in app.commands {
			offer(d, command.text, command.text, command.about)
		}
	case .History:
		for prompt in app.prompts {
			line, _, rest := strings.partition(strings.trim_space(prompt), "\n")
			offer(d, prompt, line, fmt.tprintf("+%d lines", strings.count(rest, "\n") + 1) if rest != "" else "")
		}
	case .Sessions:
		d.loading = true
		send(app, .Sessions, "list_sessions")
	case .Tree:
		d.loading = true
		send(app, .Turns, "list_turns")
	case .Models:
		d.loading = true
		send(app, .Models, "list_models")
	case .Cells:
		d.loading = true
		send(app, .Cells, "list_cells")
	case .Question:
		if len(app.questions) == 0 {
			d.kind = .None
			notice(app, "nothing is asked")
			return
		}
		q := app.questions[0]
		d.id, d.session = strings.clone(q.id), strings.clone(q.session)
		d.title, d.detail = strings.clone(q.title), strings.clone(q.detail)
		d.expires, d.came = q.expires, time.tick_now()
		for choice, i in q.choices {
			offer(d, choice, fmt.tprintf("%d  %s", i + 1, choice), "")
		}
	case .Effort:
		offer(d, "default", "default", "as the settings or the model have it")
		for rung in app.efforts {
			offer(d, rung, rung, "", here = rung == app.effort)
		}
		if len(app.efforts) == 0 {
			close_dialog(app)
			notice(app, fmt.tprintf("%s/%s has no effort to pick", app.provider, app.model))
			return
		}
	case .Themes:
		d.theme = strings.clone(app.theme)
		for name in theme_names(app.home) {
			offer(d, name, name, "", here = name == app.theme)
		}
	}
	stand_on_here(d)
}

@(private)
offer :: proc(d: ^Dialog, value, label, about: string, here := false, depth := 0) {
	append(&d.items, Item{strings.clone(value), strings.clone(label), strings.clone(about), here, depth})
}

@(private)
stand_on_here :: proc(d: ^Dialog) {
	for item, i in d.items {
		if item.here {
			d.at = i
		}
	}
}

@(private)
clear_items :: proc(d: ^Dialog) {
	for item in d.items {
		delete(item.value)
		delete(item.label)
		delete(item.about)
	}
	clear(&d.items)
}

@(private)
close_dialog :: proc(app: ^App) {
	d := &app.dialog
	if d.kind == .Themes && d.theme != app.theme {
		// One was only looked at.
		keep(&app.theme, d.theme)
		repaint(app)
	}
	if d.local != nil {
		close_local(d.local)
	}
	clear_items(d)
	empty(&d.look)
	delete(d.naming)
	delete(d.theme)
	delete(d.id)
	delete(d.session)
	delete(d.title)
	delete(d.detail)
	d^ = {items = d.items, look = d.look, full = d.full}
}

@(private)
fill_dialog :: proc(app: ^App, kind: Asked, response: wire.Value) {
	d := &app.dialog
	#partial switch kind {
	case .Sessions:
		if d.kind != .Sessions {
			return
		}
		first := d.loading
		clear_items(d)
		for entry in wire.array(response, "sessions") {
			id, folder := wire.str(entry, "id"), wire.str(entry, "working_directory")
			running := wire.at(entry, "running").(bool) or_else false
			title := wire.str(entry, "title")
			offer(d, id, title if title != "" else id, fmt.tprintf("%s%s · %s", "running · " if running else "", short_path(folder), age_of(wire.str(entry, "updated_at"))), here = id == app.session)
		}
		if first {
			stand_on_here(d)
		}
	case .Turns:
		if d.kind != .Tree {
			return
		}
		clear_items(d)
		offer(d, "0", "the start", "")
		at_start := true
		depths := make([dynamic]int, context.temp_allocator)
		append(&depths, 0)
		for turn in wire.array(response, "turns") {
			number, parent := wire.integer(turn, "number"), wire.integer(turn, "parent")
			// A turn that does not follow the one before it is a branch, and moves in.
			depth := depths[min(parent, len(depths) - 1)] + (0 if parent == number - 1 else 1)
			append(&depths, depth)
			head := wire.at(turn, "head").(bool) or_else false
			at_start &= !head
			shown := wire.at(turn, "shown").(bool) or_else false
			offer(d, fmt.tprint(number), wire.str(turn, "prompt"), "here" if head else "" if shown else "left behind", here = head, depth = min(depth, 12))
		}
		d.items[0].here = at_start
		stand_on_here(d)
	case .Models:
		if d.kind != .Models {
			return
		}
		clear_items(d)
		for entry in wire.array(response, "models") {
			provider, model := wire.str(entry, "provider"), wire.str(entry, "model")
			name := wire.str(entry, "name")
			offer(d, fmt.tprintf("%s/%s", provider, model), fmt.tprintf("%s/%s", provider, model), name if name != model else "", here = provider == app.provider && model == app.model)
		}
		stand_on_here(d)
	case .Cells:
		if d.kind != .Cells {
			return
		}
		clear_items(d)
		for entry in wire.array(response, "cells") {
			name, state := wire.str(entry, "name"), wire.str(entry, "state")
			changed := wire.at(entry, "changed").(bool) or_else false
			offer(d, name, name, fmt.tprintf("%s%s · %s", state, ", changed since" if changed else "", wire.str(entry, "description")), here = state == "on")
		}
	}
	d.loading = false
}

// fitting is the items the look leaves, by their place in the list. Every word
// of it is to be there, in any order.
@(private)
fitting :: proc(d: ^Dialog) -> []int {
	found := make([dynamic]int, context.temp_allocator)
	words := strings.fields(strings.to_lower(said(&d.look), context.temp_allocator), context.temp_allocator)
	if d.naming != "" {
		words = nil
	}
	next: for item, i in d.items {
		text := strings.to_lower(strings.concatenate({item.label, " ", item.about}, context.temp_allocator), context.temp_allocator)
		for word in words {
			if !strings.contains(text, word) {
				continue next
			}
		}
		append(&found, i)
	}
	return found[:]
}

@(private)
dialog_type :: proc(app: ^App, text: string) {
	d := &app.dialog
	if d.kind == .Local || d.kind == .Question {
		return
	}
	insert(&d.look, text)
	if d.naming == "" {
		d.at, d.top = 0, 0
		preview_theme(app)
	}
}

@(private)
preview_theme :: proc(app: ^App) {
	d := &app.dialog
	if shown := fitting(d); d.kind == .Themes && d.at < len(shown) {
		keep(&app.theme, d.items[shown[d.at]].value)
		repaint(app)
	}
}

@(private)
dialog_move :: proc(app: ^App, by: int) {
	d := &app.dialog
	count := len(fitting(d))
	if d.kind == .Local {
		d.top = max(d.top - by, 0)
		return
	}
	// One step past an end comes round; a page stops there.
	if abs(by) == 1 && count > 0 {
		d.at = (d.at + by + count) % count
	} else {
		d.at = clamp(d.at + by, 0, max(count - 1, 0))
	}
	preview_theme(app)
}

@(private)
dialog_key :: proc(app: ^App, key: Key) {
	d := &app.dialog
	k := &app.keys
	page := max(d.rows - 1, 1)
	ctrl := key.mods == {.Ctrl}
	switch {
	case is(k, key, .Toggle_Dialog_Fullscreen):
		d.full = !d.full
	case key.code == .Escape && d.naming != "":
		keep(&d.naming, "")
		empty(&d.look)
	case key.code == .Escape && len(d.look.text) > 0:
		empty(&d.look)
		d.at, d.top = 0, 0
		preview_theme(app)
	case key.code == .Escape,
	     is(k, key, .Sessions_Dialog) && d.kind == .Sessions,
	     is(k, key, .History_Dialog) && d.kind == .History:
		close_dialog(app)
	case key.code == .Enter && (d.kind != .Question || time.tick_since(d.came) > UNSEEN):
		dialog_choose(app)
	case key.code == .Up, ctrl && key.r == 'p':
		dialog_move(app, -1)
	case key.code == .Down, ctrl && key.r == 'n':
		dialog_move(app, 1)
	case key.code == .Page_Up:
		dialog_move(app, -page)
	case key.code == .Page_Down:
		dialog_move(app, page)
	case key.code == .Home:
		dialog_move(app, -max(int) / 2)
	case key.code == .End:
		dialog_move(app, max(int) / 2)
	case d.kind == .Local && ctrl && key.r == 'x':
		sync.atomic_store(&d.local.stop, true)
	case d.kind == .Question:
		if n := int(key.r - '1'); key.code == .Rune && key.mods == {} && n >= 0 && n < len(d.items) {
			d.at = n
			dialog_choose(app)
		}
	case is(k, key, .Rename) && d.kind == .Sessions && d.naming == "":
		if shown := fitting(d); d.at < len(shown) {
			item := d.items[shown[d.at]]
			d.at = shown[d.at]
			keep(&d.naming, item.value)
			set_text(&d.look, item.label)
		}
	case d.kind != .Local:
		length := len(d.look.text)
		if key.code == .Rune || key.code == .Backspace || key.code == .Delete || key.code == .Left || key.code == .Right {
			edit(&d.look, key)
		}
		if len(d.look.text) != length && d.naming == "" {
			d.at, d.top = 0, 0
			preview_theme(app)
		}
	}
}

// A question may come up as the person types, whose Enter was not for it.
@(private)
UNSEEN :: time.Second

@(private)
dialog_choose :: proc(app: ^App) {
	d := &app.dialog
	if d.kind == .Local {
		sync.lock(&d.local.lock)
		ended := d.local.ended
		sync.unlock(&d.local.lock)
		if ended {
			draft := local_draft(d.local)
			close_dialog(app)
			paste(&app.editor, draft)
			changed(app)
		}
		return
	}
	if d.naming != "" {
		name := strings.trim_space(said(&d.look))
		send(app, .Rename, "slash", {"line", fmt.tprintf("rename %s", name)}, session = d.naming)
		keep(&d.naming, "")
		empty(&d.look)
		return
	}
	shown := fitting(d)
	if d.at >= len(shown) {
		return
	}
	kind := d.kind
	value := strings.clone(d.items[shown[d.at]].value, context.temp_allocator)
	if kind == .Question {
		send(app, .Answer, "answer_question", {"question_id", d.id}, {"answer", value}, session = d.session)
	}
	if kind == .Cells {
		on := d.items[shown[d.at]].here && !strings.contains(d.items[shown[d.at]].about, ", changed since")
		notice(app, fmt.tprintf("turning %s %s", value, "off" if on else "on"))
		send(app, .Cell, "slash", {"line", fmt.tprintf("cells %s %s", value, "off" if on else "on")})
		return
	}
	if kind == .Themes {
		choose_theme(app, value)
		keep(&d.theme, value)
	}
	close_dialog(app)
	#partial switch kind {
	case .Help:
		if value != "" {
			set_text(&app.editor, value)
			insert(&app.editor, " ")
			changed(app)
		}
	case .History:
		set_text(&app.editor, value)
		changed(app)
		app.quiet = true
	case .Sessions:
		switch_to(app, value)
	case .Tree:
		line(app, fmt.tprintf("/tree %s", value))
	case .Models:
		line(app, fmt.tprintf("/models %s", value))
	case .Effort:
		line(app, fmt.tprintf("/effort %s", value))
	}
}

// short_path has the home folder as ~.
@(private)
short_path :: proc(path: string) -> string {
	home := os.get_env("HOME", context.temp_allocator)
	if home != "" && (path == home || strings.has_prefix(path, home) && path[len(home)] == '/') {
		return fmt.tprintf("~%s", path[len(home):])
	}
	return path
}

// age_of is how long ago a stamp was, in one unit.
@(private)
age_of :: proc(at: string) -> string {
	moment, read := time.rfc3339_to_time_utc(at)
	if read == 0 {
		return ""
	}
	minutes := int(time.duration_minutes(time.since(moment)))
	switch {
	case minutes < 1:
		return "now"
	case minutes < 60:
		return fmt.tprintf("%dm", minutes)
	case minutes < 24 * 60:
		return fmt.tprintf("%dh", minutes / 60)
	}
	return fmt.tprintf("%dd", minutes / 60 / 24)
}
