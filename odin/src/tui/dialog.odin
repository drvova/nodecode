package tui

import "../gateway"
import "../home"
import "../profiles"
import "../sys"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// A dialog stands where the composer does, over the transcript's end: a list
// that typing filters, or what a local command prints.

Dialog_Kind :: enum {
	None,
	// Commands, sessions, models and themes in one list.
	Menu,
	Help,
	History,
	Sessions,
	Tree,
	Models,
	Effort,
	Themes,
	Cells,
	Viewport,
	Evict,
	Gateway,
	Profiles,
	Rename,
	// What fills the model's window.
	Context,
	// How the organism stands, and what was spent: a line for each fact.
	Status,
	Usage,
	// Sheets, over the whole screen: see sheet.odin.
	Generations,
	Settings,
	Review,
	// What a command answered, where that is more than a line.
	Answer,
	// What the organism asks the person. Its look is not typed in: a number chooses.
	Question,
	Local,
	// What the session's code runs, and one of them: see execs.odin.
	Execs,
	Exec,
	// Its look goes over the transcript: see find.odin.
	Find,
}

Item :: struct {
	// What Enter gives; what is shown; what is said of it beside.
	value, label, about: string,
	// What stands ahead of the label, and at the right end.
	lead, aside:         string,
	// What heads it and those after it that have the same.
	group:               string,
	// The one in use.
	here:                bool,
	bad:                 bool,
	// Of another folder than the session's.
	elsewhere:           bool,
	// It is there to be read: Enter does nothing on it.
	still:               bool,
	// Sessions: how it stands.
	state:               State,
}

Dialog :: struct {
	kind:    Dialog_Kind,
	items:   [dynamic]Item,
	loading: bool,
	look:    Editor,
	at, top: int,
	full:    bool,
	// Sessions: 0 this folder's, 1 all. Usage: which range.
	tab:     int,
	// F2: the look is the new name of this session.
	naming:  string,
	local:   ^Local,
	exec:    ^Exec_View,
	// Execs, Exec, Sessions: when it was last asked how things stand.
	asked:   time.Tick,
	preview: Preview,
	selves:  ^Selves,
	settings: ^Settings,
	review:  ^Review,
	// Models, Themes: the setting it picks for, and goes back to. Without one
	// they are the session's and the shell's.
	back:    string,
	// How many rows it shows, as last drawn.
	rows:    int,
	// Themes: the one to go back to.
	theme:   string,
	// Question: which, all it says, and when it came up under the person's hands.
	id, session, title, detail: string,
	// Muted, beside the title.
	beside:  string,
	expires, came: time.Tick,
}

// What a dialog is headed by, what its search asks for if it has one, what
// Enter does, whether the item in use is marked, and what is said of it all.
@(private)
DIALOGS := [Dialog_Kind]struct {
	title, look, enter: string,
	marks:              bool,
	about:              string,
} {
	.None     = {},
	.Menu     = {"Menu", "Search commands, sessions, models and themes", "go", false, ""},
	.Help     = {"Shortcuts (%d)", "Type to search shortcuts…", "to composer", false, ""},
	.History  = {"History (%d)", "Type to search prompts…", "to composer", false, ""},
	.Sessions = {"Sessions", "Search names and folders", "open", false, ""},
	.Tree     = {"Session tree", "Search checkpoints", "navigate", false, ""},
	.Models   = {"Models", "Search models", "select", true, ""},
	.Effort   = {"Reasoning effort", "", "select", true, ""},
	.Themes   = {"Themes", "Search themes", "select", false, ""},
	.Cells    = {"Cells", "Search cells", "on or off", true, ""},
	.Viewport = {"Viewport", "", "select", true, "Ctrl+O switches them too"},
	.Evict    = {"Evict context", "", "evict", false, "Drop the oldest turns from what the model is sent; the transcript keeps them"},
	.Gateway  = {"Gateway", "", "do it", false, "This organism kept running by the operating system: in the background, at every login"},
	.Profiles = {"Profiles", "Search profiles", "go on in it", true, ""},
	.Rename   = {"Name this session", "Type a new name", "name it", false, ""},
	.Context  = {"Context", "", "", false, ""},
	.Status   = {"Status", "", "details / refresh", false, ""},
	.Usage    = {"Usage", "", "open session", false, ""},
	.Generations = {},
	.Settings = {},
	.Review   = {},
	.Answer   = {"Answer", "Search", "copy", false, ""},
	.Question = {"", "", "answer", false, ""},
	.Local    = {},
	.Execs    = {"Execs (%d)", "", "open", false, ""},
	.Exec     = {},
	.Find     = {"", "Type to find in the conversation…", "", false, ""},
}

// The lead of a turn in the tree is the time in so many bytes, then its marks.
@(private)
TREE_CLOCK :: 7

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
	case .Menu:
		for command in app.commands {
			item := offer(d, command.text, command.text, command.about)
			item.lead, item.aside = strings.clone("command"), strings.clone(key_of(app, command.text))
		}
		d.loading = true
		send(app, .Sessions, "list_sessions")
		send(app, .Models, "list_models")
		for name in theme_names(app.home) {
			offer(d, name, name, "in use" if name == app.theme else "").lead = strings.clone("  theme")
		}
	case .Help:
		offer_guide(app)
	case .History:
		for prompt in app.prompts {
			first, _, rest := strings.partition(strings.trim_space(prompt), "\n")
			offer(d, prompt, first, fmt.tprintf("+%d lines", strings.count(rest, "\n") + 1) if rest != "" else "")
		}
	case .Viewport:
		offer(d, "standard", "Standard", "each call as its name, input and output on a click", here = !app.developer)
		offer(d, "developer", "Developer", "every call with its code, its output previewed", here = app.developer)
	case .Evict:
		offer(d, "50", "Half the history", "50% of the retained turns, oldest first")
		offer(d, "25", "A quarter of it", "25% of the retained turns, oldest first")
		offer(d, "75", "Three quarters of it", "75% of the retained turns, oldest first")
		offer(d, "100", "All of it that can go", "100% of the retained turns, oldest first")
	case .Gateway:
		offer(d, "status", "Where it stands", "serving or not, and whether it starts at login")
		offer(d, "on", "Turn it on", "run it in the background from now on, and at every login")
		offer(d, "restart", "Restart it", "on this build, with the config as it is now")
		offer(d, "off", "Turn it off", "stop it, and stop starting it at login")
		offer(d, "logs", "Its recent log", "the last lines it wrote")
	case .Profiles:
		for name in profiles.names() {
			root := home.root_of(name, context.temp_allocator)
			offer(d, name, name, short_path(root), here = root == app.home.root)
		}
	case .Find:
		app.view.sought = app.view.first + app.view.height - 1
		clear(&app.view.found)
	case .Rename:
		d.naming = strings.clone(app.session)
		set_text(&d.look, app.title)
	case .Sessions:
		d.loading, d.asked = true, time.tick_now()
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
	case .Status:
		d.beside = strings.clone("serving organism")
		ask_facts(app)
	case .Usage:
		d.tab = int(gateway.Range.Week)
		ask_facts(app)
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
		offer(d, "default", "Default", "Use the provider default", here = app.effort == "")
		for rung in app.efforts {
			offer(d, rung, rung, "Answer without reasoning." if rung == "off" || rung == "none" else "", here = rung == app.effort)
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
offer :: proc(d: ^Dialog, value, label, about: string, here := false) -> (item: ^Item) {
	append(&d.items, Item{value = strings.clone(value), label = strings.clone(label), about = strings.clone(about), here = here})
	return &d.items[len(d.items) - 1]
}

// ask_facts reads what a page of facts shows, for the range it is at.
@(private)
ask_facts :: proc(app: ^App) {
	d := &app.dialog
	d.loading = true
	if d.kind == .Status {
		send(app, .Facts, "overview")
	} else {
		send(app, .Facts, "usage", {"range", gateway.RANGES[gateway.Range(d.tab)].word})
	}
}

// open_usage shows a range, or goes over to it.
@(private)
open_usage :: proc(app: ^App, range: gateway.Range) {
	if app.dialog.kind != .Usage {
		open_dialog(app, .Usage)
	}
	if app.dialog.tab != int(range) {
		dialog_tab(app, int(range))
	}
}

// open_answer shows what a command answered as a list, a line each.
@(private)
open_answer :: proc(app: ^App, asked, text: string) {
	close_dialog(app)
	d := &app.dialog
	d.kind = .Answer
	for text_line in wrap(one(tabs(text), {}), max(app.screen.width - 9, 20)) {
		said := strings.trim_right_space(plain_text(text_line))
		offer(d, strings.trim_space(said), said, "")
	}
	d.title = strings.clone(asked)
}

// titled is a chord as a list of them names it: Ctrl+S.
@(private)
titled :: proc(chord: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for i in 0 ..< len(chord) {
		first := i == 0 || chord[i - 1] == '+' && len(chord) > 1
		strings.write_byte(&b, chord[i] - 32 if first && len(chord) > 1 && chord[i] >= 'a' && chord[i] <= 'z' else chord[i])
	}
	return strings.to_string(b)
}

// offer_guide lists all there is to type and to press, a command and its keys in
// one row, by the parts of the guide. What a cell brings follows them.
@(private)
offer_guide :: proc(app: ^App) {
	d := &app.dialog
	for part in GUIDE {
		for row in part.rows {
			chords, about := row.key, row.about
			if action, there := row.action.?; there {
				each := make([dynamic]string, context.temp_allocator)
				for key in app.keys.actions[action] {
					append(&each, titled(chord_of(key)))
				}
				chords, about = strings.join(each[:], " / ", context.temp_allocator), ACTIONS[action].about
			}
			item: ^Item
			for command in app.commands {
				if row.command == command.text {
					item = offer(d, command.text, command.text, command.about)
					item.aside = strings.clone(chords)
				}
			}
			if item == nil && chords != "" {
				item = offer(d, "", chords, about)
			}
			if item != nil {
				item.group = strings.clone(part.name)
			}
		}
	}
	for bound in app.keys.lines {
		offer(d, "", titled(chord_of(bound.key)), bound.line).group = strings.clone("Your own keys")
	}
	for command in app.commands {
		if _, known := place_of(command.text); !known {
			offer(d, command.text, command.text, command.about).group = strings.clone("From cells")
		}
	}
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
		delete(item.lead)
		delete(item.aside)
		delete(item.group)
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
		if app.model == "" {
			// An import may have brought one.
			send(app, .State, "get_state")
		}
	}
	if d.exec != nil {
		close_exec(d.exec)
	}
	if d.selves != nil {
		close_selves(d.selves)
	}
	if d.settings != nil {
		close_settings(d.settings)
	}
	if d.review != nil {
		close_review(app)
	}
	clear_items(d)
	empty(&d.look)
	delete(d.naming)
	delete(d.theme)
	delete(d.id)
	delete(d.session)
	delete(d.title)
	delete(d.detail)
	delete(d.beside)
	delete(d.back)
	forget_preview(&d.preview)
	d^ = {items = d.items, look = d.look, full = d.full}
}

@(private)
fill_dialog :: proc(app: ^App, kind: Asked, response: wire.Value) {
	d := &app.dialog
	#partial switch kind {
	case .Sessions:
		if d.kind == .Menu {
			fill_menu(app, response, "sessions")
			return
		} else if d.kind != .Sessions {
			return
		}
		fill_sessions(app, response)
	case .Turns:
		if d.kind != .Tree {
			return
		}
		clear_items(d)
		turns := wire.array(response, "turns")
		// Where a branch begins, and whether a turn is one's last.
		MARKS :: 5
		start := offer(d, "0", "The start", "")
		start.lead = fmt.aprintf("%*s", TREE_CLOCK + MARKS, "")
		at_start := true
		depths, follows := make([]int, len(turns) + 1, context.temp_allocator), make([]bool, len(turns) + 1, context.temp_allocator)
		lines := 0
		clock, first: string
		for turn in turns {
			number, parent := wire.integer(turn, "number"), wire.integer(turn, "parent")
			// The first after a turn goes on in its line; the others branch off it.
			branches := follows[parent]
			follows[parent] = true
			depths[number] = min(depths[parent] + (1 if branches else 0), 12)
			head, shown := wire.at(turn, "head").(bool) or_else false, wire.at(turn, "shown").(bool) or_else false
			at_start &= !head
			state := wire.str(turn, "state")
			marks := strings.builder_make(context.temp_allocator)
			for _ in 0 ..< depths[number] - (1 if branches else 0) {
				strings.write_string(&marks, "  ")
			}
			strings.write_string(&marks, "╰─" if branches && depths[number] > 0 else "")
			strings.write_string(&marks, "◉" if head else "●" if shown && state == "completed" else "◦")
			for width_of(strings.to_string(marks)) < (1 if head else MARKS) {
				strings.write_byte(&marks, ' ')
			}
			item := offer(d, fmt.tprint(number), wire.str(turn, "prompt"), "", here = head)
			_, _, at := strings.partition(gateway.local_time(wire.str(turn, "at")), " ")
			item.lead = fmt.aprintf("%5s  %s", at if at != clock else "", strings.to_string(marks))
			first = at if first == "" else first
			clock = at
			calls := wire.integer(turn, "calls")
			took := time.Duration(wire.integer(turn, "took_ms")) * time.Millisecond
			said := fmt.tprintf("%d call%s", calls, "" if calls == 1 else "s") if calls > 0 else ""
			item.aside = fmt.aprintf("%s  %-9s%8s", state if state != "completed" else "", said, span_of(took) if state != "" else "running")
		}
		for i in 1 ..= len(turns) {
			lines += 0 if follows[i] else 1
		}
		delete(d.beside)
		d.beside = fmt.aprintf("%d turn%s · %d line%s · %s → %s", len(turns), "" if len(turns) == 1 else "s", lines, "" if lines == 1 else "s", first, clock) if len(turns) > 0 else ""
		d.items[0].here = at_start
		stand_on_here(d)
	case .Models:
		if d.kind == .Menu {
			fill_menu(app, response, "models")
			return
		} else if d.kind != .Models {
			return
		}
		clear_items(d)
		taken := make([dynamic]string, context.temp_allocator)
		for entry in wire.array(response, "models") {
			provider, model := wire.str(entry, "provider"), wire.str(entry, "model")
			append(&taken, fmt.tprintf("%s/%s", provider, model))
			name := wire.str(entry, "name")
			offer(d, fmt.tprintf("%s/%s", provider, model), model, name if name != model else "", here = provider == app.provider && model == app.model).group = strings.clone(provider)
		}
		if app.model != "" && !slice.contains(taken[:], fmt.tprintf("%s/%s", app.provider, app.model)) {
			// One the config names that neither it nor the catalog lists.
			offer(d, fmt.tprintf("%s/%s", app.provider, app.model), app.model, "", here = true).group = strings.clone(app.provider)
		}
		stand_on_here(d)
	case .Facts:
		of := gateway.RANGES[gateway.Range(d.tab)].word if d.kind == .Usage else ""
		if d.kind != .Status && d.kind != .Usage || wire.str(response, "of") != of {
			return
		}
		clear_items(d)
		for entry in wire.array(response, "facts") {
			does, over := wire.str(entry, "does"), wire.str(entry, "kind") == "heading"
			if over && d.kind == .Status && len(d.items) > 0 {
				offer(d, "", "", "").still = true
			}
			item := offer(d, does, wire.str(entry, "label"), wire.str(entry, "about"))
			item.still = does == "" if d.kind == .Status else over
			item.bad = wire.str(entry, "kind") == "bad"
		}
		if d.at < len(d.items) && d.kind == .Status && d.items[d.at].still {
			dialog_move(app, 1)
		}
	case .Cells:
		if d.kind != .Cells {
			return
		}
		clear_items(d)
		for entry in wire.array(response, "cells") {
			name, state := wire.str(entry, "name"), wire.str(entry, "state")
			changed := wire.at(entry, "changed").(bool) or_else false
			problem := wire.str(entry, "problem")
			item := offer(d, name, name, problem if problem != "" else wire.str(entry, "description"), here = state == "on" && !changed)
			item.bad = problem != ""
			item.aside = strings.clone("changed since" if changed else "")
			item.group = strings.clone("On" if state == "on" else "Off")
		}
	}
	if kind == .Cells {
		slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {return a.group == "On" && b.group != "On"})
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
		if d.kind == .Sessions && d.tab == 0 && item.elsewhere {
			continue
		}
		// A part of the help named as a command is, Sessions, is not to bring all it has.
		group := item.group if d.kind != .Help else ""
		text := strings.to_lower(strings.join({item.lead, item.label, item.about, item.aside, group}, " ", context.temp_allocator), context.temp_allocator)
		for word in words {
			if !strings.contains(text, word) {
				continue next
			}
		}
		append(&found, i)
	}
	if d.kind == .Menu && len(words) > 0 {
		rank_menu(d, found[:], words[0])
	}
	return found[:]
}

// dialog_tab shows the sessions of this folder, or all, and keeps to the one
// it stood on where that is there too. In Usage it goes to another range.
@(private)
dialog_tab :: proc(app: ^App, tab: int) {
	d := &app.dialog
	if d.kind == .Usage {
		d.tab, d.at, d.top = tab, 0, 0
		clear_items(d)
		ask_facts(app)
		return
	}
	shown := fitting(d)
	stood := shown[d.at] if d.at < len(shown) else -1
	d.tab, d.at, d.top = tab, 0, 0
	for n, i in fitting(d) {
		if n == stood {
			d.at = i
		}
	}
}

@(private)
dialog_type :: proc(app: ^App, text: string) {
	d := &app.dialog
	if is_sheet(d.kind) {
		sheet_type(app, text)
		return
	}
	if DIALOGS[d.kind].look == "" && d.naming == "" {
		return
	}
	insert(&d.look, text)
	if d.naming == "" {
		d.at, d.top = 0, 0
		preview_theme(app)
	}
	if d.kind == .Find {
		find_anew(app)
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
	if d.kind == .Local || d.kind == .Exec {
		d.top = max(d.top - by, 0)
		return
	}
	// One step past an end comes round; a page stops there.
	if abs(by) == 1 && count > 0 {
		d.at = (d.at + by + count) % count
	} else {
		d.at = clamp(d.at + by, 0, max(count - 1, 0))
	}
	if d.kind == .Status {
		// On to what can be chosen, and from an end that a page reached, back.
		step := 1 if by > 0 else -1
		for _ in 0 ..< 2 * count {
			if !d.items[d.at].still {
				break
			}
			if next := d.at + step; abs(by) > 1 && (next < 0 || next == count) {
				step = -step
			}
			d.at = (d.at + step + count) % count
		}
	}
	preview_theme(app)
}

@(private)
dialog_key :: proc(app: ^App, key: Key) {
	if is_sheet(app.dialog.kind) {
		sheet_key(app, key)
		return
	} else if app.dialog.kind == .Find {
		find_key(app, key)
		return
	}
	d := &app.dialog
	k := &app.keys
	page := max(d.rows - 1, 1)
	ctrl := key.mods == {.Ctrl}
	switch {
	case is(k, key, .Toggle_Dialog_Fullscreen):
		d.full = !d.full
	case key.code == .Tab && d.kind == .Sessions && d.naming == "":
		dialog_tab(app, 1 - d.tab)
	case key.code == .Tab && d.kind == .Usage:
		dialog_tab(app, (d.tab + (len(gateway.Range) - 1 if .Shift in key.mods else 1)) % len(gateway.Range))
	case key.code == .Escape && d.naming != "" && d.kind == .Sessions:
		keep(&d.naming, "")
		empty(&d.look)
	case key.code == .Escape && len(d.look.text) > 0:
		empty(&d.look)
		d.at, d.top = 0, 0
		preview_theme(app)
	case key.code == .Escape,
	     is(k, key, .Sessions_Dialog) && d.kind == .Sessions,
	     is(k, key, .History_Dialog) && d.kind == .History:
		if back := d.back; back != "" {
			open_settings(app, back)
		} else {
			close_dialog(app)
		}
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
	case (d.kind == .Exec || d.kind == .Execs) && (ctrl && key.r == 'x' || key.code == .Delete):
		stop_exec(app)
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
	case is(k, key, .Pin) && d.kind == .Sessions && d.naming == "":
		if shown := fitting(d); d.at < len(shown) {
			send(app, .Rename, "slash", {"line", "pin"}, session = d.items[shown[d.at]].value)
		}
	case DIALOGS[d.kind].look != "" || d.naming != "":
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
		if d.kind == .Rename {
			close_dialog(app)
			return
		}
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
		on := d.items[shown[d.at]].here
		notice(app, fmt.tprintf("turning %s %s", value, "off" if on else "on"))
		send(app, .Cell, "slash", {"line", fmt.tprintf("cells %s %s", value, "off" if on else "on")})
		return
	}
	if kind == .Status || kind == .Usage {
		SESSION :: "session "
		switch {
		case value == "again":
			ask_facts(app)
		case strings.has_prefix(value, SESSION):
			close_dialog(app)
			switch_to(app, value[len(SESSION):])
		case value != "":
			close_dialog(app)
			line(app, value)
		}
		return
	}
	if kind == .Themes {
		choose_theme(app, value)
		keep(&d.theme, value)
	}
	if back := d.back; back != "" {
		setting := strings.clone(back, context.temp_allocator)
		open_settings(app, setting)
		if kind == .Models {
			app.dialog.settings.changing += 1
			send(app, .Setting, "change_setting", {"setting", setting}, {"text", value}, text = setting)
		}
		return
	}
	lead := strings.clone(strings.trim_space(d.items[shown[d.at]].lead), context.temp_allocator)
	close_dialog(app)
	#partial switch kind {
	case .Menu:
		switch lead {
		case "command":
			line(app, value)
		case "session":
			switch_to(app, value)
		case "model":
			line(app, fmt.tprintf("/models %s", value))
		case "theme":
			choose_theme(app, value)
		}
	case .Execs:
		id, _ := strconv.parse_int(value, 10)
		open_exec(app, id)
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
	case .Viewport:
		line(app, fmt.tprintf("/details %s", value))
	case .Evict:
		line(app, fmt.tprintf("/evict %s", value))
	case .Gateway:
		line(app, fmt.tprintf("/gateway %s", value))
	case .Profiles:
		line(app, fmt.tprintf("/profile switch %s", value))
	case .Answer:
		copy_text(value)
		notice(app, "copied")
	}
}

// short_path has the home folder as ~.
@(private)
short_path :: proc(path: string) -> string {
	home := sys.own_home()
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
		return "just now"
	case minutes < 60:
		return fmt.tprintf("%dm ago", minutes)
	case minutes < 24 * 60:
		return fmt.tprintf("%dh ago", minutes / 60)
	}
	return fmt.tprintf("%dd ago", minutes / 60 / 24)
}

// day_of is the day of a stamp, as it is called today.
@(private)
day_of :: proc(at: string) -> string {
	day :: proc(at: string) -> string {
		date, _, _ := strings.partition(gateway.local_time(at), " ")
		return date
	}
	stamp :: proc(back: time.Duration) -> string {
		text, _ := time.time_to_rfc3339(time.time_add(time.now(), -back), allocator = context.temp_allocator)
		return day(text)
	}
	switch that := day(at); that {
	case stamp(0):
		return "Today"
	case stamp(24 * time.Hour):
		return "Yesterday"
	case:
		return that
	}
}
