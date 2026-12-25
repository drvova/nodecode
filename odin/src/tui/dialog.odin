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

// A dialog is a list that typing filters, or what a local command prints. It
// stands where the composer does, over the transcript's end, or as a sheet.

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
	// Pages, each with keys of its own: see sheet.odin.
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
	// Sessions: 0 this folder's, 1 all. Usage: which range. Models: 0 all, or one
	// provider's.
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
	// What the title goes on with.
	beside:  string,
	expires, came: time.Tick,
}

// What a dialog is headed by, whether typing goes to its look, what Enter does,
// whether the item in use is marked, and what is said of it all.
@(private)
DIALOGS := [Dialog_Kind]struct {
	title:           string,
	searches:        bool,
	enter:           string,
	marks:           bool,
	about:           string,
} {
	.None     = {},
	.Menu     = {"Menu", true, "go", false, ""},
	.Help     = {"Keyboard Shortcuts", true, "to composer", false, ""},
	.History  = {"History", true, "to composer", false, ""},
	.Sessions = {"Resume Session", true, "open", true, ""},
	.Tree     = {"Session Tree", true, "navigate", false, ""},
	.Models   = {"Models", true, "select", true, ""},
	.Effort   = {"Reasoning effort", false, "select", true, ""},
	.Themes   = {"Themes", true, "select", true, ""},
	.Cells    = {"Cells", true, "on or off", false, ""},
	.Viewport = {"Viewport", false, "select", true, "Ctrl+O switches them too"},
	.Evict    = {"Evict context", false, "evict", false, "Drop the oldest turns from what the model is sent; the transcript keeps them"},
	.Gateway  = {"Gateway", false, "do it", false, "This organism kept running by the operating system: in the background, at every login"},
	.Profiles = {"Profiles", true, "go on in it", true, ""},
	.Rename   = {"Name this session", true, "name it", false, ""},
	.Context  = {"Context", false, "", false, ""},
	.Status   = {"Status", false, "details / refresh", false, ""},
	.Usage    = {"Usage", false, "open session", false, ""},
	.Generations = {},
	.Settings = {},
	.Review   = {},
	.Answer   = {"Answer", true, "copy", false, ""},
	.Question = {"Ask", false, "answer", false, ""},
	.Local    = {},
	.Execs    = {"Execs (%d)", false, "open", false, ""},
	.Exec     = {},
	.Find     = {"Find", true, "", false, ""},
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
		for choice in q.choices {
			offer(d, choice, choice, "")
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
	provider := providers_of(d)[d.tab - 1] if d.kind == .Models && d.tab > 0 && len(d.items) > 0 else ""
	next: for item, i in d.items {
		if provider != "" && item.group != provider {
			continue
		}
		if d.kind == .Sessions && d.tab == 0 && item.elsewhere {
			continue
		}
		// A part of the help named as a command is, Sessions, is not to bring all it has.
		// A model is looked for as it is shown, by its provider and its name.
		group := "" if d.kind == .Help else item.value if d.kind == .Models else item.group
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
// it stood on where that is there too. In Models it goes to a provider's, in
// Usage to another range.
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
	if is_page(d.kind) {
		page_type(app, text)
		return
	}
	if !DIALOGS[d.kind].searches && d.naming == "" {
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
	if is_page(app.dialog.kind) {
		page_key(app, key)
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
	case d.kind == .Models && (key.code == .Tab || len(d.look.text) == 0 && (key.code == .Left || key.code == .Right)):
		count := len(providers_of(d)) + 1
		dialog_tab(app, (d.tab + (count - 1 if key.code == .Left || .Shift in key.mods else 1)) % count)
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
	case DIALOGS[d.kind].searches || d.naming != "":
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

// Shown is a row of the list: an item, or what stands over or between items.
@(private)
Shown :: struct {
	// Its place among the items shown, or -1.
	n:     int,
	// Without them the item is drawn as its kind is.
	spans: []Span,
}

// Beside the sessions or the themes there is one of them, where both have room.
@(private)
RAIL :: 26

// draw_dialog stands at the end of those rows, or as a sheet in all of them,
// and answers its first.
@(private)
draw_dialog :: proc(app: ^App, top, bottom: int, roomy: bool) -> int {
	s, p := &app.screen, &app.palette
	d := &app.dialog
	about := &DIALOGS[d.kind]
	muted := Style{fg = p[.Muted].fg}
	whole := is_sheet(d.kind)
	reach := bottom - top
	gap := 1 if roomy && reach >= ROOMY else 0
	x, right := 2, s.width - 2
	// The rule that parts what stands beside the list from it.
	split := 0
	rail := d.kind == .Models && s.width >= 84 && gap > 0
	aside := (d.kind == .Sessions || d.kind == .Themes) && s.width >= WIDE && gap > 0
	if rail {
		split = x + RAIL + 1
		x = split + 2
	} else if aside {
		split = x + (right - x) * 11 / 20
		right = split - 1
	}
	width := max(right - x, 1)

	lines: []string
	shown: []int
	if d.kind == .Local {
		sync.lock(&d.local.lock)
		lines = d.local.lines[:]
	} else if d.kind == .Exec {
		lines = d.exec.lines
	} else {
		shown = fitting(d)
	}
	defer if d.kind == .Local {
		sync.unlock(&d.local.lock)
	}
	title := dialog_title(app)
	streams := d.kind == .Local || d.kind == .Exec
	searches := about.searches || d.naming != ""

	// What the frame takes: its edges, the keys, the rule over them.
	FRAME :: 3
	chrome := FRAME + gap + (1 + 2 * gap if searches else 0) + (1 + gap if d.kind == .Usage else 0)
	told := dialog_told(app, width, reach - chrome, roomy)
	chrome += len(told)

	d.at = clamp(d.at, 0, max(len(shown) - 1, 0))
	list := dialog_rows(app, shown, width - 2)
	chosen := 0
	for entry, i in list {
		if entry.n == d.at {
			chosen = i
			break
		}
	}
	count := len(lines) if streams else len(list)

	// How things stand is to be seen at once, where there is room.
	most := reach if whole || d.full || d.kind == .Status || d.kind == .Question else min(max(s.height / 2, chrome + 3), reach)
	rows := max(reach - chrome, 1)
	if !whole && !d.full {
		least := PREVIEWED - chrome if aside else 1
		rows = clamp(max(min(count, most - chrome), least), 1, rows)
	}
	// Each of the help's is two rows, with the rule under it.
	d.rows = max(rows / 2, 1) if d.kind == .Help else rows
	y := max(bottom - rows - chrome, 0)
	b := draw_box(app, y, bottom - y, title, gap > 0)
	row := b.y

	if split > 0 {
		draw_split(app, split, y, b.y + b.height)
	}
	if rail {
		draw_providers(app, b.x, b.y, b.height)
	} else if aside && d.at < len(shown) {
		if d.kind == .Themes {
			draw_sample(app, split + 1, b.y, s.width - 1 - split - 1, b.height)
		} else {
			draw_preview(app, d.items[shown[d.at]], split + 2, b.y, s.width - 2 - split - 2, b.height)
		}
	}
	if d.kind == .Usage {
		names: [len(gateway.Range)]string
		for range, i in gateway.RANGES {
			names[int(i)] = range.name
		}
		draw_tabs(app, x, row, right, names[:], d.tab)
		row += 1 + gap
	}
	if searches {
		row += gap
		draw_search(app, x, row, right)
		row += 1 + gap
	}
	for text_line in told {
		draw_line(app, text_line, x, row, width)
		row += 1
	}
	if streams {
		// top counts from the end here, which it follows at 0.
		d.top = clamp(d.top, 0, max(count - rows, 0))
		from := max(count - rows - d.top, 0)
		for text, i in lines[from:min(from + rows, count)] {
			why := d.kind == .Exec && from + i >= count - d.exec.why
			put(s, x, row + i, text, {fg = p[.Danger if why else .Foreground].fg}, right - 2)
		}
		if d.kind == .Exec && count == 0 {
			put(s, x, row, "(no output yet)" if d.exec.running else "(no output)", muted)
		}
		draw_scroll(app, right - 1, row, rows, from, count)
		draw_hints(app, b, dialog_hints(app, false))
		return y
	}

	if chosen < d.top {
		// What heads it comes with it.
		over := chosen
		for over > 0 && list[over - 1].n < 0 && chosen - over + 1 < rows {
			over -= 1
		}
		d.top = over
	}
	if first := slice.linear_search_proc(d.items[:], proc(item: Item) -> bool {return !item.still}) or_else 0; d.kind == .Status && d.at <= first {
		d.top = 0
	}
	d.top = clamp(max(d.top, chosen - rows + 1), 0, max(count - rows, 0))
	if count == 0 && d.kind != .Context && d.kind != .Rename {
		put(s, x, row, ("Adding it up…" if d.kind == .Usage else "Reading…") if d.loading else "Nothing ran in this range" if d.kind == .Usage else NO_KEYS if d.kind == .Models && len(d.items) == 0 else "Nothing matches", muted, right)
	}
	end := right - (2 if count > rows else 0)
	names := 0
	for entry in list {
		if entry.n >= 0 && entry.spans == nil {
			names = max(names, spans_width(item_name(app, d.items[shown[entry.n]], false)))
		}
	}
	names = min(names, width * (3 if d.kind == .Tree || d.kind == .History || d.kind == .Sessions || d.kind == .Menu else 2) / 4)
	for entry, i in list[d.top:min(d.top + rows, len(list))] {
		if entry.spans != nil {
			draw_spans(app, x, row + i, end, entry.spans)
		} else if entry.n >= 0 {
			draw_item(app, d.items[shown[entry.n]], entry.n == d.at, x, row + i, end, names)
		}
		if entry.n >= 0 {
			append(&app.view.regions, Region{x, row + i, end - x, 1, .Dialog_Row, entry.n, {}})
		}
	}
	draw_scroll(app, right - 1, row, rows, d.top, count)
	if d.kind == .Question {
		s.cursor_x, s.cursor_y = x, row + chosen - d.top
	}
	draw_hints(app, b, dialog_hints(app, count > rows))
	return y
}

@(private)
dialog_title :: proc(app: ^App) -> string {
	d := &app.dialog
	title := DIALOGS[d.kind].title
	#partial switch d.kind {
	case .Answer:
		return d.title
	case .Local:
		return fmt.tprintf("! %s · %s", d.local.command, local_state(d.local))
	case .Exec:
		x := d.exec
		title = fmt.tprintf("Exec %d · %s", x.id, x.state)
		if x.count > 0 {
			title = fmt.tprintf("%s · %d line%s", title, x.count, "" if x.count == 1 else "s")
		}
		if x.hidden > 0 {
			title = fmt.tprintf("%s · +%d hidden", title, x.hidden)
		}
		return title
	case .Question:
		title = fmt.tprintf("Ask (%s)", span_of(max(time.tick_diff(time.tick_now(), d.expires), 0)))
		if d.session != "" && d.session != app.session {
			title = fmt.tprintf("%s · session %s", title, d.session)
		}
		return title
	case .Sessions:
		return fmt.tprintf("%s (%s)", title, "current folder" if d.tab == 0 else "all folders")
	case .Context:
		return fmt.tprintf("%s · %s", title, app.model)
	case .Models:
		if d.tab > 0 {
			return fmt.tprintf("%s · %s", title, providers_of(d)[d.tab - 1])
		}
	}
	if strings.contains(title, "%d") {
		title = fmt.tprintf(title, len(d.items))
	}
	return fmt.tprintf("%s · %s", title, d.beside) if d.beside != "" else title
}

// dialog_told is what stands over the list, in no more rows than there are but one.
@(private)
dialog_told :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	d, p := &app.dialog, &app.palette
	context.allocator = context.temp_allocator
	#partial switch d.kind {
	case .Context:
		return context_lines(app, width, rows)
	case .Exec:
		return exec_told(app, width)
	case .Question:
		told := make([dynamic]Line)
		append(&told, ..wrap(one(tabs(strings.trim_space(d.title)), {fg = p[.Foreground].fg, bold = true}), width))
		if d.detail != "" {
			append(&told, ..wrap(one(tabs(strings.trim_space(d.detail)), {fg = p[.Foreground].fg}), width))
		}
		// What is to be allowed is to be read whole, as far as there is room.
		if room := max(rows - len(d.items), 3); len(told) > room {
			resize_dynamic_array(&told, room)
			told[room - 1] = {spans = one("… the rest does not fit here", {fg = p[.Danger].fg})}
		}
		return told[:]
	}
	says := fmt.tprintf("%s/%s", app.provider, app.model) if d.kind == .Effort else fmt.tprintf("Now: %s", app.title if app.title != "" else app.session) if d.kind == .Rename else DIALOGS[d.kind].about
	if says == "" || !roomy {
		return nil
	}
	told := make([]Line, 2)
	told[0] = {spans = one(fitted(says, width), {fg = p[.Muted].fg})}
	return told
}

// dialog_rows has a heading over the items of each group.
@(private)
dialog_rows :: proc(app: ^App, shown: []int, width: int) -> []Shown {
	d, p := &app.dialog, &app.palette
	context.allocator = context.temp_allocator
	if d.kind == .Help {
		return help_rows(app, shown, width)
	}
	list := make([dynamic]Shown)
	group := ""
	for item, i in shown {
		// A session has its own mark for it, and a model its provider's name.
		if over := d.items[item].group; over != group && d.kind != .Sessions && d.kind != .Models {
			group = over
			append(&list, Shown{-1, one(over, {fg = p[.Muted].fg, underline = true})})
		}
		append(&list, Shown{i, nil})
	}
	return list[:]
}

// help_rows are the parts of the guide, each a table of its keys, its commands
// and what they do.
@(private)
help_rows :: proc(app: ^App, shown: []int, width: int) -> []Shown {
	d, p := &app.dialog, &app.palette
	list := make([dynamic]Shown)
	rule := Style{fg = p[.Border].fg}
	HEADS := [?]string{"Key", "Command", "Action"}
	// A command's row has it for its label, and its keys at the end.
	cells_of :: proc(item: Item) -> [3]string {
		return {item.aside, item.label, item.about} if item.value != "" else {item.label, "", item.about}
	}
	for from := 0; from < len(shown); {
		group := d.items[shown[from]].group
		to := from
		wide: [3]int
		for ; to < len(shown) && d.items[shown[to]].group == group; to += 1 {
			for cell, i in cells_of(d.items[shown[to]]) {
				wide[i] = max(wide[i], width_of(cell))
			}
		}
		taken := 2
		for head, i in HEADS {
			// A column that is empty is left out.
			wide[i] = max(wide[i], width_of(head)) if wide[i] > 0 else 0
			taken += wide[i] + 3 if wide[i] > 0 else 0
		}
		wide[2] = max(wide[2] - max(taken - width, 0), 8)
		edge :: proc(wide: [3]int, left, cross, right: string, rule: Style) -> Shown {
			b := strings.builder_make()
			for w in wide {
				if w > 0 {
					first := strings.builder_len(b) == 0
					strings.write_string(&b, left if first else cross)
					strings.write_string(&b, strings.repeat("─", w + (3 if first else 2)))
				}
			}
			strings.write_string(&b, right)
			return {-1, one(strings.to_string(b), rule)}
		}
		row :: proc(wide: [3]int, cells: [3]string, styles: [3]Style, rule: Style, here: bool, accent: Color) -> []Span {
			spans := make([dynamic]Span)
			for cell, i in cells {
				if wide[i] == 0 {
					continue
				}
				first := len(spans) == 0
				if first {
					// The cursor has its own column.
					append(&spans, Span{"│", rule}, Span{CHOSEN if here else " ", {fg = accent}}, Span{" ", {}})
				} else {
					append(&spans, Span{"│", rule}, Span{" ", {}})
				}
				text := cut_to(cell, wide[i])
				append(&spans, Span{text, styles[i]}, Span{strings.repeat(" ", wide[i] - width_of(text) + 1), {}})
			}
			append(&spans, Span{"│", rule})
			return spans[:]
		}
		if from > 0 {
			append(&list, Shown{-1, nil})
		}
		head := Style{fg = p[.Number].fg, bold = true}
		append(&list, Shown{-1, one(group, {fg = p[.Heading].fg, bold = true})}, Shown{-1, nil}, edge(wide, "┌", "┬", "┐", rule), Shown{-1, row(wide, HEADS, {head, head, head}, rule, false, {})})
		for n in from ..< to {
			key, plain := Style{fg = p[.Success].fg}, Style{fg = p[.Foreground].fg}
			styles := [3]Style{key, plain, plain}
			here := n == d.at
			if here {
				styles = {0 ..= 2 = {fg = p[.Accent].fg, bold = true}}
			}
			append(&list, edge(wide, "├", "┼", "┤", rule), Shown{n, row(wide, cells_of(d.items[shown[n]]), styles, rule, here, p[.Accent].fg)})
		}
		append(&list, edge(wide, "└", "┴", "┘", rule))
		from = to
	}
	return list[:]
}

// item_name is an item's label, with what is said of the item right after it.
@(private)
item_name :: proc(app: ^App, item: Item, here: bool) -> []Span {
	d, p := &app.dialog, &app.palette
	context.allocator = context.temp_allocator
	spans := make([dynamic]Span)
	accent := Style{fg = p[.Accent].fg}
	name := Style{fg = p[.Accent if here else .Muted if item.still else .Foreground].fg, bold = here}
	#partial switch d.kind {
	case .Models:
		append(&spans, Span{fmt.tprintf("%s/", item.group), {fg = p[.Muted].fg}})
	case .Sessions:
		name = {fg = p[.Foreground].fg, bold = true}
	case .Tree:
		if item.here {
			append(&spans, Span{"HEAD ", {fg = p[.Accent].fg, bold = true}})
		}
	}
	append(&spans, Span{item.label, name})
	if item.here && DIALOGS[d.kind].marks {
		append(&spans, Span{" current", accent})
	}
	if d.kind == .Sessions {
		if item.group == PINS {
			append(&spans, Span{" pinned", accent})
		}
		if state := STATES[item.state]; item.state != .Done {
			append(&spans, Span{fmt.tprintf(" %s %s", state.mark, state.word), {fg = p[state.tone].fg}})
		}
	}
	return spans[:]
}

@(private)
draw_item :: proc(app: ^App, item: Item, here: bool, x, y, end, names: int) {
	s, d, p := &app.screen, &app.dialog, &app.palette
	muted, accent := Style{fg = p[.Muted].fg}, Style{fg = p[.Accent].fg}
	if here && d.kind == .Tree {
		fill(s, x, y, end - x, 1, p[.Selection].bg)
	}
	if item.bad && (d.kind == .Status || d.kind == .Usage) {
		put(s, x, y, "!", {fg = p[.Danger].fg})
	} else if here && !(item.still && d.kind != .Usage) {
		put(s, x, y, CHOSEN, accent)
	}
	at := x + 2
	#partial switch d.kind {
	case .Question:
		at = put(s, at, y, "◉" if here else "○", {fg = p[.Success if here else .Muted].fg}) + 1
	case .Cells:
		at = put(s, at, y, "●" if item.here else "○", {fg = p[.Success if item.here else .Muted].fg}) + 1
	case .Tree:
		at = put(s, at, y, item.lead[:TREE_CLOCK], muted)
		at = put(s, at, y, item.lead[TREE_CLOCK:], accent) + 2
	case:
		if item.lead != "" {
			at = put(s, at, y, item.lead, muted) + 2
		}
	}
	tail := end
	if item.aside != "" {
		tail = end - width_of(item.aside)
		put(s, tail, y, item.aside, muted)
		tail -= 2
	}
	stop := min(at + names, tail) if item.about != "" else tail
	draw_name(app, at, y, stop, item_name(app, item, here))
	if from := at + names + 2; item.about != "" && from < tail {
		put(s, from, y, cut_to(item.about, tail - from), {fg = p[.Danger if item.bad else .Muted].fg}, tail)
	}
}

// draw_name cuts the label where the whole does not fit: what is said after it stays.
@(private)
draw_name :: proc(app: ^App, x, y, end: int, spans: []Span) {
	over := spans_width(spans) - (end - x)
	at := x
	for span in spans {
		text := span.text
		if over > 0 && width_of(text) > over + 6 {
			text = cut_to(text, width_of(text) - over)
			over = 0
		}
		at = put(&app.screen, at, y, text, span.style, end)
	}
}

// providers_of are those of the models, each once.
@(private)
providers_of :: proc(d: ^Dialog) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	for item in d.items {
		if !slice.contains(found[:], item.group) {
			append(&found, item.group)
		}
	}
	return found[:]
}

// draw_providers is the rail beside the models: all of them, or one provider's.
@(private)
draw_providers :: proc(app: ^App, x, y, rows: int) {
	s, d, p := &app.screen, &app.dialog, &app.palette
	entry :: proc(app: ^App, x, y, n, count: int, mark, name: string) {
		s, p := &app.screen, &app.palette
		on := n == app.dialog.tab
		style := Style{fg = p[.Accent if on else .Foreground].fg, bold = on}
		if on {
			put(s, x, y, CHOSEN, style)
		}
		put(s, x + 2, y, mark, {fg = p[.Accent if n == 0 else .Success].fg})
		tail := fmt.tprint(count)
		put(s, x + RAIL - width_of(tail), y, tail, {fg = p[.Muted].fg})
		put(s, x + 4, y, fitted(name, RAIL - 5 - width_of(tail)), style)
		append(&app.view.regions, Region{x, y, RAIL, 1, .Tab, n, {}})
	}
	names := providers_of(d)
	entry(app, x, y, 0, len(d.items), "⬢", "All models")
	put(s, x, y + 1, strings.repeat("─", RAIL, context.temp_allocator), {fg = p[.Border].fg})
	room := rows - 2
	first := clamp(d.tab - room, 0, max(len(names) - room, 0))
	for name, i in names[first:min(first + room, len(names))] {
		count := 0
		for item in d.items {
			count += int(item.group == name)
		}
		entry(app, x, y + 2 + i, first + i + 1, count, "●", name)
	}
	draw_scroll(app, x + RAIL, y + 2, room, first, len(names))
}

// dialog_hints are the keys that act. over says that there is more than it shows.
@(private)
dialog_hints :: proc(app: ^App, over: bool) -> []Hint {
	d, k := &app.dialog, &app.keys
	enter := DIALOGS[d.kind].enter
	hints := make([dynamic]Hint, context.temp_allocator)
	of :: proc(hints: ^[dynamic]Hint, keys: []Key, does: string) {
		if len(keys) > 0 {
			append(hints, hint(keys[0], does))
		}
	}
	stop := Key{.Rune, 'x', {.Ctrl}}
	escape := Key{code = .Escape}
	#partial switch d.kind {
	case .Exec:
		if d.exec.running {
			append(&hints, hint(stop, "interrupt"))
		}
		append(&hints, hint(escape, "close"))
		return hints[:]
	case .Local:
		append(&hints, hint({code = .Enter}, "to the composer") if d.local.ended else hint(stop, "stop"), hint(escape, "close"))
		return hints[:]
	}
	if d.naming != "" {
		append(&hints, hint({code = .Enter}, "name it"), hint(escape, "cancel"))
		return hints[:]
	}
	if len(d.items) > 1 {
		append(&hints, Hint{sign = "↑/↓", does = "move"})
	}
	if enter != "" {
		append(&hints, hint({code = .Enter}, enter))
	}
	#partial switch d.kind {
	case .Question:
		append(&hints, Hint{sign = fmt.tprintf("1–%d", len(d.items)), does = "answer"})
	case .Sessions:
		append(&hints, hint({code = .Tab}, "all folders" if d.tab == 0 else "current folder"))
		of(&hints, k.actions[.Rename], "rename")
		of(&hints, k.actions[.Pin], "pin")
	case .Models:
		if len(providers_of(d)) > 1 {
			append(&hints, hint({code = .Tab}, "provider"))
		}
	case .Usage:
		append(&hints, hint({code = .Tab}, "range"))
	case .Execs:
		if d.at < len(d.items) && d.items[d.at].here {
			append(&hints, hint(stop, "interrupt"))
		}
	}
	if DIALOGS[d.kind].searches {
		append(&hints, Hint{sign = "type", does = "to search"})
	}
	if !is_sheet(d.kind) && (d.full || over) {
		of(&hints, k.actions[.Toggle_Dialog_Fullscreen], "restore" if d.full else "full screen")
	}
	append(&hints, hint(escape, "later" if d.kind == .Question else "clear" if len(d.look.text) > 0 else "close"))
	return hints[:]
}

// context_lines draw the window as a field of signs, each the same share of it,
// with what takes them beside.
@(private)
context_lines :: proc(app: ^App, width, rows: int) -> []Line {
	MOST, BESIDE, APART :: 16, 32, 3
	context.allocator = context.temp_allocator
	p := &app.palette
	muted, plain := Style{fg = p[.Muted].fg}, Style{fg = p[.Foreground].fg}
	whole := app.window if app.window > 0 else max(app.tokens, 1)
	// The parts are estimates, and the whole is what the provider counted.
	tools, past := app.tool_tokens, app.past_tokens
	if over := tools + past; over > app.tokens {
		tools, past = tools * app.tokens / over, past * app.tokens / over
	}
	// Past this the oldest turns leave.
	limit := whole * 85 / 100
	Part :: struct {
		sign, name: string,
		tokens:     int,
		tone:       Tone,
	}
	// In the window's order; the last two are what is left of it.
	parts := [?]Part {
		{"⛁", "Standing prompt", app.tokens - tools - past, .Accent},
		{"⛁", fmt.tprintf("Tools · %d", app.tool_count), tools, .Warn},
		{"⛃", "History", past, .Success},
		{"⛶", "Free space", max(limit - app.tokens, 0), .Muted},
		{"⛝", "Eviction buffer", min(whole - limit, max(whole - app.tokens, 0)), .Warn},
	}
	known := parts[:] if app.window > 0 else parts[:3]
	lines := make([dynamic]Line)
	if app.window > 0 {
		append(&lines, Line{spans = one(fitted(fmt.tprintf("Used %s of %s tokens · %d%%", short_count(app.tokens), short_count(app.window), app.tokens * 100 / whole), width), muted)})
		left := fmt.tprintf("%s left before the oldest turns leave at 85%%", short_count(limit - app.tokens)) if app.tokens < limit else "The oldest turns leave with the next request"
		append(&lines, Line{spans = one(fitted(left, width), muted)})
	} else {
		append(&lines, ..wrap(one(fmt.tprintf("Used %s tokens · window unknown: set context_window for %s/%s in config.jsonc", short_count(app.tokens), app.provider, app.model), muted), width))
	}
	high := min(MOST, rows - len(lines))
	apart := 1 if width >= 72 else 0
	columns := min(MOST, (width - BESIDE - APART + apart) / (1 + apart)) if width >= 52 && high > 1 else 0
	for row in 0 ..< (high if columns > 0 else min(high, len(known))) {
		spans := make([dynamic]Span)
		for column in 0 ..< columns {
			// The one in the middle of its share.
			at := (2 * (row * columns + column) + 1) * whole / (2 * columns * high)
			for part in known {
				if at -= part.tokens; at < 0 {
					append(&spans, Span{part.sign, {fg = p[part.tone].fg}})
					break
				}
			}
			append(&spans, Span{strings.repeat(" ", apart if column < columns - 1 else APART), {}})
		}
		if row < len(known) {
			part := known[row]
			tenths := part.tokens * 1000 / whole
			tail := fmt.tprintf("%7s", short_count(part.tokens))
			share := fmt.tprintf("  %3d.%d%%", tenths / 10, tenths % 10)
			append(&spans, Span{part.sign, {fg = p[part.tone].fg}}, Span{fmt.tprintf(" %s", part.name), plain})
			append(&spans, Span{strings.repeat(" ", max(width - spans_width(spans[:]) - width_of(tail) - width_of(share), 0)), {}}, Span{tail, plain}, Span{share, muted})
		}
		append(&lines, Line{spans = spans[:]})
	}
	return lines[:]
}
