package tui

import "../client"
import "../gateway"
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
	// Of a turn picked there: what a move to it takes along.
	Move,
	Models,
	Effort,
	Themes,
	Cells,
	Viewport,
	Evict,
	Gateway,
	Profiles,
	New_Profile,
	Rename,
	// What fills the model's window: its parts, and what one of them holds.
	Context,
	Held,
	// Signing in: the providers, the accounts of one, and a key for one.
	Login,
	Accounts,
	Key,
	// How the organism stands, and what was spent: a line for each fact.
	Status,
	Usage,
	// Pages, each with keys of its own: see sheet.odin.
	Generations,
	Settings,
	Review,
	// What a command answered, where that is more than a line.
	Answer,
	// What the person asked beside the conversation: see beside.odin.
	Beside,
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
	// It heads those after it, and is not stood on.
	heading:             bool,
	// Sessions: how it stands.
	state:               State,
	// Sessions: the one it is folded behind, and whether only a search shows it;
	// how many are behind it.
	behind:              string,
	beyond:              bool,
	forks:               int,
	// Models: when it answered last, of the few that did so last.
	used:                string,
	// Something is being written in it.
	draft:               bool,
	// Login: its program is on this machine.
	there:               bool,
	// Tree: how many turns a move there leaves behind.
	leaves:              int,
}

Dialog :: struct {
	kind:    Dialog_Kind,
	items:   [dynamic]Item,
	loading: bool,
	look:    Editor,
	at, top: int,
	// The providers beside the models.
	rail:    Rail,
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
	mentions: Mentions,
	// Sessions: those whose forks are shown.
	unfolded: [dynamic]string,
	selves:  ^Selves,
	settings: ^Settings,
	review:  ^Review,
	// Models, Themes: the setting it picks for, and goes back to. Without one
	// they are the session's and the shell's.
	back:    string,
	// How many rows it shows, as last drawn.
	rows:    int,
	// Question: the first line shown of one that is too long, and how many are, as
	// last drawn. 0 when all of it is there.
	read, fits: int,
	// Held, and an Answer that is one of its entries: the part, by its place in
	// CONTEXT_PARTS, one up. Then the entry that was stood on.
	within, stood: int,
	// Themes: the one to go back to.
	theme:   string,
	// Tree: why files cannot go along, when they cannot.
	no_files: string,
	// Question: which, all it says, and when it came up under the person's hands.
	// Beside: which, the question, the answer or why there is none, and since when.
	// Move, Tree: the turn to go to, and to stand on again; Move: what it leaves.
	id, session, title, detail: string,
	// What the title goes on with.
	beside:  string,
	// Accounts: the detail is the one that is about to be forgotten.
	form:    Key_Form,
	expires, came: time.Tick,
	// Beside: the detail is why there is no answer.
	bad:     bool,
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
	.Help     = {"Shortcuts · %d", "Search shortcuts", "to composer", false, ""},
	.History  = {"History · %d", "Search prompts", "to composer", false, ""},
	.Sessions = {"Sessions", "Search names, folders and what was said", "open", false, ""},
	.Tree     = {"Session tree", "Search checkpoints", "go there", false, ""},
	.Move     = {"Session tree", "", "go there", false, ""},
	.Models   = {"Models", "Search models; prices are for a million tokens", "select", true, ""},
	.Effort   = {"Reasoning effort", "", "select", true, ""},
	.Themes   = {"Themes", "Search themes", "select", true, ""},
	.Cells    = {"Cells", "Search cells", "on or off", true, ""},
	.Viewport = {"Viewport", "", "select", true, "Ctrl+O switches them too"},
	.Evict    = {"Evict context", "", "evict", false, "Drop the oldest turns, or old results, from what the model is sent; the transcript keeps them"},
	.Gateway  = {"Gateway", "", "do it", false, "This organism kept running by the operating system: in the background, at every login"},
	.Profiles = {"Profiles", "Search profiles", "go on in it", true, ""},
	.New_Profile = {"New profile", "Name it, such as work", "make it", false, ""},
	.Rename   = {"Name this session", "Type a new name", "name it", false, ""},
	.Context  = {"Context", "", "look inside", false, ""},
	.Held     = {"Context", "Search what it holds", "read it", false, ""},
	.Login    = {"Sign in", "Search", "sign in", true, ""},
	.Accounts = {"", "", "use it", true, ""},
	.Key      = {"", "Paste the API key", "next", false, ""},
	.Status   = {"Status", "", "details / refresh", false, ""},
	.Usage    = {"Usage", "", "open session", false, ""},
	.Generations = {},
	.Settings = {},
	.Review   = {},
	.Answer   = {"Answer", "Search", "copy", false, ""},
	.Beside   = {"By the way · beside the conversation", "", "copy", false, ""},
	.Question = {"Question", "", "answer", false, ""},
	.Local    = {},
	.Execs    = {"Execs · %d", "", "open", false, ""},
	.Exec     = {},
	.Find     = {"Find", "Find in the conversation", "", false, ""},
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
		send(app, .Commands, "list_commands")
	case .History:
		for prompt in app.prompts {
			first, _, rest := strings.partition(strings.trim_space(prompt), "\n")
			offer(d, prompt, first, fmt.tprintf("+%d lines", strings.count(rest, "\n") + 1) if rest != "" else "")
		}
	case .Viewport:
		offer(d, "standard", "Standard", "the steps of a turn on one line, long ones cut", here = !app.developer)
		offer(d, "developer", "Developer", "every step, and all of each", here = app.developer)
	case .Evict:
		offer(d, "50", "Half the history", "50% of the retained turns, oldest first")
		offer(d, "25", "A quarter of it", "25% of the retained turns, oldest first")
		offer(d, "75", "Three quarters of it", "75% of the retained turns, oldest first")
		offer(d, "100", "All of it that can go", "100% of the retained turns, oldest first")
		offer(d, "results", "Old results only", fmt.tprintf("about %s tokens", short_count(app.old_result_tokens)) if app.old_result_tokens > 0 else "none is large enough to be worth it")
	case .Gateway:
		offer(d, "status", "Where it stands", "serving or not, and whether it starts at login")
		offer(d, "on", "Turn it on", "run it in the background from now on, and at every login")
		offer(d, "restart", "Restart it", "on this build, with the config as it is now")
		offer(d, "off", "Turn it off", "stop it, and stop starting it at login")
		offer(d, "logs", "Its recent log", "the last lines it wrote")
	case .Profiles:
		fill_profiles(app)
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
	case .Login:
		d.loading = true
		send(app, .Logins, "list_logins")
	case .Cells:
		d.loading = true
		send(app, .Cells, "list_cells")
	case .Status:
		d.beside = strings.clone("serving organism")
		ask_facts(app)
	case .Usage:
		d.tab = int(gateway.Range.Session)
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
	case .Context:
		for part in CONTEXT_PARTS {
			offer(d, part, part, "")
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

// ask_move asks what goes along to a turn, and says what stays behind.
@(private)
ask_move :: proc(app: ^App, turn: string, leaves: int, no_files: string) {
	close_dialog(app)
	d := &app.dialog
	d.kind, d.id = .Move, strings.clone(turn)
	d.beside = fmt.aprintf("to turn %s", turn) if turn != "0" else strings.clone("to the start")
	d.title = fmt.aprintf("Leaves %d turn%s, which the tree keeps", leaves, "" if leaves == 1 else "s") if leaves > 0 else strings.clone("Leaves no turn behind")
	if no_files == "" {
		offer(d, turn, "Conversation and files", "files go along, to how that turn left them")
	}
	offer(d, fmt.tprintf("%s talk", turn), "Conversation only", "files stay as they are now" if no_files == "" else fmt.tprintf("files cannot go along: %s", no_files))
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
				if is_row_of(row, command.text) {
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
	for from_files in ([]bool{false, true}) {
		for command in app.commands {
			if _, known := place_of(command.text); !known && command.written == from_files {
				offer(d, command.text, command.text, command.about).group = strings.clone("From files" if from_files else "From cells")
			}
		}
	}
	for command in app.unused {
		offer(d, "", command.text, command.about).group = strings.clone("From files")
	}
}

@(private)
stand_on_here :: proc(d: ^Dialog) {
	for item, i in d.items {
		if item.here {
			d.at = slice.linear_search(fitting(d), i) or_else d.at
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
		delete(item.used)
		delete(item.behind)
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
	if d.kind == .Beside && d.loading {
		// Nobody waits for it any more.
		client.send(app.link, client.command("stop_beside", d.session))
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
	delete(d.no_files)
	delete(d.id)
	delete(d.session)
	delete(d.title)
	delete(d.detail)
	delete(d.beside)
	delete(d.back)
	close_key_form(&d.form)
	forget_preview(&d.preview)
	forget_mentions(&d.mentions)
	for id in d.unfolded {
		delete(id)
	}
	delete(d.unfolded)
	d^ = {items = d.items, look = d.look, full = d.full}
}

@(private)
fill_dialog :: proc(app: ^App, kind: Asked, response: wire.Value, title := "") {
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
		lines, line_length := 0, 0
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
			// First how much of the shown line it has in it.
			item.leaves = d.items[parent].leaves + int(shown)
			line_length += int(shown)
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
		for &item in d.items {
			item.leaves = line_length - item.leaves
		}
		keep(&d.no_files, wire.str(response, "no_files"))
		stand_on_here(d)
		for item, i in d.items {
			if item.value == d.id {
				d.at = i
			}
		}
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
			item := offer(d, fmt.tprintf("%s/%s", provider, model), model, name if name != model else "", here = provider == app.provider && model == app.model)
			item.group = strings.clone(provider)
			item.aside = strings.clone(model_facts(entry))
			item.used = strings.clone(wire.str(entry, "used_at"))
		}
		keep_last_used(d)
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
			item := offer(d, does, wire.str(entry, "label"), wire.str(entry, "about"))
			item.still, item.heading = over || does == "" && d.kind == .Status, over
			item.bad = wire.str(entry, "kind") == "bad"
		}
		if d.at < len(d.items) && d.items[d.at].still {
			dialog_move(app, 1)
		}
	case .Held:
		if d.kind != .Held || CONTEXT_PARTS[d.within - 1] != wire.str(response, "of") {
			return
		}
		if wire.str(response, "entry") != "" {
			part, stood := d.within, d.stood
			open_answer(app, fmt.tprintf("Context · %s · %s", CONTEXT_PARTS[part - 1], title), wire.str(response, "text"))
			d.within, d.stood = part, stood
			return
		}
		clear_items(d)
		for entry in wire.array(response, "entries") {
			offer(d, wire.str(entry, "id"), wire.str(entry, "label"), wire.str(entry, "about")).aside = strings.clone(short_count(wire.integer(entry, "tokens")))
		}
		d.at = clamp(d.stood, 0, max(len(d.items) - 1, 0))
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
	words := sought_words(d)
	if d.kind == .Menu && len(words) == 0 {
		return first_of_menu(d)
	}
	provider := providers_of(d)[d.tab - 1] if d.kind == .Models && d.tab > 0 && len(d.items) > 0 else ""
	next: for item, i in d.items {
		if provider != "" && item.group != provider {
			continue
		}
		if d.kind == .Sessions && d.tab == 0 && item.elsewhere {
			continue
		}
		if item.behind != "" && !fork_shown(d, item) {
			continue
		}
		// A part of the help named as a command is, Sessions, is not to bring all it has.
		// A model is looked for as it is shown, by its provider and its name.
		group := "" if d.kind == .Help else item.value if d.kind == .Models || d.kind == .Login else item.group
		text := strings.to_lower(strings.join({item.lead, item.label, item.about, item.aside, group}, " ", context.temp_allocator), context.temp_allocator)
		for word in words {
			// There is always another profile to make.
			if !strings.contains(text, word) && mention_of(d, item) == nil && (d.kind != .Profiles || item.value != "") {
				continue next
			}
		}
		append(&found, i)
	}
	if d.kind == .Login && len(words) == 0 {
		for at := len(found) - 1; at >= 0; at -= 1 {
			if item := d.items[found[at]]; !item.here && !item.there && !slice.contains(FIRST_PROVIDERS, item.value) {
				ordered_remove(&found, at)
			}
		}
	}
	if (d.kind == .Menu || d.kind == .Login) && len(words) > 0 {
		rank_menu(d, found[:], words[0])
	} else if by_use(d) {
		slice.sort_by_with_data(found[:], used_later, d)
	}
	return found[:]
}

// by_use says whether the models used last are ahead of the others.
@(private)
by_use :: proc(d: ^Dialog) -> bool {
	return d.kind == .Models && d.tab == 0 && len(sought_words(d)) == 0
}

// used_later has the items that say when they were used first, the newest ahead,
// and the rest as they are in the list.
@(private)
used_later :: proc(i, j: int, d: rawptr) -> bool {
	items := (^Dialog)(d).items
	a, b := items[i].used, items[j].used
	return a > b if a != b else i < j
}

// keep_last_used forgets when a model was used, but for the few used last.
@(private)
keep_last_used :: proc(d: ^Dialog) {
	FEW :: 5
	order := make([]int, len(d.items), context.temp_allocator)
	for &n, i in order {
		n = i
	}
	slice.sort_by_with_data(order, used_later, d)
	for n in order[min(len(order), FEW):] {
		keep(&d.items[n].used, "")
	}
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
	} else if d.kind == .Beside {
		d.top = clamp(d.top + by, 0, max(int) / 2)
		return
	}
	// One step past an end comes round; a page stops there.
	if abs(by) == 1 && count > 0 {
		d.at = (d.at + by + count) % count
	} else {
		d.at = clamp(d.at + by, 0, max(count - 1, 0))
	}
	defer if first := slice.linear_search_proc(d.items[:], proc(item: Item) -> bool {return !item.still}) or_else 0; d.kind == .Status && d.at <= first {
		// What stands over the first is seen again.
		d.top = 0
	}
	if d.kind == .Status || d.kind == .Usage {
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
	if shown := fitting(d); d.kind == .Sessions && d.at < len(shown) && d.items[shown[d.at]].still {
		// How many more there are is no session.
		d.at = clamp(d.at + (1 if by > 0 else -1), 0, count - 1)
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
	case key.code == .Tab && d.kind == .Profiles:
		default_profile(app)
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
		if d.kind == .Accounts {
			open_dialog(app, .Login)
		} else if d.kind == .New_Profile {
			open_dialog(app, .Profiles)
		} else if d.kind == .Key {
			// To the accounts, if there are any.
			if slice.contains(d.form.asks[:], ASK_NAME) {
				open_accounts(app, d.form.provider)
			} else {
				open_dialog(app, .Login)
			}
		} else if d.within > 0 && d.kind == .Held {
			part := d.within - 1
			open_dialog(app, .Context)
			d.at = part
		} else if d.within > 0 {
			open_held(app, d.within - 1, d.stood)
		} else if back := d.back; back != "" {
			open_settings(app, back)
		} else if d.kind == .Move {
			turn := strings.clone(d.id, context.temp_allocator)
			open_dialog(app, .Tree)
			keep(&d.id, turn)
		} else {
			close_dialog(app)
		}
	case key.code == .Enter && (d.kind != .Question || time.tick_since(d.came) > UNSEEN):
		dialog_choose(app)
	case key.code == .Up, ctrl && key.r == 'p':
		dialog_move(app, -1)
	case key.code == .Down, ctrl && key.r == 'n':
		dialog_move(app, 1)
	case d.kind == .Question && d.fits > 0 && (key.code == .Page_Up || key.code == .Page_Down):
		d.read += max(d.fits - 1, 1) * (-1 if key.code == .Page_Up else 1)
	case key.code == .Page_Up:
		dialog_move(app, -page)
	case key.code == .Page_Down:
		dialog_move(app, page)
	case key.code == .Home:
		dialog_move(app, -max(int) / 2)
	case key.code == .End:
		dialog_move(app, max(int) / 2)
	case d.kind == .Models && d.back == "" && key == FOR_THIS_SESSION:
		if shown := fitting(d); d.at < len(shown) {
			value := strings.clone(d.items[shown[d.at]].value, context.temp_allocator)
			close_dialog(app)
			line(app, fmt.tprintf("/models %s here", value))
		}
	case d.kind == .Local && ctrl && key.r == 'x':
		sync.atomic_store(&d.local.stop, true)
	case (d.kind == .Exec || d.kind == .Execs) && (ctrl && key.r == 'x' || key.code == .Delete):
		stop_exec(app)
	case d.kind == .Accounts && (ctrl && key.r == 'x' || key.code == .Delete):
		drop_account(app)
	case d.kind == .Profiles && ctrl && key.r == 'x':
		drop_profile(app)
	case d.kind == .Question:
		if n := int(key.r - '1'); key.code == .Rune && key.mods == {} && n >= 0 && n < len(d.items) {
			d.at = n
			dialog_choose(app)
		}
	case is(k, key, .Rename) && d.kind == .Sessions && d.naming == "":
		if shown := fitting(d); d.at < len(shown) {
			item := d.items[shown[d.at]]
			// Without the search a fork would be folded again.
			unfold(d, item.behind)
			keep(&d.naming, item.value)
			set_text(&d.look, item.label)
			for n, i in fitting(d) {
				if d.items[n].value == item.value {
					d.at = i
				}
			}
		}
	case is(k, key, .Pin) && d.kind == .Sessions && d.naming == "":
		if shown := fitting(d); d.at < len(shown) {
			send(app, .Rename, "slash", {"line", "pin"}, session = d.items[shown[d.at]].value)
		}
	case d.kind == .Sessions && d.naming == "" && len(d.look.text) == 0 && (key.code == .Left || key.code == .Right):
		fold_forks(d, key.code == .Left)
	case DIALOGS[d.kind].look != "" || d.naming != "":
		length := len(d.look.text)
		if key.code == .Rune || key.code == .Backspace || key.code == .Delete || key.code == .Left || key.code == .Right {
			edit(&d.look, key)
		}
		if len(d.look.text) != length && d.naming == "" && d.kind != .New_Profile {
			d.at, d.top = 0, 0
			preview_theme(app)
		}
	}
}

// In the models: takes one, but not for the sessions to come.
@(private)
FOR_THIS_SESSION :: Key{.Rune, 't', {.Ctrl}}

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
	if d.kind == .Beside {
		if !d.loading && !d.bad {
			copy_text(d.detail)
			close_dialog(app)
			notice(app, "copied")
		}
		return
	}
	if shown := fitting(d); d.kind == .Sessions && d.naming == "" && d.at < len(shown) && d.items[shown[d.at]].still {
		return
	}
	#partial switch d.kind {
	case .Key:
		take_key(app)
		return
	case .New_Profile:
		make_profile(app)
		return
	case .Profiles:
		if stood_profile(d) == "" {
			open_new_profile(app, strings.trim_space(said(&d.look)))
			return
		}
	}
	if d.kind == .Accounts {
		choose_account(app)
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
	if kind == .Context {
		open_held(app, d.at)
		return
	}
	if kind == .Login && value != OWN_SERVICE {
		open_accounts(app, value)
		return
	}
	if kind == .Held {
		d.stood = shown[d.at]
		send(app, .Held, "list_context", {"of", CONTEXT_PARTS[d.within - 1]}, {"entry", value}, text = d.items[d.stood].label)
		return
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
	if item := d.items[shown[d.at]]; kind == .Tree && !item.here {
		ask_move(app, value, item.leaves, strings.clone(d.no_files, context.temp_allocator))
		return
	}
	lead := strings.clone(strings.trim_space(d.items[shown[d.at]].lead), context.temp_allocator)
	close_dialog(app)
	#partial switch kind {
	case .Login:
		sign_in(app)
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
		// It goes on from where it stands already.
		line(app, fmt.tprintf("/tree %s talk", value))
	case .Move:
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
	return ago(moment) if read > 0 else ""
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
	// What is said of the item, as far as it has room beside it.
	about: string,
}

// Beside the sessions or the themes there is one of them, where both have room.
@(private)
RAIL :: 26
// From this width on a model's row has room for what is known of it.
@(private)
FACTS_FROM :: 70

// nearest_shown is what can be chosen in the rows from top on that is nearest to
// the one stood on, -1 where there is none. At the end there stays room for what
// it unfolds.
@(private)
nearest_shown :: proc(d: ^Dialog, list: []Shown, shown: []int, stood, rows: int) -> int {
	UNFOLDS :: 4
	best, away := -1, max(int)
	for i in d.top ..< min(d.top + rows - (UNFOLDS if rows > 2 * UNFOLDS else 0), len(list)) {
		if n := list[i].n; n >= 0 && !d.items[shown[n]].still && abs(i - stood) < away {
			best, away = n, abs(i - stood)
		}
	}
	return best
}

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
	tabbed := d.kind == .Usage || d.kind == .Sessions
	searches := about.look != "" || d.naming != ""

	// What the box takes: the title, the keys and a row under them, and with
	// room one beside the title and the rule.
	FRAME :: 3
	chrome := FRAME + 2 * gap + (1 + gap if searches else 0) + (1 + gap if tabbed else 0)
	told := dialog_told(app, width, reach - chrome, roomy)
	chrome += len(told)

	d.at = clamp(d.at, 0, max(len(shown) - 1, 0))
	list, names, spare := dialog_rows(app, shown, width)
	laid := beside_lines(app, width - 2) if d.kind == .Beside else nil
	chosen := 0
	for entry, i in list {
		if entry.n == d.at {
			chosen = i
			break
		}
	}
	count := len(lines) if streams else len(laid) if d.kind == .Beside else len(list)
	// The box keeps its size whichever item is unfolded.
	needs := count + spare

	// How things stand is to be seen at once, where there is room.
	most := reach if whole || d.full || d.kind == .Status || d.kind == .Question else min(max(s.height / 2, chrome + 3), reach)
	rows := max(reach - chrome, 1)
	if !whole && !d.full {
		least := PREVIEWED - chrome if aside else 1
		rows = clamp(max(min(needs, most - chrome), least), 1, rows)
	}
	d.rows = rows
	if first, ok := pulled(app, .Dialog); ok {
		if streams {
			d.top = max(count - rows - first, 0)
		} else {
			d.top = first
		}
		if at := nearest_shown(d, list, shown, chosen, rows); at >= 0 && at != d.at {
			d.at = at
			if d.kind == .Themes {
				preview_theme(app)
				app.view.again = true
			}
			// Another is unfolded.
			return draw_dialog(app, top, bottom, roomy)
		}
	}
	y := max(bottom - rows - chrome, 0)
	b := draw_box(app, y, bottom - y, title, gap > 0)
	row := b.y

	if rail {
		draw_providers(app, b.x, b.y, b.height)
	} else if aside && d.at < len(shown) && !d.items[shown[d.at]].still {
		if d.kind == .Themes {
			draw_sample(app, split + 1, b.y, s.width - 1 - split - 1, b.height)
		} else {
			draw_preview(app, d.items[shown[d.at]], split + 2, b.y, s.width - 2 - split - 2, b.height)
		}
	}
	if tabbed {
		names := make([dynamic]string, context.temp_allocator)
		if d.kind == .Usage {
			for range in gateway.RANGES {
				append(&names, range.name)
			}
		} else {
			here, all := 0, 0
			for item in d.items {
				counts := !item.still && (item.behind == "" || is_unfolded(d, item.behind) && !item.beyond)
				all += int(counts)
				here += int(counts && !item.elsewhere)
			}
			append(&names, fmt.tprintf("This folder %d", here), fmt.tprintf("All %d", all))
		}
		draw_tabs(app, x, row, right, names[:], d.tab)
		row += 1 + gap
	}
	if searches {
		end := right
		if len(d.look.text) > 0 && d.naming == "" && d.kind != .Rename && d.kind != .New_Profile && d.kind != .Key {
			found := fmt.tprintf("%d found", len(shown))
			end = max(right - width_of(found) - 2, x + 1)
			put(s, end + 2, row, found, muted, right)
		}
		draw_search(app, x, row, end, "The new name" if d.naming != "" else key_look(d) if d.kind == .Key else fmt.tprintf("Search all %d providers", len(d.items)) if d.kind == .Login && len(d.items) > 0 else about.look)
		row += 1 + gap
	}
	for text_line, i in told {
		draw_line(app, text_line, x, row, width)
		if part := i - CONTEXT_HEAD; d.kind == .Context && part >= 0 && part < len(d.items) {
			append(&app.view.regions, Region{x, row, width, 1, .Dialog_Row, part, {}})
		}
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
		draw_scroll(app, .Dialog, x, right - 1, row, rows, from, count)
		draw_hints(app, b, dialog_hints(app, false))
		return y
	}

	if d.kind == .Beside {
		d.top = clamp(d.top, 0, max(count - rows, 0))
		for text_line, i in laid[d.top:min(d.top + rows, count)] {
			draw_line(app, text_line, x, row + i, width - 2)
		}
		draw_scroll(app, .Dialog, x, right - 1, row, rows, d.top, count)
		draw_hints(app, b, dialog_hints(app, count > rows))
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
	last := chosen
	for last + 1 < len(list) && list[last + 1].n < 0 && list[last + 1].about != "" {
		last += 1
	}
	d.top = clamp(clamp(d.top, last - rows + 1, max(chosen, last - rows + 1)), 0, max(count - rows, 0))
	if count == 0 && d.kind != .Context && d.kind != .Rename && d.kind != .Key {
		put(s, x, row, ("Adding it up…" if d.kind == .Usage else "Reading…") if d.loading else "Looking in what was said…" if seeking(d) else "Nothing ran in this range" if d.kind == .Usage else NO_KEYS if d.kind == .Models && len(d.items) == 0 else "Nothing matches", muted, right)
	}
	end := right - (2 if needs > rows else 0)
	words := sought_words(d)
	for entry, i in list[d.top:min(d.top + rows, len(list))] {
		if entry.spans != nil {
			draw_spans(app, x, row + i, end, entry.spans)
		} else if entry.n >= 0 {
			draw_item(app, d.items[shown[entry.n]], entry.about, shown[entry.n], entry.n == d.at, x, row + i, end, names)
		}
		if entry.n >= 0 || entry.about != "" {
			underline(app, x, row + i, end, words)
		}
		if entry.n >= 0 {
			append(&app.view.regions, Region{x, row + i, end - x, 1, .Dialog_Row, entry.n, {}})
		}
	}
	draw_scroll(app, .Dialog, x, right - 1, row, rows, d.top, count)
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
	case .Key:
		return fmt.tprintf("Add a key · %s", d.form.name)
	case .Accounts:
		return fmt.tprintf("Accounts · %s", d.title)
	case .Held:
		return fmt.tprintf("%s · %s · %d", title, CONTEXT_PARTS[d.within - 1], len(d.items))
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
		title = fmt.tprintf("%s · %s", title, span_of(max(time.tick_diff(time.tick_now(), d.expires), 0)))
		if d.session != "" && d.session != app.session {
			title = fmt.tprintf("%s · session %s", title, d.session)
		}
		return title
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
	case .Move:
		told := make([dynamic]Line)
		append(&told, ..wrap(one(d.title, {fg = p[.Foreground].fg}), width))
		if roomy {
			append(&told, Line{})
		}
		return told[:min(len(told), max(rows - len(d.items), 1))]
	case .Context:
		told := context_lines(app, width)
		return told[:min(len(told), max(rows, 0))]
	case .Accounts, .Key:
		told := told_of_login(app, width, roomy)
		return told[:min(len(told), max(rows, 0))]
	case .Profiles:
		told := told_of_profiles(app, width, roomy)
		return told[:min(len(told), max(rows, 0))]
	case .Exec:
		return exec_told(app, width)
	case .Beside:
		return beside_told(app, width, rows, roomy)
	case .Question:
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
	says := fmt.tprintf("%s/%s", app.provider, app.model) if d.kind == .Effort else fmt.tprintf("Now: %s", app.title if app.title != "" else app.session) if d.kind == .Rename else DIALOGS[d.kind].about
	if says == "" || !roomy {
		return nil
	}
	told := make([]Line, 2)
	told[0] = {spans = one(fitted(says, width), {fg = p[.Muted].fg})}
	return told
}

// dialog_rows has a heading over the items of each group, and a row of rest
// between two groups. What is said of the chosen item, or of one that went wrong,
// goes on in the rows after it where one is too short. names is the width of the
// labels, and spare how many rows more the longest would take.
@(private)
dialog_rows :: proc(app: ^App, shown: []int, width: int) -> (rows: []Shown, names, spare: int) {
	UNFOLDS :: 4
	// Narrower than this it would only be a ragged column.
	READABLE :: 24
	d, p := &app.dialog, &app.palette
	if d.kind == .Context {
		// Its rows are beside the field: see context_lines.
		return
	}
	context.allocator = context.temp_allocator
	list := make([dynamic]Shown)
	for item in shown {
		if d.items[item].about != "" {
			names = max(names, spans_width(item_name(app, d.items[item], false)))
		}
	}
	names = min(names, width * (3 if d.kind == .Tree || d.kind == .History || d.kind == .Sessions || d.kind == .Menu else 2) / 4)
	group := ""
	longest, unfolded := 0, 0
	for item, i in shown {
		over := d.items[item].group
		if d.kind == .Models {
			// Each has its provider's name; only those used last are headed.
			over = "Used last" if by_use(d) && d.items[item].used != "" else ""
		} else if d.kind == .Login && len(sought_words(d)) > 0 {
			// They come by how well they fit.
			over = ""
		}
		if over != group {
			group = over
			if len(list) > 0 {
				append(&list, Shown{n = -1})
			}
			if over != "" {
				append(&list, Shown{n = -1, spans = one(over, {fg = p[.Muted].fg, bold = true})})
			}
		}
		if d.items[item].heading && len(list) > 0 {
			append(&list, Shown{n = -1})
		}
		said := &d.items[item]
		append(&list, Shown{n = i, about = said.about})
		from := item_inset(d, said^) + names + 2
		// The scroll bar's columns are kept free.
		aside, _ := aside_of(d, said^, width)
		room := width - 2 - from - (width_of(aside) + 2 if aside != "" else 0)
		if room < READABLE || width_of(said.about) <= room {
			continue
		}
		style := Style{fg = p[.Danger if said.bad else .Muted].fg}
		lines := wrap(one(said.about, style), room)
		more := min(len(lines), UNFOLDS) - 1
		if !said.bad {
			longest = max(longest, more)
		}
		if !said.bad && i != d.at {
			continue
		}
		if !said.bad {
			unfolded = more
		}
		list[len(list) - 1].about = words_of(lines[0])
		for line, n in lines[1:][:more] {
			text := words_of(line)
			if n == more - 1 && len(lines) > UNFOLDS {
				text = fitted(fmt.tprintf("%s …", text), room)
			}
			spans := make([]Span, 2)
			spans[0], spans[1] = Span{strings.repeat(" ", from), {}}, Span{text, style}
			append(&list, Shown{-1, spans, text})
		}
	}
	return list[:], names, longest - unfolded
}

@(private)
words_of :: proc(line: Line) -> string {
	b := strings.builder_make(context.temp_allocator)
	for span in line.spans {
		strings.write_string(&b, span.text)
	}
	return strings.to_string(b)
}

// item_inset is where the label of an item begins, after its marks.
@(private)
item_inset :: proc(d: ^Dialog, item: Item) -> int {
	at := 4 if DIALOGS[d.kind].marks || d.kind == .Sessions else 2
	if d.kind == .Question {
		return at + 3
	}
	return at + width_of(item.lead) + 2 if item.lead != "" && d.kind != .Sessions else at
}

// sought_words are those that an item is looked for by.
@(private)
sought_words :: proc(d: ^Dialog) -> []string {
	if d.naming != "" || d.kind == .New_Profile {
		return nil
	}
	return strings.fields(strings.to_lower(said(&d.look), context.temp_allocator), context.temp_allocator)
}

// underline marks the words where they stand in a row.
@(private)
underline :: proc(app: ^App, x, y, end: int, words: []string) {
	s := &app.screen
	if len(words) == 0 || y < 0 || y >= s.height {
		return
	}
	cells := s.cells[y * s.width + x:][:max(min(end, s.width) - x, 0)]
	text := strings.builder_make(context.temp_allocator)
	// The cell that each byte of the text is of.
	of := make([dynamic]int, context.temp_allocator)
	for &cell, i in cells {
		strings.write_string(&text, strings.to_lower(string(cell.glyph[:cell.len]), context.temp_allocator))
		for len(of) < strings.builder_len(text) {
			append(&of, i)
		}
	}
	for word in words {
		row, from := strings.to_string(text), 0
		for {
			at := strings.index(row[from:], word)
			if at < 0 {
				break
			}
			from += at + len(word)
			for i in of[from - len(word)] ..= of[from - 1] {
				cells[i].style.underline = true
			}
		}
	}
}

// item_name is an item's label, with what is said of the item right after it.
@(private)
item_name :: proc(app: ^App, item: Item, here: bool) -> []Span {
	d, p := &app.dialog, &app.palette
	context.allocator = context.temp_allocator
	spans := make([dynamic]Span)
	name := Style{fg = p[.Accent if here else .Muted if item.still && !item.heading else .Foreground].fg, bold = here || item.heading}
	#partial switch d.kind {
	case .Models:
		append(&spans, Span{fmt.tprintf("%s/", item.group), {fg = p[.Muted].fg}})
	case .Tree:
		if item.here {
			append(&spans, Span{"HEAD ", {fg = p[.Accent].fg, bold = true}})
		}
	}
	append(&spans, Span{item.label, name})
	return spans[:]
}

// model_facts is how much a model reads at once and what a million tokens cost
// in and out, each in a column of its own; nothing where neither is known.
@(private)
model_facts :: proc(entry: wire.Value) -> string {
	money :: proc(entry: wire.Value, key: string) -> string {
		if wire.at(entry, key) == nil {
			return ""
		}
		price := wire.number(entry, key)
		text := fmt.tprintf("%.3f", price)
		return fmt.tprintf("$%s", strings.trim_suffix(strings.trim_suffix(text, "0"), ".00"))
	}
	window := wire.integer(entry, "window")
	input, output := money(entry, "input_price"), money(entry, "output_price")
	if window <= 0 && input == "" {
		return ""
	}
	costs := fmt.tprintf("%7s in %7s out", input, output) if input != "" else fmt.tprintf("%22s", "price not known")
	return fmt.tprintf("%6s %s", short_count(window) if window > 0 else "", costs)
}

// aside_of is what stands at the right end of an item. A session that is not
// done says so in place of its age, and one that is looked for how often it was
// said. The names of the models go ahead of what is known of them, and of one used
// last, when that was goes ahead of its price.
@(private)
aside_of :: proc(d: ^Dialog, item: Item, room: int) -> (aside: string, tone: Tone) {
	aside, tone = item.aside, .Muted
	if d.kind == .Models {
		facts := aside if room >= FACTS_FROM else ""
		if item.used == "" || !by_use(d) {
			return facts, tone
		}
		ago := fmt.tprintf("used %s", age_of(item.used))
		left := room - item_inset(d, item) - width_of(item.group) - 1 - width_of(item.label) - 2
		for text in ([2]string{fmt.tprintf("%s  %s", ago, strings.trim_left_space(facts)) if facts != "" else ago, ago}) {
			if width_of(text) <= left {
				return text, tone
			}
		}
		return facts, tone
	}
	if d.kind != .Sessions {
		return
	}
	if item.state != .Done {
		aside, tone = STATES[item.state].word, STATES[item.state].tone
	}
	if item.draft {
		aside = fmt.tprintf("draft · %s", aside)
	}
	if m := mention_of(d, item); m != nil {
		aside = fmt.tprintf("said %d× · %s", m.count, aside)
	}
	return
}

@(private)
draw_item :: proc(app: ^App, item: Item, about: string, n: int, here: bool, x, y, end, names: int) {
	s, d, p := &app.screen, &app.dialog, &app.palette
	muted, accent := Style{fg = p[.Muted].fg}, Style{fg = p[.Accent].fg}
	if here && d.kind == .Tree {
		fill(s, x, y, end - x, 1, p[.Selection].bg)
	}
	if item.bad && (d.kind == .Status || d.kind == .Usage) {
		put(s, x, y, "!", {fg = p[.Danger].fg})
	} else if here && !item.still {
		put(s, x, y, CHOSEN, accent)
	}
	at := x + 2
	if DIALOGS[d.kind].marks {
		at = put(s, at, y, "●" if item.here else " ", {fg = p[.Success].fg}) + 1
	}
	state := STATES[item.state]
	#partial switch d.kind {
	case .Sessions:
		if item.behind != "" && len(sought_words(d)) == 0 {
			at += 2
		}
		at = put(s, at, y, " " if item.still else state.mark, {fg = p[state.tone].fg}) + 1
	case .Question:
		at = put(s, at, y, fmt.tprint(n + 1), muted) + 2
	case .Tree:
		at = put(s, at, y, item.lead[:TREE_CLOCK], muted)
		at = put(s, at, y, item.lead[TREE_CLOCK:], accent) + 2
	case:
		if item.lead != "" {
			at = put(s, at, y, item.lead, muted) + 2
		}
	}
	tail := end
	if aside, tone := aside_of(d, item, end - x); aside != "" {
		tail = end - width_of(aside)
		put(s, tail, y, aside, {fg = p[tone].fg})
		tail -= 2
	}
	if item.forks > 0 && len(sought_words(d)) == 0 {
		text := fmt.tprintf("%s%d fork%s", "" if is_unfolded(d, item.value) else "+", item.forks, "" if item.forks == 1 else "s")
		tail -= width_of(text)
		put(s, tail, y, text, muted)
		tail -= 2
	}
	stop := min(at + names, tail) if item.about != "" else tail
	draw_name(app, at, y, stop, item_name(app, item, here))
	if from := at + names + 2; item.about != "" && from < tail {
		put(s, from, y, fitted(about, tail - from), {fg = p[.Danger if item.bad else .Muted].fg}, tail)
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
			text = fitted(text, width_of(text) - over)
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
	d := &app.dialog
	entry :: proc(app: ^App, x, y, n, count: int, name: string) {
		s, p := &app.screen, &app.palette
		on := n == app.dialog.tab
		style := Style{fg = p[.Accent if on else .Foreground].fg, bold = on}
		if on {
			put(s, x, y, CHOSEN, style)
		}
		tail := fmt.tprint(count)
		put(s, x + RAIL - width_of(tail), y, tail, {fg = p[.Muted].fg})
		put(s, x + 2, y, fitted(name, RAIL - 3 - width_of(tail)), style)
		append(&app.view.regions, Region{x, y, RAIL, 1, .Tab, n, {}})
	}
	names := providers_of(d)
	entry(app, x, y, 0, len(d.items), "All")
	room := rows - 1
	first := rail_top(app, .Providers, &d.rail, max(d.tab - 1, 0), room, len(names))
	for name, i in names[first:min(first + room, len(names))] {
		count := 0
		for item in d.items {
			count += int(item.group == name)
		}
		entry(app, x, y + 1 + i, first + i + 1, count, name)
	}
	draw_scroll(app, .Providers, x, x + RAIL, y + 1, room, first, len(names))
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
	if d.kind == .Beside {
		if over {
			append(&hints, Hint{sign = "↑↓", does = "scroll"})
		}
		if !d.loading && !d.bad {
			append(&hints, hint({code = .Enter}, enter))
		}
		if d.full || over {
			of(&hints, k.actions[.Toggle_Dialog_Fullscreen], "restore" if d.full else "full screen")
		}
		append(&hints, hint(escape, "stop" if d.loading else "close"))
		return hints[:]
	}
	if d.naming != "" {
		append(&hints, hint({code = .Enter}, "name it"), hint(escape, "cancel"))
		return hints[:]
	}
	if len(d.items) > 1 {
		append(&hints, Hint{sign = "↑↓", does = "navigate"})
	}
	if d.kind == .Key && len(d.form.got) + 1 >= len(d.form.asks) {
		enter = "save"
	} else if name, on := stood_account(d); d.kind == .Accounts && !on {
		enter = "add"
	} else if on && name != "" {
		append(&hints, hint(stop, "forget"))
	} else if d.kind == .Profiles && stood_profile(d) == "" {
		enter = "make one"
	}
	if enter != "" {
		append(&hints, hint({code = .Enter}, enter))
	}
	#partial switch d.kind {
	case .Question:
		append(&hints, Hint{sign = fmt.tprintf("1–%d", len(d.items)), does = "answer"})
	case .Sessions:
		append(&hints, hint({code = .Tab}, "all" if d.tab == 0 else "this folder"))
		of(&hints, k.actions[.Rename], "rename")
		of(&hints, k.actions[.Pin], "pin")
		if shown := fitting(d); d.at < len(shown) && len(d.look.text) == 0 {
			if root := root_of(d, d.items[shown[d.at]]); is_unfolded(d, root) {
				append(&hints, Hint{sign = "←", does = "fold"})
			} else if d.items[shown[d.at]].forks > 0 {
				append(&hints, Hint{sign = "→", does = "forks"})
			}
		}
	case .Models:
		if d.back == "" {
			append(&hints, hint(FOR_THIS_SESSION, "for this session"))
		}
		if len(providers_of(d)) > 1 {
			append(&hints, hint({code = .Tab}, "provider"))
		}
	case .Usage:
		append(&hints, hint({code = .Tab}, "range"))
	case .Profiles:
		if stood_profile(d) != "" {
			append(&hints, hint({code = .Tab}, "make default"), hint(stop, "delete"))
		}
	case .Execs:
		if d.at < len(d.items) && d.items[d.at].here {
			append(&hints, hint(stop, "interrupt"))
		}
	}
	if !is_sheet(d.kind) && (d.full || over) {
		of(&hints, k.actions[.Toggle_Dialog_Fullscreen], "restore" if d.full else "full screen")
	}
	append(&hints, hint(escape, "later" if d.kind == .Question else "back" if d.kind == .Move else "clear" if len(d.look.text) > 0 else "back" if d.within > 0 || d.kind == .Accounts || d.kind == .Key || d.kind == .New_Profile else "close"))
	return hints[:]
}

// The parts of the context that can be looked into, as the organism names them.
@(private)
CONTEXT_PARTS := [?]string{"prompt", "tools", "history"}

// How many lines stand over the first of them.
@(private)
CONTEXT_HEAD :: 2

// open_held lists what a part of the context holds, on the entry that was stood on.
@(private)
open_held :: proc(app: ^App, part: int, stood := 0) {
	close_dialog(app)
	d := &app.dialog
	d.kind, d.within, d.stood, d.loading = .Held, part + 1, stood, true
	send(app, .Held, "list_context", {"of", CONTEXT_PARTS[part]})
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
