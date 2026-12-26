package tui

import "../messages"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:time"

// Every dialog there is, each with what it is and does in one row, and those
// that are a list and little more.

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

// What the gateway is asked for as a dialog opens that takes it.
@(private)
LISTS := #partial [Asked]Maybe(messages.Ask) {
	.Sessions = .list_sessions,
	.Models   = .list_models,
	.Turns    = .list_turns,
	.Logins   = .list_logins,
	.Cells    = .list_cells,
}

@(private)
Offer :: struct {
	value, label, about: string,
}

// Dialog_Own is what a dialog is, and what it does that others do not. What it
// leaves out is done as in every other: see dialog.odin.
@(private)
Dialog_Own :: struct {
	// What heads it, and with %d how many it has; what its search asks for, if it
	// has one; what Enter does, and Escape; what is said of it all; what it says
	// while it has nothing yet, and when there is nothing.
	title, look, enter, leave, about, reading, nothing: string,
	// What is typed is a name or a key, and looks for nothing.
	names:   bool,
	// It takes the whole screen; or as much of it as it needs.
	sheet, tall: bool,
	// The item in use is marked; one that is bad has a !; the one stood on is on a
	// ground of its own; labels have more of the row; the cursor is at the one stood on.
	marks, warns, fills, wide, cursor: bool,
	// What of an item is looked for beside its texts.
	by:      enum {
		Group,
		Value,
		Label,
	},
	// How many lines what is told has over the items, where that shows them too.
	over:    int,
	// The chord that opened it closes it.
	chord:   Maybe(Action),
	// Enter was not for it before it was there this long.
	waits:   time.Duration,

	// What it begins with: these, and what it asks the gateway for. open adds to
	// that, or says why there is none.
	offers:  []Offer,
	takes:   bit_set[Asked],
	open:    proc(app: ^App) -> (refused: string),
	// An answer for it. false: it is not the one that it waits for.
	fill:    proc(app: ^App, asked: Asked, response: wire.Value, title: string) -> bool,
	close:   proc(app: ^App),
	// What of it goes by the session's state, said again when that comes: the state
	// after a turn may come behind the key that opened this.
	renew:   proc(app: ^App),

	// Enter, or a click: the line that is run with the item's value, or what else.
	runs:    string,
	choose:  proc(app: ^App),
	// Keys of its own, behind those that all have; or it takes every key.
	key:     proc(app: ^App, key: Key) -> bool,
	keys:    proc(app: ^App, key: Key),
	typed:   proc(app: ^App, text: string),
	// Escape, where that does not close it.
	back:    proc(app: ^App),
	move:    proc(app: ^App, by: int),
	tab:     proc(app: ^App, tab: int),
	click:   proc(app: ^App, r: Region),
	// Another is looked for or stood on.
	anew:    proc(app: ^App),
	// It waits for a yes or for what is typed, and stands still.
	holds:   proc(d: ^Dialog) -> bool,

	// Which of those found it shows, and in what order.
	arrange: proc(d: ^Dialog, found: ^[dynamic]int, words: []string),
	heads:   proc(d: ^Dialog, item: Item) -> string,

	// What it says, where that is more than the texts above.
	titled:  proc(app: ^App) -> string,
	asks:    proc(d: ^Dialog) -> string,
	told:    proc(app: ^App, width, rows: int, roomy: bool) -> []Line,
	tabs:    proc(d: ^Dialog) -> []string,
	hints:   proc(app: ^App, over: bool, hints: ^[dynamic]Hint),
	// Ahead of an item, right before its label, and at its right end.
	ahead:   proc(app: ^App, item: Item, n: int, spans: ^[dynamic]Span),
	before:  proc(app: ^App, item: Item, spans: ^[dynamic]Span),
	aside:   proc(d: ^Dialog, item: Item, room: int) -> (string, Tone),
	// Beside the list: what it is parted by, and more of the item stood on.
	rail:    proc(app: ^App, x, y, height: int),
	pane:    proc(app: ^App, item: Item, x, y, width, height: int),

	// In place of a list: lines whose end is followed, or a text from its start;
	// a page that is all its own, or what stands where the composer does.
	lines:   proc(app: ^App) -> []string,
	text:    proc(app: ^App, width: int) -> []Line,
	draw:    proc(app: ^App),
	stand:   proc(app: ^App, width, bottom: int, roomy: bool) -> int,
}

@(private, rodata)
DIALOGS := [Dialog_Kind]Dialog_Own {
	.None = {},
	.Menu = {
		title = "Menu", look = "Search commands, sessions, models and themes", enter = "go", wide = true,
		takes = {.Sessions, .Models}, open = open_menu, fill = fill_menu, arrange = arrange_menu, choose = choose_of_menu,
	},
	.Help = {title = "Shortcuts · %d", look = "Search shortcuts", enter = "to composer", by = .Label, sheet = true, open = open_help, choose = choose_help},
	.History = {
		title = "History · %d", look = "Search prompts", enter = "to composer", wide = true, chord = .History_Dialog,
		open = open_history, choose = choose_prompt,
	},
	.Sessions = {
		title = "Sessions", look = "Search names, folders and what was said", sheet = true, wide = true, chord = .Sessions_Dialog,
		takes = {.Sessions, .Preview, .Mentions}, open = open_sessions, fill = fill_sessions, arrange = arrange_sessions, choose = choose_session,
		key = sessions_key, move = sessions_move, tabs = sessions_tabs, hints = sessions_hints,
		ahead = session_ahead, aside = session_aside, pane = draw_preview,
	},
	.Tree = {
		title = "Session tree", look = "Search checkpoints", enter = "go there", wide = true, fills = true,
		takes = {.Turns}, fill = fill_tree, choose = choose_turn, ahead = tree_ahead, before = tree_before,
	},
	.Move = {title = "Session tree", enter = "go there", runs = "/tree", told = told_move, back = back_to_tree},
	.Models = {
		look = "Search models; prices are for a million tokens", nothing = NO_KEYS, marks = true, sheet = true, by = .Value,
		takes = {.Models}, fill = fill_models, arrange = arrange_models, heads = models_heading, choose = choose_model,
		key = models_key, titled = models_title, hints = models_hints, before = model_before, aside = model_aside, rail = draw_providers,
	},
	.Effort = {title = "Reasoning effort", enter = "select", marks = true, open = open_effort, runs = "/effort", told = told_effort},
	.Themes = {
		title = "Themes", look = "Search themes", enter = "select", marks = true,
		open = open_themes, close = close_themes, anew = preview_theme, choose = choose_of_themes, pane = draw_sample,
	},
	.Cells = {title = "Cells", look = "Search cells", enter = "on or off", marks = true, takes = {.Cells}, fill = fill_cells, choose = switch_cell},
	.Viewport = {title = "Viewport", enter = "select", marks = true, about = "Ctrl+O switches them too", open = open_viewport, runs = "/details"},
	.Evict = {
		title = "Evict context", enter = "evict", runs = "/evict", open = open_evict, renew = renew_evict,
		about = "Drop the oldest turns, or old results, from what the model is sent; the transcript keeps them",
		offers = {
			{"50", "Half the history", "50% of the retained turns, oldest first"},
			{"25", "A quarter of it", "25% of the retained turns, oldest first"},
			{"75", "Three quarters of it", "75% of the retained turns, oldest first"},
			{"100", "All of it that can go", "100% of the retained turns, oldest first"},
		},
	},
	.Gateway = {
		title = "Gateway", enter = "do it", runs = "/gateway",
		about = "This organism kept running by the operating system: in the background, at every login",
		offers = {
			{"status", "Where it stands", "serving or not, and whether it starts at login"},
			{"on", "Turn it on", "run it in the background from now on, and at every login"},
			{"restart", "Restart it", "on this build, with the config as it is now"},
			{"off", "Turn it off", "stop it, and stop starting it at login"},
			{"logs", "Its recent log", "the last lines it wrote"},
		},
	},
	.Profiles = {
		title = "Profiles", look = "Search profiles", marks = true,
		open = open_profiles, choose = choose_profile, key = profiles_key, told = told_of_profiles, hints = profiles_hints,
	},
	.New_Profile = {title = "New profile", look = "Name it, such as work", enter = "make it", names = true, choose = make_profile, back = back_to_profiles},
	.Rename = {title = "Name this session", look = "Type a new name", enter = "name it", names = true, open = open_rename, told = told_rename},
	.Context = {enter = "look inside", sheet = true, over = CONTEXT_HEAD, open = open_context, choose = choose_part, titled = context_title, told = told_context},
	.Held = {
		look = "Search what it holds", enter = "read it", sheet = true,
		takes = {.Held}, fill = fill_held, choose = choose_held, titled = held_title, back = back_to_context,
	},
	.Login = {
		title = "Sign in", look = "Search", enter = "sign in", marks = true, sheet = true, by = .Value,
		takes = {.Logins}, fill = fill_logins, arrange = arrange_logins, heads = logins_heading, asks = logins_look, choose = choose_login,
	},
	.Accounts = {
		marks = true, sheet = true, takes = {.Logins}, fill = answer_accounts, choose = choose_account,
		key = accounts_key, titled = accounts_title, told = told_accounts, hints = accounts_hints, back = back_to_logins,
	},
	.Key = {
		look = "Paste the API key", names = true, sheet = true,
		choose = take_key, titled = key_title, asks = key_look, told = told_key, hints = key_hints, back = back_from_key,
	},
	.Status = {
		title = "Status", enter = "details / refresh", tall = true, warns = true,
		takes = {.Facts}, open = open_status, fill = fill_facts, choose = choose_fact, move = status_move,
	},
	.Usage = {
		title = "Usage", sheet = true, warns = true, reading = "Adding it up…", nothing = "Nothing ran in this range",
		takes = {.Facts}, open = open_ranges, fill = fill_facts, choose = choose_fact, move = facts_move,
		key = usage_key, tab = usage_tab, tabs = usage_tabs, hints = usage_hints,
	},
	.Generations = {
		sheet = true, takes = {.Generations, .Way_Back}, fill = answer_selves,
		keys = selves_key, typed = selves_type, move = selves_move, click = selves_click, holds = selves_hold, draw = draw_selves,
	},
	.Settings = {
		sheet = true, takes = {.Settings}, fill = answer_settings,
		keys = settings_key, typed = settings_type, move = settings_move, click = settings_click, holds = settings_hold, draw = draw_settings,
	},
	.Review = {sheet = true, keys = review_key, typed = review_type, move = review_move, click = review_click, holds = review_holds, draw = draw_review},
	.Answer = {look = "Search", enter = "copy", choose = copy_line, titled = said_title},
	.Beside = {
		title = "By the way · beside the conversation", close = close_beside, choose = copy_beside, move = beside_move,
		told = beside_told, text = beside_lines, hints = beside_hints,
	},
	.Question = {
		leave = "later", tall = true, cursor = true, waits = UNSEEN, open = open_question, choose = answer_question,
		key = question_key, titled = question_title, told = told_question, hints = question_hints, ahead = question_ahead,
	},
	.Local = {choose = keep_local, key = local_key, move = end_move, titled = local_title, lines = local_lines, hints = local_hints},
	.Execs = {title = "Execs · %d", takes = {.Execs}, fill = fill_execs, choose = choose_exec, key = exec_key, hints = execs_hints},
	.Exec = {takes = {.Execs}, fill = fill_exec_view, key = exec_key, move = end_move, titled = exec_title, told = exec_told, lines = exec_lines, hints = exec_hints},
	.Find = {title = "Find", look = "Find in the conversation", open = open_find, anew = find_anew, keys = find_key, stand = draw_find},
}

@(private)
open_help :: proc(app: ^App) -> (refused: string) {
	offer_guide(app)
	send(app, .Commands, .list_commands)
	return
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
choose_help :: proc(app: ^App) {
	if value, _ := take_item(app); value != "" {
		set_text(&app.editor, value)
		insert(&app.editor, " ")
		changed(app)
	}
}

@(private)
open_history :: proc(app: ^App) -> (refused: string) {
	for prompt in app.prompts {
		first, _, rest := strings.partition(strings.trim_space(prompt), "\n")
		offer(&app.dialog, prompt, first, fmt.tprintf("+%d lines", strings.count(rest, "\n") + 1) if rest != "" else "")
	}
	return
}

@(private)
choose_prompt :: proc(app: ^App) {
	if value, ok := take_item(app); ok {
		set_text(&app.editor, value)
		changed(app)
		app.quiet = true
	}
}

@(private)
open_viewport :: proc(app: ^App) -> (refused: string) {
	offer(&app.dialog, "standard", "Standard", "the steps of a turn on one line, long ones cut", here = !app.developer)
	offer(&app.dialog, "developer", "Developer", "every step, and all of each", here = app.developer)
	return
}

@(private)
open_evict :: proc(app: ^App) -> (refused: string) {
	offer(&app.dialog, "results", "Old results only", "")
	renew_evict(app)
	return
}

@(private)
renew_evict :: proc(app: ^App) {
	results := &app.dialog.items[len(app.dialog.items) - 1]
	keep(&results.about, fmt.tprintf("about %s tokens", short_count(app.old_result_tokens)) if app.old_result_tokens > 0 else "none is large enough to be worth it")
}

@(private)
open_effort :: proc(app: ^App) -> (refused: string) {
	if len(app.efforts) == 0 {
		return fmt.tprintf("%s/%s has no effort to pick", app.provider, app.model)
	}
	offer(&app.dialog, "default", "Default", "Use the provider default", here = app.effort == "")
	for rung in app.efforts {
		offer(&app.dialog, rung, rung, "Answer without reasoning." if rung == "off" || rung == "none" else "", here = rung == app.effort)
	}
	return
}

@(private)
told_effort :: proc(app: ^App, width, _: int, roomy: bool) -> []Line {
	return says(app, fmt.tprintf("%s/%s", app.provider, app.model), width, roomy)
}

@(private)
open_rename :: proc(app: ^App) -> (refused: string) {
	app.dialog.naming = strings.clone(app.session)
	set_text(&app.dialog.look, app.title)
	return
}

@(private)
told_rename :: proc(app: ^App, width, _: int, roomy: bool) -> []Line {
	return says(app, fmt.tprintf("Now: %s", app.title if app.title != "" else app.session), width, roomy)
}

@(private)
open_themes :: proc(app: ^App) -> (refused: string) {
	app.dialog.theme = strings.clone(app.theme)
	for name in theme_names(app.home) {
		offer(&app.dialog, name, name, "", here = name == app.theme)
	}
	return
}

// preview_theme paints with the one stood on.
@(private)
preview_theme :: proc(app: ^App) {
	if item := stood_item(&app.dialog); item != nil {
		keep(&app.theme, item.value)
		repaint(app)
	}
}

@(private)
choose_of_themes :: proc(app: ^App) {
	d := &app.dialog
	item := stood_item(d)
	if item == nil {
		return
	}
	choose_theme(app, strings.clone(item.value, context.temp_allocator))
	keep(&d.theme, app.theme)
	if d.back != "" {
		open_settings(app, d.back)
	} else {
		close_dialog(app)
	}
}

// close_themes has the one again that was in use, where another was only looked at.
@(private)
close_themes :: proc(app: ^App) {
	if app.dialog.theme != app.theme {
		keep(&app.theme, app.dialog.theme)
		repaint(app)
	}
}

@(private)
fill_cells :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
	clear_items(d)
	for entry in wire.array(response, "cells") {
		name, state := wire.str(entry, "name"), wire.str(entry, "state")
		changed := wire.yes(entry, "changed")
		problem := wire.str(entry, "problem")
		item := offer(d, name, name, problem if problem != "" else wire.str(entry, "description"), here = state == "on" && !changed)
		item.bad = problem != ""
		item.aside = strings.clone("changed since" if changed else "")
		item.group = strings.clone("On" if state == "on" else "Off")
	}
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {return a.group == "On" && b.group != "On"})
	return true
}

// switch_cell turns the cell on or off, and stays for the next.
@(private)
switch_cell :: proc(app: ^App) {
	if item := stood_item(&app.dialog); item != nil {
		to := "off" if item.here else "on"
		notice(app, fmt.tprintf("turning %s %s", item.value, to))
		send(app, .Cell, .slash, {"line", fmt.tprintf("cells %s %s", item.value, to)})
	}
}

@(private)
open_context :: proc(app: ^App) -> (refused: string) {
	for part in CONTEXT_PARTS {
		offer(&app.dialog, part, part, "")
	}
	return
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

@(private)
said_title :: proc(app: ^App) -> string {
	return app.dialog.title
}

@(private)
copy_line :: proc(app: ^App) {
	if value, ok := take_item(app); ok {
		copy_text(value)
		notice(app, "copied")
	}
}
