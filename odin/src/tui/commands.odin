package tui

import "../client"
import "../commands"
import "../gateway"
import "../profiles"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"

// What the full screen does with a slash command, and /help.

@(private)
On_Screen :: struct {
	// The dialog that the command opens by itself.
	opens: Dialog_Kind,
	// What it does here. The gateway has what is left: the words of a command that only
	// opens, and one that is not in SCREEN.
	run:   proc(app: ^App, args: string),
	// It leads to a session that the gateway begins: what is typed meanwhile is for that.
	begins: bool,
}

@(private)
SCREEN := #partial [commands.Name]On_Screen {
	.tree        = {opens = .Tree},
	.fork        = {begins = true},
	.worktree    = {begins = true},
	.clear       = {begins = true},
	.resume      = {opens = .Sessions, run = proc(app: ^App, args: string) {switch_to(app, args)}},
	.sessions    = {opens = .Sessions},
	.rename      = {opens = .Rename},
	.btw         = {run = ask_beside},
	.models      = {opens = .Models},
	.think       = {opens = .Effort},
	.context_    = {opens = .Context},
	.evict       = {opens = .Evict},
	.status      = {opens = .Status},
	.usage       = {run = proc(app: ^App, args: string) {
		if range, ok := gateway.range_named(args if args != "" else "session"); ok {
			open_usage(app, range)
		} else {
			notice(app, gateway.NO_RANGE, bad = true)
		}
	}},
	.login       = {opens = .Login},
	.cells       = {opens = .Cells},
	.generations = {run = proc(app: ^App, args: string) {
		if number, ok := strconv.parse_int(strings.trim_prefix(args, "#"), 10); ok && number > 0 || args == "" {
			open_selves(app, number)
		} else {
			notice(app, "generations: no generation by that number; /generations alone lists them", bad = true)
		}
	}},
	.profile     = {opens = .Profiles, run = proc(app: ^App, args: string) {
		words := strings.fields(args, context.temp_allocator)
		if len(words) != 2 || words[0] != "switch" {
			launch(app, "profile", args)
			return
		}
		next, why := profiles.switched(app.home.root, words[1])
		if why != "" {
			notice(app, why, bad = true)
			return
		}
		app.next, app.quit = next, true
	}},
	.gateway     = {opens = .Gateway, run = proc(app: ^App, args: string) {launch(app, "gateway", args)}},
	.import_     = {run = proc(app: ^App, args: string) {launch(app, "import", args)}},
	.update      = {run = proc(app: ^App, args: string) {launch(app, "update", args)}},
	.history     = {opens = .History},
	.settings    = {run = proc(app: ^App, args: string) {open_settings(app, args)}},
	.themes      = {opens = .Themes, run = proc(app: ^App, args: string) {
		if slice.contains(theme_names(app.home), args) {
			choose_theme(app, args)
		} else {
			notice(app, fmt.tprintf("there is no theme %s", args), bad = true)
		}
	}},
	.review      = {run = proc(app: ^App, args: string) {open_review(app, name = args)}},
	.plan        = {run = proc(app: ^App, _: string) {open_plan(app)}},
	.annotate    = {run = proc(app: ^App, args: string) {
		if args == "" {
			open_annotate(app)
		} else {
			open_file(app, args)
		}
	}},
	.execs       = {run = proc(app: ^App, _: string) {ask_execs(app, opening = true)}},
	.find        = {run = proc(app: ^App, args: string) {
		open_dialog(app, .Find)
		dialog_type(app, args)
	}},
	.copy        = {run = proc(app: ^App, args: string) {
		switch args {
		case "", "code":
			copy_answer(app, args == "code")
		case:
			notice(app, "/copy takes code, or nothing for the answer", bad = true)
		}
	}},
	.editor      = {run = proc(app: ^App, _: string) {write_outside(app)}},
	.questions   = {opens = .Question},
	.details     = {opens = .Viewport, run = proc(app: ^App, args: string) {
		switch args {
		case "standard", "developer":
			app.developer = args == "standard"
			toggle_viewport(app)
		case:
			notice(app, "/details takes standard or developer", bad = true)
		}
	}},
	.export      = {run = proc(app: ^App, args: string) {
		said, ok := client.export(app.link, args, app.folder)
		notice(app, said, bad = !ok)
	}},
	.help        = {opens = .Help},
	.exit        = {run = proc(app: ^App, _: string) {app.quit = true}},
}

// is_only_here says that a command, by the name that lists show, is not the gateway's.
@(private)
is_only_here :: proc(name: commands.Name) -> bool {
	return SCREEN[name] != {} && commands.first_of(name) == name && !gateway.takes(name)
}

// line runs a slash line.
@(private)
line :: proc(app: ^App, text: string) {
	word, _, args := strings.partition(text, " ")
	args = strings.trim_space(args)
	if name, known := commands.slash_named(word); known {
		here := SCREEN[name] if SCREEN[name] != {} else SCREEN[commands.first_of(name)]
		switch {
		case here.opens != .None && (args == "" || here.run == nil && !gateway.takes(name)):
			open_dialog(app, here.opens)
			return
		case here.run != nil:
			here.run(app, args)
			return
		}
	}
	send(app, .Line, .slash, {"line", text[1:]}, text = text)
}

// near_command is the one that the line's was most likely to be, empty if none is
// close: a letter in three may be wrong.
@(private)
near_command :: proc(offered: []Suggestion, line: string) -> (near: string) {
	word, _, _ := strings.partition(line, " ")
	least := max(1, (len(word) - 1) / 3) + 1
	for command in offered {
		for name in ([]string{command.text, command.alias}) {
			if far := strings.levenshtein_distance(word, name, context.temp_allocator); name != "" && far < least {
				near, least = name, far
			}
		}
	}
	return
}

// launch has the launcher do it, beside the session as any command would run.
@(private)
launch :: proc(app: ^App, command, args: string) {
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, ..own_command(app, command))
	append(&argv, ..strings.fields(args, context.temp_allocator))
	close_dialog(app)
	app.dialog.kind = .Local
	app.dialog.local = run_local(argv[:], app.folder, strings.trim_space(fmt.tprintf("%s %s", command, args)))
}

// Guide_Row is something to type or to press: a command, with the action that
// does the same if there is one, an action alone, or a key that is always so.
@(private)
Guide_Row :: struct {
	// A cell's is a string.
	command:    union {
		commands.Name,
		string,
	},
	// Shown before anything is typed. The others are found by typing, or in /help.
	everyday:   bool,
	action:     Maybe(Action),
	key, about: string,
}

@(private)
Guide_Part :: struct {
	name: string,
	rows: []Guide_Row,
}

// GUIDE is /help, by what somebody wants to do. Its commands stand in the same
// order after a slash and in the menu, and it says which key does what a
// command does. Every action is in it once.
@(private)
GUIDE := []Guide_Part{
	{"Start here", {
		{command = .help, everyday = true, action = .Help},
		{action = .Open_Command_Palette},
		{key = "Esc", about = "Interrupt the turn; twice when none runs, the session tree"},
		{key = "Ctrl+C", about = "Clear the composer, then interrupt the turn, then quit"},
		{action = .Toggle_Dialog_Fullscreen},
	}},
	{"Sessions", {
		{command = .clear, everyday = true},
		{command = .sessions, everyday = true, action = .Sessions_Dialog},
		{key = "Left", about = "With an empty composer, pick a session"},
		{command = .rename},
		{action = .Rename},
		{command = .pin},
		{action = .Pin},
		{command = .fork},
		{command = .worktree},
		{command = .tree},
		{command = .export},
		{command = .exit, action = .Quit},
	}},
	{"Talk", {
		{action = .Submit},
		{action = .Submit_Turn_Queue},
		{action = .Insert_Newline},
		{key = "@", about = "Complete a file's path"},
		{key = "!command", about = "Run a command here, beside the session"},
		{action = .Paste_Image},
		{key = "Ctrl+Z", about = "Take back the last change of the draft"},
		{key = "Ctrl+Y", about = "Put back what Ctrl+W, Ctrl+U, Ctrl+K or Alt+D cut last"},
		{action = .Accept_Suggestion},
		{action = .History_Previous},
		{action = .History_Next},
		{command = .history, action = .History_Dialog},
		{command = .editor, action = .Open_Editor},
		{command = .questions},
		{command = .btw},
		{command = .errand},
		{command = .retry, action = .Retry},
	}},
	{"Changes and plan", {
		{command = .review, everyday = true, action = .Review},
		{command = "commit", everyday = true},
		{command = .plan},
		{command = .annotate},
		{command = .undo, everyday = true},
		{command = .redo},
	}},
	{"Look and find", {
		{command = .find, action = .Find},
		{action = .Tags},
		{action = .Previous_Prompt},
		{action = .Next_Prompt},
		{action = .Page_Up},
		{action = .Page_Down},
		{action = .Scroll_Home},
		{action = .Scroll_End},
		{command = .copy},
		{action = .Copy_Selection},
		{command = .details, action = .Toggle_Viewport},
	}},
	{"Models and settings", {
		{command = .models, everyday = true},
		{action = .Previous_Model},
		{command = .think, action = .Next_Effort},
		{command = .context_, everyday = true},
		{command = .evict},
		{command = .usage, everyday = true},
		{command = .themes},
		{command = .settings, everyday = true},
		{command = .profile},
		{command = .login},
		{command = .import_},
	}},
	{"Machine", {
		{command = .status},
		{command = .execs},
		{command = .gateway},
		{command = .web},
		{command = .link},
		{command = .channels},
		{command = .cell},
		{command = .cells},
		{command = .generations},
		{command = .rollback},
		{command = .update},
	}},
}

// is_row_of says that a row has a command, which is told with its slash.
@(private)
is_row_of :: proc(row: Guide_Row, command: string) -> bool {
	switch has in row.command {
	case commands.Name:
		return strings.has_prefix(command, "/") && command[1:] == commands.name_of(has)
	case string:
		return strings.has_prefix(command, "/") && command[1:] == has
	}
	return false
}

@(private)
is_everyday :: proc(command: string) -> bool {
	for part in GUIDE {
		for row in part.rows {
			if row.everyday && is_row_of(row, command) {
				return true
			}
		}
	}
	return false
}

// place_of is where the guide has a command. One it does not know, a cell's, is
// behind them all.
@(private)
place_of :: proc(command: string) -> (place: int, known: bool) {
	for part in GUIDE {
		for row in part.rows {
			if is_row_of(row, command) {
				return place, true
			}
			place += 1
		}
	}
	return
}

// key_of is the chord that does what a command does.
@(private)
key_of :: proc(app: ^App, command: string) -> string {
	for part in GUIDE {
		for row in part.rows {
			action := row.action.? or_continue
			if keys := app.keys.actions[action]; is_row_of(row, command) && len(keys) > 0 {
				return titled(chord_of(keys[0]))
			}
		}
	}
	return ""
}

// take_commands puts what the gateway offers beside what the shell does itself.
@(private)
take_commands :: proc(app: ^App, offered: []wire.Value) {
	// Its command is one of these.
	forget_words(&app.words)
	for list in ([]^[dynamic]Suggestion{&app.commands, &app.unused}) {
		for command in list {
			delete(command.text)
			delete(command.about)
			delete(command.hint)
			delete(command.alias)
			for word in command.words {
				delete(word.text)
				delete(word.about)
			}
			delete(command.words)
		}
		clear(list)
	}
	for name in commands.Name {
		if is_only_here(name) {
			append(&app.commands, Suggestion{text = fmt.aprintf("/%s", commands.name_of(name)), about = strings.clone(commands.slash_about(name))})
		}
	}
	for entry in offered {
		name, about := fmt.tprintf("/%s", wire.str(entry, "name")), wire.str(entry, "description")
		is_written := wire.yes(entry, "written")
		is_unused := wire.yes(entry, "hidden")
		if known, taken := commands.slash_named(name); taken {
			if !is_written && commands.COMMANDS[known].of != nil {
				// It stands beside the other.
				continue
			}
			if is_written && !is_unused {
				// The shell takes it before the gateway hears of it.
				is_unused, about = true, fmt.tprintf("not used: the name is taken%s", about[max(strings.last_index(about, " · "), 0):])
			}
		}
		words := make([]Suggestion, len(wire.array(entry, "words")))
		for word, i in wire.array(entry, "words") {
			words[i] = {text = strings.clone(wire.str(word, "word")), about = strings.clone(wire.str(word, "description"))}
		}
		append(&app.unused if is_unused else &app.commands, Suggestion{text = strings.clone(name), about = strings.clone(about), hint = strings.clone(wire.str(entry, "hint")), written = is_written, words = words})
	}
	for c, name in commands.COMMANDS {
		if first, is_other := c.of.?; is_other && !c.unsaid {
			for &command in app.commands {
				if known, _ := commands.slash_named(command.text); known == first && !command.written {
					command.alias = fmt.aprintf("/%s", commands.name_of(name))
				}
			}
		}
	}
	slice.sort_by(app.commands[:], proc(a, b: Suggestion) -> bool {
		first, _ := place_of(a.text)
		second, _ := place_of(b.text)
		return first < second || first == second && a.text < b.text
	})
	if d := &app.dialog; d.kind == .Help && len(d.look.text) == 0 {
		clear_items(d)
		offer_guide(app)
	}
	open_words(app)
}
