package tui

import "../home"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:unicode"
import "core:unicode/utf8"

Action :: enum {
	Quit,
	Submit,
	Submit_Turn_Queue,
	Insert_Newline,
	Accept_Suggestion,
	History_Previous,
	History_Next,
	History_Dialog,
	Sessions_Dialog,
	Rename,
	Toggle_Viewport,
	Toggle_Dialog_Fullscreen,
	Page_Up,
	Page_Down,
	Scroll_Home,
	Scroll_End,
	Help,
	Open_Command_Palette,
	Paste_Image,
	Copy_Selection,
	Open_Editor,
	Find,
	Previous_Prompt,
	Next_Prompt,
	Review,
	Next_Effort,
	Previous_Model,
	Retry,
	Pin,
	Tags,
}

@(private)
Action_About :: struct {
	name, chords, about: string,
}

// The names are keybinds.json's, the Lisp shell's own but for those from Find on.
@(private)
ACTIONS := [Action]Action_About{
	.Quit                     = {"quit", "ctrl+q ctrl+d", "Quit"},
	.Submit                   = {"submit", "enter", "Submit message; while a turn runs, steer it"},
	.Submit_Turn_Queue        = {"submit_turn_queue", "tab", "Queue the message behind the running turn"},
	.Insert_Newline           = {"insert_newline", "shift+enter alt+enter ctrl+j", "Insert newline"},
	.Accept_Suggestion        = {"accept_suggestion", "tab", "Accept suggestion"},
	.History_Previous         = {"history_previous", "up", "Previous prompt / suggestion; edit the last queued prompt"},
	.History_Next             = {"history_next", "down", "Next prompt / suggestion"},
	.History_Dialog           = {"history_dialog", "ctrl+r", "Browse every past prompt"},
	.Sessions_Dialog          = {"sessions_dialog", "ctrl+s", "Open or close the sessions picker"},
	.Rename                   = {"rename", "f2", "Rename the highlighted session in the sessions picker"},
	.Toggle_Viewport          = {"toggle_viewport", "ctrl+o", "Switch Developer / Standard viewport"},
	.Toggle_Dialog_Fullscreen = {"toggle_dialog_fullscreen", "ctrl+f", "Expand dialog to full height"},
	.Page_Up                  = {"page_up", "pgup", "Scroll transcript up"},
	.Page_Down                = {"page_down", "pgdn", "Scroll transcript down"},
	.Scroll_Home              = {"scroll_home", "home", "Jump to transcript top"},
	.Scroll_End               = {"scroll_end", "end", "Jump to transcript bottom"},
	.Help                     = {"help", "?", "Open keyboard help"},
	.Open_Command_Palette     = {"open_command_palette", "ctrl+p", "Open command palette"},
	.Paste_Image              = {"paste_image", "ctrl+v ctrl+alt+v", "Paste image from clipboard"},
	.Copy_Selection           = {"copy_selection", "ctrl+shift+c", "Copy selection"},
	.Open_Editor              = {"open_editor", "ctrl+g", "Write the message in $VISUAL or $EDITOR"},
	.Find                     = {"find", "alt+/", "Find text in the conversation"},
	.Previous_Prompt          = {"previous_prompt", "alt+pgup", "Jump to the prompt before"},
	.Next_Prompt              = {"next_prompt", "alt+pgdn", "Jump to the prompt after"},
	.Review                   = {"review", "alt+r", "Read what changed, and comment on it"},
	.Next_Effort              = {"next_effort", "shift+tab", "Have the model think one level harder, and after the hardest by default"},
	.Previous_Model           = {"previous_model", "alt+m", "Go back to the model this session had before; again returns"},
	.Retry                    = {"retry", "f5", "Ask again what the last turn failed at"},
	.Pin                      = {"pin", "alt+k", "Pin the highlighted session in the sessions picker, or take the pin off"},
	.Tags                     = {"tags", "alt+o", "Name what is on the screen, to open or copy it by its letter"},
}

// Keys is what each chord does.
Keys :: struct {
	actions: [Action][]Key,
	lines:   []Line_Key,
}

Line_Key :: struct {
	key:  Key,
	// The slash line it runs.
	line: string,
}

// normal has a key read the same however the terminal told it: without ctrl, a
// letter's case stands for shift.
normal :: proc(key: Key) -> Key {
	key := key
	if key.code == .Rune && .Ctrl not_in key.mods && .Shift in key.mods {
		key.r = unicode.to_upper(key.r)
		key.mods -= {.Shift}
	}
	if key.code == .Rune && .Ctrl in key.mods {
		if unicode.is_upper(key.r) {
			key.mods += {.Shift}
		}
		key.r = unicode.to_lower(key.r)
	}
	return key
}

@(private)
NAMED := []struct {
	name: string,
	key:  Key,
}{
	{"enter", {code = .Enter}},
	{"tab", {code = .Tab}},
	{"esc", {code = .Escape}},
	{"backspace", {code = .Backspace}},
	{"delete", {code = .Delete}},
	{"up", {code = .Up}},
	{"down", {code = .Down}},
	{"left", {code = .Left}},
	{"right", {code = .Right}},
	{"space", {code = .Rune, r = ' '}},
	{"pgup", {code = .Page_Up}},
	{"pgdn", {code = .Page_Down}},
	{"home", {code = .Home}},
	{"end", {code = .End}},
}

parse_chord :: proc(text: string) -> (key: Key, ok: bool) {
	mods: bit_set[Mod]
	rest := strings.to_lower(strings.trim_space(text), context.temp_allocator)
	for {
		plus := strings.index_byte(rest, '+')
		if plus <= 0 {
			break
		}
		switch rest[:plus] {
		case "ctrl", "mod":
			mods += {.Ctrl}
		case "alt":
			mods += {.Alt}
		case "shift":
			mods += {.Shift}
		case:
			return
		}
		rest = rest[plus + 1:]
	}
	for known in NAMED {
		if known.name == rest {
			key, ok = known.key, true
		}
	}
	if !ok && len(rest) > 1 && rest[0] == 'f' {
		number := 0
		for c in rest[1:] {
			number = number * 10 + int(c - '0') if c >= '0' && c <= '9' else 99
		}
		key, ok = {code = .Function, r = rune(number)}, number >= 1 && number <= 12
	}
	if !ok && utf8.rune_count(rest) == 1 {
		r, _ := utf8.decode_rune(rest)
		key, ok = {code = .Rune, r = r}, true
	}
	key.mods = mods
	return normal(key), ok
}

read_keys :: proc(h: home.Home) -> (keys: Keys) {
	for about, action in ACTIONS {
		chords := make([dynamic]Key)
		rest := about.chords
		for chord in strings.split_iterator(&rest, " ") {
			key, _ := parse_chord(chord)
			append(&chords, key)
		}
		keys.actions[action] = chords[:]
	}
	data, _ := os.read_entire_file(home.path(h, "keybinds.json", context.temp_allocator), context.temp_allocator)
	written, _ := wire.parse(string(data), true, context.temp_allocator)
	for about, action in ACTIONS {
		chord := wire.str(written, about.name)
		if chord == "none" {
			keys.actions[action] = nil
		} else if key, ok := parse_chord(chord); ok {
			keys.actions[action] = slice.clone([]Key{key})
		}
	}
	lines := make([dynamic]Line_Key)
	next: for name, chord in wire.object(written) {
		key, ok := parse_chord(chord.(string) or_else "")
		if !strings.has_prefix(name, "/") || !ok {
			continue
		}
		if .Ctrl not_in key.mods && .Alt not_in key.mods && key.code != .Function {
			// It would take a letter from typing.
			continue
		}
		for chords in keys.actions {
			if slice.contains(chords, key) {
				continue next
			}
		}
		append(&lines, Line_Key{key, strings.clone(name)})
	}
	keys.lines = lines[:]
	return
}

is :: proc(keys: ^Keys, key: Key, action: Action) -> bool {
	return slice.contains(keys.actions[action], key)
}

// chord_of is a key as a person reads it.
chord_of :: proc(key: Key) -> string {
	b := strings.builder_make(context.temp_allocator)
	NAMES := [Mod]string{.Ctrl = "ctrl+", .Alt = "alt+", .Shift = "shift+"}
	for mod in ([]Mod{.Ctrl, .Alt, .Shift}) {
		if mod in key.mods {
			strings.write_string(&b, NAMES[mod])
		}
	}
	for known in NAMED {
		if known.key.code == key.code && known.key.r == key.r {
			strings.write_string(&b, known.name)
			return strings.to_string(b)
		}
	}
	if key.code == .Function {
		fmt.sbprintf(&b, "f%d", int(key.r))
	} else {
		strings.write_rune(&b, key.r)
	}
	return strings.to_string(b)
}

// chord_for is what an action is under, the first of its chords.
chord_for :: proc(keys: ^Keys, action: Action) -> string {
	return chord_of(keys.actions[action][0]) if len(keys.actions[action]) > 0 else ""
}
