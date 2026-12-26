package tui

import "../gateway"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"

// What a setting is changed by: each kind with what it shows, and what the
// arrows and Enter do to it.

@(private)
Setting_Kind :: enum {
	text,
	toggle,
	choice,
	number,
	list,
	secret,
	model,
	file,
	// The shell's own.
	theme,
	viewport,
	reset,
}

// Each of the gateway's types is one here, in the same order.
#assert(int(max(gateway.Setting_Type)) + 1 == int(Setting_Kind.theme))

@(private, rodata)
SETTING_KINDS := [Setting_Kind]struct {
	// What → does and what Enter does, for the keys at the foot.
	right, enter: string,
	// The options of every one of the kind.
	options:      []string,
	// The space goes to the next; what is typed is not shown; it is changed in the
	// file alone.
	turns, hidden, filed: bool,
	// What it is at, where the gateway does not know; and as a person reads it.
	held:         proc(app: ^App, s: Setting) -> (value: string, set: bool),
	shown:        proc(app: ^App, s: Setting) -> string,
	// The text of the one beside it, or a step on.
	step:         proc(app: ^App, s: Setting, by: int, round: bool) -> (text: string, ok: bool),
	act:          proc(app: ^App, s: ^Setting),
	// Where the gateway does not write it.
	change:       proc(app: ^App, s: ^Setting, text: string),
} {
	.text     = {enter = "edit", act = edit_setting},
	.toggle   = {enter = "change", turns = true, options = {"true", "false"}, shown = shown_option, step = step_option, act = turn_setting},
	.choice   = {enter = "change", turns = true, shown = shown_choice, step = step_option, act = turn_setting},
	.number   = {right = "up", enter = "type", shown = shown_number, step = step_number, act = edit_setting},
	.list     = {enter = "edit", shown = shown_list, act = edit_setting},
	.secret   = {enter = "edit", hidden = true, shown = shown_secret, act = edit_setting},
	.model    = {enter = "open", shown = shown_model, act = pick_model},
	.file     = {filed = true, act = point_to_file},
	.theme    = {right = "change", enter = "open", held = held_theme, step = step_theme, act = pick_theme, change = change_theme},
	.viewport = {enter = "change", turns = true, options = {"standard", "developer"}, held = held_viewport, shown = shown_option, step = step_option, act = turn_setting, change = change_viewport},
	.reset    = {enter = "review", shown = shown_reset, act = arm_reset},
}

@(private)
held_theme :: proc(app: ^App, s: Setting) -> (value: string, set: bool) {
	return app.theme, s.set
}

@(private)
held_viewport :: proc(app: ^App, _: Setting) -> (value: string, set: bool) {
	return "developer" if app.developer else "standard", app.developer
}

@(private)
shown_option :: proc(app: ^App, s: Setting) -> string {
	value, _ := held(app, s)
	return option_label(value)
}

@(private)
shown_choice :: proc(_: ^App, s: Setting) -> string {
	return "None for this model" if len(s.options) == 0 else option_label(s.value) if s.value != "" else "Not set"
}

@(private)
shown_number :: proc(_: ^App, s: Setting) -> string {
	return "Not set" if s.value == "" else fmt.tprintf("%s %s", s.value, s.unit) if s.unit != "" else s.value
}

@(private)
shown_list :: proc(_: ^App, s: Setting) -> string {
	return s.value if s.value != "" else "None"
}

@(private)
shown_secret :: proc(_: ^App, s: Setting) -> string {
	return "Set" if s.value != "" else "Not set"
}

@(private)
shown_model :: proc(_: ^App, s: Setting) -> string {
	provider, _, model := strings.partition(s.value, "/")
	return fmt.tprintf("%s on %s", model, provider) if s.value != "" else "Not set"
}

@(private)
shown_reset :: proc(app: ^App, _: Setting) -> string {
	count := len(resets(app))
	return fmt.tprintf("%d changed", count) if count > 0 else "Nothing changed"
}

@(private)
step_option :: proc(app: ^App, s: Setting, by: int, round: bool) -> (text: string, ok: bool) {
	return step_among(app, s, s.options, by, round)
}

@(private)
step_theme :: proc(app: ^App, s: Setting, by: int, round: bool) -> (text: string, ok: bool) {
	return step_among(app, s, theme_names(app.home), by, round)
}

@(private)
step_among :: proc(app: ^App, s: Setting, options: []string, by: int, round: bool) -> (text: string, ok: bool) {
	count := len(options)
	if count == 0 {
		return
	}
	now, _ := held(app, s)
	at, known := slice.linear_search(options, now)
	to := (0 if by > 0 else count - 1) if !known else (at + by + count) % count if round else clamp(at + by, 0, count - 1)
	return options[to], !known || to != at
}

// step_number goes a tenth of the number's order on.
@(private)
step_number :: proc(_: ^App, s: Setting, by: int, _: bool) -> (text: string, ok: bool) {
	value, whole := strconv.parse_int(s.value, 10)
	if !whole {
		if s.value != "" || by < 0 {
			return
		}
		value = max(s.least, 1) - by
	}
	step := 1
	for rest := abs(value) / 100; rest > 0; rest /= 10 {
		step *= 10
	}
	to := max(value + by * step, s.least)
	return fmt.tprint(to), to != value
}

@(private)
turn_setting :: proc(app: ^App, s: ^Setting) {
	step_setting(app, s, 1, true)
}

@(private)
edit_setting :: proc(app: ^App, s: ^Setting) {
	v := app.dialog.settings
	quiet_setting(app)
	v.editing = true
	if !SETTING_KINDS[s.kind].hidden {
		set_text(&v.field, s.value)
	}
}

@(private)
pick_model :: proc(app: ^App, s: ^Setting) {
	id := strings.clone(s.id)
	open_dialog(app, .Models)
	app.dialog.back = id
}

@(private)
pick_theme :: proc(app: ^App, _: ^Setting) {
	open_dialog(app, .Themes)
	app.dialog.back = strings.clone("theme")
}

@(private)
point_to_file :: proc(app: ^App, _: ^Setting) {
	say_setting(app, "This one is more than a line: it is changed in config.jsonc.", false)
}

// arm_reset says what Enter would do now.
@(private)
arm_reset :: proc(app: ^App, _: ^Setting) {
	count := len(resets(app))
	app.dialog.settings.armed = count > 0
	switch count {
	case 0:
		say_setting(app, "Every setting is at its default.", false)
	case 1:
		say_setting(app, "Enter again gives this one its default back; Esc keeps it.", true)
	case:
		say_setting(app, fmt.tprintf("Enter again gives these %d their defaults back; Esc keeps them.", count), true)
	}
}

@(private)
change_theme :: proc(app: ^App, s: ^Setting, text: string) {
	if text != "" {
		choose_theme(app, text)
	} else {
		forget_theme(app)
	}
	s.set = text != ""
}

@(private)
change_viewport :: proc(app: ^App, _: ^Setting, text: string) {
	app.developer = text == "developer"
}
