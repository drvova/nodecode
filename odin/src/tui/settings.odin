package tui

import "../home"
import "../wire"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:reflect"
import "core:slice"
import "core:strconv"
import "core:strings"

// /settings: every setting that can be changed one at a time, a page for each
// part, and first what this shell looks like. The gateway tells them, checks
// what is typed and writes it; the theme and the viewport are the shell's own.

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

@(private)
Setting :: struct {
	id, label, doc, unit: string,
	kind:                 Setting_Kind,
	usual, value:         string,
	options:              []string,
	least:                int,
	set:                  bool,
	// Not among what a reset gives back.
	kept:                 bool,
}

@(private)
Page :: struct {
	key, label, group, guide: string,
	settings:                 []Setting,
}

@(private)
Settings :: struct {
	using sheet:   Sheet,
	pages:         []Page,
	loading:       bool,
	// The page to open at, or the setting, once they are here.
	wanted:        string,
	page, at:      int,
	// Of what a search finds, the one stood on.
	hit:           int,
	// The keys are on the pages, not on the open one's settings.
	on_rail:       bool,
	rail:          Rail,
	// The setting stood on is being typed into, and what is typed is being saved.
	editing:       bool,
	saving:        bool,
	field:         Editor,
	// Enter resets.
	armed:         bool,
	// What is said under the setting stood on.
	said:          string,
	said_bad:      bool,
	// How many changes have no answer yet. Only the last one's list is as it is.
	changing:      int,
}

@(private)
Found :: struct {
	page, setting: int,
}

@(private)
open_settings :: proc(app: ^App, at := "") {
	v := new(Settings)
	v.loading, v.on_rail = true, at == ""
	v.wanted = strings.clone(at)
	close_dialog(app)
	app.dialog.kind = .Settings
	app.dialog.settings = v
	send(app, .Settings, "list_settings")
}

@(private)
close_settings :: proc(v: ^Settings) {
	virtual.arena_destroy(&v.memory)
	close_editor(&v.field)
	delete(v.said)
	delete(v.wanted)
	free(v)
}

@(private)
answer_settings :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	fill_settings(app, response)
	return true
}

@(private)
settings_hold :: proc(d: ^Dialog) -> bool {
	return d.settings.editing || d.settings.saving
}

@(private)
settings_type :: proc(app: ^App, text: string) {
	if app.dialog.settings.editing {
		insert(&app.dialog.settings.field, text)
		return
	}
	insert(&app.dialog.look, text)
	settings_searched(app)
}

// settings_searched is told that what is searched for is another.
@(private)
settings_searched :: proc(app: ^App) {
	app.dialog.settings.hit = 0
	quiet_setting(app)
}

@(private)
own_page :: proc(app: ^App) -> Page {
	saved, _ := os.read_entire_file(home.path(app.home, "theme-selection", context.temp_allocator), context.temp_allocator)
	return {
		key = "general",
		label = "General",
		guide = "How this shell looks, and every setting you changed given its default back.",
		settings = slice.clone([]Setting{
			{id = "theme", label = "Theme", kind = .theme, set = strings.trim_space(string(saved)) != "", doc = "The palette every shell on this machine paints with."},
			{id = "viewport", label = "Transcript view", kind = .viewport, options = slice.clone([]string{"standard", "developer"}), doc = "Standard folds the steps of a turn to one line and cuts long ones; Developer shows every step whole. Ctrl+O switches it too."},
			{id = "reset", label = "Reset to defaults", kind = .reset, doc = "Every setting changed here back to its default. The models, the secrets and what a section needs to work stay as they are."},
		}),
	}
}

// read_settings has the sheet's arena for its allocator; what it does not own
// must not be made in here.
@(private)
read_settings :: proc(app: ^App, response: wire.Value) {
	v := app.dialog.settings
	virtual.arena_free_all(&v.memory)
	context.allocator = virtual.arena_allocator(&v.memory)
	copied :: proc(value: wire.Value, name: string) -> string {
		return strings.clone(wire.str(value, name))
	}
	yes :: proc(value: wire.Value, name: string) -> bool {
		return wire.at(value, name).(bool) or_else false
	}
	sections := wire.array(response, "sections")
	v.loading = false
	pages := make([dynamic]Page, 0, len(sections) + 1)
	append(&pages, own_page(app))
	for section in sections {
		page := Page{copied(section, "key"), copied(section, "label"), copied(section, "group"), copied(section, "guide"), nil}
		entries := wire.array(section, "settings")
		page.settings = make([]Setting, len(entries))
		for entry, n in entries {
			s := Setting {
				id    = copied(entry, "id"),
				label = copied(entry, "label"),
				doc   = copied(entry, "doc"),
				unit  = copied(entry, "unit"),
				usual = copied(entry, "usual"),
				value = copied(entry, "value"),
				least = wire.integer(entry, "least"),
				set   = yes(entry, "set"),
				kept  = yes(entry, "kept"),
			}
			// A kind a newer gateway has and this shell does not is for the file.
			s.kind = reflect.enum_from_name(Setting_Kind, wire.str(entry, "type")) or_else .file
			options := wire.array(entry, "options")
			s.options = make([]string, len(options))
			for option, o in options {
				s.options[o] = strings.clone(option.(string) or_else "")
			}
			if s.kind == .toggle {
				s.options = slice.clone([]string{"true", "false"})
			}
			page.settings[n] = s
			if s.id == "general.diff_colors" && (s.value == BLUE_ORANGE) != app.blue_orange {
				app.blue_orange = !app.blue_orange
				repaint(app)
			}
			if s.id == "general." + DIFF_LAYOUT {
				use_layout(app, s.value)
			}
		}
		if own := &pages[0]; page.key == own.key {
			// What the config has of this page stands ahead of the reset.
			last := len(own.settings) - 1
			own.settings = slice.concatenate([][]Setting{own.settings[:last], page.settings, own.settings[last:]})
			continue
		}
		append(&pages, page)
	}
	v.pages = pages[:]
}

@(private)
fill_settings :: proc(app: ^App, response: wire.Value) {
	v := app.dialog.settings
	read_settings(app, response)
	if v.wanted != "" {
		found := false
		for page, i in v.pages {
			if strings.equal_fold(page.key, v.wanted) || strings.equal_fold(page.label, v.wanted) {
				v.page, found = i, true
			}
			for s, n in page.settings {
				if s.id == v.wanted {
					v.page, v.at, found = i, n, true
				}
			}
		}
		if !found {
			v.on_rail = true
			notice(app, fmt.tprintf("there is no section %s", v.wanted), bad = true)
		}
		keep(&v.wanted, "")
	}
	v.page = clamp(v.page, 0, len(v.pages) - 1)
	v.at = clamp(v.at, 0, max(len(v.pages[v.page].settings) - 1, 0))
}

@(private)
is_searching :: proc(app: ^App) -> bool {
	return strings.trim_space(said(&app.dialog.look)) != ""
}

// found_settings are those whose name holds what is searched for, and all of a
// page whose name does: the page of the best find first.
@(private)
found_settings :: proc(app: ^App) -> []Found {
	v := app.dialog.settings
	look := strings.to_lower(strings.trim_space(said(&app.dialog.look)), context.temp_allocator)
	if look == "" {
		return nil
	}
	rank :: proc(look, name: string) -> int {
		text := strings.to_lower(name, context.temp_allocator)
		at := strings.index(text, look)
		switch {
		case at < 0:
			return max(int)
		case text == look:
			return 0
		case at == 0:
			return 1
		case strings.index_byte(" _/-(", text[at - 1]) >= 0:
			return 2
		}
		return 3
	}
	PAGE :: 4
	Ranked :: struct {
		rank: int,
		rows: []Found,
	}
	pages := make([dynamic]Ranked, context.temp_allocator)
	for page, i in v.pages {
		by_page := rank(look, page.label)
		best := max(int)
		rows := make([dynamic]Found, context.temp_allocator)
		for s, n in page.settings {
			at := rank(look, s.label)
			if at == max(int) && by_page != max(int) {
				at = by_page + PAGE
			}
			if at != max(int) {
				best = min(best, at)
				append(&rows, Found{i, n})
			}
		}
		if len(rows) > 0 {
			append(&pages, Ranked{best, rows[:]})
		}
	}
	slice.stable_sort_by(pages[:], proc(a, b: Ranked) -> bool {return a.rank < b.rank})
	found := make([dynamic]Found, context.temp_allocator)
	for r in pages {
		append(&found, ..r.rows)
	}
	return found[:]
}

// stood_on is the setting the keys act on, or nil while they are on the pages.
@(private)
stood_on :: proc(app: ^App) -> ^Setting {
	v := app.dialog.settings
	if is_searching(app) {
		if found := found_settings(app); v.hit < len(found) {
			return &v.pages[found[v.hit].page].settings[found[v.hit].setting]
		}
		return nil
	}
	if v.on_rail || v.page >= len(v.pages) || v.at >= len(v.pages[v.page].settings) {
		return nil
	}
	return &v.pages[v.page].settings[v.at]
}

@(private)
is_set :: proc(app: ^App, s: Setting) -> bool {
	return app.developer if s.kind == .viewport else s.set
}

// resets are the settings a reset gives their defaults back, as their pages
// and they are called.
@(private)
resets :: proc(app: ^App) -> [][2]string {
	names := make([dynamic][2]string, context.temp_allocator)
	for page in app.dialog.settings.pages {
		for s in page.settings {
			if is_set(app, s) && !s.kept && s.kind != .file {
				append(&names, [2]string{fmt.tprintf("%s › %s", page.label, s.label), shown_value(app, s)})
			}
		}
	}
	return names[:]
}

@(private)
option_label :: proc(option: string) -> string {
	switch option {
	case "true":
		return "On"
	case "false":
		return "Off"
	case "auto":
		return "Automatic"
	case "ask":
		return "Ask first"
	case BLUE_ORANGE:
		return "Blue and orange"
	case DIFF_LAYOUTS[.Side_By_Side]:
		return "Side by side"
	}
	return titled(option)
}

@(private)
held :: proc(app: ^App, s: Setting) -> string {
	return ("developer" if app.developer else "standard") if s.kind == .viewport else s.value
}

@(private)
shown_value :: proc(app: ^App, s: Setting) -> string {
	switch s.kind {
	case .toggle, .viewport:
		return option_label(held(app, s))
	case .choice:
		if len(s.options) == 0 {
			return "None for this model"
		}
		return option_label(s.value) if s.value != "" else "Not set"
	case .secret:
		return "Set" if s.value != "" else "Not set"
	case .model:
		provider, _, model := strings.partition(s.value, "/")
		return fmt.tprintf("%s on %s", model, provider) if s.value != "" else "Not set"
	case .number:
		if s.value != "" && s.unit != "" {
			return fmt.tprintf("%s %s", s.value, s.unit)
		}
	case .list:
		return s.value if s.value != "" else "None"
	case .theme:
		return app.theme
	case .reset:
		count := len(resets(app))
		return fmt.tprintf("%d changed", count) if count > 0 else "Nothing changed"
	case .text, .file:
	}
	return s.value if s.value != "" else "Not set"
}

// say_setting says something under the setting stood on, until the keys move on.
@(private)
say_setting :: proc(app: ^App, text: string, bad: bool) {
	v := app.dialog.settings
	keep(&v.said, text)
	v.said_bad = bad
	if bad {
		keep(&app.toast, "")
	}
}

@(private)
quiet_setting :: proc(app: ^App) {
	v := app.dialog.settings
	v.armed, v.editing, v.saving = false, false, false
	empty(&v.field)
	keep(&v.said, "")
}

// change_setting has the gateway write what was chosen or typed; no text is
// the default back.
@(private)
change_setting :: proc(app: ^App, s: ^Setting, text: string) {
	switch {
	case s.kind == .theme && text != "":
		choose_theme(app, text)
		s.set = true
	case s.kind == .theme:
		forget_theme(app)
		s.set = false
	case s.kind == .viewport:
		app.developer = text == "developer"
	case:
		app.dialog.settings.changing += 1
		send(app, .Setting, "change_setting", {"setting", s.id}, {"text", text}, text = s.id)
	}
}

// forget_theme goes back to the configured one.
@(private)
forget_theme :: proc(app: ^App) {
	os.remove(home.path(app.home, "theme-selection", context.temp_allocator))
	keep(&app.theme, chosen_theme(app.home, app.ground))
	repaint(app)
}

// step_setting goes to the option beside, or a number a step on. Past an end
// it comes round, or stops there.
@(private)
step_setting :: proc(app: ^App, s: ^Setting, by: int, round: bool) {
	v := app.dialog.settings
	text: string
	#partial switch s.kind {
	case .toggle, .choice, .viewport, .theme:
		options := s.options if s.kind != .theme else theme_names(app.home)
		count := len(options)
		if count == 0 {
			return
		}
		at, known := slice.linear_search(options, app.theme if s.kind == .theme else held(app, s^))
		to := (0 if by > 0 else count - 1) if !known else (at + by + count) % count if round else clamp(at + by, 0, count - 1)
		if known && to == at {
			return
		}
		text = options[to]
	case .number:
		value, whole := strconv.parse_int(s.value, 10)
		if !whole {
			if s.value != "" || by < 0 {
				return
			}
			value = max(s.least, 1) - by
		}
		// A tenth of its order at a time.
		step := 1
		for rest := abs(value) / 100; rest > 0; rest /= 10 {
			step *= 10
		}
		to := max(value + by * step, s.least)
		if to == value {
			return
		}
		text = fmt.tprint(to)
	case:
		return
	}
	keep(&v.said, "")
	change_setting(app, s, text)
	if s.kind != .theme && s.kind != .viewport {
		// As it will be, so that the next step goes on from there.
		s.value, s.set = strings.clone(text, virtual.arena_allocator(&v.memory)), true
	}
}

@(private)
act_on_setting :: proc(app: ^App, s: ^Setting) {
	v := app.dialog.settings
	switch s.kind {
	case .toggle, .choice, .viewport:
		step_setting(app, s, 1, true)
	case .number, .text, .list, .secret:
		quiet_setting(app)
		v.editing = true
		if s.kind != .secret {
			set_text(&v.field, s.value)
		}
	case .model:
		id := strings.clone(s.id)
		open_dialog(app, .Models)
		app.dialog.back = id
	case .theme:
		open_dialog(app, .Themes)
		app.dialog.back = strings.clone("theme")
	case .file:
		say_setting(app, "This one is more than a line: it is changed in config.jsonc.", false)
	case .reset:
		count := len(resets(app))
		v.armed = count > 0
		switch count {
		case 0:
			say_setting(app, "Every setting is at its default.", false)
		case 1:
			say_setting(app, "Enter again gives this one its default back; Esc keeps it.", true)
		case:
			say_setting(app, fmt.tprintf("Enter again gives these %d their defaults back; Esc keeps them.", count), true)
		}
	}
}

@(private)
reset_all :: proc(app: ^App) {
	v := app.dialog.settings
	count := len(resets(app))
	quiet_setting(app)
	app.developer = false
	forget_theme(app)
	v.changing += 1
	send(app, .Reset, "reset_settings", text = fmt.tprintf("Reset %d setting%s · applies now", count, "" if count == 1 else "s"))
}

// setting_changed is told how a change went: the settings as they are now, or
// why not. of is the setting's id, or for a reset what to say of it.
@(private)
setting_changed :: proc(app: ^App, kind: Asked, of: string, response: wire.Value, refused: string) {
	open := app.dialog.kind == .Settings
	v := app.dialog.settings
	if open {
		v.changing = max(v.changing - 1, 0)
	}
	if refused != "" {
		if s := stood_on(app) if open else nil; s != nil && (s.id == of || kind == .Reset && s.kind == .reset) {
			v.saving = false
			say_setting(app, refused, true)
		} else {
			notice(app, refused, bad = true)
		}
		if open && v.changing == 0 {
			send(app, .Settings, "list_settings")
		}
		return
	}
	notice(app, of if kind == .Reset else "Saved · applies now")
	if open {
		if s := stood_on(app); v.saving && s != nil && s.id == of {
			quiet_setting(app)
		}
		if v.changing == 0 {
			fill_settings(app, response)
		}
	}
}

@(private)
open_page :: proc(app: ^App, page: int, on_rail: bool) {
	v := app.dialog.settings
	if page != v.page {
		v.page, v.at, v.top = page, 0, 0
	}
	v.on_rail = on_rail
	quiet_setting(app)
}

@(private)
settings_move :: proc(app: ^App, by: int) {
	v := app.dialog.settings
	if v.editing || len(v.pages) == 0 {
		return
	}
	switch {
	case is_searching(app):
		quiet_setting(app)
		v.hit = clamp(v.hit + by, 0, max(len(found_settings(app)) - 1, 0))
	case v.on_rail:
		open_page(app, clamp(v.page + by, 0, len(v.pages) - 1), true)
	case:
		quiet_setting(app)
		v.at = clamp(v.at + by, 0, max(len(v.pages[v.page].settings) - 1, 0))
	}
}

@(private)
settings_key :: proc(app: ^App, key: Key) {
	v := app.dialog.settings
	s := stood_on(app)
	searching := is_searching(app)
	if v.editing && s != nil {
		#partial switch key.code {
		case .Escape:
			quiet_setting(app)
		case .Enter:
			text := strings.trim_space(said(&v.field))
			if s.kind == .secret && text == "" {
				// Delete takes one away, not an empty field.
				quiet_setting(app)
			} else if !v.saving {
				v.saving = true
				keep(&v.said, "")
				change_setting(app, s, text)
			}
		case:
			edit(&v.field, key)
		}
		return
	}
	if v.armed && (key.code == .Enter || key.code == .Escape) {
		if key.code == .Enter {
			reset_all(app)
		} else {
			quiet_setting(app)
		}
		return
	}
	stepped := s != nil && (s.kind == .toggle || s.kind == .choice || s.kind == .viewport)
	switch {
	case search_key(app, key, space = len(app.dialog.look.text) > 0 && !stepped):
		settings_searched(app)
	case key.code == .Escape:
		switch {
		case len(app.dialog.look.text) > 0:
			empty(&app.dialog.look)
			settings_searched(app)
		case !v.on_rail:
			open_page(app, v.page, true)
		case:
			close_dialog(app)
		}
	case key.code == .Up, key == {.Rune, 'p', {.Ctrl}}:
		settings_move(app, -1)
	case key.code == .Down, key == {.Rune, 'n', {.Ctrl}}:
		settings_move(app, 1)
	case key.code == .Page_Up:
		settings_move(app, -10)
	case key.code == .Page_Down:
		settings_move(app, 10)
	case key.code == .Tab:
		if !searching {
			open_page(app, v.page, !v.on_rail)
		}
	case s == nil:
		if !searching && (key.code == .Right || key.code == .Enter || key.r == ' ') {
			open_page(app, v.page, false)
		}
	case key.code == .Left && .Shift not_in key.mods:
		if !searching {
			open_page(app, v.page, true)
		}
	case key.code == .Left:
		step_setting(app, s, -1, false)
	case key.code == .Right:
		step_setting(app, s, 1, .Shift not_in key.mods)
	case key == {.Rune, ' ', {}} && stepped:
		step_setting(app, s, 1, true)
	case key.code == .Enter:
		act_on_setting(app, s)
	case key.code == .Delete, key == {.Rune, 'x', {.Ctrl}}:
		if resettable(app, s^) {
			keep(&v.said, "")
			change_setting(app, s, "")
		}
	}
}

@(private)
resettable :: proc(app: ^App, s: Setting) -> bool {
	return is_set(app, s) && s.kind != .file && s.kind != .reset
}

// settings_click is a click on a page, a setting, or one of its options.
@(private)
settings_click :: proc(app: ^App, r: Region) {
	v := app.dialog.settings
	if v.saving {
		return
	}
	#partial switch r.target {
	case .Press:
		on_key(app, r.key)
	case .Tab:
		empty(&app.dialog.look)
		open_page(app, r.n, false)
	case .Dialog_Row:
		at := &v.hit if is_searching(app) else &v.at
		again := at^ == r.n && stood_on(app) != nil
		if !again {
			at^ = r.n
			v.on_rail = false
			quiet_setting(app)
		} else if !v.editing {
			act_on_setting(app, stood_on(app))
		}
	case .Option:
		if s := stood_on(app); s != nil && r.n < len(s.options) && s.options[r.n] != held(app, s^) {
			change_setting(app, s, s.options[r.n])
		}
	}
}

@(private)
settings_hints :: proc(app: ^App) -> []Hint {
	v := app.dialog.settings
	s := stood_on(app)
	enter, escape := Key{code = .Enter}, Key{code = .Escape}
	hints := make([dynamic]Hint, context.temp_allocator)
	if v.editing {
		append(&hints, hint(enter, "save"), hint(escape, "cancel"), hint({.Rune, 'u', {.Ctrl}}, "clear"))
		return hints[:]
	}
	if v.armed {
		append(&hints, hint(enter, "reset"), hint(escape, "keep"))
		return hints[:]
	}
	if s == nil && !is_searching(app) {
		append(&hints, Hint{sign = "↑↓", does = "section"}, hint({code = .Right}, "open"), Hint{sign = "type", does = "to search"}, hint(escape, "close"))
		return hints[:]
	}
	if s != nil {
		switch s.kind {
		case .toggle, .choice, .viewport:
			append(&hints, hint(enter, "change"))
		case .theme:
			append(&hints, hint({code = .Right}, "change"), hint(enter, "open"))
		case .number:
			append(&hints, hint({code = .Right}, "up"), hint(enter, "type"))
		case .model:
			append(&hints, hint(enter, "open"))
		case .reset:
			append(&hints, hint(enter, "review"))
		case .text, .list, .secret:
			append(&hints, hint(enter, "edit"))
		case .file:
		}
		if resettable(app, s^) {
			append(&hints, hint({code = .Delete}, "default"))
		}
	}
	if is_searching(app) {
		append(&hints, Hint{sign = "↑↓", does = "move"}, hint(escape, "clear"))
	} else {
		append(&hints, Hint{sign = "↑↓", does = "setting"}, hint({code = .Left}, "sections"), Hint{sign = "type", does = "to search"})
	}
	return hints[:]
}

// GENERAL is what the pages of no group are under.
@(private)
GENERAL :: "General"

// draw_groups has the groups for tabs. A click on one opens its first page.
@(private)
draw_groups :: proc(app: ^App, x, y, end: int) {
	v := app.dialog.settings
	names := make([dynamic]string, context.temp_allocator)
	first := make([dynamic]int, context.temp_allocator)
	chosen := 0
	for page, i in v.pages {
		if i == 0 || page.group != v.pages[i - 1].group {
			append(&names, page.group if page.group != "" else GENERAL)
			append(&first, i)
		}
		if i == v.page {
			chosen = len(names) - 1
		}
	}
	if len(names) == 0 {
		return
	}
	before := len(app.view.regions)
	draw_tabs(app, x, y, end, names[:], chosen)
	for &region in app.view.regions[before:] {
		region.n = first[region.n]
	}
}

// draw_settings has the groups for its tabs, the open one's pages for its rail,
// and under the settings of the open page what is to be said of the one stood on.
@(private)
draw_settings :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	roomy := s.height >= ROOMY
	b := draw_box(app, 0, s.height, "Settings", roomy)
	end := b.x + b.width
	muted := Style{fg = p[.Muted].fg}
	searching := is_searching(app)
	if len(app.dialog.look.text) > 0 {
		draw_search(app, b.x, b.y, end, "")
	} else {
		draw_groups(app, b.x, b.y, end)
	}
	y := b.y + 1
	if roomy {
		draw_rule(app, y)
		y += 1
	}
	if v.loading {
		put(s, b.x + 2, y, "Reading the settings…", muted)
	}
	if len(v.pages) == 0 {
		draw_hints(app, b, settings_hints(app))
		return
	}

	// Below the list: a row of rest, and what is said.
	said := settings_said(app, b.width - 2)
	left := b.y + b.height - y
	foot := min(max(len(said), 5 if s.height >= AIRY else 2), max(left / 3, 1))
	if v.armed || v.said_bad && v.said != "" {
		foot = min(max(foot, len(said)), max(left - 4, 1))
	}
	apart := 1 if roomy else 0
	rows := max(left - foot - apart, 1)
	x := b.x
	if !searching {
		rail := 20 if b.width >= 80 else 13
		draw_rail(app, b.x, y, rows, rail)
		x = b.x + rail + 3
	}
	draw_page(app, x, y, end, rows)
	from := y + rows + apart
	for line, i in said[:min(len(said), foot)] {
		draw_line(app, line, b.x + 2, from + i, b.width - 2)
		if i == 0 && !v.armed {
			options_regions(app, b.x + 2, from, end)
		}
	}
	draw_hints(app, b, settings_hints(app))
}

// options_of are a setting's options side by side, the one it has marked.
@(private)
options_of :: proc(app: ^App, setting: Setting, width: int) -> []Span {
	p := &app.palette
	context.allocator = context.temp_allocator
	spans := make([dynamic]Span)
	for option in setting.options {
		on := option == held(app, setting)
		text := fmt.tprintf("%s %s", "●" if on else "○", option_label(option))
		if spans_width(spans[:]) + width_of(text) > width {
			break
		}
		append(&spans, Span{text, {fg = p[.Success if on else .Muted].fg}}, Span{"  ", {}})
	}
	return spans[:]
}

// options_regions has a click on one of those choose it.
@(private)
options_regions :: proc(app: ^App, x, y, end: int) {
	if s := stood_on(app); s != nil {
		at := x
		for span, i in options_of(app, s^, end - x) {
			if i % 2 == 0 {
				append(&app.view.regions, Region{at, y, width_of(span.text), 1, .Option, i / 2, {}})
			}
			at += width_of(span.text)
		}
	}
}

// settings_said are the lines under the list: of a setting its options and what
// it is for, or how a change went; of a page what it is about.
@(private)
settings_said :: proc(app: ^App, width: int) -> []Line {
	v, p := app.dialog.settings, &app.palette
	context.allocator = context.temp_allocator
	muted := Style{fg = p[.Muted].fg}
	setting := stood_on(app)
	if setting == nil {
		return wrap(one(v.pages[v.page].guide, muted), width) if !is_searching(app) else nil
	}
	lines := make([dynamic]Line)
	if len(setting.options) > 0 {
		append(&lines, Line{spans = options_of(app, setting^, width)})
	}
	if v.said != "" {
		append(&lines, ..wrap(one(v.said, {fg = p[.Danger if v.said_bad else .Foreground].fg}), width))
		if v.armed {
			for name in resets(app) {
				append(&lines, Line{spans = one(fitted(fmt.tprintf("%s  %s", name[0], name[1]), width), muted)})
			}
		}
	} else if setting.doc != "" {
		append(&lines, ..wrap(one(setting.doc, muted), width))
	}
	return lines[:]
}

@(private)
draw_rail :: proc(app: ^App, x, y, rows, width: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	first, count := v.page, 0
	for first > 0 && v.pages[first - 1].group == v.pages[v.page].group {
		first -= 1
	}
	for page in v.pages[first:] {
		if page.group != v.pages[v.page].group {
			break
		}
		count += 1
	}
	top := rail_top(app, .Settings_Rail, &v.rail, v.page - first, rows, count)
	for row in 0 ..< min(rows, count - top) {
		n := first + top + row
		on := n == v.page
		style := Style{fg = p[.Accent if on else .Muted].fg, bold = on}
		if on && v.on_rail {
			put(s, x, y + row, CHOSEN, style)
		}
		at := put(s, x + 2, y + row, fitted(v.pages[n].label, width - 4), style)
		for setting in v.pages[n].settings {
			if is_set(app, setting) {
				put(s, at + 1, y + row, "•", {fg = p[.Accent].fg})
				break
			}
		}
		append(&app.view.regions, Region{x, y + row, width, 1, .Tab, n, {}})
	}
	draw_scroll(app, .Settings_Rail, x, x + width, y, rows, top, count)
}

@(private)
draw_page :: proc(app: ^App, x, y, right, rows: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	// A page's name, a setting, or what is said in place of any.
	Pane_Line :: struct {
		text:   string,
		s:      ^Setting,
		// Its place among those shown.
		n:      int,
		heads:  bool,
	}
	lines := make([dynamic]Pane_Line, context.temp_allocator)
	chosen := -1
	if is_searching(app) {
		found := found_settings(app)
		append(&lines, Pane_Line{text = fmt.tprintf("%d setting%s", len(found), " matches" if len(found) == 1 else "s match") if len(found) > 0 else "Nothing matches"})
		for f, n in found {
			page := v.pages[f.page]
			if n == 0 || found[n - 1].page != f.page {
				append(&lines, Pane_Line{text = page.label, heads = true})
			}
			chosen = len(lines) if n == v.hit else chosen
			append(&lines, Pane_Line{s = &page.settings[f.setting], n = n})
		}
	} else {
		page := v.pages[v.page]
		append(&lines, Pane_Line{text = page.label, heads = true})
		for &setting, n in page.settings {
			chosen = len(lines) if n == v.at && !v.on_rail else chosen
			append(&lines, Pane_Line{s = &setting, n = n})
		}
		if len(page.settings) == 0 {
			append(&lines, Pane_Line{text = "Nothing to set here."})
		}
	}
	if first, ok := pulled(app, .Settings_Page); ok {
		// The nearest in view is stood on.
		v.top = first
		near := -1
		for i in first + 1 ..< min(first + rows, len(lines)) {
			if lines[i].s != nil && (near < 0 || abs(i - chosen) < abs(near - chosen)) {
				near = i
			}
		}
		if near >= 0 && near != chosen {
			(&v.hit if is_searching(app) else &v.at)^ = lines[near].n
			v.on_rail = false
			quiet_setting(app)
			chosen = near
		}
	}
	end := right - (2 if len(lines) > rows else 0)
	if chosen < 0 {
		v.top = 0
	} else {
		// The line above it is seen too.
		v.top = clamp(max(min(v.top, chosen - 1), chosen - rows + 1), 0, max(len(lines) - rows, 0))
	}
	muted := Style{fg = p[.Muted].fg}
	value_at := x + 2 + clamp((end - x) / 2, 8, 32)
	for line, i in lines[v.top:min(v.top + rows, len(lines))] {
		row := y + i
		if line.s == nil {
			style := muted
			style.bold = line.heads
			put(s, x + 2, row, line.text, style, end)
			continue
		}
		setting, on := line.s^, v.top + i == chosen
		append(&app.view.regions, Region{x, row, end - x, 1, .Dialog_Row, line.n, {}})
		if on {
			put(s, x, row, CHOSEN, {fg = p[.Accent].fg})
		}
		put(s, x + 2, row, fitted(setting.label, value_at - x - 3), {fg = p[.Accent if on else .Foreground].fg})
		if on && v.editing {
			fill(s, value_at, row, end - value_at, 1, p[.Selection].bg)
			draw_typed(app, value_at, row, end, &v.field, setting.kind == .secret)
			continue
		}
		value := tail_of(shown_value(app, setting), end - value_at - 2)
		at := put(s, value_at, row, value, {fg = p[.Accent if on else .Foreground if is_set(app, setting) else .Muted].fg})
		if is_set(app, setting) {
			put(s, at + 1, row, "•", {fg = p[.Accent].fg}, end)
		}
	}
	draw_scroll(app, .Settings_Page, x, right - 1, y, rows, v.top, len(lines))
}
