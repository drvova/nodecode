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
	rail_top:      int,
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
	empty(&v.field)
	delete(v.field.text)
	delete(v.field.pastes)
	delete(v.field.pictures)
	delete(v.said)
	delete(v.wanted)
	free(v)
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
			{id = "viewport", label = "Transcript view", kind = .viewport, options = slice.clone([]string{"standard", "developer"}), doc = "Standard shows each call as its name and comment; Developer groups routine calls and previews what they wrote. Ctrl+O switches it too."},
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

@(private)
is_quiet :: proc(text: string) -> bool {
	return slice.contains([]string{"Not set", "None", "None for this model", "Nothing changed"}, text)
}

// chips_width is what a setting's options take side by side; 0 has none.
@(private)
chips_width :: proc(s: Setting) -> (width: int) {
	for option in s.options {
		width += width_of(option_label(option)) + 2
	}
	return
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
		sheet_searched(app)
	case key.code == .Escape:
		switch {
		case len(app.dialog.look.text) > 0:
			empty(&app.dialog.look)
			sheet_searched(app)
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
settings_keys :: proc(app: ^App) -> [][2]string {
	v := app.dialog.settings
	s := stood_on(app)
	keys := make([dynamic][2]string, context.temp_allocator)
	if v.editing {
		append(&keys, [2]string{"enter", "save"}, [2]string{"esc", "cancel"}, [2]string{"ctrl+u", "clear"})
		return keys[:]
	}
	if v.armed {
		append(&keys, [2]string{"enter", "reset"}, [2]string{"esc", "keep"})
		return keys[:]
	}
	if s == nil && !is_searching(app) {
		append(&keys, [2]string{"↑↓", "section"}, [2]string{"→", "open"}, [2]string{"type", "search"}, [2]string{"esc", "close"})
		return keys[:]
	}
	if s != nil {
		switch s.kind {
		case .toggle, .choice, .viewport:
			append(&keys, [2]string{"→", "change"})
		case .theme:
			append(&keys, [2]string{"→", "change"}, [2]string{"enter", "open"})
		case .number:
			append(&keys, [2]string{"→", "up"}, [2]string{"enter", "type"})
		case .model:
			append(&keys, [2]string{"enter", "open"})
		case .reset:
			append(&keys, [2]string{"enter", "review"})
		case .text, .list, .secret:
			append(&keys, [2]string{"enter", "edit"})
		case .file:
		}
	}
	if is_searching(app) {
		append(&keys, [2]string{"↑↓", "move"}, [2]string{"esc", "clear"})
	} else {
		append(&keys, [2]string{"↑↓", "setting"}, [2]string{"←", "sections"})
	}
	if s != nil && resettable(app, s^) {
		append(&keys, [2]string{"del", "default"})
	}
	return keys[:]
}

@(private)
Pane_Line :: struct {
	kind: enum {
		Text,
		Setting,
		Control,
	},
	// What it stands on is the ground of the setting stood on.
	on:   bool,
	text: string,
	tone: Tone,
	in_:  int,
	s:    ^Setting,
	// Its place among those shown.
	n:    int,
}

@(private)
draw_settings :: proc(app: ^App) {
	context.allocator = context.temp_allocator
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	b, rail := draw_sheet_ground(app, 108, 32, proc(width: int) -> int {
		return 26 if width >= 104 else 22 if width >= 84 else 16
	})
	x, width := b.x + rail + 3, b.width - rail - 6
	end := x + width
	put(s, b.x + 3, b.title, "Settings", p[.Title])
	draw_search(app, x, b.title, width, "Search every setting")
	top := b.title + 2
	rows := max(b.keys - top - (0 if b.height < 20 else 1), 1)
	if v.loading {
		put(s, x, top, "Reading the settings…", {fg = p[.Muted].fg})
	}
	if len(v.pages) > 0 {
		draw_rail(app, b.x, top, max(b.y + b.height - top - 1, 1), rail)
		draw_page(app, x, top, width, rows)
	}
	draw_keys(app, x, b.keys, end, settings_keys(app))
}

@(private)
draw_rail :: proc(app: ^App, x, y, rows, width: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	// A page's place, or -1 for a name of a group and -2 for the blank before it.
	entries := make([dynamic]int, context.temp_allocator)
	names := make([dynamic]string, context.temp_allocator)
	at := 0
	for page, i in v.pages {
		if i > 0 && page.group != v.pages[i - 1].group {
			append(&entries, -2, -1)
			append(&names, "", strings.to_upper(page.group, context.temp_allocator))
		}
		if i == v.page {
			at = len(entries)
		}
		append(&entries, i)
		append(&names, page.label)
	}
	v.rail_top = clamp(max(min(v.rail_top, at - 1), at - rows + 1), 0, max(len(entries) - rows, 0))
	for entry, i in entries[v.rail_top:min(v.rail_top + rows, len(entries))] {
		row, name := y + i, names[v.rail_top + i]
		if entry < 0 {
			put(s, x + 3, row, fitted(name, width - 5), {fg = p[.Muted].fg})
			continue
		}
		on := entry == v.page && !is_searching(app)
		if on {
			fill(s, x, row, width, 1, p[.Sheet].bg)
		}
		tone := Tone.System if !on else .Dialog_Accent if v.on_rail else .Foreground
		put(s, x + 3, row, fitted(name, width - 7), {fg = p[tone].fg, bold = on})
		for setting in v.pages[entry].settings {
			if is_set(app, setting) {
				put(s, x + width - 3, row, "•", {fg = p[.Dialog_Accent].fg})
				break
			}
		}
		append(&app.view.regions, Region{x, row, width, 1, .Tab, entry, {}})
	}
	draw_more(app, x + width - 2, y, rows, v.rail_top, len(entries))
}

@(private)
draw_page :: proc(app: ^App, x, y, width, rows: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.settings
	end := x + width
	lines := make([dynamic]Pane_Line, context.temp_allocator)
	say :: proc(lines: ^[dynamic]Pane_Line, text: string, width: int, tone: Tone, in_ := 0, on := false, most := max(int)) {
		parts := wrap(one(text, {}), width)
		for part, i in parts[:min(len(parts), most)] {
			line := strings.trim_space(plain_text(part))
			if i == most - 1 && len(parts) > most {
				line = strings.concatenate({cut_to(line, width - 1), "…"}, context.temp_allocator)
			}
			append(lines, Pane_Line{text = line, tone = tone, in_ = in_, on = on})
		}
	}
	// The first line of the setting stood on, and its last.
	from, to := 0, 0
	docs := 3 if rows >= 18 else 2
	add :: proc(app: ^App, lines: ^[dynamic]Pane_Line, setting: ^Setting, n: int, on: bool, width, docs: int) -> (from, to: int) {
		v := app.dialog.settings
		from = len(lines)
		append(lines, Pane_Line{kind = .Setting, s = setting, n = n, on = on})
		to = from
		if !on {
			return
		}
		if v.editing || chips_width(setting^) > 0 && !chips_beside(setting^, width) {
			append(lines, Pane_Line{kind = .Control, s = setting, n = n, on = true, in_ = 2})
		}
		if v.said != "" {
			say(lines, v.said, width - 2, .Danger if v.said_bad else .System, 2, true)
			if v.armed {
				for name in resets(app) {
					append(lines, Pane_Line{text = fitted(fmt.tprintf("%s  %s", name[0], name[1]), width - 2), tone = .Muted, in_ = 2, on = true})
				}
			}
		} else {
			say(lines, setting.doc, width - 2, .Muted, 2, true, docs)
		}
		return from, len(lines) - 1
	}
	if is_searching(app) {
		found := found_settings(app)
		if len(found) == 0 {
			say(&lines, fmt.tprintf("Nothing matches “%s”", strings.trim_space(said(&app.dialog.look))), width, .Muted)
		} else {
			say(&lines, fmt.tprintf("%d setting%s", len(found), " matches" if len(found) == 1 else "s match"), width, .Muted)
		}
		append(&lines, Pane_Line{})
		for f, n in found {
			page := v.pages[f.page]
			if n == 0 || found[n - 1].page != f.page {
				append(&lines, Pane_Line{text = page.label, tone = .Muted})
			}
			first, last := add(app, &lines, &page.settings[f.setting], n, n == v.hit, width, docs)
			if n == v.hit {
				from, to = first, last
			}
		}
	} else {
		page := v.pages[v.page]
		append(&lines, Pane_Line{text = page.label, tone = .Title})
		if guides := 2 if rows >= 18 else 1 if rows >= 12 else 0; guides > 0 && page.guide != "" {
			say(&lines, page.guide, width, .Muted, most = guides)
		}
		append(&lines, Pane_Line{})
		for &setting, n in page.settings {
			on := !v.on_rail && n == v.at
			first, last := add(app, &lines, &setting, n, on, width, docs)
			if on {
				from, to = first, last
			}
		}
		if len(page.settings) == 0 {
			say(&lines, "Nothing to set here.", width, .Muted)
		}
	}
	// The line above it is seen too.
	if v.on_rail && !is_searching(app) {
		v.top = 0
	}
	v.top = clamp(min(from, max(min(v.top, from - 1), to - rows + 1)), 0, max(len(lines) - rows, 0))
	for line, i in lines[v.top:min(v.top + rows, len(lines))] {
		row := y + i
		if line.on {
			fill(s, x - 2, row, width + 4, 1, p[.Sheet_Focus].bg)
		}
		switch line.kind {
		case .Text:
			title := line.tone == .Title
			put(s, x + line.in_, row, fitted(line.text, width - line.in_), {fg = p[line.tone].fg, bold = title})
			APPLIES :: "applies now"
			if title && width_of(line.text) + 2 + len(APPLIES) <= width {
				put(s, end - len(APPLIES), row, APPLIES, {fg = p[.Muted].fg})
			}
		case .Control:
			if v.editing {
				draw_field(app, x + 2, row, min(width - 2, 40), line.s.kind == .secret)
			} else {
				draw_chips(app, x + 2, row, end, line.s^)
			}
		case .Setting:
			setting := line.s^
			append(&app.view.regions, Region{x - 2, row, width + 4, 1, .Dialog_Row, line.n, {}})
			if is_set(app, setting) {
				put(s, x, row, "•", {fg = p[.Dialog_Accent].fg})
			}
			used := 0
			if line.on && chips_width(setting) > 0 {
				if chips_beside(setting, width) {
					used = chips_width(setting)
					draw_chips(app, end - used, row, end, setting)
				}
			} else if !(line.on && v.editing) {
				value := shown_value(app, setting)
				tone := Tone.Muted if is_quiet(value) else .Foreground if line.on || is_set(app, setting) else .System
				value = tail_of(value, max(width / 2, 8))
				used = width_of(value)
				put(s, end - used, row, value, {fg = p[tone].fg})
			}
			put(s, x + 2, row, fitted(setting.label, max(width - used - 4, 1)), {fg = p[.Dialog_Accent if line.on else .System].fg})
		}
	}
	draw_more(app, end + 1, y, rows, v.top, len(lines))
}

// chips_beside says whether a setting's options fit on its own row.
@(private)
chips_beside :: proc(s: Setting, width: int) -> bool {
	return width_of(s.label) + 4 + chips_width(s) <= width - 2
}

@(private)
draw_chips :: proc(app: ^App, x, y, end: int, setting: Setting) {
	p := &app.palette
	at := x
	for option, i in setting.options {
		label := fmt.tprintf(" %s ", option_label(option))
		if at + width_of(label) > end {
			break
		}
		style := p[.Tab] if option == held(app, setting) else Style{fg = p[.Muted].fg}
		from := at
		at = put(&app.screen, at, y, label, style)
		append(&app.view.regions, Region{from, y, at - from, 1, .Option, i, {}})
	}
}

@(private)
draw_field :: proc(app: ^App, x, y, width: int, secret: bool) {
	s, p := &app.screen, &app.palette
	field := &app.dialog.settings.field
	fill(s, x, y, width, 1, p[.Composer].bg)
	shown :: proc(text: string, secret: bool) -> string {
		return strings.repeat("*", strings.rune_count(text), context.temp_allocator) if secret else text
	}
	// The end of what is ahead of the cursor, and what follows it.
	text := said(field)
	at := put(s, x + 1, y, tail_of(shown(text[:field.at], secret), width - 3), {fg = p[.Composer].fg})
	put(s, at, y, shown(text[field.at:], secret), {fg = p[.Composer].fg}, x + width - 1)
	s.cursor_x, s.cursor_y = at, y
}
