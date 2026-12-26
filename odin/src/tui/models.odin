package tui

import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"

// /models: the models of every provider there is a key for, those used last
// ahead, with the providers in a rail beside them.

// The rail's width.
@(private)
RAIL :: 26
// From this width on a model's row has room for what is known of it.
@(private)
FACTS_FROM :: 70

// In the models: takes one, but not for the sessions to come.
@(private)
FOR_THIS_SESSION :: Key{.Rune, 't', {.Ctrl}}

// Where the label of one begins, after its marks.
@(private)
MARKED :: 4

@(private)
fill_models :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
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
	return true
}

// arrange_models keeps to the provider whose tab it is.
@(private)
arrange_models :: proc(d: ^Dialog, found: ^[dynamic]int, _: []string) {
	if d.tab > 0 && len(d.items) > 0 {
		provider := providers_of(d)[d.tab - 1]
		#reverse for n, i in found {
			if d.items[n].group != provider {
				ordered_remove(found, i)
			}
		}
	}
	if by_use(d) {
		slice.sort_by_with_data(found[:], used_later, d)
	}
}

// by_use says whether the models used last are ahead of the others.
@(private)
by_use :: proc(d: ^Dialog) -> bool {
	return d.tab == 0 && len(sought_words(d)) == 0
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

// Each has its provider's name; only those used last are headed.
@(private)
models_heading :: proc(d: ^Dialog, item: Item) -> string {
	return "Used last" if by_use(d) && item.used != "" else ""
}

@(private)
models_title :: proc(app: ^App) -> string {
	d := &app.dialog
	return fmt.tprintf("Models · %s", providers_of(d)[d.tab - 1]) if d.tab > 0 else "Models"
}

@(private)
models_key :: proc(app: ^App, key: Key) -> bool {
	d := &app.dialog
	if key.code == .Tab || len(d.look.text) == 0 && (key.code == .Left || key.code == .Right) {
		count := len(providers_of(d)) + 1
		dialog_tab(app, (d.tab + (count - 1 if key.code == .Left || .Shift in key.mods else 1)) % count)
		return true
	}
	if d.back != "" || key != FOR_THIS_SESSION {
		return false
	}
	if value, ok := take_item(app); ok {
		line(app, fmt.tprintf("/models %s here", value))
	}
	return true
}

// choose_model takes it for the session, or for the setting it picks for.
@(private)
choose_model :: proc(app: ^App) {
	setting := strings.clone(app.dialog.back, context.temp_allocator)
	value, ok := take_item(app)
	if !ok {
		return
	}
	if setting == "" {
		line(app, fmt.tprintf("/models %s", value))
		return
	}
	open_settings(app, setting)
	app.dialog.settings.changing += 1
	send(app, .Setting, "change_setting", {"setting", setting}, {"text", value}, text = setting)
}

@(private)
models_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	d := &app.dialog
	append(hints, hint({code = .Enter}, "select"))
	if d.back == "" {
		append(hints, hint(FOR_THIS_SESSION, "for this session"))
	}
	if len(providers_of(d)) > 1 {
		append(hints, hint({code = .Tab}, "provider"))
	}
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

@(private)
model_before :: proc(app: ^App, item: Item, spans: ^[dynamic]Span) {
	append(spans, Span{fmt.tprintf("%s/", item.group), {fg = app.palette[.Muted].fg}})
}

// model_aside: the names of the models go ahead of what is known of them, and of
// one used last, when that was goes ahead of its price.
@(private)
model_aside :: proc(d: ^Dialog, item: Item, room: int) -> (aside: string, tone: Tone) {
	facts := item.aside if room >= FACTS_FROM else ""
	if item.used == "" || !by_use(d) {
		return facts, .Muted
	}
	ago := fmt.tprintf("used %s", age_of(item.used))
	left := room - MARKED - width_of(item.group) - 1 - width_of(item.label) - 2
	for text in ([2]string{fmt.tprintf("%s  %s", ago, strings.trim_left_space(facts)) if facts != "" else ago, ago}) {
		if width_of(text) <= left {
			return text, .Muted
		}
	}
	return facts, .Muted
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
