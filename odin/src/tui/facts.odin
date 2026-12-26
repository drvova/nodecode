package tui

import "../gateway"
import "../wire"
import "core:slice"
import "core:strings"

// /status and /usage: how the organism stands and what was spent, a line for
// each fact, some of which lead somewhere.

@(private)
open_status :: proc(app: ^App) -> (refused: string) {
	app.dialog.beside = strings.clone("serving organism")
	ask_facts(app)
	return
}

@(private)
open_ranges :: proc(app: ^App) -> (refused: string) {
	app.dialog.tab = int(gateway.Range.Session)
	ask_facts(app)
	return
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

@(private)
fill_facts :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
	of := gateway.RANGES[gateway.Range(d.tab)].word if d.kind == .Usage else ""
	if wire.str(response, "of") != of {
		return false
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
	return true
}

// choose_fact reads them again, or goes where the one stood on leads.
@(private)
choose_fact :: proc(app: ^App) {
	SESSION :: "session "
	item := stood_item(&app.dialog)
	switch {
	case item == nil || item.value == "":
	case item.value == "again":
		ask_facts(app)
	case:
		value, _ := take_item(app)
		if strings.has_prefix(value, SESSION) {
			switch_to(app, value[len(SESSION):])
		} else {
			line(app, value)
		}
	}
}

// facts_move goes on to what can be chosen, and from an end that a page reached,
// back.
@(private)
facts_move :: proc(app: ^App, by: int) {
	d := &app.dialog
	count := len(d.items)
	step_item(d, by)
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

@(private)
status_move :: proc(app: ^App, by: int) {
	d := &app.dialog
	facts_move(app, by)
	if first := slice.linear_search_proc(d.items[:], proc(item: Item) -> bool {return !item.still}) or_else 0; d.at <= first {
		// What stands over the first is seen again.
		d.top = 0
	}
}

@(private)
usage_tabs :: proc(_: ^Dialog) -> []string {
	names := make([]string, len(gateway.Range), context.temp_allocator)
	for range, i in gateway.RANGES {
		names[int(i)] = range.name
	}
	return names
}

@(private)
usage_tab :: proc(app: ^App, tab: int) {
	d := &app.dialog
	d.tab, d.at, d.top = tab, 0, 0
	clear_items(d)
	ask_facts(app)
}

@(private)
usage_key :: proc(app: ^App, key: Key) -> bool {
	RANGES :: len(gateway.Range)
	if key.code != .Tab {
		return false
	}
	dialog_tab(app, (app.dialog.tab + (RANGES - 1 if .Shift in key.mods else 1)) % RANGES)
	return true
}

@(private)
usage_hints :: proc(_: ^App, _: bool, hints: ^[dynamic]Hint) {
	append(hints, hint({code = .Enter}, "open session"), hint({code = .Tab}, "range"))
}
