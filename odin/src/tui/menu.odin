package tui

import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"

// The menu: commands, sessions, models and themes in one list. What an item is
// stands ahead of it.

@(private)
open_menu :: proc(app: ^App) -> (refused: string) {
	d := &app.dialog
	for command in app.commands {
		item := offer(d, command.text, command.text, command.about)
		item.lead, item.aside = strings.clone("command"), strings.clone(key_of(app, command.text))
	}
	for name in theme_names(app.home) {
		offer(d, name, name, "in use" if name == app.theme else "").lead = strings.clone("  theme")
	}
	return
}

// fill_menu puts what the gateway lists in the menu, ahead of the themes.
@(private)
fill_menu :: proc(app: ^App, asked: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
	stood := ""
	if item := stood_item(d); item != nil {
		stood = strings.clone(item.value, context.temp_allocator)
	}
	for entry in wire.array(response, "sessions" if asked == .Sessions else "models") {
		item := Item{}
		if asked == .Sessions {
			id, title, folder := wire.str(entry, "id"), wire.str(entry, "title"), wire.str(entry, "working_directory")
			if id == app.session || title == "" {
				continue
			}
			state := state_of(wire.str(entry, "state"))
			item = {value = strings.clone(id), label = strings.clone(title), lead = strings.clone("session")}
			item.about = strings.clone(STATES[state].word if folder == app.where_ else fmt.tprintf("%s · %s", STATES[state].word, short_path(folder)))
			item.aside = strings.clone(age_of(wire.str(entry, "updated_at")))
		} else {
			provider, model := wire.str(entry, "provider"), wire.str(entry, "model")
			item = {value = fmt.aprintf("%s/%s", provider, model), label = strings.clone(model), about = strings.clone(provider), lead = strings.clone("  model")}
		}
		append(&d.items, item)
	}
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {
		place :: proc(item: Item) -> int {
			switch strings.trim_space(item.lead) {
			case "command":
				return 0
			case "session":
				return 1
			case "model":
				return 2
			}
			return 3
		}
		return place(a) < place(b)
	})
	for n, i in fitting(d) {
		if d.items[n].value == stood && d.at > 0 {
			d.at = i
		}
	}
	return true
}

// arrange_menu has, before anything is typed, the everyday commands and the
// sessions last at work. Models and themes come with the words.
@(private)
arrange_menu :: proc(d: ^Dialog, found: ^[dynamic]int, words: []string) {
	FEW :: 5
	if len(words) > 0 {
		rank_menu(d, found[:], words[0])
		return
	}
	clear(found)
	sessions := 0
	for item, i in d.items {
		switch strings.trim_space(item.lead) {
		case "command":
			if slice.contains(EVERYDAY, item.value) {
				append(found, i)
			}
		case "session":
			if sessions < FEW {
				append(found, i)
			}
			sessions += 1
		}
	}
}

// rank_menu puts those first whose name begins with what is looked for, then
// those that have it in the name.
@(private)
rank_menu :: proc(d: ^Dialog, found: []int, word: string) {
	rank :: proc(item: Item, word: string) -> int {
		name := strings.to_lower(strings.trim_prefix(item.label, "/"), context.temp_allocator)
		switch at := strings.index(name, strings.trim_prefix(word, "/")); at {
		case 0:
			return 0
		case -1:
			return 2
		}
		return 1
	}
	ordered := make([dynamic]int, 0, len(found), context.temp_allocator)
	for wanted in 0 ..= 2 {
		for n in found {
			if rank(d.items[n], word) == wanted {
				append(&ordered, n)
			}
		}
	}
	copy(found, ordered[:])
}

@(private)
choose_of_menu :: proc(app: ^App) {
	item := stood_item(&app.dialog)
	if item == nil {
		return
	}
	lead := strings.clone(strings.trim_space(item.lead), context.temp_allocator)
	value, _ := take_item(app)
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
}
