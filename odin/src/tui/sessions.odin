package tui

import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:time"

// The list of sessions, how each stands, and what the one stood on is about.

State :: enum {
	// Nothing was asked in it yet.
	New,
	Working,
	Asking,
	Done,
	Stopped,
	Failed,
}

@(private)
STATES := [State]struct {
	name, mark, word: string,
	tone:             Tone,
} {
	.New     = {"", "·", "new", .Muted},
	.Working = {"working", "●", "working", .User},
	.Asking  = {"asking", "?", "needs you", .User},
	.Done    = {"done", "✓", "done", .Success},
	.Stopped = {"stopped", "■", "stopped", .Muted},
	.Failed  = {"failed", "✕", "failed", .Danger},
}

@(private)
state_of :: proc(name: string) -> State {
	for known, state in STATES {
		if known.name == name {
			return state
		}
	}
	return .New
}

// Preview is what is said of the session stood on. Its texts are its own.
@(private)
Preview :: struct {
	id, folder, prompt, answer, problem: string,
	turns:                               int,
	files:                               [dynamic]Previewed_File,
	// The one that is being read, a string of an item's. One is asked for at a time.
	asked:                               string,
	// Its session went on since.
	stale:                               bool,
}

@(private)
Previewed_File :: struct {
	path:           string,
	added, removed: int,
}

@(private)
forget_preview :: proc(v: ^Preview) {
	for text in ([]string{v.id, v.folder, v.prompt, v.answer, v.problem, v.asked}) {
		delete(text)
	}
	for file in v.files {
		delete(file.path)
	}
	delete(v.files)
	v^ = {}
}

@(private)
PINS :: "Pinned"

@(private)
open_sessions :: proc(app: ^App) -> (refused: string) {
	app.dialog.asked = time.tick_now()
	return
}

@(private)
fill_sessions :: proc(app: ^App, asked: Asked, response: wire.Value, _: string) -> bool {
	#partial switch asked {
	case .Preview:
		take_preview(app, response)
		return false
	case .Mentions:
		take_mentions(app, response)
		return false
	}
	d := &app.dialog
	first := d.loading
	stood := ""
	if item := stood_item(d); item != nil {
		stood = strings.clone(item.value, context.temp_allocator)
	}
	clear_items(d)
	for entry in wire.array(response, "sessions") {
		id, folder := wire.str(entry, "id"), wire.str(entry, "working_directory")
		title := wire.str(entry, "title")
		elsewhere := folder != app.where_
		item := offer(d, id, title if title != "" else id, short_path(folder) if elsewhere else "", here = id == app.session)
		item.elsewhere = elsewhere
		written := app.editor if id == app.session else app.drafts[id]
		item.draft = len(written.text) > 0
		item.state = state_of(wire.str(entry, "state"))
		item.aside = strings.clone(age_of(wire.str(entry, "updated_at")))
		pinned := wire.at(entry, "pinned").(bool) or_else false
		item.group = strings.clone(PINS if pinned else day_of(wire.str(entry, "updated_at")))
		if wire.at(entry, "apart").(bool) or_else false && !pinned {
			item.behind = strings.clone(wire.str(entry, "parent"))
		}
	}
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {return a.group == PINS && b.group != PINS})
	fold_behind(d)
	if first {
		d.tab = 0
	}
	d.preview.stale = !first
	for n, i in fitting(d) {
		if first && d.items[n].here || !first && d.items[n].value == stood {
			d.at = i
		}
	}
	return true
}

// arrange_sessions leaves out those of other folders, but in the tab of all.
@(private)
arrange_sessions :: proc(d: ^Dialog, found: ^[dynamic]int, _: []string) {
	for at := len(found) - 1; at >= 0 && d.tab == 0; at -= 1 {
		if d.items[found[at]].elsewhere {
			ordered_remove(found, at)
		}
	}
}

@(private)
sessions_tabs :: proc(d: ^Dialog) -> []string {
	here, all := 0, 0
	for item in d.items {
		counts := !item.still && (item.behind == "" || is_unfolded(d, item.behind) && !item.beyond)
		all += int(counts)
		here += int(counts && !item.elsewhere)
	}
	names := make([]string, 2, context.temp_allocator)
	names[0], names[1] = fmt.tprintf("This folder %d", here), fmt.tprintf("All %d", all)
	return names
}

@(private)
sessions_move :: proc(app: ^App, by: int) {
	d := &app.dialog
	step_item(d, by)
	if item := stood_item(d); item != nil && item.still {
		// How many more there are is no session.
		d.at = clamp(d.at + (1 if by > 0 else -1), 0, len(fitting(d)) - 1)
	}
}

@(private)
sessions_key :: proc(app: ^App, key: Key) -> bool {
	d, k := &app.dialog, &app.keys
	item := stood_item(d)
	switch {
	case d.naming != "":
		return false
	case key.code == .Tab:
		dialog_tab(app, 1 - d.tab)
	case is(k, key, .Rename):
		if item != nil {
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
	case is(k, key, .Pin):
		if item != nil {
			send(app, .Rename, "slash", {"line", "pin"}, session = item.value)
		}
	case len(d.look.text) == 0 && (key.code == .Left || key.code == .Right):
		fold_forks(d, key.code == .Left)
	case:
		return false
	}
	return true
}

@(private)
choose_session :: proc(app: ^App) {
	if item := stood_item(&app.dialog); item != nil && !item.still {
		id, _ := take_item(app)
		switch_to(app, id)
	}
}

@(private)
sessions_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	d := &app.dialog
	append(hints, hint({code = .Enter}, "open"), hint({code = .Tab}, "all" if d.tab == 0 else "this folder"))
	hint_action(app, .Rename, "rename", hints)
	hint_action(app, .Pin, "pin", hints)
	if item := stood_item(d); item != nil && len(d.look.text) == 0 {
		if is_unfolded(d, root_of(d, item^)) {
			append(hints, Hint{sign = "←", does = "fold"})
		} else if item.forks > 0 {
			append(hints, Hint{sign = "→", does = "forks"})
		}
	}
}

@(private)
session_ahead :: proc(app: ^App, item: Item, _: int, spans: ^[dynamic]Span) {
	state := STATES[item.state]
	append(spans, Span{" " if item.still else state.mark, {fg = app.palette[state.tone].fg}}, Span{" ", {}})
}

// session_aside: one that is not done says so in place of its age, and one that
// is looked for how often it was said.
@(private)
session_aside :: proc(d: ^Dialog, item: Item, _: int) -> (aside: string, tone: Tone) {
	aside, tone = item.aside, .Muted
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

// How many forks are shown under one session.
@(private)
FORKS_SHOWN :: 50

// fold_behind puts each fork after the session it is of. One whose session is
// not in the list, or is another folder's, stands on its own.
@(private)
fold_behind :: proc(d: ^Dialog) {
	places := make(map[string]int, context.temp_allocator)
	for item, i in d.items {
		places[item.value] = i
	}
	roots := make([]int, len(d.items), context.temp_allocator)
	for &item, i in d.items {
		roots[i] = i
		// A fork that was gone on with may have some of its own.
		for _ in 0 ..< len(d.items) {
			at := places[d.items[roots[i]].behind] or_break
			roots[i] = at
		}
		if roots[i] != i && d.items[roots[i]].elsewhere != item.elsewhere {
			roots[i] = i
		}
	}
	ordered := make([dynamic]Item)
	behind := make([][dynamic]int, len(d.items), context.temp_allocator)
	for root, i in roots {
		if root != i {
			if behind[root] == nil {
				behind[root] = make([dynamic]int, context.temp_allocator)
			}
			append(&behind[root], i)
		}
	}
	for root, i in roots {
		if root != i {
			continue
		}
		first := d.items[i]
		delete(first.behind)
		first.behind, first.forks = "", len(behind[i])
		append(&ordered, first)
		for n, count in behind[i] {
			fork := d.items[n]
			delete(fork.behind)
			delete(fork.group)
			fork.behind, fork.group, fork.beyond = strings.clone(first.value), strings.clone(first.group), count >= FORKS_SHOWN
			append(&ordered, fork)
			if fork.here {
				unfold(d, first.value)
			}
		}
		if more := len(behind[i]) - FORKS_SHOWN; more > 0 {
			append(&ordered, Item{label = fmt.aprintf("and %d more", more), behind = strings.clone(first.value), group = strings.clone(first.group), still = true, elsewhere = first.elsewhere})
		}
	}
	delete(d.items)
	d.items = ordered
}

@(private)
is_unfolded :: proc(d: ^Dialog, id: string) -> bool {
	return id != "" && slice.contains(d.unfolded[:], id)
}

@(private)
unfold :: proc(d: ^Dialog, id: string) {
	if id != "" && !is_unfolded(d, id) {
		append(&d.unfolded, strings.clone(id))
	}
}

// fork_shown says whether what is folded behind a session is in the list now. A
// search finds them all.
@(private)
fork_shown :: proc(d: ^Dialog, item: Item) -> bool {
	if len(sought_words(d)) > 0 {
		return !item.still
	}
	return is_unfolded(d, item.behind) && !item.beyond
}

@(private)
root_of :: proc(d: ^Dialog, item: Item) -> string {
	return item.behind if item.behind != "" else item.value
}

// fold_forks folds what is behind the session stood on, or shows it. From one
// of them it goes back to the session.
@(private)
fold_forks :: proc(d: ^Dialog, folds: bool) {
	item := stood_item(d)
	if item == nil {
		return
	}
	if !folds {
		if item.forks > 0 {
			unfold(d, item.value)
		}
		return
	}
	root := root_of(d, item^)
	at, found := slice.linear_search(d.unfolded[:], root)
	if !found {
		return
	}
	delete(d.unfolded[at])
	ordered_remove(&d.unfolded, at)
	for n, i in fitting(d) {
		if d.items[n].value == root {
			d.at = i
		}
	}
}

// pulse_sessions reads the list again now and then while it is open, and
// answers how long until the next time, or -1.
@(private)
pulse_sessions :: proc(app: ^App, now: time.Tick) -> time.Duration {
	EVERY :: 2 * time.Second
	d := &app.dialog
	if d.kind != .Sessions || d.loading {
		return -1
	}
	at_work := app.busy || app.elsewhere > 0
	for item in d.items {
		at_work ||= item.state == .Working || item.state == .Asking
	}
	if !at_work {
		return -1
	}
	if left := EVERY - time.tick_diff(d.asked, now); left > 0 {
		return left
	}
	d.asked = now
	if !app.lost {
		send(app, .Sessions, "list_sessions")
	}
	return EVERY
}

// Mentions is where the words of the search were said, as the gateway tells it.
// Its texts are its own.
@(private)
Mentions :: struct {
	// What is in the field, and since when: it is asked for once the typing rests.
	typed: string,
	since: time.Tick,
	// What was asked for last, and what `found` is of.
	asked: string,
	of:    string,
	found: map[string]Mentioned,
}

@(private)
Mentioned :: struct {
	text:  string,
	count: int,
}

@(private)
forget_mentions :: proc(m: ^Mentions) {
	settle_mentions(m)
	delete(m.found)
	delete(m.typed)
	delete(m.asked)
	delete(m.of)
	m^ = {}
}

// SOUGHT is how much of a word is looked for: one letter was said everywhere.
@(private)
SOUGHT :: 2

@(private)
looked_for :: proc(d: ^Dialog) -> string {
	if .Mentions not_in DIALOGS[d.kind].takes || d.naming != "" {
		return ""
	}
	words := strings.trim_space(said(&d.look))
	return words if strings.rune_count(words) >= SOUGHT else ""
}

// seek_mentions asks where the words were said, and answers how long until it
// is to look again, or -1.
@(private)
seek_mentions :: proc(app: ^App, now: time.Tick) -> time.Duration {
	RESTS :: 200 * time.Millisecond
	m := &app.dialog.mentions
	words := looked_for(&app.dialog)
	if words != m.typed {
		keep(&m.typed, words)
		m.since = now
	}
	if words == "" || words == m.asked || app.lost {
		return -1
	}
	if left := RESTS - time.tick_diff(m.since, now); left > 0 {
		return left
	}
	keep(&m.asked, words)
	send(app, .Mentions, "search_sessions", {"words", words})
	return -1
}

// seeking says whether the answer for what is in the field is on its way.
@(private)
seeking :: proc(d: ^Dialog) -> bool {
	words := looked_for(d)
	return words != "" && words != d.mentions.of
}

// settle_mentions has nothing found of what was asked for last.
@(private)
settle_mentions :: proc(m: ^Mentions) {
	for id, found in m.found {
		delete(id)
		delete(found.text)
	}
	clear(&m.found)
	keep(&m.of, m.asked)
}

@(private)
take_mentions :: proc(app: ^App, response: wire.Value) {
	m := &app.dialog.mentions
	if wire.str(response, "words") != m.asked {
		return
	}
	settle_mentions(m)
	for entry in wire.array(response, "sessions") {
		m.found[strings.clone(wire.str(entry, "id"))] = {strings.clone(wire.str(entry, "text")), wire.integer(entry, "count")}
	}
}

// mention_of is what was found of the words in a session. What was found of
// their beginning stands until the rest is answered.
@(private)
mention_of :: proc(d: ^Dialog, item: Item) -> ^Mentioned {
	words := looked_for(d)
	if words == "" || d.mentions.of == "" || !strings.has_prefix(words, d.mentions.of) {
		return nil
	}
	return &d.mentions.found[item.value]
}

// want_preview asks for the session stood on, unless it is there. While one is
// being read another waits: going down a long list asks for few of it.
@(private)
want_preview :: proc(app: ^App, item: Item) {
	v := &app.dialog.preview
	if v.asked != "" || v.id == item.value && !v.stale || app.lost {
		return
	}
	v.asked, v.stale = strings.clone(item.value), false
	send(app, .Preview, "preview_session", session = item.value)
}

@(private)
take_preview :: proc(app: ^App, response: wire.Value) {
	v := &app.dialog.preview
	forget_preview(v)
	v.id, v.folder = strings.clone(wire.str(response, "id")), strings.clone(wire.str(response, "folder"))
	v.prompt, v.answer, v.problem = strings.clone(wire.str(response, "prompt")), strings.clone(wire.str(response, "answer")), strings.clone(wire.str(response, "problem"))
	v.turns = wire.integer(response, "turns")
	for file in wire.array(response, "files") {
		append(&v.files, Previewed_File{strings.clone(wire.str(file, "path")), wire.integer(file, "added"), wire.integer(file, "removed")})
	}
}

// refuse_preview puts the reason where the session would be told of, so that it
// is not asked for again at every drawing.
@(private)
refuse_preview :: proc(app: ^App, reason: string) {
	v := &app.dialog.preview
	id := strings.clone(v.asked)
	forget_preview(v)
	v.id, v.problem = id, strings.clone(reason)
}

// draw_preview tells of a session beside the list.
@(private)
draw_preview :: proc(app: ^App, item: Item, left, y, width, height: int) {
	s, p := &app.screen, &app.palette
	x, inner := left + 1, width - 2
	want_preview(app, item)
	muted := Style{fg = p[.Muted].fg}
	row, last := y, y + height
	put(s, x, row, fitted(item.label, inner), {fg = p[.Foreground].fg, bold = true})
	row += 1
	v := &app.dialog.preview
	if v.id != item.value {
		put(s, x, row, "Reading…", muted)
		return
	}
	put(s, x, row, fitted(fmt.tprintf("%d turn%s · %s", v.turns, "" if v.turns == 1 else "s", short_path(v.folder)), inner), muted)
	row += 2

	// The files have their rows first: the reply takes what is left.
	FILES, PROMPT :: 4, 3
	files := min(len(v.files), FILES)
	below := 0 if files == 0 else files + 2 + int(len(v.files) > FILES)
	part :: proc(app: ^App, heading, text: string, tone: Tone, x, width, last: int, row: ^int, most: int) {
		s, p := &app.screen, &app.palette
		room := min(last - row^ - 1, most)
		if text == "" || room < 1 {
			return
		}
		context.allocator = context.temp_allocator
		put(s, x, row^, heading, {fg = p[.Muted].fg})
		row^ += 1
		lines := wrap(inline(tabs(strings.trim_space(text)), {fg = p[tone].fg}, p), width)
		for text_line, i in lines[:min(len(lines), room)] {
			at := x
			for span in text_line.spans {
				style := span.style
				style.bg = {}
				at = put(s, at, row^, span.text, style, x + width)
			}
			if i == room - 1 && len(lines) > room {
				put(s, at, row^, "…", {fg = p[.Muted].fg})
			}
			row^ += 1
		}
		row^ += 1
	}
	if m := mention_of(&app.dialog, item); m != nil {
		from := row
		part(app, "Where it was said last", m.text, .Foreground, x, inner, last, &row, PROMPT + 1)
		for at in from + 1 ..< row {
			underline(app, x, at, x + inner, sought_words(&app.dialog))
		}
	}
	part(app, "You asked", v.prompt, .Foreground, x, inner, last, &row, PROMPT)
	if v.problem != "" {
		part(app, "What went wrong", v.problem, .Danger, x, inner, last - below, &row, max(int))
	} else {
		part(app, "So far" if item.state == .Working || item.state == .Asking else "Last reply", v.answer, .Foreground, x, inner, last - below, &row, max(int))
	}
	if files == 0 || row + 1 >= last {
		return
	}
	put(s, x, row, "Changed", muted)
	row += 1
	for file, i in v.files {
		if row >= last {
			return
		}
		if i == FILES {
			put(s, x, row, fmt.tprintf("+%d more", len(v.files) - FILES), muted)
			return
		}
		added, removed := fmt.tprintf(" +%d", file.added) if file.added > 0 else "", fmt.tprintf(" −%d", file.removed) if file.removed > 0 else ""
		at := put(s, x, row, fitted(file.path, inner - width_of(added) - width_of(removed)), {fg = p[.Foreground].fg})
		at = put(s, at, row, added, {fg = p[.Added].fg})
		put(s, at, row, removed, {fg = p[.Removed].fg})
		row += 1
	}
}
