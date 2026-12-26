package tui

import "../gateway"
import "../sys"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// A dialog is a list that typing filters, or what a local command prints. It
// stands where the composer does, over the transcript's end, or as a sheet.
// Here is what they have in common; what each of them does is in DIALOGS.

Item :: struct {
	// What Enter gives; what is shown; what is said of it beside.
	value, label, about: string,
	// What stands ahead of the label, and at the right end.
	lead, aside:         string,
	// What heads it and those after it that have the same.
	group:               string,
	// The one in use.
	here:                bool,
	bad:                 bool,
	// Of another folder than the session's.
	elsewhere:           bool,
	// It is there to be read: Enter does nothing on it.
	still:               bool,
	// It heads those after it, and is not stood on.
	heading:             bool,
	// Sessions: how it stands.
	state:               State,
	// Sessions: the one it is folded behind, and whether only a search shows it;
	// how many are behind it.
	behind:              string,
	beyond:              bool,
	forks:               int,
	// Models: when it answered last, of the few that did so last.
	used:                string,
	// Something is being written in it.
	draft:               bool,
	// Login: its program is on this machine.
	there:               bool,
	// Tree: how many turns a move there leaves behind.
	leaves:              int,
	// It is there whatever is looked for.
	always:              bool,
}

Dialog :: struct {
	kind:    Dialog_Kind,
	items:   [dynamic]Item,
	loading: bool,
	look:    Editor,
	at, top: int,
	// The providers beside the models.
	rail:    Rail,
	full:    bool,
	// Sessions: 0 this folder's, 1 all. Usage: which range. Models: 0 all, or one
	// provider's.
	tab:     int,
	// F2: the look is the new name of this session.
	naming:  string,
	local:   ^Local,
	exec:    ^Exec_View,
	// Execs, Exec, Sessions: when it was last asked how things stand.
	asked:   time.Tick,
	preview: Preview,
	mentions: Mentions,
	// Sessions: those whose forks are shown.
	unfolded: [dynamic]string,
	selves:  ^Selves,
	settings: ^Settings,
	review:  ^Review,
	// Models, Themes: the setting it picks for, and goes back to. Without one
	// they are the session's and the shell's.
	back:    string,
	// How many rows it shows, as last drawn.
	rows:    int,
	// Question: the first line shown of one that is too long, and how many are, as
	// last drawn. 0 when all of it is there.
	read, fits: int,
	// Held, and an Answer that is one of its entries: the part, by its place in
	// CONTEXT_PARTS, one up. Then the entry that was stood on.
	within, stood: int,
	// Themes: the one to go back to.
	theme:   string,
	// Tree: why files cannot go along, when they cannot.
	no_files: string,
	// Question: which, all it says, and when it came up under the person's hands.
	// Beside: which, the question, the answer or why there is none, and since when.
	// Move, Tree: the turn to go to, and to stand on again; Move: what it leaves.
	id, session, title, detail: string,
	// What the title goes on with.
	beside:  string,
	// Accounts: the detail is the one that is about to be forgotten.
	form:    Key_Form,
	expires, came: time.Tick,
	// Beside: the detail is why there is no answer.
	bad:     bool,
}

@(private)
open_dialog :: proc(app: ^App, kind: Dialog_Kind) {
	if app.dialog.kind == kind {
		close_dialog(app)
		return
	}
	close_dialog(app)
	d, own := &app.dialog, &DIALOGS[kind]
	d.kind = kind
	for item in own.offers {
		offer(d, item.value, item.label, item.about)
	}
	for asked in own.takes {
		if list, there := LISTS[asked].?; there {
			d.loading = true
			send(app, asked, list)
		}
	}
	if own.open != nil {
		if refused := own.open(app); refused != "" {
			close_dialog(app)
			notice(app, refused)
			return
		}
	}
	stand_on_here(d)
}

// fill_dialog gives the open dialog what the gateway answered, if it is one that
// waits for that.
@(private)
fill_dialog :: proc(app: ^App, asked: Asked, response: wire.Value, title := "") {
	if own := &DIALOGS[app.dialog.kind]; asked in own.takes && own.fill(app, asked, response, title) {
		app.dialog.loading = false
	}
}

@(private)
offer :: proc(d: ^Dialog, value, label, about: string, here := false) -> (item: ^Item) {
	append(&d.items, Item{value = strings.clone(value), label = strings.clone(label), about = strings.clone(about), here = here})
	return &d.items[len(d.items) - 1]
}

// titled is a chord as a list of them names it: Ctrl+S.
@(private)
titled :: proc(chord: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for i in 0 ..< len(chord) {
		first := i == 0 || chord[i - 1] == '+' && len(chord) > 1
		strings.write_byte(&b, chord[i] - 32 if first && len(chord) > 1 && chord[i] >= 'a' && chord[i] <= 'z' else chord[i])
	}
	return strings.to_string(b)
}

@(private)
stand_on_here :: proc(d: ^Dialog) {
	for item, i in d.items {
		if item.here {
			d.at = slice.linear_search(fitting(d), i) or_else d.at
		}
	}
}

@(private)
clear_items :: proc(d: ^Dialog) {
	for item in d.items {
		delete(item.value)
		delete(item.label)
		delete(item.about)
		delete(item.lead)
		delete(item.aside)
		delete(item.group)
		delete(item.used)
		delete(item.behind)
	}
	clear(&d.items)
}

@(private)
close_dialog :: proc(app: ^App) {
	d := &app.dialog
	if close := DIALOGS[d.kind].close; close != nil {
		close(app)
	}
	if d.local != nil {
		close_local(d.local)
		if app.model == "" {
			// An import may have brought one.
			send(app, .State, .get_state)
		}
	}
	if d.exec != nil {
		close_exec(d.exec)
	}
	if d.selves != nil {
		close_selves(d.selves)
	}
	if d.settings != nil {
		close_settings(d.settings)
	}
	if d.review != nil {
		close_review(app)
	}
	clear_items(d)
	empty(&d.look)
	delete(d.naming)
	delete(d.theme)
	delete(d.no_files)
	delete(d.id)
	delete(d.session)
	delete(d.title)
	delete(d.detail)
	delete(d.beside)
	delete(d.back)
	close_key_form(&d.form)
	forget_preview(&d.preview)
	forget_mentions(&d.mentions)
	for id in d.unfolded {
		delete(id)
	}
	delete(d.unfolded)
	d^ = {items = d.items, look = d.look, full = d.full}
}

// fitting is the items the look leaves, by their place in the list. Every word
// of it is to be there, in any order.
@(private)
fitting :: proc(d: ^Dialog) -> []int {
	found := make([dynamic]int, context.temp_allocator)
	words, own := sought_words(d), &DIALOGS[d.kind]
	next: for item, i in d.items {
		if item.behind != "" && !fork_shown(d, item) {
			continue
		}
		if len(words) > 0 && !item.always && mention_of(d, item) == nil {
			also := ""
			switch own.by {
			case .Group:
				also = item.group
			case .Value:
				also = item.value
			case .Label:
			}
			text := strings.to_lower(strings.join({item.lead, item.label, item.about, item.aside, also}, " ", context.temp_allocator), context.temp_allocator)
			for word in words {
				if !strings.contains(text, word) {
					continue next
				}
			}
		}
		append(&found, i)
	}
	if own.arrange != nil {
		own.arrange(d, &found, words)
	}
	return found[:]
}

// stood_item is the one that Enter would take, nil where nothing fits.
@(private)
stood_item :: proc(d: ^Dialog) -> ^Item {
	shown := fitting(d)
	return &d.items[shown[d.at]] if d.at < len(shown) else nil
}

// take_item closes the dialog, and has what was stood on.
@(private)
take_item :: proc(app: ^App) -> (value: string, ok: bool) {
	item := stood_item(&app.dialog)
	if item == nil {
		return
	}
	value = strings.clone(item.value, context.temp_allocator)
	close_dialog(app)
	return value, true
}

// is_text is whether it is there to be read, and has no list.
@(private)
is_text :: proc(d: ^Dialog) -> bool {
	return DIALOGS[d.kind].lines != nil || DIALOGS[d.kind].text != nil
}

// dialog_tab goes to another tab, and keeps to the item it stood on where that is
// there too.
@(private)
dialog_tab :: proc(app: ^App, tab: int) {
	d := &app.dialog
	if go := DIALOGS[d.kind].tab; go != nil {
		go(app, tab)
		return
	}
	shown := fitting(d)
	stood := shown[d.at] if d.at < len(shown) else -1
	d.tab, d.at, d.top = tab, 0, 0
	for n, i in fitting(d) {
		if n == stood {
			d.at = i
		}
	}
}

// dialog_type is a paste.
@(private)
dialog_type :: proc(app: ^App, text: string) {
	d, own := &app.dialog, &DIALOGS[app.dialog.kind]
	if own.typed != nil {
		own.typed(app, text)
		return
	}
	if own.look == "" && d.naming == "" {
		return
	}
	insert(&d.look, text)
	if d.naming == "" {
		stand_anew(app)
	}
}

// stand_anew is for another look: it stands on the first that fits.
@(private)
stand_anew :: proc(app: ^App) {
	app.dialog.at, app.dialog.top = 0, 0
	tell_anew(app)
}

@(private)
tell_anew :: proc(app: ^App) {
	if anew := DIALOGS[app.dialog.kind].anew; anew != nil {
		anew(app)
	}
}

@(private)
dialog_move :: proc(app: ^App, by: int) {
	if move := DIALOGS[app.dialog.kind].move; move != nil {
		move(app, by)
	} else {
		step_item(&app.dialog, by)
	}
	tell_anew(app)
}

// step_item goes on in a list. One step past an end comes round; a page stops
// there.
@(private)
step_item :: proc(d: ^Dialog, by: int) {
	count := len(fitting(d))
	if abs(by) == 1 && count > 0 {
		d.at = (d.at + by + count) % count
	} else {
		d.at = clamp(d.at + by, 0, max(count - 1, 0))
	}
}

// dialog_wheel does not come round, as the arrows do.
@(private)
dialog_wheel :: proc(app: ^App, by: int) {
	d := &app.dialog
	switch {
	case DIALOGS[d.kind].draw != nil:
		dialog_move(app, by)
	case d.fits > 0:
		d.read += by * WHEEL
	case is_text(d):
		dialog_move(app, by * WHEEL)
	case d.at + by >= 0 && d.at + by < len(fitting(d)):
		dialog_move(app, by)
	}
}

@(private)
dialog_key :: proc(app: ^App, key: Key) {
	d, k, own := &app.dialog, &app.keys, &DIALOGS[app.dialog.kind]
	if own.keys != nil {
		own.keys(app, key)
		return
	}
	page := max(d.rows - 1, 1)
	ctrl := key.mods == {.Ctrl}
	chord, has_chord := own.chord.?
	switch {
	case is(k, key, .Toggle_Dialog_Fullscreen):
		d.full = !d.full
	case key.code == .Escape && d.naming != "" && !own.names:
		keep(&d.naming, "")
		empty(&d.look)
	case key.code == .Escape && len(d.look.text) > 0:
		empty(&d.look)
		stand_anew(app)
	case key.code == .Escape, has_chord && is(k, key, chord):
		if own.back != nil {
			own.back(app)
		} else if d.within > 0 {
			open_held(app, d.within - 1, d.stood)
		} else if d.back != "" {
			open_settings(app, d.back)
		} else {
			close_dialog(app)
		}
	case key.code == .Enter && time.tick_since(d.came) >= own.waits:
		dialog_choose(app)
	case key.code == .Up, ctrl && key.r == 'p':
		dialog_move(app, -1)
	case key.code == .Down, ctrl && key.r == 'n':
		dialog_move(app, 1)
	case d.fits > 0 && (key.code == .Page_Up || key.code == .Page_Down):
		d.read += max(d.fits - 1, 1) * (-1 if key.code == .Page_Up else 1)
	case key.code == .Page_Up:
		dialog_move(app, -page)
	case key.code == .Page_Down:
		dialog_move(app, page)
	case key.code == .Home:
		dialog_move(app, -max(int) / 2)
	case key.code == .End:
		dialog_move(app, max(int) / 2)
	case own.key != nil && own.key(app, key):
	case own.look != "" || d.naming != "":
		length := len(d.look.text)
		if key.code == .Rune || key.code == .Backspace || key.code == .Delete || key.code == .Left || key.code == .Right {
			edit(&d.look, key)
		}
		if len(d.look.text) != length && d.naming == "" && !own.names {
			stand_anew(app)
		}
	}
}

// is_forget is the key that stops or forgets what is stood on.
@(private)
is_forget :: proc(key: Key) -> bool {
	return key == FORGET || key.code == .Delete
}

@(private)
FORGET :: Key{.Rune, 'x', {.Ctrl}}

// dialog_choose takes what is stood on: Enter, or a click.
@(private)
dialog_choose :: proc(app: ^App) {
	d, own := &app.dialog, &DIALOGS[app.dialog.kind]
	if d.naming != "" {
		name := strings.trim_space(said(&d.look))
		send(app, .Rename, .slash, {"line", fmt.tprintf("rename %s", name)}, session = d.naming)
		if own.names {
			close_dialog(app)
			return
		}
		keep(&d.naming, "")
		empty(&d.look)
	} else if own.choose != nil {
		own.choose(app)
	} else if value, ok := take_item(app); ok && own.runs != "" {
		line(app, fmt.tprintf("%s %s", own.runs, value))
	}
}

// short_path has the home folder as ~.
@(private)
short_path :: proc(path: string) -> string {
	home := sys.own_home()
	if home != "" && (path == home || strings.has_prefix(path, home) && path[len(home)] == '/') {
		return fmt.tprintf("~%s", path[len(home):])
	}
	return path
}

// age_of is how long ago a stamp was, in one unit.
@(private)
age_of :: proc(at: string) -> string {
	moment, read := time.rfc3339_to_time_utc(at)
	return ago(moment) if read > 0 else ""
}

// day_of is the day of a stamp, as it is called today.
@(private)
day_of :: proc(at: string) -> string {
	day :: proc(at: string) -> string {
		date, _, _ := strings.partition(gateway.local_time(at), " ")
		return date
	}
	stamp :: proc(back: time.Duration) -> string {
		text, _ := time.time_to_rfc3339(time.time_add(time.now(), -back), allocator = context.temp_allocator)
		return day(text)
	}
	switch that := day(at); that {
	case stamp(0):
		return "Today"
	case stamp(24 * time.Hour):
		return "Yesterday"
	case:
		return that
	}
}

// Shown is a row of the list: an item, or what stands over or between items.
@(private)
Shown :: struct {
	// Its place among the items shown, or -1.
	n:     int,
	// Without them the item is drawn as its kind is.
	spans: []Span,
	// What is said of the item, as far as it has room beside it.
	about: string,
}

// nearest_shown is what can be chosen in the rows from top on that is nearest to
// the one stood on, -1 where there is none. At the end there stays room for what
// it unfolds.
@(private)
nearest_shown :: proc(d: ^Dialog, list: []Shown, shown: []int, stood, rows: int) -> int {
	UNFOLDS :: 4
	best, away := -1, max(int)
	for i in d.top ..< min(d.top + rows - (UNFOLDS if rows > 2 * UNFOLDS else 0), len(list)) {
		if n := list[i].n; n >= 0 && !d.items[shown[n]].still && abs(i - stood) < away {
			best, away = n, abs(i - stood)
		}
	}
	return best
}

// draw_dialog stands at the end of those rows, or as a sheet in all of them,
// and answers its first.
@(private)
draw_dialog :: proc(app: ^App, top, bottom: int, roomy: bool) -> int {
	s, p := &app.screen, &app.palette
	d := &app.dialog
	own := &DIALOGS[d.kind]
	muted := Style{fg = p[.Muted].fg}
	whole := own.sheet
	reach := bottom - top
	gap := 1 if roomy && reach >= ROOMY else 0
	x, right := 2, s.width - 2
	// The rule that parts what stands beside the list from it.
	split := 0
	rail := own.rail != nil && s.width >= 84 && gap > 0
	aside := own.pane != nil && s.width >= WIDE && gap > 0
	if rail {
		split = x + RAIL + 1
		x = split + 2
	} else if aside {
		split = x + (right - x) * 11 / 20
		right = split - 1
	}
	width := max(right - x, 1)

	lines: []string
	shown: []int
	if d.local != nil {
		sync.lock(&d.local.lock)
	}
	defer if d.local != nil {
		sync.unlock(&d.local.lock)
	}
	if own.lines != nil {
		lines = own.lines(app)
	} else {
		shown = fitting(d)
	}
	title := dialog_title(app)
	streams := own.lines != nil
	tabbed := own.tabs != nil
	searches := own.look != "" || d.naming != ""

	// What the box takes: the title, the keys and a row under them, and with
	// room one beside the title and the rule.
	FRAME :: 3
	chrome := FRAME + 2 * gap + (1 + gap if searches else 0) + (1 + gap if tabbed else 0)
	told := dialog_told(app, width, reach - chrome, roomy)
	chrome += len(told)

	d.at = clamp(d.at, 0, max(len(shown) - 1, 0))
	list, names, spare := dialog_rows(app, shown, width)
	laid := own.text(app, width - 2) if own.text != nil else nil
	chosen := 0
	for entry, i in list {
		if entry.n == d.at {
			chosen = i
			break
		}
	}
	count := len(lines) if streams else len(laid) if own.text != nil else len(list)
	// The box keeps its size whichever item is unfolded.
	needs := count + spare

	// How things stand is to be seen at once, where there is room.
	most := reach if whole || d.full || own.tall else min(max(s.height / 2, chrome + 3), reach)
	rows := max(reach - chrome, 1)
	if !whole && !d.full {
		least := PREVIEWED - chrome if aside else 1
		rows = clamp(max(min(needs, most - chrome), least), 1, rows)
	}
	d.rows = rows
	if first, ok := pulled(app, .Dialog); ok {
		if streams {
			d.top = max(count - rows - first, 0)
		} else {
			d.top = first
		}
		if at := nearest_shown(d, list, shown, chosen, rows); at >= 0 && at != d.at {
			d.at = at
			if own.anew != nil {
				own.anew(app)
				app.view.again = true
			}
			// Another is unfolded.
			return draw_dialog(app, top, bottom, roomy)
		}
	}
	y := max(bottom - rows - chrome, 0)
	b := draw_box(app, y, bottom - y, title, gap > 0)
	row := b.y

	if rail {
		own.rail(app, b.x, b.y, b.height)
	} else if aside && d.at < len(shown) && !d.items[shown[d.at]].still {
		own.pane(app, d.items[shown[d.at]], split + 1, b.y, s.width - split - 2, b.height)
	}
	if tabbed {
		draw_tabs(app, x, row, right, own.tabs(d), d.tab)
		row += 1 + gap
	}
	if searches {
		end := right
		if len(d.look.text) > 0 && d.naming == "" && !own.names {
			found := fmt.tprintf("%d found", len(shown))
			end = max(right - width_of(found) - 2, x + 1)
			put(s, end + 2, row, found, muted, right)
		}
		draw_search(app, x, row, end, "The new name" if d.naming != "" else own.asks(d) if own.asks != nil else own.look)
		row += 1 + gap
	}
	for text_line, i in told {
		draw_line(app, text_line, x, row, width)
		if part := i - own.over; own.over > 0 && part >= 0 && part < len(d.items) {
			append(&app.view.regions, Region{x, row, width, 1, .Dialog_Row, part, {}})
		}
		row += 1
	}
	if streams {
		// top counts from the end here, which it follows at 0.
		d.top = clamp(d.top, 0, max(count - rows, 0))
		from := max(count - rows - d.top, 0)
		for text, i in lines[from:min(from + rows, count)] {
			why := d.exec != nil && from + i >= count - d.exec.why
			put(s, x, row + i, text, {fg = p[.Danger if why else .Foreground].fg}, right - 2)
		}
		if d.exec != nil && count == 0 {
			put(s, x, row, "(no output yet)" if d.exec.running else "(no output)", muted)
		}
		draw_scroll(app, .Dialog, x, right - 1, row, rows, from, count)
		draw_hints(app, b, dialog_hints(app, false))
		return y
	}

	if own.text != nil {
		d.top = clamp(d.top, 0, max(count - rows, 0))
		for text_line, i in laid[d.top:min(d.top + rows, count)] {
			draw_line(app, text_line, x, row + i, width - 2)
		}
		draw_scroll(app, .Dialog, x, right - 1, row, rows, d.top, count)
		draw_hints(app, b, dialog_hints(app, count > rows))
		return y
	}

	if chosen < d.top {
		// What heads it comes with it.
		over := chosen
		for over > 0 && list[over - 1].n < 0 && chosen - over + 1 < rows {
			over -= 1
		}
		d.top = over
	}
	last := chosen
	for last + 1 < len(list) && list[last + 1].n < 0 && list[last + 1].about != "" {
		last += 1
	}
	d.top = clamp(clamp(d.top, last - rows + 1, max(chosen, last - rows + 1)), 0, max(count - rows, 0))
	if count == 0 && own.over == 0 && !own.names {
		reading, nothing := own.reading if own.reading != "" else "Reading…", own.nothing if own.nothing != "" && len(d.items) == 0 else "Nothing matches"
		put(s, x, row, reading if d.loading else "Looking in what was said…" if seeking(d) else nothing, muted, right)
	}
	end := right - (2 if needs > rows else 0)
	words := sought_words(d)
	for entry, i in list[d.top:min(d.top + rows, len(list))] {
		if entry.spans != nil {
			draw_spans(app, x, row + i, end, entry.spans)
		} else if entry.n >= 0 {
			draw_item(app, d.items[shown[entry.n]], entry.about, shown[entry.n], entry.n == d.at, x, row + i, end, names)
		}
		if entry.n >= 0 || entry.about != "" {
			underline(app, x, row + i, end, words)
		}
		if entry.n >= 0 {
			append(&app.view.regions, Region{x, row + i, end - x, 1, .Dialog_Row, entry.n, {}})
		}
	}
	draw_scroll(app, .Dialog, x, right - 1, row, rows, d.top, count)
	if own.cursor {
		s.cursor_x, s.cursor_y = x, row + chosen - d.top
	}
	draw_hints(app, b, dialog_hints(app, count > rows))
	return y
}

@(private)
dialog_title :: proc(app: ^App) -> string {
	d, own := &app.dialog, &DIALOGS[app.dialog.kind]
	if own.titled != nil {
		return own.titled(app)
	}
	title := own.title
	if strings.contains(title, "%d") {
		title = fmt.tprintf(title, len(d.items))
	}
	return fmt.tprintf("%s · %s", title, d.beside) if d.beside != "" else title
}

// dialog_told is what stands over the list, in no more rows than there are but one.
@(private)
dialog_told :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	context.allocator = context.temp_allocator
	own := &DIALOGS[app.dialog.kind]
	return own.told(app, width, rows, roomy) if own.told != nil else says(app, own.about, width, roomy)
}

// says is one line over a list, where it has room.
@(private)
says :: proc(app: ^App, text: string, width: int, roomy: bool) -> []Line {
	if text == "" || !roomy {
		return nil
	}
	told := make([]Line, 2)
	told[0] = {spans = one(fitted(text, width), {fg = app.palette[.Muted].fg})}
	return told
}

// dialog_rows has a heading over the items of each group, and a row of rest
// between two groups. What is said of the chosen item, or of one that went wrong,
// goes on in the rows after it where one is too short. names is the width of the
// labels, and spare how many rows more the longest would take.
@(private)
dialog_rows :: proc(app: ^App, shown: []int, width: int) -> (rows: []Shown, names, spare: int) {
	UNFOLDS :: 4
	// Narrower than this it would only be a ragged column.
	READABLE :: 24
	d, p, own := &app.dialog, &app.palette, &DIALOGS[app.dialog.kind]
	if own.over > 0 {
		// They are told already.
		return
	}
	context.allocator = context.temp_allocator
	list := make([dynamic]Shown)
	for item in shown {
		if d.items[item].about != "" {
			names = max(names, spans_width(item_name(app, d.items[item], false)))
		}
	}
	names = min(names, width * (3 if own.wide else 2) / 4)
	group := ""
	longest, unfolded := 0, 0
	for item, i in shown {
		over := own.heads(d, d.items[item]) if own.heads != nil else d.items[item].group
		if over != group {
			group = over
			if len(list) > 0 {
				append(&list, Shown{n = -1})
			}
			if over != "" {
				append(&list, Shown{n = -1, spans = one(over, {fg = p[.Muted].fg, bold = true})})
			}
		}
		if d.items[item].heading && len(list) > 0 {
			append(&list, Shown{n = -1})
		}
		said := &d.items[item]
		append(&list, Shown{n = i, about = said.about})
		if said.about == "" {
			continue
		}
		from := 2 + spans_width(item_ahead(app, said^, i)) + names + 2
		// The scroll bar's columns are kept free.
		aside, _ := aside_of(d, said^, width)
		room := width - 2 - from - (width_of(aside) + 2 if aside != "" else 0)
		if room < READABLE || width_of(said.about) <= room {
			continue
		}
		style := Style{fg = p[.Danger if said.bad else .Muted].fg}
		lines := wrap(one(said.about, style), room)
		more := min(len(lines), UNFOLDS) - 1
		if !said.bad {
			longest = max(longest, more)
		}
		if !said.bad && i != d.at {
			continue
		}
		if !said.bad {
			unfolded = more
		}
		list[len(list) - 1].about = words_of(lines[0])
		for line, n in lines[1:][:more] {
			text := words_of(line)
			if n == more - 1 && len(lines) > UNFOLDS {
				text = fitted(fmt.tprintf("%s …", text), room)
			}
			spans := make([]Span, 2)
			spans[0], spans[1] = Span{strings.repeat(" ", from), {}}, Span{text, style}
			append(&list, Shown{-1, spans, text})
		}
	}
	return list[:], names, longest - unfolded
}

@(private)
words_of :: proc(line: Line) -> string {
	b := strings.builder_make(context.temp_allocator)
	for span in line.spans {
		strings.write_string(&b, span.text)
	}
	return strings.to_string(b)
}

// item_ahead is what stands ahead of an item's label.
@(private)
item_ahead :: proc(app: ^App, item: Item, n: int) -> []Span {
	own, p := &DIALOGS[app.dialog.kind], &app.palette
	spans := make([dynamic]Span, context.temp_allocator)
	if own.marks {
		append(&spans, Span{"●" if item.here else " ", {fg = p[.Success].fg}}, Span{" ", {}})
	}
	if own.ahead != nil {
		own.ahead(app, item, n, &spans)
	} else if item.lead != "" {
		append(&spans, Span{item.lead, {fg = p[.Muted].fg}}, Span{"  ", {}})
	}
	return spans[:]
}

// sought_words are those that an item is looked for by.
@(private)
sought_words :: proc(d: ^Dialog) -> []string {
	if d.naming != "" || DIALOGS[d.kind].names {
		return nil
	}
	return strings.fields(strings.to_lower(said(&d.look), context.temp_allocator), context.temp_allocator)
}

// underline marks the words where they stand in a row.
@(private)
underline :: proc(app: ^App, x, y, end: int, words: []string) {
	s := &app.screen
	if len(words) == 0 || y < 0 || y >= s.height {
		return
	}
	cells := s.cells[y * s.width + x:][:max(min(end, s.width) - x, 0)]
	text := strings.builder_make(context.temp_allocator)
	// The cell that each byte of the text is of.
	of := make([dynamic]int, context.temp_allocator)
	for &cell, i in cells {
		strings.write_string(&text, strings.to_lower(string(cell.glyph[:cell.len]), context.temp_allocator))
		for len(of) < strings.builder_len(text) {
			append(&of, i)
		}
	}
	for word in words {
		row, from := strings.to_string(text), 0
		for {
			at := strings.index(row[from:], word)
			if at < 0 {
				break
			}
			from += at + len(word)
			for i in of[from - len(word)] ..= of[from - 1] {
				cells[i].style.underline = true
			}
		}
	}
}

// item_name is an item's label, with what its dialog has right before it.
@(private)
item_name :: proc(app: ^App, item: Item, here: bool) -> []Span {
	p := &app.palette
	spans := make([dynamic]Span, context.temp_allocator)
	if before := DIALOGS[app.dialog.kind].before; before != nil {
		before(app, item, &spans)
	}
	append(&spans, Span{item.label, {fg = p[.Accent if here else .Muted if item.still && !item.heading else .Foreground].fg, bold = here || item.heading}})
	return spans[:]
}

// aside_of is what stands at the right end of an item.
@(private)
aside_of :: proc(d: ^Dialog, item: Item, room: int) -> (aside: string, tone: Tone) {
	if has := DIALOGS[d.kind].aside; has != nil {
		return has(d, item, room)
	}
	return item.aside, .Muted
}

@(private)
draw_item :: proc(app: ^App, item: Item, about: string, n: int, here: bool, x, y, end, names: int) {
	s, d, p, own := &app.screen, &app.dialog, &app.palette, &DIALOGS[app.dialog.kind]
	muted := Style{fg = p[.Muted].fg}
	if here && own.fills {
		fill(s, x, y, end - x, 1, p[.Selection].bg)
	}
	if item.bad && own.warns {
		put(s, x, y, "!", {fg = p[.Danger].fg})
	} else if here && !item.still {
		put(s, x, y, CHOSEN, {fg = p[.Accent].fg})
	}
	at := x + 2
	if item.behind != "" && len(sought_words(d)) == 0 {
		at += 2
	}
	for span in item_ahead(app, item, n) {
		// A gap is only gone past.
		at = put(s, at, y, span.text, span.style) if span.style != {} else at + width_of(span.text)
	}
	tail := end
	if aside, tone := aside_of(d, item, end - x); aside != "" {
		tail = end - width_of(aside)
		put(s, tail, y, aside, {fg = p[tone].fg})
		tail -= 2
	}
	if item.forks > 0 && len(sought_words(d)) == 0 {
		text := fmt.tprintf("%s%d fork%s", "" if is_unfolded(d, item.value) else "+", item.forks, "" if item.forks == 1 else "s")
		tail -= width_of(text)
		put(s, tail, y, text, muted)
		tail -= 2
	}
	stop := min(at + names, tail) if item.about != "" else tail
	draw_name(app, at, y, stop, item_name(app, item, here))
	if from := at + names + 2; item.about != "" && from < tail {
		put(s, from, y, fitted(about, tail - from), {fg = p[.Danger if item.bad else .Muted].fg}, tail)
	}
}

// draw_name cuts the label where the whole does not fit: what is said after it stays.
@(private)
draw_name :: proc(app: ^App, x, y, end: int, spans: []Span) {
	over := spans_width(spans) - (end - x)
	at := x
	for span in spans {
		text := span.text
		if over > 0 && width_of(text) > over + 6 {
			text = fitted(text, width_of(text) - over)
			over = 0
		}
		at = put(&app.screen, at, y, text, span.style, end)
	}
}

// dialog_hints are the keys that act. over says that there is more than it shows.
@(private)
dialog_hints :: proc(app: ^App, over: bool) -> []Hint {
	d, own := &app.dialog, &DIALOGS[app.dialog.kind]
	hints := make([dynamic]Hint, context.temp_allocator)
	escape := Key{code = .Escape}
	if is_text(d) {
		own.hints(app, over, &hints)
		return hints[:]
	}
	if d.naming != "" {
		append(&hints, hint({code = .Enter}, "name it"), hint(escape, "cancel"))
		return hints[:]
	}
	if len(d.items) > 1 {
		append(&hints, Hint{sign = "↑↓", does = "navigate"})
	}
	if own.hints != nil {
		own.hints(app, over, &hints)
	} else if own.enter != "" {
		append(&hints, hint({code = .Enter}, own.enter))
	}
	if !own.sheet {
		hint_full(app, over, &hints)
	}
	leads := own.back != nil || d.within > 0
	append(&hints, hint(escape, own.leave if own.leave != "" else "clear" if len(d.look.text) > 0 else "back" if leads else "close"))
	return hints[:]
}

@(private)
hint_full :: proc(app: ^App, over: bool, hints: ^[dynamic]Hint) {
	if app.dialog.full || over {
		hint_action(app, .Toggle_Dialog_Fullscreen, "restore" if app.dialog.full else "full screen", hints)
	}
}

// hint_action names the first of an action's keys, if it has any.
@(private)
hint_action :: proc(app: ^App, action: Action, does: string, hints: ^[dynamic]Hint) {
	if keys := app.keys.actions[action]; len(keys) > 0 {
		append(hints, hint(keys[0], does))
	}
}
