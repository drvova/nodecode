package tui

import "../gateway"
import "../wire"
import "core:fmt"
import "core:mem/virtual"
import "core:reflect"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time/datetime"

// /generations: every change this home sealed, the newest first by day, and
// the way back to any of them.

@(private)
Self_Kind :: enum {
	Agent,
	Install,
	Remove,
	Cell,
	Edits,
	Restore,
	First,
}

@(private)
Self_Filter :: enum {
	All,
	Agent,
	Cells,
}

@(private)
SELF_KINDS := [Self_Kind]struct {
	glyph:     string,
	tone:      Tone,
	one, many: string,
	filter:    Self_Filter,
} {
	.Agent   = {"✦", .Success, "agent change", "agent changes", .Agent},
	.Install = {"+", .Success, "install", "installs", .Cells},
	.Remove  = {"−", .Danger, "removal", "removals", .Cells},
	.Cell    = {"•", .System, "cell change", "cell changes", .Cells},
	.Edits   = {"~", .Muted, "edit by hand", "edits by hand", .All},
	.Restore = {"↺", .Sheet_Restart, "restore", "restores", .All},
	.First   = {"○", .Muted, "first generation", "first generations", .All},
}

@(private)
Self :: struct {
	number:           int,
	at, day, clock:   string,
	title, session:   string,
	kind:             Self_Kind,
	paths:            []string,
	added, removed:   int,
}

@(private)
Selves :: struct {
	using sheet: Sheet,
	list:        []Self,
	version:     string,
	loading:     bool,
	filter:      Self_Filter,
	// The one stood on, by its place in the list. The first is where this home stands.
	chosen:      int,
	// The one asked about: going back to it is offered. 0 is none.
	asking:      int,
	// To be asked about once the list is here.
	wanted:      int,
	moves:       []string,
	planned:     bool,
	going:       bool,
	problem:     string,
}

@(private)
open_selves :: proc(app: ^App, number := 0) {
	close_dialog(app)
	app.dialog.kind = .Generations
	v := new(Selves)
	v.loading, v.wanted = true, number
	app.dialog.selves = v
	send(app, .Generations, "list_generations")
}

@(private)
close_selves :: proc(v: ^Selves) {
	virtual.arena_destroy(&v.memory)
	free(v)
}

// long_day is a day as its heading has it: Today, Fri 25 Dec.
@(private)
long_day :: proc(at: string) -> string {
	date, _, _ := strings.partition(gateway.local_time(at), " ")
	if len(date) != len("2026-01-01") {
		return date
	}
	year, month, day := strconv.parse_int(date[:4], 10) or_else 0, strconv.parse_int(date[5:7], 10) or_else 1, strconv.parse_int(date[8:], 10) or_else 1
	ordinal, err := datetime.components_to_ordinal(year, month, day)
	if err != nil {
		return date
	}
	text := fmt.tprintf("%s %d %s", reflect.enum_string(datetime.day_of_week(ordinal))[:3], day, gateway.MONTHS[month - 1])
	if name := day_of(at); name != date {
		return fmt.tprintf("%s, %s", name, text)
	}
	return text
}

// read_selves has the sheet's arena for its allocator; what it does not own
// must not be made in here.
@(private)
read_selves :: proc(v: ^Selves, response: wire.Value) {
	virtual.arena_free_all(&v.memory)
	context.allocator = virtual.arena_allocator(&v.memory)
	v.loading, v.planned, v.moves, v.problem = false, false, nil, ""
	v.version = strings.clone(wire.str(response, "version"))
	entries := wire.array(response, "generations")
	v.list = make([]Self, len(entries))
	for entry, i in entries {
		at := wire.str(entry, "at")
		kind, _ := reflect.enum_from_name(Self_Kind, wire.str(entry, "kind"))
		it := Self {
			number  = wire.integer(entry, "number"),
			at      = strings.clone(at),
			day     = strings.clone(long_day(at)),
			clock   = strings.clone(clock_of(at)),
			title   = strings.clone(wire.str(entry, "title")),
			session = strings.clone(wire.str(entry, "session")),
			kind    = kind,
			added   = wire.integer(entry, "added"),
			removed = wire.integer(entry, "removed"),
		}
		paths := wire.array(entry, "paths")
		it.paths = make([]string, len(paths))
		for path, n in paths {
			it.paths[n] = strings.clone(path.(string) or_else "")
		}
		v.list[i] = it
	}
}

@(private)
fill_selves :: proc(app: ^App, response: wire.Value) {
	v := app.dialog.selves
	read_selves(v, response)
	v.chosen = clamp(v.chosen, 0, max(len(v.list) - 1, 0))
	if number := v.wanted; number != 0 {
		v.wanted = 0
		for it, i in v.list {
			if it.number == number {
				v.chosen = i
				ask_self(app)
				return
			}
		}
		notice(app, fmt.tprintf("There is no generation %d: 1 to %d are sealed", number, v.list[0].number) if len(v.list) > 0 else "No generation is sealed yet", bad = true)
	}
}

// ask_self asks about the one stood on, and has what going back moves read.
@(private)
ask_self :: proc(app: ^App) {
	v := app.dialog.selves
	if v.chosen == 0 || !slice.contains(visible_selves(app), v.chosen) {
		return
	}
	v.asking = v.list[v.chosen].number
	v.planned, v.going, v.problem = false, false, ""
	send(app, .Way_Back, "way_back", raw = fmt.tprintf(`"number":%d`, v.asking))
}

@(private)
fill_way_back :: proc(app: ^App, response: wire.Value) {
	v := app.dialog.selves
	if wire.integer(response, "number") != v.asking {
		return
	}
	context.allocator = virtual.arena_allocator(&v.memory)
	moves := wire.array(response, "moves")
	v.moves, v.planned = make([]string, len(moves)), true
	for move, i in moves {
		v.moves[i] = strings.clone(move.(string) or_else "")
	}
}

@(private)
visible_selves :: proc(app: ^App) -> []int {
	v := app.dialog.selves
	found := make([dynamic]int, context.temp_allocator)
	look := strings.to_lower(strings.trim_space(said(&app.dialog.look)), context.temp_allocator)
	digits := strings.trim_prefix(look, "#")
	number, is_number := strconv.parse_int(digits, 10)
	next: for it, i in v.list {
		if v.filter != .All && SELF_KINDS[it.kind].filter != v.filter {
			continue
		}
		if look != "" {
			if is_number {
				if it.number != number {
					continue
				}
			} else {
				text := strings.to_lower(strings.join({it.title, it.session, SELF_KINDS[it.kind].one, it.day, strings.join(it.paths, " ", context.temp_allocator)}, "\n", context.temp_allocator), context.temp_allocator)
				if !strings.contains(text, look) {
					continue
				}
			}
		}
		append(&found, i)
	}
	return found[:]
}

@(private)
stand_on_first :: proc(app: ^App) {
	if seen := visible_selves(app); len(seen) > 0 {
		app.dialog.selves.chosen = seen[0]
	}
}

@(private)
selves_move :: proc(app: ^App, by: int) {
	v := app.dialog.selves
	seen := visible_selves(app)
	if len(seen) == 0 || v.asking != 0 {
		return
	}
	at, _ := slice.linear_search(seen, v.chosen)
	v.chosen = seen[clamp(max(at, 0) + by, 0, len(seen) - 1)]
}

// filter_selves keeps to the change stood on where the filter shows it.
@(private)
filter_selves :: proc(app: ^App, filter: Self_Filter) {
	v := app.dialog.selves
	v.filter, v.top = filter, 0
	if !slice.contains(visible_selves(app), v.chosen) {
		stand_on_first(app)
	}
}

@(private)
selves_key :: proc(app: ^App, key: Key) {
	v := app.dialog.selves
	if v.asking != 0 {
		#partial switch key.code {
		case .Enter:
			if !v.going {
				v.going, v.problem = true, ""
				send(app, .Go_Back, "go_back", raw = fmt.tprintf(`"number":%d`, v.asking))
			}
		case .Escape:
			// What is under way goes on; it says how it went.
			v.asking = 0
		}
		return
	}
	FILTERS :: len(Self_Filter)
	switch {
	case search_key(app, key, space = true):
		stand_on_first(app)
	case key.code == .Escape:
		if len(app.dialog.look.text) > 0 {
			empty(&app.dialog.look)
		} else {
			close_dialog(app)
		}
	case key.code == .Up, key == {.Rune, 'p', {.Ctrl}}:
		selves_move(app, -1)
	case key.code == .Down, key == {.Rune, 'n', {.Ctrl}}:
		selves_move(app, 1)
	case key.code == .Page_Up:
		selves_move(app, -10)
	case key.code == .Page_Down:
		selves_move(app, 10)
	case key.code == .Home:
		selves_move(app, -len(v.list))
	case key.code == .End:
		selves_move(app, len(v.list))
	case key.code == .Tab:
		filter_selves(app, Self_Filter((int(v.filter) + (FILTERS - 1 if .Shift in key.mods else 1)) % FILTERS))
	case key.code == .Enter:
		ask_self(app)
	}
}

// selves_click is a click on a filter, or on a change: again, it asks.
@(private)
selves_click :: proc(app: ^App, r: Region) {
	v := app.dialog.selves
	if v.asking != 0 {
		return
	}
	#partial switch r.target {
	case .Tab:
		filter_selves(app, Self_Filter(r.n))
	case .Dialog_Row:
		if v.chosen == r.n {
			ask_self(app)
		} else {
			v.chosen = r.n
		}
	}
}

// went_back is told how going back went.
@(private)
went_back :: proc(app: ^App, said: string, done: bool) {
	if app.dialog.kind != .Generations {
		notice(app, said, bad = !done)
		return
	}
	v := app.dialog.selves
	if !done && v.asking != 0 {
		v.going = false
		v.problem = strings.clone(said, virtual.arena_allocator(&v.memory))
		return
	}
	close_dialog(app)
	notice(app, said, bad = !done)
}

// undone says how many changes of each kind going back to a place in the list undoes.
@(private)
undone :: proc(v: ^Selves, to: int) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "Undoes %d change%s: ", to, "" if to == 1 else "s")
	first := true
	for words, kind in SELF_KINDS {
		count := 0
		for it in v.list[:to] {
			count += 1 if it.kind == kind else 0
		}
		if count > 0 {
			fmt.sbprintf(&b, "%s%d %s", "" if first else " · ", count, words.one if count == 1 else words.many)
			first = false
		}
	}
	return strings.to_string(b)
}

@(private)
Self_Line :: struct {
	kind:  enum {
		Day,
		Row,
		Detail,
	},
	n:     int,
	spans: []Span,
}

// details are the lines under the change stood on.
@(private)
details :: proc(app: ^App, it: Self, width: int, told: bool) -> [][]Span {
	p := &app.palette
	context.allocator = context.temp_allocator
	lines := make([dynamic][]Span)
	muted := Style{fg = p[.Muted].fg}
	if it.session != "" && !told {
		append(&lines, one(fitted(fmt.tprintf("in “%s”", it.session), width), muted))
	}
	if len(it.paths) > 0 {
		spans := make([dynamic]Span)
		append(&spans, Span{fmt.tprintf("%d file%s  ", len(it.paths), "" if len(it.paths) == 1 else "s"), muted})
		append(&spans, Span{fmt.tprintf("+%d", it.added), {fg = p[.Added].fg}}, Span{fmt.tprintf(" −%d", it.removed), {fg = p[.Removed].fg}})
		append(&spans, Span{fitted(fmt.tprintf("  %s", strings.join(it.paths, ", ")), max(width - spans_width(spans[:]), 0)), muted})
		append(&lines, spans[:])
	}
	append(&lines, one(fitted(fmt.tprintf("%s · generation %d · %s", it.clock, it.number, age_of(it.at)), width), muted))
	return lines[:]
}

@(private)
draw_spans :: proc(app: ^App, x, y, end: int, spans: []Span) {
	at := x
	for span in spans {
		at = put(&app.screen, at, y, span.text, span.style, end)
	}
}

@(private)
draw_selves :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, app.dialog.selves
	b, _ := draw_sheet_ground(app, 112, 32)
	pad := 3 if b.width >= 60 else 2
	x, width := b.x + pad, b.width - 2 * pad
	end := x + width
	title := put(s, x, b.title, "Generations", p[.Title])
	draw_search(app, title + 3, b.title, max(end - title - 3, 1), "Search changes, cells, sessions, #numbers")
	seen := visible_selves(app)
	stands := slice.contains(seen, v.chosen)
	muted := Style{fg = p[.Muted].fg}

	y := b.title + 2
	if b.height >= 18 {
		at := x
		for filter in Self_Filter {
			count := 0
			for it in v.list {
				count += 1 if filter == .All || SELF_KINDS[it.kind].filter == filter else 0
			}
			on := filter == v.filter
			style := Style{fg = p[.Title].fg, bg = p[.Sheet_Chip].bg, bold = true} if on else muted
			from := at
			at = put(s, at, y, fmt.tprintf(" %v %d ", filter, count), style, end)
			append(&app.view.regions, Region{from, y, at - from, 1, .Tab, int(filter), {}})
			at += 1
		}
		y += 2
	}

	card, keys := question_card(app, width) if v.asking != 0 else (nil), selves_keys(app, stands)
	if room := b.keys - y - 4; len(card) > max(room, 1) {
		card = card[:max(room, 1)]
	}
	gap := 1 if b.height >= 16 else 0
	foot := b.keys - 1 - gap
	last := b.keys - len(card) - 3 if len(card) > 0 else foot - 1 - gap
	draw_self_list(app, x, y, width, max(last - y + 1, 1), seen, v.chosen if stands else -1, b.width >= 84)
	if len(card) > 0 {
		ground := p[.Sheet_Ask].bg
		from := b.keys - 1 - len(card)
		fill(s, x - 2, from - 1, width + 4, len(card) + 2, ground)
		for spans, i in card {
			draw_spans(app, x, from + i, end, spans)
		}
	} else if stands && v.chosen == 0 {
		at := put(s, x, foot, "● You are here", {fg = p[.Success].fg, bold = true}, end)
		put(s, at, foot, fmt.tprintf("   generation %d · nodecode %s", v.list[0].number, v.version), muted, end)
	} else if stands {
		at := put(s, x, foot, "↶ ", {fg = p[.Sheet_Restart].fg}, end)
		put(s, at, foot, fitted(undone(v, v.chosen), end - at), muted, end)
	} else if len(v.list) > 0 {
		put(s, x, foot, fitted("Pick a change: this line says what going back to it undoes.", width), muted, end)
	}
	draw_keys(app, x, b.keys, end, keys)
}

@(private)
selves_keys :: proc(app: ^App, stands: bool) -> [][2]string {
	v := app.dialog.selves
	keys := make([dynamic][2]string, context.temp_allocator)
	if v.asking != 0 {
		if !v.going {
			append(&keys, [2]string{"enter", "go back"}, [2]string{"esc", "stay"})
		}
		return keys[:]
	}
	searching := len(app.dialog.look.text) > 0
	append(&keys, [2]string{"↑↓", "move" if searching else "change"})
	if stands && v.chosen > 0 {
		append(&keys, [2]string{"enter", "go back here"})
	}
	if searching {
		append(&keys, [2]string{"esc", "clear"})
	} else {
		append(&keys, [2]string{"tab", "filter"}, [2]string{"type", "search"}, [2]string{"esc", "close"})
	}
	return keys[:]
}

// question_card asks whether to go back, over what that moves.
@(private)
question_card :: proc(app: ^App, width: int) -> [][]Span {
	v, p := app.dialog.selves, &app.palette
	context.allocator = context.temp_allocator
	lines := make([dynamic][]Span)
	add :: proc(lines: ^[dynamic][]Span, text: string, tone: Color, width: int) {
		for line in wrap(one(tabs(text), {fg = tone}), width) {
			append(lines, line.spans)
		}
	}
	it := v.list[v.chosen]
	head := make([]Span, 2)
	head[0] = {fmt.tprintf("Go back to %s, %s?", it.day, it.clock), {fg = p[.Foreground].fg, bold = true}}
	head[1] = {fmt.tprintf("   generation %d", it.number), {fg = p[.Muted].fg}}
	append(&lines, head)
	add(&lines, undone(v, v.chosen), p[.Sheet_Restart].fg, width)
	switch {
	case v.problem != "":
		add(&lines, v.problem, p[.Danger].fg, width)
	case v.going:
		add(&lines, "Going back…", p[.Muted].fg, width)
	case !v.planned:
		add(&lines, "Reading what going back moves…", p[.Muted].fg, width)
	case:
		for move in v.moves {
			add(&lines, move, p[.Muted].fg, width)
		}
		if len(v.moves) == 0 {
			add(&lines, "Every file is as it was then: only the record moves.", p[.Muted].fg, width)
		}
	}
	add(&lines, "Sessions, memories, skills and settings stay; this one becomes a change you can go back to.", p[.Muted].fg, width)
	return lines[:]
}

@(private)
draw_self_list :: proc(app: ^App, x, y, width, rows: int, seen: []int, chosen: int, wide: bool) {
	s, p, v := &app.screen, &app.palette, app.dialog.selves
	context.allocator = context.temp_allocator
	end := x + width
	muted, quiet := Style{fg = p[.Muted].fg}, Style{fg = p[.Sheet_Undone].fg}
	searching := len(app.dialog.look.text) > 0
	if len(seen) == 0 {
		text := "No change of this kind"
		if searching {
			text = fmt.tprintf("Nothing matches “%s”", strings.trim_space(said(&app.dialog.look)))
		} else if v.loading {
			text = "Reading the generations…"
		} else if len(v.list) == 0 {
			text = "No generation sealed yet"
		}
		put(s, x, y, fitted(text, width), muted, end)
		return
	}
	WHERE_MOST :: 32
	told :: proc(it: Self, width: int, wide: bool) -> bool {
		return wide && width >= 70 && width_of(it.session) <= width * WHERE_MOST / 100
	}
	lines := make([dynamic]Self_Line)
	day := ""
	from, to := 0, 0
	for i in seen {
		it := v.list[i]
		if it.day != day {
			day = it.day
			append(&lines, Self_Line{kind = .Day, n = i})
		}
		append(&lines, Self_Line{kind = .Row, n = i})
		if i == chosen {
			from = len(lines) - 1
			for spans in details(app, it, width - 11, told(it, width, wide)) {
				append(&lines, Self_Line{.Detail, i, spans})
			}
			to = len(lines) - 1
		}
	}
	// The heading of the one stood on comes with it, and what it carries too.
	head := from - 1 if from > 0 && lines[from - 1].kind == .Day else from
	v.top = clamp(min(head, max(min(v.top, head), to - rows + 1)), 0, max(len(lines) - rows, 0))
	for line, i in lines[v.top:min(v.top + rows, len(lines))] {
		row := y + i
		it := v.list[line.n]
		on := line.n == chosen
		if line.kind != .Day && on {
			fill(s, x - 2, row, width + 4, 1, p[.Sheet_Focus].bg)
		}
		switch line.kind {
		case .Day:
			at := put(s, x, row, fitted(it.day, width), {fg = p[.Foreground].fg, bold = true})
			count := 0
			for n in seen {
				count += 1 if v.list[n].day == it.day else 0
			}
			if text := fmt.tprintf("%d change%s", count, "" if count == 1 else "s"); !searching && at + 4 + width_of(text) <= end {
				put(s, end - width_of(text), row, text, muted)
			}
		case .Detail:
			draw_spans(app, x + 11, row, end, line.spans)
		case .Row:
			undoes := line.n < chosen
			if undoes {
				put(s, x - 2, row, "↶", {fg = p[.Sheet_Restart].fg})
			}
			plain := Style{fg = p[.Foreground].fg}
			put(s, x, row, fmt.tprintf("%8s", it.clock), plain if on else quiet if undoes else muted)
			kind := SELF_KINDS[it.kind]
			now := line.n == 0
			put(s, x + 9, row, "●" if now else kind.glyph, {fg = p[.Success if now else .Sheet_Undone if undoes else kind.tone].fg})
			right := end
			if now {
				put(s, end - 3, row, "now", {fg = p[.Success].fg, bold = true})
				right -= 5
			} else if it.session != "" && wide && width >= 70 {
				session := fitted(it.session, width * WHERE_MOST / 100)
				put(s, end - width_of(session), row, session, quiet if undoes else muted)
				right -= width_of(session) + 2
			}
			put(s, x + 11, row, fitted(it.title, max(right - x - 11, 1)), {fg = p[.Foreground if on else .Sheet_Undone if undoes else .System].fg, bold = on})
			append(&app.view.regions, Region{x - 2, row, width + 4, 1, .Dialog_Row, line.n, {}})
		}
	}
	draw_more(app, end + 1, y, rows, v.top, len(lines))
}
