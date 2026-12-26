package tui

import "../commands"
import "../gateway"
import "../home"
import "../wire"
import "core:fmt"
import "core:math"
import "core:strings"
import "core:time"

// The shell is what stands around a conversation. That flows from the top,
// under the masthead. The prompt keeps its place at the bottom, over a line
// that says where things stand; above it are what completes it, and the dock
// with what goes on.

// SUGGESTED is how many completions are in view.
@(private)
SUGGESTED :: 10
// And how many of what a command takes.
@(private)
MOST_WORDS :: 8

// EDGE runs along what is typed, and what opens in its place.
@(private)
EDGE :: "▌"

// PROMPT begins each row of what is typed.
@(private)
PROMPT :: EDGE + " "

// DIVIDING is a cell that becomes two, for while there is work.
@(private)
DIVIDING := [?]string{" · ", " • ", " ● ", "● ●", "• •", "· ·"}

// Above the prompt the conversation keeps at least so many rows.
@(private)
KEPT :: 3

@(private)
draw_shell :: proc(app: ^App, width: int) {
	s := &app.screen
	roomy := s.height >= ROOMY
	inner := max(width - 4, 4)
	rows := flow(said(&app.editor), inner)
	app.view.draft_width = inner
	typed := clamp(len(rows), 1, composer_most(s) if roomy else 1)
	bottom := s.height
	if roomy {
		bottom -= 1
		draw_standing(app, bottom, width)
	}
	pad := 1 if s.height >= AIRY else 0
	bottom -= typed + 2 * pad
	draw_prompt(app, bottom, width, rows, typed, pad)
	found := suggestions(app)
	listed := clamp(len(found.list), 0, clamp(bottom - KEPT, 0, MOST_WORDS if found.argument else SUGGESTED))
	if found.others > 0 && listed == len(found.list) && bottom - listed > KEPT {
		bottom -= 1
		put(s, 2, bottom, fitted(fmt.tprintf("%d more: keep typing, or /help for all", found.others), width - 4), {fg = app.palette[.Muted].fg})
	}
	bottom -= listed
	draw_suggestions(app, bottom, width, listed, found)
	dock := dock_of(app, width)
	if most := max(bottom - KEPT, 1); len(dock) > most {
		// The last ones say what goes on now.
		dock = dock[len(dock) - most:]
	}
	bottom -= len(dock)
	for row, i in dock {
		draw_line(app, row.line, 0, bottom + i, width)
		for r in row.regions {
			r := r
			r.y = bottom + i
			append(&app.view.regions, r)
		}
	}
	draw_conversation(app, width, bottom)
}

// Docked is a row of the dock, and what a click in it does.
@(private)
Docked :: struct {
	line:    Line,
	regions: []Region,
}

// dock_of is what stands between the conversation and the band: the plan, the
// prompts that wait, what is told, and at last what goes on now.
@(private)
dock_of :: proc(app: ^App, width: int) -> []Docked {
	context.allocator = context.temp_allocator
	p := &app.palette
	muted := p[.Muted]
	dock := make([dynamic]Docked)
	whole :: proc(width: int, target: Target) -> []Region {
		regions := make([]Region, 1)
		regions[0] = {0, 0, width, 1, target, 0, {}}
		return regions
	}
	if app.screen.height >= AIRY && app.plan.shown {
		append(&dock, Docked{})
		for line in todo_lines(app, width) {
			append(&dock, Docked{line, whole(width, .Plan)})
		}
	}
	for steer in ([]bool{true, false}) {
		n := 0
		for queued in app.queue {
			if queued.steer != steer {
				continue
			}
			if n == 0 {
				append(&dock, Docked{})
				append(&dock, Docked{line = {spans = one("  Goes in after this call" if steer else "  Waits for the turn to end", muted)}})
			}
			n += 1
			text, _, more := strings.partition(strings.trim_space(queued.text), "\n")
			append(&dock, Docked{line = {spans = one(fitted(fmt.tprintf("  %d  %s%s", n, tabs(text), " …" if more != "" else ""), width - 1), muted)}})
		}
	}
	if len(app.queue) > 0 {
		INSET, BACK, FIRST :: 5, "↑ takes the last back", "esc sends the first at once"
		keys := make([]Region, 2)
		back := width_of(BACK)
		keys[0] = {INSET, 0, back, 1, .Press, 0, {code = .Up}}
		keys[1] = {INSET + back + 3, 0, width_of(FIRST), 1, .Press, 0, {code = .Escape}}
		text := fmt.tprintf("%s%s · %s", strings.repeat(" ", INSET), BACK, FIRST)
		append(&dock, Docked{{spans = one(fitted(text, width - 1), muted)}, keys})
	}
	if app.toast != "" {
		append(&dock, Docked{})
		style := p[.Danger if app.toast_bad else .Muted]
		made := wrap(one(tabs(app.toast), style) if app.toast_bad else said_spans(tabs(app.toast), style, p[.Foreground]), width - 1, one("✕ " if app.toast_bad else "  ", style), one("  ", {}))
		if most := max(app.screen.height / 3, 1); len(made) > most {
			made = made[:most]
			made[most - 1] = {spans = one("  …", style)}
		}
		for line in made {
			append(&dock, Docked{line, whole(width, .Toast)})
		}
	}
	if app.status != "" || len(app.leads) > 0 {
		append(&dock, Docked{})
	}
	if app.status != "" {
		append(&dock, Docked{line = {spans = one(fitted(fmt.tprintf("  %s", app.status), width - 1), muted)}})
	}
	for lead, i in app.leads {
		took := fmt.tprintf(" · %s", ticked(time.tick_since(lead.began))) if lead.timed else ""
		regions := whole(width, .Lead)
		regions[0].n = i
		append(&dock, Docked{{spans = one(fmt.tprintf("  %s%s", fitted(tabs(lead.text), width - 3 - width_of(took)), took), muted)}, regions})
	}
	if app.screen.height >= ROOMY {
		append(&dock, Docked{})
	}
	append(&dock, working_row(app, width))
	return dock[:]
}

// draw_conversation has the transcript in the first rows, and over that of a
// fork the way back to what it is a fork of.
@(private)
draw_conversation :: proc(app: ^App, width, bottom: int) {
	top := 0
	if app.fork_of != "" && bottom > KEPT {
		top = 1
		put(&app.screen, 2, 0, fitted(fmt.tprintf("a fork of %s", tabs(app.fork_of)), width - 3), {fg = app.palette[.Muted].fg})
		append(&app.view.regions, Region{0, 0, width, 1, .Parent, 0, {}})
	}
	draw_transcript(app, 0, top, width, bottom - top)
}

// Lead is a row that tells of work beside this session's, in a session it opens.
@(private)
Lead :: struct {
	text, session: string,
	// Since when, where it still goes on.
	began:         time.Tick,
	timed:         bool,
}

@(private)
take_leads :: proc(app: ^App, rows: string) {
	for lead in app.leads {
		delete(lead.text)
		delete(lead.session)
	}
	clear(&app.leads)
	listed, _ := wire.parse(rows, false, context.temp_allocator)
	for row in wire.array(listed) {
		began := time.tick_add(time.tick_now(), -time.Duration(wire.integer(row, "seconds")) * time.Second)
		append(&app.leads, Lead{strings.clone(wire.str(row, "text")), strings.clone(wire.str(row, "opens")), began, wire.at(row, "seconds") != nil})
	}
}

// timed says whether a row counts the seconds.
@(private)
timed :: proc(app: ^App) -> bool {
	for lead in app.leads {
		if lead.timed {
			return true
		}
	}
	return false
}

@(private)
ticked :: proc(d: time.Duration) -> string {
	seconds := int(time.duration_seconds(d))
	return fmt.tprintf("%ds", seconds) if seconds < 60 else fmt.tprintf("%dm %02ds", seconds / 60, seconds % 60)
}

// RUNS_CODE is what goes on during a call that does not say it itself.
@(private)
RUNS_CODE :: "running code"

// working_row says what goes on, or how to try again. The session's title is the
// terminal's; the developer's view has its id here.
@(private)
working_row :: proc(app: ^App, width: int) -> (row: Docked) {
	p := &app.palette
	muted := p[.Muted]
	spans := make([dynamic]Span)
	if app.busy {
		now := time.tick_now()
		waits := app.waits_since != {} && !app.stopping
		stops := !app.stopping && app.running != ""
		rests := time.diff(time.now(), app.resting) > 0
		verb := app.activity if app.activity != "" else "waiting on the model"
		if app.stopping {
			verb = "stopping…"
		} else if waits {
			verb = "waiting for you"
		} else if app.retry.of > 0 {
			verb = retrying(app, now)
		} else if app.resting != {} {
			verb = gateway.rests(app.resting) if rests else "waiting on the model"
		} else if call := last_live(&app.transcript, .Call); call != nil && call.noted {
			verb = call.title
		}
		spent := worked(app, now)
		tail := fmt.tprintf(" · %s", brief(spent))
		if waits {
			tail = fmt.tprintf(" · paused at %s", span_of(spent))
		} else if quiet := time.tick_diff(app.heard, now); quiet > 5 * time.Second && app.activity != RUNS_CODE && !app.stopping && app.retry.of == 0 && !rests {
			tail = fmt.tprintf("%s · quiet %ds", tail, int(time.duration_seconds(quiet)))
		}
		STOPS :: " · esc stops"
		if stops {
			tail = strings.concatenate({tail, STOPS})
		}
		lit := Style{fg = p[.Warn if waits else .Accent].fg}
		append(&spans, Span{" ? " if waits else DIVIDING[int(spent / SPIN) % len(DIVIDING)], lit}, Span{" ", {}})
		append(&spans, Span{fitted(tabs(verb), max(width - 5 - width_of(tail), 8)), {fg = p[.Foreground].fg}}, Span{tail, muted})
		if stops {
			wide := width_of(STOPS) - 3
			row.regions = make([]Region, 1)
			row.regions[0] = {spans_width(spans[:]) - wide, 0, wide, 1, .Press, 0, {code = .Escape}}
		}
	} else if again := app.keys.actions[.Retry]; len(again) > 0 && ended_early(&app.transcript) {
		append(&spans, Span{fmt.tprintf("  %s", titled(chord_of(again[0]))), {fg = p[.Accent].fg}}, Span{" to retry", muted})
		row.regions = make([]Region, 1)
		row.regions[0] = {1, 0, spans_width(spans[:]), 1, .Press, 0, again[0]}
	}
	if room := width - 1 - spans_width(spans[:]) - 2; app.developer && room >= 8 && app.session != "" {
		id := fitted(app.session, room)
		append(&spans, Span{strings.repeat(" ", room + 2 - width_of(id)), {}}, Span{id, muted})
	}
	row.line.spans = spans[:]
	return
}

// retrying counts down to the next try, then says that it is made.
@(private)
retrying :: proc(app: ^App, now: time.Tick) -> string {
	r := &app.retry
	when_ := "asking again"
	if left := time.tick_diff(now, r.at); left > 0 {
		when_ = fmt.tprintf("asking again in %ds", int(math.ceil(time.duration_seconds(left))))
	}
	return fmt.tprintf("%s · try %d of %d · %s", when_, r.count, r.of, r.why)
}

// Segment is a part of the line under the prompt. The higher `gives` is, the
// sooner it goes where there is no room; none does at 0.
@(private)
Segment :: struct {
	spans:  []Span,
	target: Target,
	gives:  int,
}

// LEAST_TOLD is the least worth telling: three places after the point show it.
@(private)
LEAST_TOLD :: 0.001

// spend_told is what the session took: about how many dollars, or the tokens
// where no model of it has a price. A plus is for calls that are not in it.
@(private)
spend_told :: proc(u: Usage) -> string {
	if u.calls > u.unpriced {
		return fmt.tprintf("~%s%s", gateway.dollars(u.dollars), "+" if u.unpriced > 0 else "") if u.dollars >= LEAST_TOLD else ""
	}
	all := u.input + u.output + u.cache_read + u.cache_write
	return fmt.tprintf("%s tokens used", short_count(all)) if all > 0 else ""
}

// draw_standing says who answers and where, and at the right end what is not
// to be missed and how full the context is.
@(private)
draw_standing :: proc(app: ^App, y, width: int) {
	context.allocator = context.temp_allocator
	p := &app.palette
	muted, accent, warn := Style{fg = p[.Muted].fg}, Style{fg = p[.Accent].fg}, Style{fg = p[.Warn].fg}
	left, right := make([dynamic]Segment), make([dynamic]Segment)

	if app.lost {
		append(&left, Segment{one("✕ disconnected", {fg = p[.Danger].fg}), .None, 0})
	}
	if app.model == "" {
		append(&left, Segment{one("no model; /models", warn), .Models, 0})
	} else {
		// A vendor's own program with the model it is set to: only its name says which.
		shown := app.provider if app.model == home.AGENT_MODEL else app.model
		append(&left, Segment{one(fitted(shown, 32), accent), .Models, 0})
		if app.effort != "" {
			append(&left, Segment{one(fmt.tprintf("%s %s", effort_sign(app), app.effort), muted), .Effort, 3})
		}
	}
	if name := home.name_of(app.home.root); name != "" && name != "default" {
		append(&left, Segment{one(name, muted), .None, 4})
	}
	path := muted
	path.link = link_to(fmt.tprintf("file://%s", app.where_))
	append(&left, Segment{one(tail_of(short_path(app.where_), 40), path), .None, 2})
	if app.branch != "" {
		append(&left, Segment{one(fmt.tprintf("⑂ %s", fitted(app.branch, 24)), muted), .None, 5})
	}

	if waits := len(app.questions); waits > 0 {
		append(&right, Segment{one(fmt.tprintf("? %d need%s you", waits, "s" if waits == 1 else ""), warn), .Question, 1})
	}
	if app.elsewhere > 0 {
		append(&right, Segment{one(fmt.tprintf("%d more running", app.elsewhere), muted), .Sessions, 6})
	}
	if app.window > 0 && app.tokens * 100 >= app.window * NEAR {
		past := app.tokens * 100 >= app.window * EVICTS
		append(&right, Segment{one("evicts next request" if past else fmt.tprintf("evicts at %s", short_count(app.window * EVICTS / 100)), {fg = p[.Danger if past else .Warn].fg}), .Context, 1})
	}
	if told := spend_told(app.usage); told != "" {
		append(&right, Segment{one(told, muted), .Spend, 3})
	}
	if u := app.usage; app.developer && u.input + u.cache_read + u.cache_write > 0 {
		append(&right, Segment{one(fmt.tprintf("↑ %s (cache %s) ↓ %s", short_count(u.input + u.cache_write), hit_rate(u), short_count(u.output)), muted), .None, 7})
	}

	DOT :: " · "
	taken :: proc(group: []Segment) -> (width: int) {
		for part, i in group {
			width += spans_width(part.spans) + (len(DOT) - 1 if i > 0 else 0)
		}
		return
	}
	if app.window > 0 || app.tokens > 0 {
		append(&right, Segment{context_cells(app, 20), .Context, 1})
		if taken(left[:]) + taken(right[:]) + 6 > width {
			right[len(right) - 1].spans = context_cells(app, 10 if width >= 60 else 0)
		}
	}
	for taken(left[:]) + taken(right[:]) + 6 > width {
		most, at := 0, -1
		for part, i in left {
			if part.gives > most {
				most, at = part.gives, i
			}
		}
		from_right := false
		for part, i in right {
			if part.gives > most {
				most, at, from_right = part.gives, i, true
			}
		}
		if at < 0 {
			break
		}
		if most == 2 && spans_width(left[at].spans) > 12 {
			over := taken(left[:]) + taken(right[:]) + 6 - width
			left[at].spans[0].text = tail_of(left[at].spans[0].text, max(spans_width(left[at].spans) - over, 12))
			continue
		}
		ordered_remove(&right if from_right else &left, at)
	}

	group :: proc(app: ^App, x, y, width: int, parts: []Segment) {
		s, p := &app.screen, &app.palette
		at := x
		for part, i in parts {
			if i > 0 {
				at = put(s, at, y, DOT, p[.Border], width)
			}
			from := at
			for span in part.spans {
				at = put(s, at, y, span.text, span.style, width)
			}
			if part.target != .None {
				append(&app.view.regions, Region{from, y, at - from, 1, part.target, 0, {}})
			}
		}
	}
	group(app, 2, y, width - 1, left[:])
	group(app, width - 1 - taken(right[:]), y, width, right[:])
}

// From these hundredths of the window on the context is nearly full, and has
// its oldest part put away.
@(private)
NEAR :: 75
@(private)
EVICTS :: 85

// context_cells is the context as a row of so many cells: those that are full,
// those there is room in, and dots for what is put away before it fills.
@(private)
context_cells :: proc(app: ^App, cells: int) -> []Span {
	p := &app.palette
	muted, rest := Style{fg = p[.Muted].fg}, p[.Border]
	if app.window <= 0 {
		return one(fmt.tprintf("%s in context", short_count(app.tokens)), muted)
	}
	share := app.tokens * 100 / app.window
	lit := Style{fg = p[.Danger if share >= EVICTS else .Warn if share >= NEAR else .Accent].fg}
	spans := make([]Span, 4)
	if cells > 0 {
		full := clamp((app.tokens * cells + app.window - 1) / app.window, 0, cells)
		kept := max(cells * EVICTS / 100, full)
		spans[0] = {strings.repeat("■", full), lit}
		spans[1] = {strings.repeat("□", kept - full), rest}
		spans[2] = {strings.concatenate({strings.repeat("·", cells - kept), " "}), rest}
	}
	spans[3] = {fmt.tprintf("%d%% of %s", share, short_count(app.window)), lit if share >= NEAR else muted}
	return spans
}

// brief is how long something has gone on, for where it moves all the time.
@(private)
brief :: proc(d: time.Duration) -> string {
	seconds := int(time.duration_seconds(d))
	switch {
	case seconds < 60:
		return fmt.tprintf("%ds", seconds)
	case seconds < 3600:
		return fmt.tprintf("%dm", seconds / 60)
	}
	return fmt.tprintf("%dh%dm", seconds / 3600, seconds / 60 % 60)
}

// effort_sign is the fuller, the harder the model thinks for one that can.
@(private)
effort_sign :: proc(app: ^App) -> string {
	SIGNS := [?]string{"○", "◔", "◑", "◕", "◉"}
	for level, i in app.efforts {
		if level == app.effort {
			return SIGNS[i * (len(SIGNS) - 1) / max(len(app.efforts) - 1, 1)]
		}
	}
	return SIGNS[len(SIGNS) / 2]
}

// composer_most is how many rows the composer grows to.
@(private)
composer_most :: proc(s: ^Screen) -> int {
	return clamp(s.height * 3 / 10, 5, max(s.height - 10, 5))
}

// said_spans is what a command answered. In a line that shows a command and,
// some blanks on, what that does, the command stands out.
@(private)
said_spans :: proc(text: string, style, strong: Style) -> []Span {
	spans := make([dynamic]Span, context.temp_allocator)
	for line, i in strings.split(text, "\n", context.temp_allocator) {
		if i > 0 {
			append(&spans, Span{text = "\n", style = style})
		}
		about := line
		if gap := strings.index(line, "  "); gap > 0 && line[0] == '/' {
			append(&spans, Span{text = line[:gap], style = strong})
			about = line[gap:]
		}
		append(&spans, Span{text = about, style = style})
	}
	return spans[:]
}

// hints_now is what is worth pressing, or knowing, with the prompt as it is.
@(private)
hints_now :: proc(app: ^App) -> (keys: []Hint, words: string) {
	hints := make([dynamic]Hint, context.temp_allocator)
	offer :: proc(app: ^App, hints: ^[dynamic]Hint, action: Action, does: string) {
		if chords := app.keys.actions[action]; len(chords) > 0 {
			append(hints, hint(chords[0], does))
		}
	}
	switch {
	case len(app.tags) > 0:
		return nil, "Type a letter; any other key goes back"
	case len(app.editor.text) > 0:
		if app.running != "" {
			offer(app, &hints, .Submit, "steer")
			offer(app, &hints, .Submit_Turn_Queue, "queue")
		}
	case len(app.questions) > 0:
		return nil, "a question waits: /questions"
	case len(ways_to_model(app)) > 0:
		return nil, "It needs a model first"
	case at_home(app) && len(app.efforts) > 1 && len(app.keys.actions[.Next_Effort]) > 0:
		offer(app, &hints, .Next_Effort, "changes the effort")
	case:
		append(&hints, hint({code = .Rune, r = '/'}, "for commands"))
	}
	return hints[:], ""
}

// draw_prompt is what is typed, `most` rows of it at once, with `pad` rows of
// rest over and under it.
@(private)
draw_prompt :: proc(app: ^App, top, width: int, rows: []Extent, most, pad: int) {
	s, p := &app.screen, &app.palette
	e := &app.editor
	text := said(e)
	box := Style{fg = p[.Foreground].fg, bg = p[.User_Block].bg}
	muted := Style{fg = p[.Muted].fg, bg = box.bg}
	at := row_of(rows, e.at)
	first := clamp(at - most + 1, 0, max(len(rows) - most, 0))
	x := width_of(PROMPT)
	fill(s, 0, top, width, most + 2 * pad, box.bg)
	for row in 0 ..< most + 2 * pad {
		put(s, 0, top + row, PROMPT, {fg = p[.Accent].fg, bg = box.bg})
	}
	y := top + pad
	if app.dialog.kind == .None {
		append(&app.view.regions, Region{x = x, y = y, width = max(width - x, 0), height = most, target = .Draft, n = first})
	}
	last := 0
	marked := chips(e)
	for row, i in rows[first:min(first + most, len(rows))] {
		last = put(s, x, y + i, text[row.from:row.to], box, width)
		for chip in marked {
			if from, to := max(chip.from, row.from), min(chip.to, row.to); from < to {
				put(s, x + width_of(text[row.from:from]), y + i, text[from:to], {fg = p[.Accent].fg, bg = box.bg}, width)
			}
		}
	}
	s.cursor_x = min(x + width_of(text[rows[at].from:e.at]), s.width - 1)
	s.cursor_y = y + at - first
	if found := suggestions(app); found.command && len(found.list) > 0 && e.at == len(text) {
		if whole := found.list[clamp(app.chosen, 0, len(found.list) - 1)].text; strings.has_prefix(whole, text) {
			last = put(s, s.cursor_x, s.cursor_y, whole[len(text):], muted, width)
		}
	} else if hint := hint_of(text, app.commands[:]); hint != "" && e.at == len(text) {
		last = put(s, s.cursor_x + 1, s.cursor_y, fitted(hint, max(width - s.cursor_x - 2, 0)), muted, width)
	}

	// What does not fit beside the words stays away.
	if above, below := first, len(rows) - first - most; above > 0 || below > 0 {
		said := fmt.tprintf("+%d above, +%d below", above, max(below, 0))
		if width - 1 - width_of(said) > last + 1 {
			put(s, width - 1 - width_of(said), y + most - 1, said, muted)
		}
		return
	}
	keys, words := hints_now(app)
	if words != "" {
		if from := width - 1 - width_of(words); from > last + 1 {
			put(s, from, y + most - 1, words, muted)
			if len(app.questions) > 0 && len(app.tags) == 0 {
				append(&app.view.regions, Region{from, y + most - 1, width_of(words), 1, .Question, 0, {}})
			}
		}
		return
	}
	wide := 0
	for hint, i in keys {
		wide += width_of(chord_of(hint.key)) + 1 + width_of(hint.does) + (3 if i > 0 else 0)
	}
	from := width - 1 - wide
	if wide == 0 || from <= last + 1 {
		return
	}
	for hint, i in keys {
		if i > 0 {
			from = put(s, from, y + most - 1, " · ", muted)
		}
		start := from
		from = put(s, from, y + most - 1, chord_of(hint.key), box)
		from = put(s, from, y + most - 1, fmt.tprintf(" %s", hint.does), muted)
		append(&app.view.regions, Region{start, y + most - 1, from - start, 1, .Press, 0, hint.key})
	}
}

// now_of is how what a command changes or shows stands now.
@(private)
now_of :: proc(app: ^App, command: string) -> string {
	name := commands.slash_named(command) or_else {}
	#partial switch name {
	case .models:
		return fmt.tprintf("%s/%s", app.provider, app.model) if app.model != "" else "none yet"
	case .think:
		return "" if len(app.efforts) == 0 else app.effort if app.effort != "" else "default"
	case .context_:
		return fmt.tprintf("%d%% full", app.tokens * 100 / app.window) if app.window > 0 else ""
	case .usage:
		return spend_told(app.usage)
	case .themes:
		return app.theme
	case .details:
		return "developer" if app.developer else "standard"
	case .plan:
		plan := &app.plan
		return fmt.tprintf("%d of %d done", plan.done, len(plan.steps)) if len(plan.steps) > 0 else ""
	case .questions:
		return fmt.tprintf("%d waiting", len(app.questions)) if len(app.questions) > 0 else ""
	case .sessions:
		return fmt.tprintf("%d more running", app.elsewhere) if app.elsewhere > 0 else ""
	}
	return ""
}

// draw_suggestions lists over the prompt what completes it.
@(private)
draw_suggestions :: proc(app: ^App, y, width, shown: int, found: Suggestions) {
	if shown <= 0 {
		return
	}
	s, p := &app.screen, &app.palette
	app.chosen = clamp(app.chosen, 0, len(found.list) - 1)
	if first, ok := pulled(app, .Suggestions); ok {
		app.chosen = first + shown / 2
	}
	first := clamp(app.chosen - shown / 2, 0, len(found.list) - shown)
	typed := said(&app.editor)
	// Its other name is told where that is what was typed.
	alias :: proc(item: Suggestion, typed: string) -> string {
		return fmt.tprintf(" (%s)", item.alias) if len(typed) > 1 && item.alias != "" && strings.has_prefix(item.alias, typed) else ""
	}
	names := 0
	for item in found.list {
		names = max(names, width_of(item.text) + width_of(alias(item, typed)))
	}
	names = min(names, width - 8)
	about_end := width - 3
	for item, i in found.list[first:][:shown] {
		chosen := first + i == app.chosen && (app.picked || !found.argument)
		name, muted := Style{fg = p[.Foreground].fg}, Style{fg = p[.Muted].fg}
		if chosen {
			name = {fg = p[.Accent].fg, bold = true}
			put(s, 0, y + i, CHOSEN, name)
		}
		at := put(s, 2, y + i, fitted(item.text, names), name)
		put(s, at, y + i, alias(item, typed), muted, 2 + names)
		about := 4 + names
		if now := now_of(app, item.text); now != "" && found.command {
			about = put(s, about, y + i, fitted(now, max(about_end - about, 0)), {fg = p[.Foreground].fg})
			about = put(s, about, y + i, " · ", muted, about_end)
		}
		put(s, about, y + i, fitted(item.about, max(about_end - about, 0)), muted)
		append(&app.view.regions, Region{0, y + i, width, 1, .Suggestion, first + i, {}})
	}
	draw_scroll(app, .Suggestions, 0, width - 1, y, shown, first, len(found.list))
}

@(private)
LOGO := [3]string{"▄  ▄  ▄▄▄", "█▀▄█ █   ", "▀  ▀  ▀▀▀"}
@(private)
LOGO_WIDTH :: 9
// The light that runs once over it.
@(private)
GLINT_BEGINS :: 150 * time.Millisecond
@(private)
GLINT_TAKES :: 550 * time.Millisecond

@(private)
glinting :: proc(app: ^App) -> bool {
	return app.entered && len(app.rows) == 0 && app.dialog.kind == .None && time.tick_since(app.home_since) < GLINT_BEGINS + GLINT_TAKES + 2 * FRAME
}

// at_home is a session nothing was said in.
@(private)
at_home :: proc(app: ^App) -> bool {
	return app.entered && len(app.rows) == 0 && !app.busy && app.screen.height >= ROOMY && app.screen.width >= 48
}

Way :: struct {
	command, about: string,
}

@(private)
WAYS := [?]Way {
	{"/login", "Sign in: nodecode.ai, or any provider with an API key"},
	{"/models", "Pick one of those there is a key for"},
	{"/import", "Bring over another agent's keys and settings"},
}

// ways_to_model is what the first screen offers while there is no model.
@(private)
ways_to_model :: proc(app: ^App) -> []Way {
	return WAYS[:] if at_home(app) && app.model == "" else nil
}

// What is typed of a tip stands out.
@(private)
TIPS := [?][3]string {
	{"Try \"", "you can't read PDFs. teach yourself.", "\""},
	{"Type ", "/", " to browse commands; /help shows shortcuts"},
	{"Use ", "/generations", " to restore any earlier self"},
	{"Use ", "/tree", " to rewind to any turn, or to continue from it"},
	{"Use ", "/think", " to set how hard the model reasons"},
}

// Welcome is the masthead the conversation begins under. Its regions count
// their rows from its own first.
@(private)
Welcome :: struct {
	lines:   [dynamic]Line,
	regions: [dynamic]Region,
}

// LINEAGE is how many generations are drawn before they are only counted.
@(private)
LINEAGE :: 6

// welcome has the mark, and beside it who this is, what it is made of and a
// tip; while nothing was said also what there is to go on with. A window with
// no room to spare has none.
@(private)
welcome :: proc(app: ^App, width: int) -> (w: Welcome) {
	if !app.entered || app.screen.height < ROOMY || width < 47 {
		return
	}
	context.allocator = context.temp_allocator
	p := &app.palette
	w.lines, w.regions = make([dynamic]Line), make([dynamic]Region)
	muted, plain, accent := Style{fg = p[.Muted].fg}, Style{fg = p[.Foreground].fg}, Style{fg = p[.Accent].fg}
	home := at_home(app)
	first := home && (app.model == "" || app.prompts_known && len(app.prompts) == 0)

	LEFT :: 2
	BESIDE :: LEFT + LOGO_WIDTH + 3
	beside: [3][dynamic]Span
	for &row in beside {
		row = make([dynamic]Span)
	}
	version := app.version if app.version == "" || app.version[0] > '9' else fmt.tprintf("v%s", app.version)
	append(&beside[0], Span{"nodecode ", p[.Title]}, Span{version, muted})
	cells := fmt.tprintf("%d cell%s", app.cells, "" if app.cells == 1 else "s")
	generations := fmt.tprintf("%d generation%s", app.generations, "" if app.generations == 1 else "s")
	line := strings.builder_make()
	drawn := min(app.generations, LINEAGE)
	strings.write_string(&line, "┄" if app.generations > drawn else "")
	for i in 0 ..< drawn {
		strings.write_string(&line, "─○" if i > 0 || app.generations > drawn else "○")
	}
	strings.write_string(&line, " " if drawn > 0 else "")
	lineage := strings.to_string(line)
	if app.cells > 0 || app.generations > 0 {
		append(&beside[1], Span{"■ ", accent}, Span{cells, muted}, Span{"   ", {}}, Span{lineage, accent}, Span{generations, muted})
		at := BESIDE + 2 + len(cells) + 3
		append(&w.regions, Region{BESIDE, 1, 2 + len(cells), 1, .Fact, 0, {}}, Region{at, 1, width_of(lineage) + len(generations), 1, .Fact, 1, {}})
	}
	if tip := TIPS[app.tip % len(TIPS)]; !first && BESIDE + len(tip[0]) + len(tip[1]) + len(tip[2]) <= width {
		append(&beside[2], Span{tip[0], muted}, Span{tip[1], plain}, Span{tip[2], muted})
	}

	along := f64(time.tick_since(app.home_since) - GLINT_BEGINS) / f64(GLINT_TAKES)
	SPAN, HALF :: 10.0, 3.5
	middle := -HALF + (1 - math.cos(math.PI * clamp(along, 0, 1))) / 2 * (SPAN + 2 * HALF)
	append(&w.regions, Region{LEFT, 0, LOGO_WIDTH, 3, .Glint, 0, {}})
	for row, r in LOGO {
		spans := make([dynamic]Span)
		append(&spans, Span{strings.repeat(" ", LEFT), {}})
		column := 0
		for sign in row {
			color := p[.Accent].fg
			if off := math.abs(f64(column) + f64(2 - r) - middle) / HALF; along > 0 && along < 1 && off < 1 {
				color = blend(p[.Title].fg, color, int((1 - off) * 100))
			}
			append(&spans, Span{fmt.tprint(sign), {fg = color, bold = true}})
			column += 1
		}
		append(&spans, Span{"   ", {}})
		append(&spans, ..beside[r][:])
		append(&w.lines, Line{spans = spans[:], gutter = BESIDE})
	}
	if !home {
		return
	}

	WIDEST :: 76
	wide := min(WIDEST, width - 2 * LEFT)
	put_row :: proc(w: ^Welcome, wide: int, target: Target, n: int, spans: ..Span) {
		made := make([]Span, len(spans) + 1)
		made[0] = {strings.repeat(" ", LEFT), {}}
		copy(made[1:], spans)
		if target != .None {
			append(&w.regions, Region{LEFT, len(w.lines), wide, 1, target, n, {}})
		}
		append(&w.lines, Line{spans = made, gutter = LEFT})
	}
	if ways := ways_to_model(app); len(ways) > 0 {
		append(&w.lines, Line{})
		put_row(&w, wide, .None, 0, Span{"No model yet. Press a number:", p[.Title]})
		for way, i in ways {
			put_row(&w, wide, .Way, i, Span{fmt.tprintf("%d  ", i + 1), accent}, Span{fmt.tprintf("%-10s", way.command), plain}, Span{fitted(way.about, wide - 13), muted})
		}
	} else if first {
		menu := "/help"
		if keys := app.keys.actions[.Open_Command_Palette]; len(keys) > 0 {
			menu = chord_of(keys[0])
		}
		append(&w.lines, Line{})
		for told in ([?][2]string {
			{"Ask", "in your own words; @ names a file"},
			{"/", fmt.tprintf("for commands; %s finds sessions, models and themes too", menu)},
			{"/undo", "rewinds a turn, files too; Nodecode acts without asking"},
		}) {
			put_row(&w, wide, .None, 0, Span{fmt.tprintf("%-7s", told[0]), accent}, Span{fitted(told[1], wide - 7), muted})
		}
	}
	if len(app.recent) > 0 {
		append(&w.lines, Line{})
		put_row(&w, wide, .None, 0, Span{"Pick up where you left off", p[.Title]})
		for past, i in app.recent {
			about := STATES[past.state]
			mark, told, style := "◇", age_of(past.at), muted
			if past.state != .Done {
				mark, told, style = about.mark, about.word, {fg = p[about.tone].fg}
			}
			title := fitted(past.title, wide - 4 - width_of(told))
			put_row(&w, wide, .Recent, i, Span{mark, style}, Span{" ", {}}, Span{title, plain}, Span{strings.repeat(" ", wide - 2 - width_of(title) - width_of(told)), {}}, Span{told, style})
		}
	}
	return
}
