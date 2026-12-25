package tui

import "../home"
import "core:fmt"
import "core:math"
import "core:strings"
import "core:time"

// The shell is what stands around a conversation, as oh-my-pi has it. All of it
// flows from the top: the welcome, what was said, the dock with what goes on,
// the band that says where things stand, the prompt, and what completes it.
// Only once the window is full does the conversation scroll above the others.

// SUGGESTED is how many completions are in view.
@(private)
SUGGESTED :: 10

// PROMPT begins the first line of what is typed.
@(private)
PROMPT :: "╰─ "

@(private)
SPINNER := [?]string{"⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"}

// Above the prompt the conversation keeps at least so many rows.
@(private)
KEPT :: 3

@(private)
draw_shell :: proc(app: ^App, width: int) {
	s := &app.screen
	tone := session_tone(app)
	rows := flow(said(&app.editor), max(width - 4, 4))
	app.view.draft_width = max(width - 4, 4)
	typed := clamp(len(rows), 1, composer_most(s) if s.height >= ROOMY else 1)
	found := suggestions(app)
	listed := clamp(len(found.list), 0, clamp(s.height - typed - 1 - KEPT, 0, SUGGESTED))
	dock := dock_of(app, width, tone)
	if most := max(s.height - typed - 1 - listed - KEPT, 1); len(dock) > most {
		// The last ones say what goes on now.
		dock = dock[len(dock) - most:]
	}
	y := draw_transcript(app, 0, 0, width, s.height - typed - 1 - listed - len(dock))
	for row in dock {
		draw_line(app, row.line, 0, y, width)
		for r in row.regions {
			r := r
			r.y = y
			append(&app.view.regions, r)
		}
		y += 1
	}
	draw_band(app, y, width, tone)
	draw_prompt(app, y + 1, width, rows, typed, tone)
	draw_suggestions(app, y + 1 + typed, width, listed, found)
}

// session_tone sets a session apart from the others: a hue its title comes to,
// between cyan and magenta, where none says success, a warning or a failure.
@(private)
session_tone :: proc(app: ^App) -> Color {
	p := &app.palette
	accent, canvas := p[.Accent].fg, p[.Canvas].bg
	if app.title == "" || !accent.set || !canvas.set {
		return accent
	}
	hash := u32(5381)
	for i in 0 ..< len(app.title) {
		hash = hash * 33 ~ u32(app.title[i])
	}
	return standing(f64(180 + hash % 141), 0.95, max(contrast(accent, canvas), READABLE), canvas)
}

// Docked is a row of the dock, and what a click in it does.
@(private)
Docked :: struct {
	line:    Line,
	regions: []Region,
}

// dock_of is what stands between the conversation and the band: the plan, the
// prompts that wait, what is told, and at last what goes on now and the
// session's title.
@(private)
dock_of :: proc(app: ^App, width: int, tone: Color) -> []Docked {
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
				append(&dock, Docked{line = {spans = one(" Steers when the call is over" if steer else " Queued behind the turn", muted)}})
			}
			n += 1
			text, _, more := strings.partition(strings.trim_space(queued.text), "\n")
			append(&dock, Docked{line = {spans = one(fitted(fmt.tprintf("   %d. %s%s", n, tabs(text), " …" if more != "" else ""), width - 1), muted)}})
		}
	}
	if len(app.queue) > 0 {
		append(&dock, Docked{line = {spans = one(fitted("   └ ↑ to edit the last · ⎋ sends the first now", width - 1), muted)}})
	}
	if app.toast != "" {
		append(&dock, Docked{})
		style := p[.Danger if app.toast_bad else .Muted]
		made := wrap(one(tabs(app.toast), style), width - 1, one(" ✕ " if app.toast_bad else " ", style), one("   " if app.toast_bad else " ", {}))
		if most := max(app.screen.height / 3, 1); len(made) > most {
			made = made[:most]
			made[most - 1] = {spans = one(" …", style)}
		}
		for line in made {
			append(&dock, Docked{line = line})
		}
	}
	if app.status != "" {
		append(&dock, Docked{}, Docked{line = {spans = one(fitted(fmt.tprintf(" %s", app.status), width - 1), muted)}})
	}
	if app.screen.height >= ROOMY {
		append(&dock, Docked{})
	}
	append(&dock, working_row(app, width, tone))
	return dock[:]
}

// working_row says what goes on, or how to try again, and whose session it is.
@(private)
working_row :: proc(app: ^App, width: int, tone: Color) -> (row: Docked) {
	p := &app.palette
	muted := p[.Muted]
	spans := make([dynamic]Span)
	if app.busy {
		now := time.tick_now()
		waits := app.waits_since != {} && !app.stopping
		stops := !app.stopping && app.running != ""
		verb := app.activity if app.activity != "" else "waiting on the model"
		if app.stopping {
			verb = "stopping…"
		} else if waits {
			verb = "waiting for you"
		} else if call := last_live(&app.transcript, .Call); call != nil && call.noted {
			verb = call.title
		}
		tail := make([dynamic]string)
		if waits {
			append(&tail, fmt.tprintf(" · paused at %s", span_of(worked(app, now))))
		} else if quiet := time.tick_diff(app.heard, now); quiet > 5 * time.Second && app.activity != "evaluating" && !app.stopping {
			append(&tail, fmt.tprintf(" · quiet %ds", int(time.duration_seconds(quiet))))
		}
		said := strings.concatenate(tail[:])
		append(&spans, Span{"  ⎋ " if stops else "    ", {fg = p[.Muted].fg}})
		verb = fitted(tabs(verb), max(width - 5 - width_of(said), 8))
		if waits || app.screen.profile == .None {
			append(&spans, Span{verb, {fg = tone}})
		} else {
			shimmer(&spans, verb, worked(app, now), muted, {fg = tone})
		}
		append(&spans, Span{said, muted})
		if stops {
			row.regions = make([]Region, 1)
			row.regions[0] = {1, 0, spans_width(spans[:]), 1, .Press, 0, {code = .Escape}}
		}
	} else if again := app.keys.actions[.Retry]; len(again) > 0 && len(app.rows) > 0 && app.rows[len(app.rows) - 1].kind == .Ended {
		append(&spans, Span{fmt.tprintf("  %s", titled(chord_of(again[0]))), {fg = p[.Accent].fg}}, Span{" to retry", muted})
		row.regions = make([]Region, 1)
		row.regions[0] = {1, 0, spans_width(spans[:]), 1, .Press, 0, again[0]}
	}
	title := app.title
	if app.developer {
		title = fmt.tprintf("%s · %s", title, app.session) if title != "" else app.session
	}
	if room := width - 1 - spans_width(spans[:]) - 2; room >= 8 && title != "" {
		title = fitted(title, room)
		append(&spans, Span{strings.repeat(" ", room + 2 - width_of(title)), {}}, Span{title, {fg = p[.Muted].fg, italic = true}})
	}
	row.line.spans = spans[:]
	return
}

// shimmer has a light run over words, twenty signs a second.
@(private)
shimmer :: proc(spans: ^[dynamic]Span, text: string, at: time.Duration, low, lit: Style) {
	SPEED, PADDING, BAND :: 20.0, 10, 6.0
	total := 0
	count := glyphs(text)
	for _ in next_glyph(&count) {
		total += 1
	}
	position := math.mod(time.duration_seconds(at) * SPEED, f64(total + 2 * PADDING))
	it := glyphs(text)
	i := 0
	for glyph in next_glyph(&it) {
		off := math.abs(f64(i + PADDING) - position)
		style := low
		if off < BAND {
			light := (1 + math.cos(math.PI * off / BAND)) / 2
			if light >= 0.22 {
				style = lit
				style.bold = light >= 0.65
			}
		}
		append(spans, Span{glyph, style})
		i += 1
	}
}

// Segment is a part of the band. The higher `gives` is, the sooner it goes
// where there is no room; none does at 0.
@(private)
Segment :: struct {
	spans:  []Span,
	target: Target,
	gives:  int,
}

// draw_band says who answers, where, and how full the context is.
@(private)
draw_band :: proc(app: ^App, y, width: int, tone: Color) {
	context.allocator = context.temp_allocator
	s, p := &app.screen, &app.palette
	ground := p[.Band].bg
	on :: proc(fg: Style, ground: Color, bold := false) -> Style {
		return {fg = fg.fg, bg = ground, bold = bold}
	}
	muted, lit := on(p[.Muted], ground), Style{fg = tone, bg = ground}
	left, right := make([dynamic]Segment), make([dynamic]Segment)

	now := time.tick_now()
	switch {
	case app.lost:
		append(&left, Segment{one("✕ disconnected", on(p[.Danger], ground)), .None, 0})
	case app.busy && app.waits_since != {}:
		append(&left, Segment{one(fmt.tprintf("? %s", brief(time.tick_diff(app.waits_since, now))), on(p[.Warn], ground)), .Question, 0})
	case app.busy:
		spent := worked(app, now)
		append(&left, Segment{one(fmt.tprintf("%s %s", SPINNER[int(spent / SPIN) % len(SPINNER)], brief(spent)), lit), .Menu, 0})
	case:
		append(&left, Segment{one("◆", muted), .Menu, 0})
	}
	if app.model == "" {
		append(&left, Segment{one("no model; /models", on(p[.Warn], ground)), .Models, 0})
	} else {
		if app.effort != "" {
			append(&left, Segment{one(fmt.tprintf("%s %s", effort_sign(app), app.effort), lit), .Effort, 3})
		}
		append(&left, Segment{one(fitted(app.model, 32), lit), .Models, 0})
	}
	if name := home.name_of(app.home.root); name != "" && name != "default" {
		append(&left, Segment{one(name, muted), .None, 4})
	}
	path := on(p[.Foreground], ground)
	path.link = link_to(fmt.tprintf("file://%s", app.where_))
	append(&left, Segment{one(tail_of(short_path(app.where_), 40), path), .None, 2})
	if app.branch != "" {
		append(&left, Segment{one(fmt.tprintf("⑂ %s", fitted(app.branch, 24)), on(p[.Warn], ground)), .None, 5})
	}

	if waits := len(app.questions); waits > 0 {
		append(&right, Segment{one(fmt.tprintf("? %d need%s you", waits, "s" if waits == 1 else ""), on(p[.Warn], ground)), .Question, 1})
	}
	if app.elsewhere > 0 {
		append(&right, Segment{one(fmt.tprintf("%d more running", app.elsewhere), muted), .Sessions, 6})
	}
	if app.window > 0 && app.tokens * 100 >= app.window * NEAR {
		past := app.tokens * 100 >= app.window * EVICTS
		append(&right, Segment{one("evicts next request" if past else fmt.tprintf("evicts at %s", short_count(app.window * EVICTS / 100)), on(p[.Danger if past else .Warn], ground)), .None, 1})
	}
	if u := app.usage; app.developer && u.input + u.cache_read + u.cache_write > 0 {
		append(&right, Segment{one(fmt.tprintf("↑ %s (cache %s) ↓ %s", short_count(u.input + u.cache_write), hit_rate(u), short_count(u.output)), muted), .None, 7})
	}

	taken :: proc(group: []Segment) -> (width: int) {
		for part in group {
			width += spans_width(part.spans) + 3
		}
		return width + (1 if len(group) > 0 else 0)
	}
	GAUGE :: 14
	for taken(left[:]) + taken(right[:]) + GAUGE > width {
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
			over := taken(left[:]) + taken(right[:]) + GAUGE - width
			left[at].spans[0].text = tail_of(left[at].spans[0].text, max(spans_width(left[at].spans) - over, 12))
			continue
		}
		ordered_remove(&right if from_right else &left, at)
	}

	group :: proc(app: ^App, x, y, width: int, parts: []Segment, sign: string, ground: Color) -> int {
		s, p := &app.screen, &app.palette
		at := put(s, x, y, " ", {bg = ground}, width)
		for part, i in parts {
			if i > 0 {
				at = put(s, at, y, fmt.tprintf(" %s ", sign), {fg = p[.Border].fg, bg = ground}, width)
			}
			from := at
			for span in part.spans {
				at = put(s, at, y, span.text, span.style, width)
			}
			if part.target != .None {
				append(&app.view.regions, Region{from, y, at - from, 1, part.target, 0, {}})
			}
		}
		return put(s, at, y, " ", {bg = ground}, width)
	}
	at := group(app, 0, y, width, left[:], ">", ground)
	at = put(s, at, y, "▶", {fg = ground}, width)
	end := width
	if len(right) > 0 {
		end = width - taken(right[:])
		put(s, end, y, "◀", {fg = ground}, width)
		group(app, end + 1, y, width, right[:], "<", ground)
	}
	draw_gauge(app, at, y, end - at, tone)
}

// From these hundredths of the window on the context is nearly full, and has
// its oldest part put away.
@(private)
NEAR :: 75
@(private)
EVICTS :: 85

// draw_gauge is a rule as long as the context's window: lit as far as it is
// full, with that share at its end, and marked where it is nearly full and
// where it is cut.
@(private)
draw_gauge :: proc(app: ^App, x, y, width: int, tone: Color) {
	if width <= 0 {
		return
	}
	s, p := &app.screen, &app.palette
	lit, rest := Style{fg = tone}, Style{fg = p[.Border].fg}
	put(s, x, y, strings.repeat("─", width, context.temp_allocator), rest)
	if app.window <= 0 {
		if app.tokens > 0 {
			put(s, x + 1, y, fmt.tprintf("%s tokens", short_count(app.tokens)), lit, x + width)
		}
		return
	}
	share := app.tokens * 100 / app.window
	if share >= NEAR {
		lit.fg = p[.Danger if share >= EVICTS else .Warn].fg
	}
	said, window := fmt.tprintf("%d%%", share), short_count(app.window)
	scale := width
	if width >= width_of(said) + width_of(window) + 4 {
		scale = width - width_of(window) - 1
		put(s, x + scale, y, window, {fg = blend(tone, p[.Canvas].bg, 70)})
	}
	filled := clamp(app.tokens * scale / app.window, 1, scale)
	put(s, x, y, strings.repeat("─", filled, context.temp_allocator), lit)
	marks := [2]int{NEAR * scale / 100, EVICTS * scale / 100}
	if scale >= 24 {
		put(s, x + marks[0], y, "╎", {fg = p[.Muted].fg})
		put(s, x + marks[1], y, "┃", {fg = blend(tone, p[.Canvas].bg, 70)})
	}
	from := clamp(filled, 1, max(scale - width_of(said) - 1, 1))
	for mark in marks {
		if scale >= 24 && from <= mark && mark < from + width_of(said) {
			from = mark - width_of(said)
		}
	}
	put(s, x + from, y, said, lit, x + width)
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

// Hint is a key and what it does, at the right end of the prompt.
@(private)
Hint :: struct {
	key:  Key,
	does: string,
}

// hints_now is what is worth pressing, or knowing, with the prompt as it is.
@(private)
hints_now :: proc(app: ^App) -> (keys: []Hint, words: string) {
	hints := make([dynamic]Hint, context.temp_allocator)
	offer :: proc(app: ^App, hints: ^[dynamic]Hint, action: Action, does: string) {
		if chords := app.keys.actions[action]; len(chords) > 0 {
			append(hints, Hint{chords[0], does})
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
		offer(app, &hints, .Next_Effort, "to change thinking effort")
	case:
		return nil, "/ for commands"
	}
	return hints[:], ""
}

// draw_prompt is what is typed, `most` rows of it at once.
@(private)
draw_prompt :: proc(app: ^App, y, width: int, rows: []Extent, most: int, tone: Color) {
	s, p := &app.screen, &app.palette
	e := &app.editor
	text := said(e)
	muted := p[.Muted]
	at := row_of(rows, e.at)
	first := clamp(at - most + 1, 0, max(len(rows) - most, 0))
	x := width_of(PROMPT)
	put(s, 0, y, PROMPT, {fg = tone})
	last := 0
	for row, i in rows[first:min(first + most, len(rows))] {
		last = put(s, x, y + i, text[row.from:row.to], {fg = p[.Foreground].fg}, width)
	}
	s.cursor_x = min(x + width_of(text[rows[at].from:e.at]), s.width - 1)
	s.cursor_y = y + at - first
	if found := suggestions(app); found.command && len(found.list) > 0 && e.at == len(text) {
		if whole := found.list[clamp(app.chosen, 0, len(found.list) - 1)].text; strings.has_prefix(whole, text) {
			last = put(s, s.cursor_x, s.cursor_y, whole[len(text):], muted, width)
		}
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
	italic := muted
	italic.italic = true
	if words != "" {
		if from := width - 1 - width_of(words); from > last + 1 {
			put(s, from, y + most - 1, words, italic)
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
		from = put(s, from, y + most - 1, chord_of(hint.key), {fg = p[.Accent].fg})
		from = put(s, from, y + most - 1, fmt.tprintf(" %s", hint.does), italic)
		append(&app.view.regions, Region{start, y + most - 1, from - start, 1, .Press, 0, hint.key})
	}
}

// draw_suggestions lists under the prompt what completes it.
@(private)
draw_suggestions :: proc(app: ^App, y, width, shown: int, found: Suggestions) {
	if shown <= 0 {
		return
	}
	s, p := &app.screen, &app.palette
	app.chosen = clamp(app.chosen, 0, len(found.list) - 1)
	first := clamp(app.chosen - shown / 2, 0, len(found.list) - shown)
	alias :: proc(item: Suggestion) -> string {
		return fmt.tprintf(" (%s)", item.alias) if item.alias != "" else ""
	}
	names, keys := 0, 0
	for item in found.list {
		names = max(names, width_of(item.text) + width_of(alias(item)))
		keys = max(keys, width_of(key_of(app, item.text)))
	}
	names = min(names, width - 8)
	right := width - 2
	about_end := right - keys - 2
	for item, i in found.list[first:][:shown] {
		chosen := first + i == app.chosen
		name, muted := Style{fg = p[.Foreground].fg}, Style{fg = p[.Muted].fg}
		if chosen {
			put(s, 0, y + i, "❯", {fg = p[.Accent].fg})
			name.fg, muted.fg = p[.Accent].fg, p[.Accent].fg
		}
		at := put(s, 2, y + i, fitted(item.text, names), name)
		put(s, at, y + i, alias(item), muted, 2 + names)
		put(s, 4 + names, y + i, fitted(item.about, max(about_end - 4 - names, 0)), muted)
		put(s, right - keys, y + i, key_of(app, item.text), muted)
		append(&app.view.regions, Region{0, y + i, width, 1, .Suggestion, first + i, {}})
	}
	if len(found.list) > shown {
		draw_bar(app, width - 1, y, shown, len(found.list), first)
	}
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
	{"/login", "Sign in to nodecode.ai in a browser"},
	{"/models", "Pick one, with an API key in the environment"},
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

// Welcome is what the conversation begins under. Its regions count their rows
// from its own first.
@(private)
Welcome :: struct {
	lines:   [dynamic]Line,
	regions: [dynamic]Region,
}

// welcome has the name and a tip, and while nothing was said what there is to
// go on with. A window with no room to spare has none.
@(private)
welcome :: proc(app: ^App, width: int) -> (w: Welcome) {
	if !app.entered || app.screen.height < ROOMY || width < 47 {
		return
	}
	context.allocator = context.temp_allocator
	p := &app.palette
	w.lines, w.regions = make([dynamic]Line), make([dynamic]Region)
	muted := Style{fg = p[.Muted].fg}

	centred :: proc(w: ^Welcome, width: int, spans: []Span) -> (x: int) {
		x = max((width - spans_width(spans)) / 2, 0)
		made := make([]Span, len(spans) + 1)
		made[0] = {strings.repeat(" ", x), {}}
		copy(made[1:], spans)
		append(&w.lines, Line{spans = made, gutter = x})
		return
	}
	version := app.version if app.version == "" || app.version[0] > '9' else fmt.tprintf("v%s", app.version)
	NAME :: "nodecode"
	side := max(len(NAME), width_of(version))
	beside := [3]Span{{}, {NAME, {fg = p[.Title].fg, bold = true}}, {version, muted}}
	along := f64(time.tick_since(app.home_since) - GLINT_BEGINS) / f64(GLINT_TAKES)
	SPAN, HALF :: 10.0, 3.5
	middle := -HALF + (1 - math.cos(math.PI * clamp(along, 0, 1))) / 2 * (SPAN + 2 * HALF)
	for row, r in LOGO {
		spans := make([dynamic]Span)
		column := 0
		for sign in row {
			// From the accent to what stands out in an answer, and lighter where
			// the light is.
			color := blend(p[.Inline_Strong].fg, p[.Accent].fg, (LOGO_WIDTH - 1 - column + r) * 100 / (LOGO_WIDTH + 1))
			if off := math.abs(f64(column) + f64(2 - r) - middle) / HALF; along > 0 && along < 1 && off < 1 {
				color = blend(p[.Title].fg, color, int((1 - off) * 100))
			}
			append(&spans, Span{fmt.tprint(sign), {fg = color, bold = true}})
			column += 1
		}
		append(&spans, Span{"   ", {}}, beside[r], Span{strings.repeat(" ", side - width_of(beside[r].text)), {}})
		x := centred(&w, width, spans[:])
		append(&w.regions, Region{x, r, LOGO_WIDTH, 1, .Glint, 0, {}})
	}
	home := at_home(app)
	first := home && (app.model == "" || app.prompts_known && len(app.prompts) == 0)
	if !first {
		append(&w.lines, Line{})
		tip := TIPS[app.tip % len(TIPS)]
		italic := muted
		italic.italic = true
		spans := make([]Span, 4)
		spans[0] = {"Tip: ", {fg = p[.Tool].fg, italic = true}}
		spans[1], spans[2], spans[3] = {tip[0], italic}, {tip[1], {fg = p[.Chrome].fg, italic = true}}, {tip[2], italic}
		if spans_width(spans) <= width {
			centred(&w, width, spans)
		}
	}
	if !home {
		return
	}

	WIDEST :: 72
	wide := min(WIDEST, width - 2)
	x := (width - wide) / 2
	put_row :: proc(w: ^Welcome, x, wide: int, target: Target, n: int, spans: ..Span) {
		made := make([]Span, len(spans) + 1)
		made[0] = {strings.repeat(" ", x), {}}
		copy(made[1:], spans)
		if target != .None {
			append(&w.regions, Region{x, len(w.lines), wide, 1, target, n, {}})
		}
		append(&w.lines, Line{spans = made, gutter = x})
	}
	name := Style{fg = p[.Accent].fg}
	if ways := ways_to_model(app); len(ways) > 0 {
		append(&w.lines, Line{})
		put_row(&w, x, wide, .None, 0, Span{"No model yet. Press a number:", {fg = p[.Title].fg, bold = true}})
		for way, i in ways {
			put_row(&w, x, wide, .Way, i, Span{fmt.tprintf("%d  ", i + 1), name}, Span{fmt.tprintf("%-10s", way.command), {fg = p[.Foreground].fg}}, Span{fitted(way.about, wide - 13), muted})
		}
	} else if first {
		menu := "/help"
		if keys := app.keys.actions[.Open_Command_Palette]; len(keys) > 0 {
			menu = chord_of(keys[0])
		}
		append(&w.lines, Line{})
		for told in ([?][2]string {
			{"Ask", "in your own words; @ names a file"},
			{"/", fmt.tprintf("lists the commands; %s has them with the rest", menu)},
			{"/undo", "rewinds a turn, files too; Nodecode acts without asking"},
		}) {
			put_row(&w, x, wide, .None, 0, Span{fmt.tprintf("%-7s", told[0]), name}, Span{fitted(told[1], wide - 7), muted})
		}
	}
	if len(app.recent) > 0 {
		append(&w.lines, Line{})
		put_row(&w, x, wide, .None, 0, Span{"Recent sessions", {fg = p[.Accent].fg, bold = true}})
		for past, i in app.recent {
			told, style := age_of(past.at), muted
			if past.state != .Done {
				about := STATES[past.state]
				told, style = fmt.tprintf("%s %s", about.mark, about.word), {fg = p[about.tone].fg}
			}
			title := fitted(past.title, wide - 3 - width_of(told))
			put_row(&w, x, wide, .Recent, i, Span{"• ", muted}, Span{title, {fg = p[.Foreground].fg}}, Span{strings.repeat(" ", wide - 2 - width_of(title) - width_of(told)), {}}, Span{told, style})
		}
	}
	append(&w.lines, Line{})
	cells, generations := fmt.tprintf("%d cells", app.cells), fmt.tprintf("%d generations", app.generations)
	facts := make([]Span, 3)
	facts[0], facts[1], facts[2] = {cells, muted}, {" · ", muted}, {generations, muted}
	at := len(w.lines)
	from := centred(&w, width, facts)
	append(&w.regions, Region{from, at, len(cells), 1, .Fact, 0, {}}, Region{from + len(cells) + 3, at, len(generations), 1, .Fact, 1, {}})
	return
}
