package tui

import "../gateway"
import "../home"
import "core:fmt"
import "core:math"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// What a click does, where it is no more than a row of something.
@(private)
Target :: enum {
	None,
	Suggestion,
	Dialog_Row,
	Press,
	Models,
	Effort,
	Sessions,
	Scrollbar,
	Gateway,
	Pinned,
	// The word on a code block that copies it.
	Copy,
	// One of the last sessions, on the first screen.
	Recent,
	Menu,
	Question,
	Glint,
	Fact,
	// A way to a model.
	Way,
	// The panel's: a step of the plan, and a file that was changed.
	Plan,
	Changed,
	Tab,
	// One of a setting's.
	Option,
}

@(private)
Region :: struct {
	x, y, width, height: int,
	target:              Target,
	n:                   int,
	key:                 Key,
}

@(private)
Spot :: struct {
	// A line of the transcript, and a column.
	line, column: int,
}

// View is where things stand, as last drawn.
View :: struct {
	// The transcript's place, and how many lines it has.
	x, y, width, height, total: int,
	first:                      int,
	draft_width:                int,
	// The column of the turn's key to stop it, or -1.
	stop:                       int,
	regions:                    [dynamic]Region,

	// The mouse went down at `from`, and is or was at `to`.
	pressed, selected:          bool,
	from, to:                   Spot,
	bar:                        bool,

	// Where /find has its look, which of them it stands on, and the line the
	// search goes up from.
	found:                      [dynamic]Place,
	at_found, sought:           int,
}

// The signs a running turn moves through, a step each SPIN, and what it is at.
@(private)
Mark :: struct {
	verb:   string,
	frames: []string,
}

@(private)
MARKS := []Mark {
	{"waiting on the model", {"⠐⠂", "⠐⠂", "⠐⠂", "⠐⠂", "⠂⠐", "⠂⠐", "⠂⠐", "⠂⠐"}},
	{"thinking", {"⠜⠀", "⠘⠠", "⠊⠠", "⠂⠨", "⠢⠈", "⠠⠊", "⠡⠂", "⠁⠆", "⠁⠔", "⠀⠕", "⠄⠑", "⠔⠁"}},
	{"streaming", {"⠑⠔", "⠊⠢", "⠔⠑", "⠢⠊"}},
	{"evaluating", {"⠇⠸", "⠇⠸", "⠸⠇", "⠐⠂", "⠐⠂", "⠐⠂"}},
	// What else is said of it, a retry for one.
	{"", {"⠸⠇", "⠺⠗", "⠿⠿", "⠺⠗"}},
}

// A turn that waits for the person stands still.
@(private)
WAITS := Mark{"", {"? "}}

// Below this many rows there is no footer, and the composer is one line.
@(private)
ROOMY :: 12
// From this many on there is room to spare.
@(private)
AIRY :: 24
// And from this many columns, room beside a list.
@(private)
WIDE :: 100
// How many rows a list has at least that has one of it beside it.
@(private)
PREVIEWED :: 20

@(private)
draw :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, &app.view
	clear(&v.regions)
	clear_screen(s, p[.Background].bg)
	defer if len(app.tags) > 0 {
		draw_tags(app)
	}
	width, height := s.width, s.height
	roomy := height >= ROOMY
	margin := 2 if width >= 24 else 0
	panel := has_panel(app)
	x, inner := margin, width - 2 * margin - (PANEL if panel else 0)

	header, top := 1 if roomy else 0, 3 if roomy else 1
	draw_header(app, x + 1, header, inner - 1)

	bottom := height - 3 if roomy else max(height - 2, 1)
	if roomy {
		draw_footer(app, x + 1, height - 2, inner - 1)
		if app.status != "" {
			put(s, x + 1, height - 3, fitted(app.status, inner - 2), p[.Muted])
		}
	}
	end: int
	if at_home(app) && app.dialog.kind == .None {
		draw_home(app)
		return
	}
	if is_sheet(app.dialog.kind) {
		end = bottom
	} else if app.dialog.kind == .Find {
		seek(app, inner)
		end = draw_find(app, bottom, roomy)
	} else if app.dialog.kind != .None {
		end = draw_dialog(app, top, bottom, roomy)
	} else {
		if roomy {
			bottom = draw_suggestions(app, x, top, inner, bottom)
		}
		end = draw_composer(app, x, top, inner, bottom, roomy)
	}
	if at_home(app) && !is_sheet(app.dialog.kind) {
		if end > 8 {
			draw_logo(app, (end - 3) / 2)
		}
		return
	}
	if panel {
		draw_panel(app, width - PANEL, end if app.dialog.kind != .None && !is_sheet(app.dialog.kind) else height - 3)
	} else if app.plan.shown && end - top > ROOMY {
		end -= 1
		draw_plan_line(app, x + 1, end, inner - 2)
	}
	draw_transcript(app, x, top, inner, max(end - top - (1 if roomy else 0), 1))
	if is_sheet(app.dialog.kind) {
		draw_sheet(app)
	}
}

@(private)
draw_header :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	if len(app.rows) == 0 {
		return
	}
	parts := make([dynamic]Span, context.temp_allocator)
	muted := p[.Muted]
	if has_panel(app) {
		// It says how full the context is.
	} else if app.window > 0 {
		full := muted
		near, past := app.tokens * 100 >= app.window * 75, app.tokens * 100 >= app.window * 85
		if past {
			full = p[.Danger]
		} else if near {
			full = p[.Warn]
		}
		tenths := min((app.tokens * 1000 + app.window / 2) / app.window, 9999)
		append(&parts, Span{fmt.tprintf("%d.%d%%/%s", tenths / 10, tenths % 10, short_count(app.window)), full})
		if near {
			append(&parts, Span{"evicts next request" if past else fmt.tprintf("evicts at %s", short_count(app.window * 85 / 100)), full})
		}
	} else if app.tokens > 0 {
		append(&parts, Span{fmt.tprintf("ctx %s", short_count(app.tokens)), muted})
	}
	u := app.usage
	input := u.input + u.cache_read + u.cache_write
	switch {
	case input == 0 || has_panel(app) && !app.developer:
	case app.developer:
		append(&parts, Span{fmt.tprintf("↑ %s%s", short_count(input - u.cache_read), fmt.tprintf(" (cache %s)", hit_rate(u)) if u.cache_read > 0 else ""), muted}, Span{fmt.tprintf("↓ %s", short_count(u.output)), muted})
	case u.cache_read > 0:
		append(&parts, Span{fmt.tprintf("cache %s", hit_rate(u)), muted})
	}
	wide := 0
	for part, i in parts {
		wide += width_of(part.text) + (3 if i > 0 else 0)
	}
	if width - wide - 2 < 8 {
		clear(&parts)
		wide = 0
	}
	at := x + width - wide
	for part, i in parts {
		if i > 0 {
			at = put(s, at, y, " · ", muted)
		}
		at = put(s, at, y, part.text, part.style)
	}
	room := width - wide - 2
	title := app.title
	if app.developer {
		title = fmt.tprintf("%s · %s", title, app.session) if title != "" else app.session
	}
	put(s, x, y, fitted(title, room), p[.Session_Title])
}

// hit_rate is the share of what was sent that the provider had kept, finer
// where it nears the whole.
@(private)
hit_rate :: proc(u: Usage) -> string {
	all := u.input + u.cache_read + u.cache_write
	hundredths := min((u.cache_read * 10000 + all / 2) / max(all, 1), 10000)
	tenths := (hundredths + 5) / 10
	if tenths >= 990 {
		return fmt.tprintf("%d.%02d%%", hundredths / 100, hundredths % 100)
	}
	return fmt.tprintf("%d.%d%%", tenths / 10, tenths % 10)
}

@(private)
short_count :: proc(n: int) -> string {
	unit, sign := 1000, "k"
	if n < 1000 {
		return fmt.tprint(n)
	} else if n >= 999_950 {
		unit, sign = 1_000_000, "M"
	}
	tenths := (n * 10 + unit / 2) / unit
	return fmt.tprintf("%d.%d%s", tenths / 10, tenths % 10, sign) if tenths % 10 > 0 else fmt.tprintf("%d%s", tenths / 10, sign)
}

@(private)
draw_footer :: proc(app: ^App, x, y, width: int) {
	s, p := &app.screen, &app.palette
	muted := p[.Muted]
	if app.lost {
		put(s, x, y, "disconnected", p[.Danger])
		return
	}
	at := x
	region :: proc(app: ^App, from, to, y: int, target: Target) {
		append(&app.view.regions, Region{x = from, y = y, width = to - from, height = 1, target = target})
	}
	at = put(s, x, y, "← sessions", muted, x + width)
	region(app, x, at, y, .Sessions)
	at = put(s, at, y, " · ", muted, x + width)
	from := at
	if menu := app.keys.actions[.Open_Command_Palette]; len(menu) > 0 {
		at = put(s, at, y, fmt.tprintf("%s menu", chord_of(menu[0])), muted, x + width)
	} else {
		at = put(s, at, y, "/ commands", muted, x + width)
	}
	region(app, from, at, y, .Menu)
	if running := app.elsewhere + (1 if app.busy else 0); running > 0 {
		at = put(s, at, y, fmt.tprintf(" · %d running", running), muted, x + width)
	}
	if waits := len(app.questions); waits > 0 {
		at = put(s, at, y, " · ", muted, x + width)
		from = at
		at = put(s, at, y, fmt.tprintf("? %d need%s you", waits, "s" if waits == 1 else ""), p[.User], x + width)
		region(app, from, at, y, .Question)
	}

	GATEWAY :: "Gateway"
	linked := muted
	linked.link = link_to(fmt.tprintf("file://%s", app.where_))
	profile := fmt.tprintf("%s · ", profile_of(app))
	folder := short_path(app.where_)
	branch := fmt.tprintf(":%s", fitted(app.branch, 24)) if app.branch != "" else ""
	right := x + width - len(GATEWAY)
	if right < at + 2 {
		return
	}
	put(s, right, y, GATEWAY, p[.Success])
	region(app, right, x + width, y, .Gateway)
	place := width_of(folder) + width_of(branch)
	if right - 3 - width_of(profile) - place < at + 2 {
		profile = ""
	}
	if right - 3 - place < at + 2 {
		folder = folder[strings.last_index_byte(folder, '/') + 1:]
		place = width_of(folder) + width_of(branch)
	}
	if start := right - 3 - width_of(profile) - place; start >= at + 2 {
		start = put(s, start, y, profile, muted)
		start = put(s, start, y, folder, linked)
		start = put(s, start, y, branch, muted)
		put(s, start, y, " · ", muted)
	}
}

@(private)
profile_of :: proc(app: ^App) -> string {
	name := home.name_of(app.home.root)
	return name if name != "" else short_path(app.home.root)
}

// turn_lines are what stands under the transcript: the turn that runs, or how
// the last one ended badly, and the prompts that wait for it.
@(private)
turn_lines :: proc(app: ^App, width: int) -> []Line {
	context.allocator = context.temp_allocator
	p := &app.palette
	muted := p[.Muted]
	lines := make([dynamic]Line)
	now := time.tick_now()
	app.view.stop = -1
	bar := make([dynamic]Span)
	if !app.busy {
		return nil
	}
	{
		mark := &MARKS[0]
		verb := app.activity
		for &known in MARKS {
			if known.verb == verb || known.verb == "" {
				mark = &known
				break
			}
		}
		if app.stopping {
			verb = "stopping…"
		} else if verb == "" {
			mark, verb = &MARKS[0], MARKS[0].verb
		}
		spent := worked(app, now)
		waits := app.waits_since != {} && !app.stopping
		if waits {
			mark, verb = &WAITS, "waiting for you"
		}
		tail := make([dynamic]string)
		append(&tail, fmt.tprintf(" · %s%s", "paused at " if waits else "", span_of(spent)))
		if quiet := time.tick_diff(app.heard, now); quiet > 5 * time.Second && verb != "evaluating" && !app.stopping && !waits {
			append(&tail, fmt.tprintf(" · quiet %ds", int(time.duration_seconds(quiet))))
		}
		if app.developer {
			u := Usage{app.usage.input - app.before.input, app.usage.output - app.before.output, app.usage.cache_read - app.before.cache_read, app.usage.cache_write - app.before.cache_write}
			if input := u.input + u.cache_read + u.cache_write; input > 0 {
				append(&tail, fmt.tprintf(" · ↑%s c%s ↓%s", short_count(input), hit_rate(u), short_count(u.output)))
			}
		}
		said := strings.concatenate(tail[:])
		full := ""
		if app.window > 0 && app.tokens * 100 >= app.window * 75 {
			full = fmt.tprintf(" · ctx %d%%", app.tokens * 100 / app.window)
		}
		STOP :: 13
		stop := !app.stopping && app.dialog.kind == .None && app.running != ""
		append(&bar, Span{mark.frames[max(int(spent / SPIN), 0) % len(mark.frames)], p[.Foreground]}, Span{" ", {}})
		append(&bar, Span{fitted(verb, max(width - 4 - width_of(said) - width_of(full) - (STOP if stop else 0), 8)), p[.Foreground]}, Span{said, muted})
		append(&bar, Span{full, p[.Danger if app.tokens * 100 >= app.window * 90 else .Warn]})
		if at := spans_width(bar[:]); stop && at + STOP <= width {
			append(&bar, Span{"   ", {}}, Span{" esc ", p[.Key_Chip]}, Span{" stop", muted})
			app.view.stop = at + 3
		}
	}
	append(&lines, Line{spans = bar[:]})
	if !app.developer {
		// What it thought last, once that is whole.
		#reverse for row in app.rows {
			if row.kind == .User {
				break
			}
			if row.kind != .Thought {
				continue
			}
			thought := strings.trim_space(strings.to_string(row.text))
			if row.live && row.took == 0 {
				cut := strings.last_index(thought, "\n\n")
				if cut < 0 {
					continue
				}
				thought = thought[:cut]
			}
			if at := strings.last_index(thought, "\n\n"); at >= 0 {
				thought = thought[at + 2:]
			}
			style := muted
			style.italic = true
			append(&lines, ..wrap(inline(thought, style, p), width - 1, one("   ", {}), one("   ", {})))
			break
		}
	}
	MOST :: 5
	next := true
	for queued in app.queue {
		first, rest := with(one("   ", {}), {"⌎ ", muted}), one("     ", {})
		made := wrap(one(tabs(strings.trim_space(queued.text)), muted), width - 1, first, rest)
		if len(made) > MOST {
			cut := fmt.tprintf("[%d lines omitted]", len(made) - MOST + 1)
			made = made[:MOST]
			made[MOST - 1] = {spans = with(rest, {cut, muted})}
		}
		if next {
			last := &made[len(made) - 1]
			tail := "  — steers when the call is over" if queued.steer else "  — esc dispatches now"
			if spans_width(last.spans) + width_of(tail) < width {
				last.spans = with(last.spans, {tail, muted})
			}
		}
		next = false
		append(&lines, ..made)
	}
	if len(app.queue) > 0 {
		append(&lines, Line{spans = one("     up edits the last queued prompt", muted)})
	}
	return lines[:]
}

// chip is a key that can be clicked, and what it does.
@(private)
chip :: proc(app: ^App, x, y: int, key: Key, does: string) -> int {
	s, p := &app.screen, &app.palette
	at := put(s, x, y, fmt.tprintf(" %s ", chord_of(key)), p[.Key_Chip])
	at = put(s, at, y, fmt.tprintf(" %s", does), p[.Muted])
	append(&app.view.regions, Region{x, y, at - x, 1, .Press, 0, key})
	return at + 2
}

@(private)
placed_all :: proc(app: ^App, width: int) -> (placed: []Placed, total: int) {
	app.expand = key_of(app, "/details")
	placed, total = lay_out(&app.transcript, width, app.busy)
	if lines := turn_lines(app, width); len(lines) > 0 {
		with_turn := make([]Placed, len(placed) + 1, context.temp_allocator)
		copy(with_turn, placed)
		total += 1 if total > 0 else 0
		with_turn[len(placed)] = {lines = lines, y = total}
		return with_turn, total + len(lines)
	} else if total > 0 {
		// A row of rest, so that the end moves less when a turn begins.
		total += 1
	}
	return
}

@(private)
draw_line :: proc(app: ^App, line: Line, x, y, width: int) {
	s := &app.screen
	if line.bg.set {
		fill(s, x + line.from, y, width - line.from - (1 if line.from > 0 else 0), 1, line.bg)
	}
	at := x
	for span in line.spans {
		at = put(s, at, y, span.text, span.style, x + width)
	}
	if line.aside != "" {
		put(s, x + width - 1 - width_of(line.aside), y, line.aside, app.palette[.Muted])
	}
}

@(private)
draw_transcript :: proc(app: ^App, x, y, width, height: int) {
	s, p, v := &app.screen, &app.palette, &app.view
	placed, total := placed_all(app, width)
	v.total = total
	v.x, v.y, v.width, v.height = x, y, width, height
	last := max(total - height, 0)
	if app.follow || app.top > last {
		app.top = last
	}
	v.first = app.top
	if len(app.rows) == 0 && app.entered && !app.busy {
		return
	}
	for part in placed {
		if part.y + len(part.lines) <= app.top || part.y >= app.top + height {
			continue
		}
		for text_line, i in part.lines {
			row := part.y + i - app.top
			if row < 0 || row >= height {
				continue
			}
			draw_line(app, text_line, x, y + row, width)
			if text_line.source != "" {
				wide := width_of(text_line.aside)
				append(&v.regions, Region{x + width - 1 - wide, y + row, wide, 1, .Copy, part.y + i, {}})
			}
			if part.row == nil && i == 0 && v.stop >= 0 {
				append(&v.regions, Region{x + v.stop, y + row, 10, 1, .Press, 0, {code = .Escape}})
			}
		}
	}
	if v.selected {
		from, to := ordered(v.from, v.to)
		for row in 0 ..< height {
			at := row + app.top
			if at < from.line || at > to.line {
				continue
			}
			for column in (from.column if at == from.line else 0) ..< (to.column if at == to.line else width) {
				if column < width {
					cell := &s.cells[(y + row) * s.width + x + column]
					cell.style.fg, cell.style.bg = p[.Selection].fg, p[.Selection].bg
				}
			}
		}
	} else if app.dialog.kind == .Find {
		draw_found(app)
	} else {
		draw_pinned(app, placed, x, y, width, height)
	}
	if total > height {
		bar := min(x + width + 1, s.width - 1)
		size := max(height * height / total, 1)
		at := (height - size) * app.top / max(last, 1)
		for row in at ..< at + size {
			put(s, bar, y + row, "▐", {fg = p[.Muted].fg})
		}
		append(&v.regions, Region{bar, y, 1, height, .Scrollbar, 0, {}})
		draw_landmarks(app, placed, bar, y, height, total, at, size)
	}
}

// draw_landmarks puts on the scroll bar where the prompts, the changes and the
// failures are. A click on one goes to it. Prompts so many that they would be
// most of the bar are left out.
@(private)
draw_landmarks :: proc(app: ^App, placed: []Placed, x, y, height, total, thumb, size: int) {
	// What is gone to stands below the prompt that is pinned.
	s, p := &app.screen, &app.palette
	shown := make([]Landmark, height, context.temp_allocator)
	line := make([]int, height, context.temp_allocator)
	below := min(6, height / 3)
	prompts := 0
	for part in placed {
		prompts += int(part.mark == .Prompt)
	}
	for part in placed {
		if part.mark == .Prompt && prompts * 3 > height {
			continue
		}
		if row := min(part.at * height / total, height - 1); part.mark > shown[row] {
			shown[row], line[row] = part.mark, part.at
		}
	}
	SIGNS := [Landmark]string{.None = "", .Prompt = "›", .Change = "±", .Failure = "!"}
	tones := [Landmark]Tone{.None = .Muted, .Prompt = .Chrome, .Change = .Added, .Failure = .Danger}
	for mark, row in shown {
		if mark == .None {
			continue
		}
		inside := row >= thumb && row < thumb + size
		put(s, x, y + row, SIGNS[mark], {fg = p[tones[mark]].fg, bg = p[.Selection].bg if inside else Color{}, bold = true})
		append(&app.view.regions, Region{x, y + row, 1, 1, .Pinned, line[row] if mark == .Prompt else max(line[row] - below, 0), {}})
	}
}

// draw_pinned keeps the prompt on the screen whose answer is being read, and
// under it the headings above what is read. It
// lets go once the next prompt comes up to it.
@(private)
draw_pinned :: proc(app: ^App, placed: []Placed, x, y, width, height: int) {
	MOST :: 3
	s, p := &app.screen, &app.palette
	prompt: ^Placed
	next := max(int)
	for &part in placed {
		if part.row == nil || part.row.kind != .User {
			continue
		}
		if part.y >= app.top {
			next = part.y
			break
		}
		prompt = &part
	}
	if prompt == nil || height < 10 {
		return
	}
	lines := make([dynamic]Line, context.temp_allocator)
	append(&lines, ..prompt.lines)
	if cut := len(prompt.lines) - 2 - MOST; cut > 0 {
		resize_dynamic_array(&lines, 1 + MOST)
		lines[MOST] = {bg = prompt.lines[0].bg, spans = one(fmt.tprintf(" [+%d lines omitted]", cut + 1), p[.Muted])}
		append(&lines, prompt.lines[0])
	}
	if next <= app.top + len(lines) + 1 {
		return
	}
	for text_line, i in lines {
		fill(s, x, y + i, width, 1, p[.Background].bg)
		draw_line(app, text_line, x, y + i, width)
	}
	// The row under it hides what is there: that line's heading may stand on it.
	under := y + len(lines)
	fill(s, x, under, width, 1, p[.Background].bg)
	append(&app.view.regions, Region{x, y, width, len(lines) + 1, .Pinned, prompt.y, {}})
	if path := headings_at(placed, app.top + len(lines)); len(path) > 0 {
		at := x + INDENT
		end := x + width - 1
		last := path[len(path) - 1]
		for above in path[:len(path) - 1] {
			// Those above it go first where there is no room.
			if at + width_of(above.title) + 3 + width_of(last.title) > end {
				continue
			}
			at = put(s, put(s, at, under, above.title, p[.Muted]), under, " › ", p[.Rule])
		}
		put(s, at, under, fitted(last.title, end - at), p[.Subheading])
		append(&app.view.regions, Region{x, under, width, 1, .Pinned, max(last.y - len(lines), 0), {}})
	}
}

@(private)
Heading :: struct {
	title:   string,
	rank, y: int,
}

// headings_at is the heading a line of an answer stands under, and those that
// one stands under, the highest first.
@(private)
headings_at :: proc(placed: []Placed, at: int) -> []Heading {
	path := make([dynamic]Heading, context.temp_allocator)
	for part in placed {
		if at < part.y || at >= part.y + len(part.lines) || part.row == nil || part.row.kind != .Answer {
			continue
		}
		for text_line, i in part.lines[:at - part.y + 1] {
			if text_line.rank == 0 {
				continue
			}
			for len(path) > 0 && path[len(path) - 1].rank >= text_line.rank {
				pop(&path)
			}
			append(&path, Heading{text_line.title, text_line.rank, part.y + i})
		}
	}
	return path[:]
}

@(private)
LOGO := [3]string{"▄  ▄  ▄▄▄", "█▀▄█ █   ", "▀  ▀  ▀▀▀"}
// The light that runs once over it.
@(private)
GLINT_BEGINS :: 150 * time.Millisecond
@(private)
GLINT_TAKES :: 550 * time.Millisecond

@(private)
glinting :: proc(app: ^App) -> bool {
	return app.entered && len(app.rows) == 0 && app.dialog.kind == .None && time.tick_since(app.home_since) < GLINT_BEGINS + GLINT_TAKES + 2 * FRAME
}

@(private)
at_home :: proc(app: ^App) -> bool {
	return app.entered && len(app.rows) == 0 && !app.busy && app.screen.height >= ROOMY && app.screen.width >= 48
}

// draw_home is the screen of a session nothing was said in: the composer in the
// middle, and under it what there is to go on with.
@(private)
draw_home :: proc(app: ^App) {
	WIDEST :: 76
	s := &app.screen
	airy := s.height >= AIRY
	width := min(WIDEST, s.width - 8)
	x := (s.width - width) / 2

	// The suggestions take the place of what is under the composer.
	bottom := s.height / 2 + (1 if airy else 2)
	end := bottom
	if found := suggestions(app); len(found.list) > 0 {
		end = draw_suggestions(app, x, 0, width, min(bottom + min(len(found.list), SUGGESTED) + 1, s.height - 2))
	} else {
		draw_under(app, x, bottom + 1, width, s.height - 3)
	}
	top := draw_composer(app, x, 0, width, end, true)
	if y := top - (5 if airy else 4); y >= 0 {
		draw_logo(app, y)
	}
}

@(private)
draw_logo :: proc(app: ^App, y: int) {
	RAMP := [4]Color{{242, 87, 15, true}, {250, 139, 62, true}, {255, 171, 104, true}, {255, 210, 171, true}}
	s, p := &app.screen, &app.palette
	left := max((s.width - 9) / 2, 0)
	along := f64(time.tick_since(app.home_since) - GLINT_BEGINS) / f64(GLINT_TAKES)
	SPAN, HALF :: 10.0, 3.5
	centre := -HALF + (1 - math.cos(math.PI * clamp(along, 0, 1))) / 2 * (SPAN + 2 * HALF)
	for row, r in LOGO {
		column := 0
		for sign in row {
			style := p[.Title]
			if off := math.abs(f64(column) + f64(2 - r) - centre) / HALF; along > 0 && along < 1 && off < 1 && s.profile != .None {
				style.fg = RAMP[min(int((1 - off) * len(RAMP)), len(RAMP) - 1)]
			}
			put(s, left + column, y + r, fmt.tprint(sign), style)
			column += 1
		}
	}
	append(&app.view.regions, Region{left, y, 9, 3, .Glint, 0, {}})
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

// draw_first is the first screen's guide: the ways to a model, or what is worth
// knowing before the first prompt of this home. It answers the row under it.
@(private)
draw_first :: proc(app: ^App, x, y, width, last: int) -> int {
	s, p := &app.screen, &app.palette
	y, muted := y, p[.Muted]
	end := x + width
	if ways := ways_to_model(app); len(ways) > 0 {
		if y + len(ways) + 1 > last {
			return y
		}
		put(s, x + 3, y, "No model yet. Press a number:", p[.Title], end)
		for way, i in ways {
			y += 1
			at := put(s, x + 3, y, fmt.tprintf(" %d ", i + 1), p[.Key_Chip])
			put(s, at + 2, y, way.command, p[.Chrome])
			put(s, at + 11, y, fitted(way.about, end - at - 11), muted)
			append(&app.view.regions, Region{x, y, width, 1, .Way, i, {}})
		}
		return y + 2
	}
	menu := "/help"
	if keys := app.keys.actions[.Open_Command_Palette]; len(keys) > 0 {
		menu = chord_of(keys[0])
	}
	told := [?][2]string {
		{"Ask", "in your own words; @ names a file"},
		{"/", fmt.tprintf("lists the commands; %s has them with the rest", menu)},
		{"/undo", "rewinds a turn, files too; Nodecode acts without asking"},
	}
	if y + len(told) > last {
		return y
	}
	for row in told {
		put(s, x + 3, y, row[0], p[.Chrome])
		put(s, x + 10, y, fitted(row[1], end - x - 10), muted)
		y += 1
	}
	return y + 1
}

// draw_under lists the sessions to go on with, a tip, and what this home has.
@(private)
draw_under :: proc(app: ^App, x, y, width, last: int) {
	s, p := &app.screen, &app.palette
	y, muted := y, p[.Muted]
	first := app.model == "" || app.prompts_known && len(app.prompts) == 0
	if first {
		y = draw_first(app, x, y, width, last)
	}
	if len(app.recent) > 0 && y + len(app.recent) < last {
		put(s, x + 3, y, "Continue", muted)
		for past, i in app.recent {
			y += 1
			said, style := age_of(past.at), muted
			if past.state != .Done {
				about := STATES[past.state]
				said, style = fmt.tprintf("%s %s", about.mark, about.word), p[about.tone]
			}
			right := x + width - 3 - width_of(said)
			put(s, x + 3, y, fitted(past.title, right - x - 5), p[.Chrome])
			put(s, right, y, said, style)
			append(&app.view.regions, Region{x, y, width, 1, .Recent, i, {}})
		}
		y += 2
	}

	// What is typed of a tip stands out.
	TIPS := [][3]string {
		{"Try \"", "you can't read PDFs. teach yourself.", "\""},
		{"Type ", "/", " to browse commands; /help shows shortcuts."},
		{"", "/generations", " restores any earlier self."},
		{"", "/tree", " rewinds to any turn, or continues from it."},
		{"", "/think", " sets how hard the model reasons."},
	}
	if y > last {
		return
	}
	at := 0
	if !first {
		tip := TIPS[0 if app.generations == 0 else 1 + app.tip % (len(TIPS) - 1)]
		at = put(s, x + 3, y, "Tip ", p[.Tool])
		at = put(s, at, y, tip[0], muted)
		at = put(s, at, y, tip[1], p[.Chrome])
		put(s, at, y, tip[2], muted)
		y += 1
	}

	if y > last {
		return
	}
	at = x + 3
	facts := [3]string{fmt.tprintf("%d cells", app.cells), fmt.tprintf("%d generations", app.generations), app.version if app.version == "" || app.version[0] > '9' else fmt.tprintf("v%s", app.version)}
	for fact, i in facts {
		if fact == "" {
			continue
		}
		if i > 0 {
			at = put(s, at, y, " · ", muted)
		}
		from := at
		at = put(s, at, y, fact, muted)
		if i < 2 {
			append(&app.view.regions, Region{from, y, at - from, 1, .Fact, i, {}})
		}
	}
}

// NO_KEYS is /models where no provider has a key.
@(private)
NO_KEYS :: "No key found. Set ANTHROPIC_API_KEY or another's, then start again"

@(private)
SUGGESTED :: 8

// composer_most is how many rows the composer grows to.
@(private)
composer_most :: proc(s: ^Screen) -> int {
	return clamp(s.height * 3 / 10, 5, max(s.height - 10, 5))
}

// said_now is what the empty composer says: the last thing done, what waits, or
// what it is there for.
@(private)
said_now :: proc(app: ^App) -> (text: string, bad: bool) {
	switch {
	case len(app.tags) > 0:
		return "Type a letter; any other key goes back", false
	case app.toast != "":
		return app.toast, app.toast_bad
	case len(app.questions) > 0:
		return "a question waits: /questions", false
	case len(app.queue) > 0:
		return fmt.tprintf("Queued (%d waiting)", len(app.queue)), false
	case len(ways_to_model(app)) > 0:
		return "It needs a model first", false
	case app.busy:
		return "Steer it, or / for commands", false
	case len(app.rows) > 0:
		if again := chord_for(&app.keys, .Retry); again != "" && app.rows[len(app.rows) - 1].kind == .Ended {
			return fmt.tprintf("Reply, or / for commands; %s asks again", titled(again)), false
		}
		return "Reply, or / for commands", false
	}
	return "Ask anything, or / for commands", false
}

// draw_composer draws up from the bottom, and answers its first row.
@(private)
draw_composer :: proc(app: ^App, x, top, width, bottom: int, roomy: bool) -> int {
	s, p := &app.screen, &app.palette
	e := &app.editor
	text := said(e)
	steers := app.running != "" && len(text) > 0
	box := p[.Composer_Steer if steers else .Composer]
	pad := 1 if roomy else 0
	// Under the text: a row of rest where there is room, then who answers.
	under := 0 if !roomy else 2 if s.height >= AIRY else 1
	inner := max(width - 6, 4)
	app.view.draft_width = inner
	rows := flow(text, inner)
	at := row_of(rows, e.at)
	most := composer_most(s) if roomy else 1
	shown := min(len(rows), most)
	first := clamp(at - shown + 1, 0, len(rows) - shown)
	// What is said stands in the empty box's place; under a draft only what
	// is not to be missed does.
	now, bad := said_now(app)
	says: []Line
	if len(text) == 0 {
		shown = 0
	}
	if len(text) == 0 || roomy && app.toast != "" && app.toast_held {
		context.allocator = context.temp_allocator
		says = wrap(one(tabs(now), p[.Danger if bad else .Muted]), inner)
		says = says[:min(len(says), max(most - shown, 1))]
	}
	y := bottom - shown - len(says) - pad - under
	fill(s, x, y, width, bottom - y, box.bg)
	for row, i in rows[first:first + shown] {
		put(s, x + 3, y + pad + i, text[row.from:row.to], box, x + width)
	}
	for said_line, i in says {
		put(s, x + 3, y + pad + shown + i, plain_text(said_line), p[.Danger if bad else .Muted], x + width)
	}
	if roomy {
		draw_model(app, x + 3, bottom - 1, inner, len(rows) - first - shown if len(text) > 0 else 0)
	}
	if len(text) > 0 && roomy {
		if steers {
			submit, queue := app.keys.actions[.Submit], app.keys.actions[.Submit_Turn_Queue]
			wide :: proc(key: []Key, does: string) -> int {
				return width_of(chord_of(key[0])) + 3 + len(does) if len(key) > 0 else 0
			}
			keys := x + width - 2 - wide(submit, "steer") - 2 - wide(queue, "queue")
			if len(submit) > 0 {
				keys = chip(app, keys, bottom - 1, submit[0], "steer")
			}
			if len(queue) > 0 {
				chip(app, keys, bottom - 1, queue[0], "queue")
			}
		}
		if first > 0 {
			put(s, x + 3, y, fmt.tprintf("+%d lines above", first), p[.Muted])
		}
	}
	for row in y ..< bottom {
		put(s, x, row, "▌", {fg = p[.Tool if steers else .User].fg, bg = box.bg})
	}
	s.cursor_x = min(x + 3 + width_of(text[rows[at].from:e.at]), s.width - 1)
	s.cursor_y = y + pad + at - first
	if found := suggestions(app); found.command && len(found.list) > 0 && e.at == len(text) {
		if whole := found.list[clamp(app.chosen, 0, len(found.list) - 1)].text; strings.has_prefix(whole, text) {
			put(s, s.cursor_x, s.cursor_y, whole[len(text):], {fg = p[.Muted].fg}, x + width)
		}
	}
	return y
}

// draw_model says who answers and how hard it thinks, or how much of the draft
// is out of sight.
@(private)
draw_model :: proc(app: ^App, x, y, width, hidden: int) {
	s, p := &app.screen, &app.palette
	if hidden > 0 {
		put(s, x, y, fmt.tprintf("+%d lines below", hidden), p[.Muted])
		return
	}
	end := x + width
	if app.model == "" {
		at := put(s, x, y, "no model; /models", p[.Warn], end)
		append(&app.view.regions, Region{x, y, at - x, 1, .Models, 0, {}})
		return
	}
	at := x
	if app.effort != "" {
		at = put(s, at, y, app.effort, {fg = p[.User].fg}, end)
		append(&app.view.regions, Region{x, y, at - x, 1, .Effort, 0, {}})
		at = put(s, at, y, " · ", {fg = p[.Muted].fg}, end)
	}
	from := at
	at = put(s, at, y, app.model, {fg = p[.Foreground].fg, bold = true}, end)
	if !strings.has_prefix(app.model, app.provider) {
		at = put(s, at, y, fmt.tprintf(" %s", app.provider), {fg = p[.Muted].fg}, end)
	}
	append(&app.view.regions, Region{from, y, at - from, 1, .Models, 0, {}})
}

// draw_suggestions stands under the composer, which gives it the rows. It
// answers where the composer ends.
@(private)
draw_suggestions :: proc(app: ^App, x, top, width, bottom: int) -> int {
	s, p := &app.screen, &app.palette
	found := suggestions(app)
	shown := min(len(found.list), SUGGESTED, bottom - top - 6)
	if shown <= 0 {
		return bottom
	}
	app.chosen = clamp(app.chosen, 0, len(found.list) - 1)
	first := clamp(app.chosen - shown + 1, 0, len(found.list) - shown)
	y := bottom - shown - 1
	fill(s, x, y, width, shown + 1, p[.User_Block].bg)
	alias :: proc(item: Suggestion) -> string {
		return fmt.tprintf(" (%s)", item.alias) if item.alias != "" else ""
	}
	names, keys := 0, 0
	for item in found.list[first:][:shown] {
		names = max(names, width_of(item.text) + width_of(alias(item)))
		keys = max(keys, width_of(key_of(app, item.text)))
	}
	names = min(names, width - 8)
	bar := len(found.list) > shown
	right := x + width - 5
	about_end := right - keys - 2
	for item, i in found.list[first:][:shown] {
		chosen := first + i == app.chosen
		if chosen {
			fill(s, x, y + i, width, 1, p[.Selection].bg)
		}
		at := put(s, x + 3, y + i, fitted(item.text, names), {fg = p[.Type].fg})
		put(s, at, y + i, alias(item), {fg = p[.Muted].fg}, x + 3 + names)
		put(s, x + 5 + names, y + i, fitted(item.about, max(about_end - x - 5 - names, 0)), {fg = p[.Foreground if chosen else .Muted].fg})
		put(s, right - keys, y + i, key_of(app, item.text), {fg = p[.Muted].fg})
		append(&app.view.regions, Region{x, y + i, width, 1, .Suggestion, first + i, {}})
	}
	if bar {
		draw_bar(app, x + width - 3, y, shown, len(found.list), first)
	}
	return y
}

// draw_bar is a panel's scrollbar.
@(private)
draw_bar :: proc(app: ^App, x, y, height, total, first: int) {
	s, p := &app.screen, &app.palette
	size := max(height * height / total, 1)
	at := (height - size) * first / max(total - height, 1)
	fill(s, x, y, 1, height, p[.Track].bg)
	for row in at ..< at + size {
		put(s, x, y + row, "█", {fg = p[.Thumb].bg})
	}
}

// draw_dialog stands where the composer does, as wide as the screen, and
// answers its first row.
@(private)
draw_dialog :: proc(app: ^App, top, bottom: int, roomy: bool) -> int {
	s, p := &app.screen, &app.palette
	d := &app.dialog
	panel := p[.Composer].bg
	x := 4 if s.width >= 24 else 1
	right := s.width - x
	gap := 1 if roomy && bottom - top >= ROOMY else 0
	// Beside the sessions or the themes there is one of them, where both have room.
	beside_list := (d.kind == .Sessions || d.kind == .Themes) && s.width >= WIDE && gap > 0
	if beside_list {
		right = x + (right - x) * 11 / 20
	}
	width := right - x
	about := &DIALOGS[d.kind]

	lines: []string
	shown: []int
	title := d.title if d.kind == .Answer else fmt.tprintf(about.title, len(d.items)) if strings.contains(about.title, "%d") else about.title
	if d.kind == .Local {
		sync.lock(&d.local.lock)
		lines = d.local.lines[:]
		title = fmt.tprintf("! %s · %s", d.local.command, local_state(d.local))
	} else if d.kind == .Exec {
		lines = d.exec.lines
		title = fmt.tprintf("Exec %d", d.exec.id)
	} else {
		shown = fitting(d)
	}
	beside := d.beside
	defer if d.kind == .Local {
		sync.unlock(&d.local.lock)
	}
	searches := about.look != "" || d.naming != ""
	told: []Line
	if d.kind == .Context {
		told = context_lines(app, width)
	} else if d.kind == .Exec {
		beside, told = exec_told(app, width)
	} else if says := fmt.tprintf("%s/%s", app.provider, app.model) if d.kind == .Effort else fmt.tprintf("Now: %s", app.title if app.title != "" else app.session) if d.kind == .Rename else about.about; says != "" && roomy {
		told = make([]Line, 2, context.temp_allocator)
		context.allocator = context.temp_allocator
		told[0] = {spans = one(fitted(says, width), p[.Muted])}
	}
	if d.kind == .Question {
		title = fmt.tprintf("%s · %s", d.title, span_of(max(time.tick_diff(time.tick_now(), d.expires), 0)))
		if d.session != "" && d.session != app.session {
			title = fmt.tprintf("%s · session %s", title, d.session)
		}
		if d.detail != "" {
			context.allocator = context.temp_allocator
			told = wrap(one(tabs(strings.trim_space(d.detail)), p[.Foreground]), width)
			// What is to be allowed is to be read whole, as far as there is room.
			if room := max(bottom - top - 2 - 5 * gap - len(d.items), 3); len(told) > room {
				told = told[:room]
				told[room - 1] = {spans = one("… the rest does not fit here", p[.Danger])}
			}
			if gap > 0 {
				// Apart from the answers.
				apart := make([]Line, len(told) + 1)
				copy(apart, told)
				told = apart
			}
		}
	}

	// A heading takes a row above the items it is over.
	Shown :: struct {
		heading: string,
		n:       int,
	}
	list := make([dynamic]Shown, context.temp_allocator)
	d.at = clamp(d.at, 0, max(len(shown) - 1, 0))
	chosen := 0
	group := ""
	for item, i in shown {
		if over := d.items[item].group; over != group {
			group = over
			append(&list, Shown{over, i})
		}
		if i == d.at {
			chosen = len(list)
		}
		append(&list, Shown{"", i})
	}
	streams := d.kind == .Local || d.kind == .Exec
	count := len(lines) if streams else len(list)

	chrome := 2 + 4 * gap + len(told) + (1 + gap if searches else 0)
	reach := bottom - top - gap
	// How things stand is to be seen at once, where there is room.
	most := reach if d.full || d.kind == .Status else max(s.height / 2, chrome + 3)
	d.rows = clamp(min(count, most - chrome), 1, max(reach - chrome, 1))
	if d.full {
		d.rows = max(reach - chrome, 1)
	} else if beside_list {
		d.rows = clamp(PREVIEWED - chrome, d.rows, max(reach - chrome, 1))
	}
	y := max(bottom - d.rows - chrome, 0)
	fill(s, 0, y, s.width, bottom - y, panel)
	row := y + gap
	if beside_list && d.at < len(shown) {
		if d.kind == .Themes {
			draw_sample(app, right + 2, y, s.width - right - 2, bottom - y)
		} else {
			draw_preview(app, d.items[shown[d.at]], right + 2, y, s.width - right - 2, bottom - y)
		}
	}

	if d.kind == .Sessions || d.kind == .Usage {
		at := x - 1
		tabs := make([dynamic]string, context.temp_allocator)
		if d.kind == .Usage {
			at = put(s, x, row, title, p[.Muted]) + 2
			for range in gateway.RANGES {
				append(&tabs, fmt.tprintf(" %s ", range.name))
			}
			EVERY :: "every session"
			put(s, right - len(EVERY), row, EVERY, p[.Muted])
		} else {
			here := 0
			for item in d.items {
				here += 0 if item.elsewhere else 1
			}
			append(&tabs, fmt.tprintf(" This folder  %d ", here), fmt.tprintf(" All  %d ", len(d.items)))
		}
		for text, i in tabs {
			end := put(s, at, row, text, p[.Tab if d.tab == i else .Key_Chip])
			append(&app.view.regions, Region{at, row, end - at, 1, .Tab, i, {}})
			at = end + 2
		}
	} else {
		accent := p[.Dialog_Accent]
		at := put(s, x, row, fitted(title, width), accent)
		if d.kind == .Context {
			put(s, at + 1, row, short_count(app.tokens), p[.Muted], right)
		}
		if beside != "" {
			put(s, at + 2, row, beside, p[.Muted], right)
		}
	}
	row += 1 + gap
	if searches {
		look := said(&d.look)
		if len(look) == 0 {
			put(s, x, row, fitted("The new name" if d.naming != "" else about.look, width), p[.Muted])
		}
		put(s, x, row, look, p[.Foreground], right)
		s.cursor_x, s.cursor_y = min(x + width_of(look[:d.look.at]), right), row
		row += 1 + gap
	}
	for text_line in told {
		at := x
		for span in text_line.spans {
			at = put(s, at, row, span.text, span.style)
		}
		row += 1
	}

	hints := x
	keys :: proc(app: ^App, x: ^int, y, right: int, key: Key, does: string) {
		if x^ + width_of(chord_of(key)) + width_of(does) + 3 <= right {
			x^ = chip(app, x^, y, key, does)
		}
	}
	hint_row := bottom - 1 - gap
	if streams {
		// top counts from the end here, which it follows at 0.
		d.top = clamp(d.top, 0, max(count - d.rows, 0))
		from := max(count - d.rows - d.top, 0)
		for text, i in lines[from:min(from + d.rows, count)] {
			why := d.kind == .Exec && from + i >= count - d.exec.why
			put(s, x, row + i, text, p[.Danger if why else .Foreground], right - 1)
		}
		if d.kind == .Exec && count == 0 {
			put(s, x, row, "(no output yet)" if d.exec.running else "(no output)", p[.Muted])
		}
		if count > d.rows {
			draw_bar(app, right - 1, row, d.rows, count, from)
		}
		if text, bad := said_now(app); d.kind == .Exec && app.toast != "" {
			put(s, x, hint_row, fitted(text, width), p[.Danger if bad else .Muted])
			return y - gap + 1 if gap > 0 else y
		}
		if d.kind == .Exec {
			if d.exec.running {
				keys(app, &hints, hint_row, right, {.Rune, 'x', {.Ctrl}}, "interrupt")
			}
		} else if d.local.ended {
			keys(app, &hints, hint_row, right, {code = .Enter}, "to the composer")
		} else {
			keys(app, &hints, hint_row, right, {.Rune, 'x', {.Ctrl}}, "stop")
		}
		keys(app, &hints, hint_row, right, {code = .Escape}, "close")
		return y - gap + 1 if gap > 0 else y
	}

	if chosen < d.top {
		// Its heading comes with it.
		d.top = chosen - 1 if chosen > 0 && list[chosen - 1].heading != "" else chosen
	}
	if first := slice.linear_search_proc(d.items[:], proc(item: Item) -> bool {return !item.still}) or_else 0; d.kind == .Status && d.at <= first {
		d.top = 0
	}
	d.top = clamp(max(d.top, chosen - d.rows + 1), 0, max(count - d.rows, 0))
	if count == 0 && d.kind != .Context && d.kind != .Rename {
		put(s, x, row, ("Adding it up…" if d.kind == .Usage else "Reading…") if d.loading else "Nothing ran in this range" if d.kind == .Usage else NO_KEYS if d.kind == .Models && len(d.items) == 0 else "Nothing matches", p[.Muted], right)
	}
	end := right - (2 if count > d.rows else 0)
	names := 0
	for entry in list {
		if entry.heading == "" {
			item := d.items[shown[entry.n]]
			names = max(names, width_of(item.label))
		}
	}
	names = min(names, width * (3 if d.kind == .Tree || d.kind == .History || d.kind == .Sessions || d.kind == .Menu else 2) / 4)
	for entry, i in list[d.top:min(d.top + d.rows, len(list))] {
		if entry.heading != "" {
			style := p[.Muted]
			style.bold = true
			put(s, x, row + i, entry.heading, style)
			continue
		}
		item := d.items[shown[entry.n]]
		here := entry.n == d.at
		if here && d.kind != .Status && d.kind != .Usage {
			fill(s, x - 1, row + i, end - x + 1, 1, p[.Panel_Lift].bg)
			put(s, x - 1, row + i, "▌", {fg = p[.Dialog_Accent].fg})
		}
		at := x
		if d.kind == .Status || d.kind == .Usage {
			mark := "!" if item.bad else ">" if here else " "
			put(s, at, row + i, mark, {fg = p[.Danger if item.bad else .Dialog_Accent].fg})
			at += 2
		}
		if about.marks {
			put(s, at, row + i, "●" if item.here else " ", {fg = p[.Success].fg})
			at += 2
		}
		if d.kind == .Sessions {
			state := STATES[item.state]
			at = put(s, at, row + i, state.mark, {fg = p[state.tone].fg}) + 1
		}
		if item.lead != "" {
			quiet := Style{fg = p[.Chrome if here else .Muted].fg}
			if d.kind == .Tree {
				at = put(s, at, row + i, item.lead[:TREE_CLOCK], quiet)
				at = put(s, at, row + i, item.lead[TREE_CLOCK:], {fg = p[.Dialog_Accent].fg}) + 2
			} else {
				at = put(s, at, row + i, item.lead, quiet) + 2
			}
		}
		if d.kind == .Tree && item.here {
			at = put(s, at, row + i, " HEAD ", {fg = p[.Canvas].bg, bg = p[.Dialog_Accent].fg, bold = true}) + 2
		}
		tail := end
		if item.aside != "" {
			tail = end - width_of(item.aside)
			put(s, tail, row + i, item.aside, {fg = p[.Chrome if here else .Muted].fg})
			if d.kind == .Sessions && item.state != .Done {
				put(s, tail, row + i, STATES[item.state].word, {fg = p[STATES[item.state].tone].fg})
			}
			tail -= 2
		}
		label := p[.Dialog_Accent if here else .Muted if item.still else .Foreground]
		label.bg = {}
		if d.kind == .Tree {
			label = {fg = p[.Title if here else .Foreground].fg, bold = here}
		}
		put(s, at, row + i, cut_to(item.label, min(names if item.about != "" else max(int), tail - at)), label, tail)
		if from := at + names + 2; item.about != "" && from < tail {
			put(s, from, row + i, cut_to(item.about, tail - from), {fg = p[.Danger if item.bad else .Muted].fg}, tail)
		}
		append(&app.view.regions, Region{x - 1, row + i, end - x + 1, 1, .Dialog_Row, entry.n, {}})
	}
	if count > d.rows {
		draw_bar(app, right - 1, row, d.rows, count, d.top)
	}
	if d.kind == .Question {
		s.cursor_x, s.cursor_y = x - 1, row + chosen - d.top
	}

	if text, bad := said_now(app); app.toast != "" {
		line, _, _ := strings.partition(text, "\n")
		put(s, x, hint_row, fitted(line, width), p[.Danger if bad else .Muted])
		return y - gap + 1 if gap > 0 else y
	}
	if about.enter != "" {
		keys(app, &hints, hint_row, right, {code = .Enter}, "name it" if d.naming != "" else about.enter)
	}
	if d.kind == .Sessions && d.naming == "" {
		keys(app, &hints, hint_row, right, {code = .Tab}, "all" if d.tab == 0 else "this folder")
		if key := app.keys.actions[.Rename]; len(key) > 0 {
			keys(app, &hints, hint_row, right, key[0], "rename")
		}
		if key := app.keys.actions[.Pin]; len(key) > 0 {
			keys(app, &hints, hint_row, right, key[0], "pin")
		}
	}
	if d.kind == .Execs && d.at < len(d.items) && d.items[d.at].here {
		keys(app, &hints, hint_row, right, {.Rune, 'x', {.Ctrl}}, "interrupt")
	}
	if d.kind == .Usage {
		keys(app, &hints, hint_row, right, {code = .Tab}, "range")
	}
	keys(app, &hints, hint_row, right, {code = .Escape}, "later" if d.kind == .Question else "close")
	if len(list) > 1 && hints + 20 <= right {
		hints = put(s, hints, hint_row, " ↑↓ ", p[.Key_Chip])
		hints = put(s, hints, hint_row, " navigate", p[.Muted]) + 2
	}
	if key := app.keys.actions[.Toggle_Dialog_Fullscreen]; len(key) > 0 && (d.full || count > d.rows && reach > d.rows + chrome) {
		keys(app, &hints, hint_row, right, key[0], "restore" if d.full else "full screen")
	}
	return y - gap + 1 if gap > 0 else y
}

// context_lines draw the window as a field of cells, each the same share of
// it, with what takes them beside.
@(private)
context_lines :: proc(app: ^App, width: int) -> []Line {
	COLUMNS, ROWS :: 40, 5
	context.allocator = context.temp_allocator
	p := &app.palette
	muted := p[.Muted]
	whole := app.window if app.window > 0 else max(app.tokens, 1)
	// The parts are estimates, and the whole is what the provider counted.
	tools, past := app.tool_tokens, app.past_tokens
	if over := tools + past; over > app.tokens {
		tools, past = tools * app.tokens / over, past * app.tokens / over
	}
	Part :: struct {
		name:   string,
		tokens: int,
		color:  Color,
	}
	parts := [?]Part {
		{"standing prompt", app.tokens - tools - past, p[.Link].fg},
		{fmt.tprintf("tools · %d", app.tool_count), tools, p[.Tool].fg},
		{"history", past, p[.Success].fg},
		{"free", max(whole - app.tokens, 0), p[.Track].bg},
	}
	lines := make([dynamic]Line)
	about := fmt.tprintf("%s/%s · window %s", app.provider, app.model, short_count(app.window)) if app.window > 0 else fmt.tprintf("%s/%s · window unknown · set context_window for it in config.jsonc", app.provider, app.model)
	if app.window > 0 {
		about = fmt.tprintf("%s · the oldest turns leave past %s", about, short_count(app.window * 85 / 100))
	}
	append(&lines, Line{spans = one(fitted(about, width), muted)}, Line{})
	columns := COLUMNS if width >= COLUMNS + 38 else 0
	for row in 0 ..< ROWS {
		spans := make([dynamic]Span)
		for column in 0 ..< columns {
			at := (row * COLUMNS + column) * whole / (ROWS * COLUMNS)
			color := parts[3].color
			upto := 0
			for part in parts {
				upto += part.tokens
				if at < upto {
					color = part.color
					break
				}
			}
			append(&spans, Span{"▀", {fg = color}})
		}
		if row < len(parts) && (row < 3 || app.window > 0) {
			part := parts[row]
			tenths := part.tokens * 1000 / whole
			append(&spans, Span{"     " if columns > 0 else "", {}}, Span{"██", {fg = part.color}}, Span{fmt.tprintf(" %-18s", part.name), p[.Foreground]}, Span{fmt.tprintf("%7s  %3d.%d%%", short_count(part.tokens), tenths / 10, tenths % 10), muted})
		}
		append(&lines, Line{spans = spans[:]})
	}
	return lines[:]
}

// cut_to is a text cut to a width that says it goes on.
@(private)
cut_to :: proc(text: string, width: int) -> string {
	if width_of(text) <= width || width < 6 {
		return fitted(text, width)
	}
	cut := fitted(text, width - 2)
	return strings.concatenate({strings.trim_right_space(strings.trim_suffix(cut, "…")), " … "}, context.temp_allocator)
}

@(private)
ordered :: proc(a, b: Spot) -> (Spot, Spot) {
	if b.line < a.line || b.line == a.line && b.column < a.column {
		return b, a
	}
	return a, b
}

// selection is the text selected, with rows that one line was broken into joined.
@(private)
selection :: proc(app: ^App) -> string {
	from, to := ordered(app.view.from, app.view.to)
	b := strings.builder_make(context.temp_allocator)
	placed, _ := placed_all(app, app.view.width)
	wrote := -1
	for part in placed {
		for text_line, i in part.lines {
			at := part.y + i
			if at < from.line || at > to.line {
				continue
			}
			start := from.column if at == from.line else 0
			// What only moves the text in is not its own.
			start = max(start, text_line.gutter)
			if start < INDENT && strings.trim_space(columns(plain_text(text_line), start, INDENT)) == "" {
				start = INDENT
			}
			end := to.column if at == to.line else max(int)
			if text_line.trailer > 0 {
				end = min(end, spans_width(text_line.spans) - text_line.trailer)
			}
			text := columns(plain_text(text_line), start, max(end, start))
			if marks := text_line.gutter + text_line.marked - start; text_line.marked > 0 && marks > 0 {
				text = strings.concatenate({strings.repeat(" ", min(marks, width_of(text)), context.temp_allocator), columns(text, marks, max(int))}, context.temp_allocator)
			}
			if wrote >= 0 && text_line.soft {
				if !text_line.glued {
					strings.write_byte(&b, ' ')
				}
				text = strings.trim_left_space(text)
			} else if wrote >= 0 {
				for _ in wrote ..< at {
					strings.write_byte(&b, '\n')
				}
			}
			strings.write_string(&b, strings.trim_right_space(text))
			wrote = at
		}
	}
	return strings.to_string(b)
}

@(private)
copy_selection :: proc(app: ^App) {
	if text := selection(app) if app.view.selected else ""; text != "" {
		copy_text(text)
		notice(app, "copied")
	}
}

@(private)
on_mouse :: proc(app: ^App, m: Mouse) {
	WHEEL :: 3
	v := &app.view
	if len(app.tags) > 0 {
		close_tags(app)
	}
	spot := Spot{v.first + clamp(m.y - v.y, 0, v.height - 1), clamp(m.x - v.x, 0, v.width)}
	inside := m.x >= v.x && m.x < v.x + v.width && m.y >= v.y && m.y < v.y + v.height
	switch m.kind {
	case .Wheel_Up, .Wheel_Down:
		by := -1 if m.kind == .Wheel_Up else 1
		if is_sheet(app.dialog.kind) {
			sheet_wheel(app, by)
			return
		}
		if app.dialog.kind != .None && !inside {
			if app.dialog.kind == .Local || app.dialog.kind == .Exec {
				dialog_move(app, by * WHEEL)
			} else if app.dialog.at + by >= 0 && app.dialog.at + by < len(fitting(&app.dialog)) {
				dialog_move(app, by)
			}
			return
		}
		scroll(app, by * WHEEL)
	case .Press:
		v.selected, v.pressed, v.bar = false, false, false
		#reverse for r in v.regions {
			if m.x >= r.x && m.x < r.x + r.width && m.y >= r.y && m.y < r.y + r.height {
				on_click(app, r, m)
				return
			}
		}
		if inside && !is_sheet(app.dialog.kind) {
			v.pressed, v.from, v.to = true, spot, spot
		}
	case .Drag:
		if v.bar {
			drag_bar(app, m.y)
		} else if v.pressed {
			// At an edge the text comes to the mouse.
			if m.y < v.y {
				scroll(app, -1)
			} else if m.y >= v.y + v.height {
				scroll(app, 1)
			}
			v.to = spot
			v.selected = v.to != v.from
		}
	case .Release:
		if v.selected {
			copy_selection(app)
		} else if v.pressed {
			open_row(app, v.from.line)
		}
		v.pressed, v.bar = false, false
	}
}

@(private)
drag_bar :: proc(app: ^App, y: int) {
	v := &app.view
	last := max(v.total - v.height, 0)
	app.top = clamp((y - v.y) * last / max(v.height - 1, 1), 0, last)
	app.follow = app.top == last
}

@(private)
on_click :: proc(app: ^App, r: Region, m: Mouse) {
	if app.dialog.kind == .Settings {
		settings_click(app, r)
		return
	} else if app.dialog.kind == .Generations {
		selves_click(app, r)
		return
	} else if app.dialog.kind == .Review {
		review_click(app, r)
		return
	}
	switch r.target {
	case .Suggestion:
		if found := suggestions(app); r.n < len(found.list) {
			app.chosen = r.n
			accept(app, found, found.command)
		}
	case .Dialog_Row:
		app.dialog.at = r.n
		dialog_choose(app)
	case .Press:
		on_key(app, r.key)
	case .Models:
		open_dialog(app, .Models)
	case .Effort:
		open_dialog(app, .Effort)
	case .Sessions:
		open_dialog(app, .Sessions)
	case .Menu:
		open_dialog(app, .Menu)
	case .Question:
		open_dialog(app, .Question)
	case .Gateway:
		line(app, "/web")
	case .Pinned:
		app.follow, app.top = false, r.n
	case .Copy:
		placed, _ := placed_all(app, app.view.width)
		for part in placed {
			if r.n >= part.y && r.n < part.y + len(part.lines) {
				copy_text(part.lines[r.n - part.y].source)
				notice(app, "copied the code")
			}
		}
	case .Recent:
		if r.n < len(app.recent) {
			switch_to(app, app.recent[r.n].id)
		}
	case .Glint:
		app.home_since = time.tick_now()
	case .Way:
		line(app, WAYS[r.n].command)
	case .Fact:
		FACTS := [?]string{"/cells", "/generations"}
		line(app, FACTS[r.n])
	case .Plan:
		open_plan(app, r.n)
	case .Changed:
		if files := files_of(&app.transcript); r.n < len(files) {
			open_review(app, files[r.n].path)
		}
	case .Tab:
		dialog_tab(app, r.n)
	case .Scrollbar:
		app.view.bar = true
		drag_bar(app, m.y)
	case .Option, .None:
	}
}

// opens is whether a click on a row does something.
@(private)
opens :: proc(part: Placed) -> bool {
	row := part.row
	return part.fold || row != nil && (row.kind == .Closed && row.changed > 0 || row.kind == .Call || row.kind == .Thought)
}

// open_row shows more of what was clicked, or less.
@(private)
open_row :: proc(app: ^App, at: int) {
	placed, _ := placed_all(app, app.view.width)
	for part in placed {
		if at < part.y || at >= part.y + len(part.lines) {
			continue
		}
		row := part.row
		if !opens(part) {
			return
		} else if part.fold {
			row.unfolded = !row.unfolded
		} else if row.kind == .Closed {
			open_review(app)
			return
		} else {
			row.turned = !row.turned
		}
		// What was clicked stays where it is.
		app.top, app.follow = app.view.first, false
		_, total := placed_all(app, app.view.width)
		if total - app.view.height <= app.top {
			app.follow = true
		}
		return
	}
}
