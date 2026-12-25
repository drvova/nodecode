package tui

import "../client"
import "../gateway"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"

Row_Kind :: enum {
	User,
	Answer,
	Thought,
	Call,
	Note,
	Problem,
	// How a turn ended that did not get to its end.
	Ended,
	// What a turn that got there took.
	Closed,
}

Detail :: enum {
	// As the viewport has it: Standard shows a name, Developer a preview.
	Usual,
	Whole,
}

Row :: struct {
	kind:         Row_Kind,
	turn, call:   string,
	// The prompt, the answer, the thought, the note. Of a call, its arguments.
	text:         strings.Builder,
	// Call: what it does.
	title:        string,
	// Its title is a note or a tool's name, not its code.
	noted:        bool,
	steps:        [dynamic]Step,
	// How many more there were.
	unlisted:     int,
	result:       string,
	done, failed: bool,
	// Still being written.
	live:         bool,
	// The turn was stopped as this was written, or ran.
	cut:          bool,
	// Which answer of the session a call belongs to: those of one run side by side.
	round:        int,
	clock:        string,
	began:        time.Tick,
	// When the log has it begun.
	at:           time.Time,
	took:         time.Duration,
	// Closed: how many files the turn changed. Closed and Ended: how long it had
	// the person think, which took leaves out.
	changed:      int,
	waited:       time.Duration,
	detail:       Detail,
	// Whether the work of the turn this row begins is listed.
	unfolded:     bool,

	// Counts what changed, so that lines are only laid out again when they must be.
	version:      int,
	lines:        []Line,
	laid:         Laid,
	arena:        runtime.Arena,
}

@(private)
Laid :: struct {
	width, version, look: int,
	developer:            bool,
	detail:               Detail,
}

Transcript :: struct {
	rows:      [dynamic]^Row,
	developer: bool,
	palette:   Palette,
	// Counts the changes of palette.
	look:      int,
	// Counts the answers.
	round:     int,
	// Who gave the last answer.
	answered:  string,
	plan:      Plan,
}

@(private)
add :: proc(t: ^Transcript, kind: Row_Kind, turn, text: string) -> ^Row {
	row := new(Row)
	row.kind, row.turn = kind, strings.clone(turn)
	row.began = time.tick_now()
	_ = runtime.arena_init(&row.arena, 0, runtime.heap_allocator())
	strings.write_string(&row.text, text)
	append(&t.rows, row)
	return row
}

@(private)
discard :: proc(row: ^Row) {
	for text in ([]string{row.turn, row.call, row.title, row.result, row.clock}) {
		delete(text)
	}
	forget_steps(row)
	strings.builder_destroy(&row.text)
	runtime.arena_destroy(&row.arena)
	free(row)
}

@(private)
last_live :: proc(t: ^Transcript, kind: Row_Kind) -> ^Row {
	#reverse for row in t.rows {
		if !row.live {
			break
		}
		if row.kind == kind {
			return row
		}
	}
	return nil
}

// begin_replay empties the transcript for the session's rows to come.
begin_replay :: proc(t: ^Transcript) {
	for row in t.rows {
		discard(row)
	}
	clear(&t.rows)
	forget_plan(t)
}

// take writes an event of the session down. Of a whole replay it is told `past`,
// and what is not over by its end was cut.
take :: proc(t: ^Transcript, event: client.Event) {
	#partial switch event.kind {
	case .Asked:
		if !event.wake {
			prompted(t)
		}
		row := add(t, .Note if event.wake else .User, event.turn, event.text)
		row.clock = clock_of(event.at)
		row.at, _ = time.rfc3339_to_time_utc(event.at)
	case .Thinking, .Text:
		kind := Row_Kind.Thought if event.kind == .Thinking else .Answer
		row := last_live(t, kind)
		if row == nil {
			row = add(t, kind, event.turn, "")
			row.live = true
			now, _ := time.time_to_rfc3339(time.now(), allocator = context.temp_allocator)
			row.clock = clock_of(now)
		}
		if kind == .Answer {
			if thought := last_live(t, .Thought); thought != nil && thought.took == 0 {
				thought.took = time.tick_since(thought.began)
				thought.version += 1
			}
		}
		strings.write_string(&row.text, event.text)
		row.version += 1
	case .Voided:
		for len(t.rows) > 0 && t.rows[len(t.rows) - 1].live {
			discard(pop(&t.rows))
		}
	case .Answer:
		t.round += 1
		if event.model != t.answered {
			delete(t.answered)
			t.answered = strings.clone(event.model)
		}
		settle(t, .Thought, event, event.thinking)
		settle(t, .Answer, event, event.text)
		for row in t.rows {
			row.live = false
		}
	case .Call:
		row := add(t, .Call, event.turn, event.text)
		row.call, row.round = strings.clone(event.call), t.round
		row.at, _ = time.rfc3339_to_time_utc(event.at)
		title, _ := gateway.call_title(event.name, event.text)
		row.title = strings.clone(title)
		row.noted = event.name != "eval" || begins_with_note(event.text)
	case .Result:
		// Some providers number their calls anew in every answer.
		#reverse for row in t.rows {
			if row.kind == .Call && row.call == event.call && !row.done {
				row.result = strings.clone(event.text)
				row.done, row.failed = true, event.failed
				// What the engine says of a call the turn was stopped in.
				row.cut = strings.has_suffix(event.text, "[stopped]") || strings.has_prefix(event.text, "[not run:")
				read_steps(t, row, event.steps)
				row.took = time.tick_since(row.began)
				if event.past {
					ended, _ := time.rfc3339_to_time_utc(event.at)
					row.took = time.diff(row.at, ended)
				}
				row.took = max(row.took - waited(row), 0)
				row.version += 1
				break
			}
		}
	case .Completed, .Failed, .Cancelled:
		for row in t.rows {
			if row.live && event.kind != .Completed {
				row.cut = true
				row.version += 1
			}
			row.live = false
			if row.kind == .Call && !row.done && row.turn == event.turn {
				row.done, row.cut = true, true
				row.version += 1
			}
		}
		if event.kind == .Failed {
			add(t, .Problem, event.turn, event.text)
		}
		if event.kind != .Completed {
			outcome := "failed" if event.kind == .Failed else "interrupted"
			row := add(t, .Ended, event.turn, outcome)
			row.clock = clock_of(event.at)
			row.took, row.waited = turn_took(t, event)
		} else if took, waited := turn_took(t, event); took > 0 {
			row := add(t, .Closed, event.turn, t.answered)
			row.took, row.waited, row.changed = took, waited, len(files_of(t, event.turn))
		}
	case .Plan:
		list, _ := wire.parse(event.steps, false, context.temp_allocator)
		for entry in wire.array(list) {
			take_plan(t, entry)
		}
	case .Note:
		add(t, .Note, event.turn, event.text)
	}
}

// turn_took is how long a turn worked, and how long it waited for the person.
@(private)
turn_took :: proc(t: ^Transcript, event: client.Event) -> (took, had_waited: time.Duration) {
	#reverse for row in t.rows {
		if row.turn != event.turn {
			continue
		}
		if row.kind == .Call {
			had_waited += waited(row)
		} else if (row.kind == .User || row.kind == .Note) && row.at != {} {
			ended, _ := time.rfc3339_to_time_utc(event.at)
			whole := time.diff(row.at, ended)
			// Questions put side by side are waited for at once.
			had_waited = min(had_waited, whole)
			return whole - had_waited, had_waited
		}
	}
	return 0, 0
}

@(private)
Changed :: struct {
	path:           string,
	added, removed: int,
}

// files_of is what a turn changed, or all of them did, in the order it was
// first. It is the temp allocator's.
@(private)
files_of :: proc(t: ^Transcript, turn := "") -> []Changed {
	files := make([dynamic]Changed, context.temp_allocator)
	for row in t.rows {
		if row.kind != .Call || turn != "" && row.turn != turn {
			continue
		}
		steps: for step in row.steps {
			if step.kind != .Edited && step.kind != .Created {
				continue
			}
			for &file in files {
				if file.path == step.what {
					file.added += step.added
					file.removed += step.removed
					continue steps
				}
			}
			append(&files, Changed{step.what, step.added, step.removed})
		}
	}
	return files[:]
}

// settle puts what the log has of an answer in place of what was streamed of it.
@(private)
settle :: proc(t: ^Transcript, kind: Row_Kind, event: client.Event, text: string) {
	row := last_live(t, kind)
	if strings.trim_space(text) == "" {
		return
	}
	if row == nil {
		row = add(t, kind, event.turn, "")
	}
	strings.builder_reset(&row.text)
	strings.write_string(&row.text, strings.trim_space(text))
	delete(row.clock)
	row.clock = clock_of(event.at)
	row.version += 1
}

@(private)
clock_of :: proc(at: string) -> string {
	_, _, clock := strings.partition(gateway.local_time(at), " ")
	hour, _, minute := strings.partition(clock, ":")
	h, read := strconv.parse_int(hour, 10)
	if !read {
		return ""
	}
	return fmt.aprintf("%d:%s %s", (h + 11) % 12 + 1, minute, "AM" if h < 12 else "PM")
}

// Placed is a part of the transcript as it is shown: a row, or the one line
// that stands for a turn's work.
Placed :: struct {
	row:   ^Row,
	fold:  bool,
	lines: []Line,
	// Its first line, counted from the transcript's.
	y:     int,
	mark:  Landmark,
}

// Landmark is what the scroll bar shows of a place. Where two fall on one of
// its rows the later of these is shown.
@(private)
Landmark :: enum {
	None,
	Prompt,
	Change,
	Failure,
}

@(private)
landmark_of :: proc(row: ^Row) -> Landmark {
	switch {
	case row.kind == .Problem || row.failed:
		return .Failure
	case changed_files(row):
		return .Change
	case row.kind == .User:
		return .Prompt
	}
	return .None
}

// The text of a block begins here; what marks a row stands before.
@(private)
INDENT :: 3

// lay_out places every row, and answers how many lines they take. What is
// placed is the temp allocator's; the lines are their rows'.
//
// Developer shows all in the order it came. Standard shows of a turn that it
// worked, what it is at while it runs, what it changed, and the last thing it
// said.
lay_out :: proc(t: ^Transcript, width: int, running: bool) -> (placed: []Placed, height: int) {
	list := make([dynamic]Placed, context.temp_allocator)
	put_row :: proc(t: ^Transcript, list: ^[dynamic]Placed, height: ^int, row: ^Row, width: int, gap: bool) {
		lay_row(t, row, width)
		if len(row.lines) == 0 {
			return
		}
		height^ += 1 if gap && len(list) > 0 else 0
		append(list, Placed{row = row, lines = row.lines, y = height^, mark = landmark_of(row)})
		height^ += len(row.lines)
	}
	of_turn :: proc(row: ^Row) -> bool {
		return row.kind == .Call || row.kind == .Thought || row.kind == .Answer
	}
	for i := 0; i < len(t.rows); {
		first := t.rows[i]
		if t.developer || !of_turn(first) {
			put_row(t, &list, &height, first, width, true)
			i += 1
			continue
		}
		end := i
		thoughts := 0
		work: Work
		said: ^Row
		// It is at something of it now.
		busy := false
		for ; end < len(t.rows) && of_turn(t.rows[end]) && t.rows[end].turn == first.turn; end += 1 {
			#partial switch t.rows[end].kind {
			case .Call:
				count(&work, t.rows[end])
				busy = !t.rows[end].done
			case .Thought:
				thoughts += 1
				busy = t.rows[end].live && t.rows[end].took == 0
			case .Answer:
				said = t.rows[end]
			}
		}
		rows := t.rows[i:end]
		going := running && end == len(t.rows)
		if work.calls + thoughts > 0 {
			height += 1 if len(list) > 0 else 0
			append(&list, Placed{row = first, fold = true, lines = fold_line(t, work, first.unfolded, busy), y = height, mark = .Failure if work.failed > 0 else .None})
			height += 1
			gap := !first.unfolded
			for row in rows {
				at_it := going && row.kind == .Call && row.round == t.round
				if row.kind != .Answer && (first.unfolded || at_it || changed_files(row)) {
					put_row(t, &list, &height, row, width, gap)
					// What a card ends with is no place to begin.
					gap = changed_files(row)
				}
			}
		}
		if said != nil {
			put_row(t, &list, &height, said, width, true)
		}
		i = end
	}
	return list[:], height
}

@(private)
fold_line :: proc(t: ^Transcript, work: Work, unfolded, busy: bool) -> []Line {
	context.allocator = context.temp_allocator
	what := said_of(work) if work.calls > 0 else "Thinking" if busy else "Thought"
	spans := one(fmt.tprintf(" %s %s", "▾" if unfolded else "▸", what), t.palette[.Muted])
	if work.failed > 0 {
		spans = with(spans, {fmt.tprintf(" · %d failed", work.failed), t.palette[.Danger]})
	}
	if busy {
		spans = with(spans, {"…", t.palette[.Muted]})
	}
	return slice.clone([]Line{{spans = spans}})
}

@(private)
lay_row :: proc(t: ^Transcript, row: ^Row, width: int) {
	now := Laid{width, row.version, t.look, t.developer, row.detail}
	if row.laid == now && row.lines != nil {
		return
	}
	row.laid = now
	runtime.arena_free_all(&row.arena)
	context.allocator = runtime.arena_allocator(&row.arena)
	p := &t.palette
	lines := make([dynamic]Line)
	text := strings.to_string(row.text)
	inset := one(strings.repeat(" ", INDENT), {})
	// Beside the first line there is a clock.
	short := len(row.clock) + 1 if row.clock != "" && width > 40 else 0
	painted :: proc(lines: ^[dynamic]Line, made: []Line, bg: Color) {
		for line in made {
			grounded := line
			grounded.bg = bg
			append(lines, grounded)
		}
	}
	switch row.kind {
	case .User:
		block := p[.User_Block]
		edge := one("▌", {fg = p[.Success].fg, bg = block.bg})
		head := with(edge, {strings.repeat(" ", INDENT - 1), block})
		append(&lines, Line{spans = edge, bg = block.bg, gutter = INDENT})
		painted(&lines, wrap(one(tabs(strings.trim_space(text)), block), width - 1, head, head, short), block.bg)
		append(&lines, Line{spans = edge, bg = block.bg, gutter = INDENT})
		for &line in lines {
			line.gutter = INDENT
		}
		if short > 0 {
			lines[1].aside = row.clock
		}
	case .Answer:
		faded := p^
		if row.cut {
			faded[.Foreground] = p[.Muted]
		}
		append(&lines, ..markdown(text, width, &faded, short))
		if short > 0 && len(lines) > 0 {
			lines[0].aside = row.clock
		}
	case .Thought:
		lay_thought(t, row, &lines, width)
	case .Call:
		lay_call(t, row, &lines, width)
	case .Note:
		append(&lines, ..wrap(one(tabs(strings.trim_space(text)), p[.Muted]), width - 1, one(" ■ ", p[.Muted]), inset))
	case .Problem:
		block := p[.Error_Block]
		words := make([]Span, 2)
		words[0], words[1] = {"Error: ", p[.Danger]}, {tabs(strings.trim_space(text)), block}
		painted(&lines, wrap(words, width - 1, one(" ■ ", p[.Danger]), inset), block.bg)
	case .Ended:
		b := strings.builder_make()
		if row.took > 0 {
			fmt.sbprintf(&b, "%s ", span_of(row.took))
		}
		strings.write_string(&b, text)
		if row.clock != "" {
			fmt.sbprintf(&b, " (%s)", row.clock)
		}
		append(&lines, Line{spans = with(one(" ×  ", p[.Danger]), {strings.to_string(b), p[.Muted]})})
	case .Closed:
		spans := one(fmt.aprintf(" ◇ %s%s%s", text, " · " if text != "" else "", span_of(row.took)), p[.Muted])
		if row.waited >= time.Second {
			spans = with(spans, {fmt.aprintf(" · waited %s for you", span_of(row.waited)), p[.Muted]})
		}
		if row.changed > 0 {
			spans = with(spans, {fmt.aprintf(" · %d file%s changed ", row.changed, "" if row.changed == 1 else "s"), p[.Muted]})
			spans = with(spans, {"/review", p[.Link]})
		}
		append(&lines, Line{spans = spans})
	}
	row.lines = lines[:]
}

// lay_thought: its one line, unless it was opened, and with the calls' code the
// end of it while it is thought.
@(private)
lay_thought :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	TAIL :: 4
	p := &t.palette
	quiet, name := p[.Muted], p[.Thought]
	quiet.italic = true
	name.italic, name.bold = true, true
	inset := one("   ", {})
	thought := tabs(strings.trim_space(strings.to_string(row.text)))
	whole := wrap(one(thought, quiet), width - 1, inset, inset)
	thinking := row.live && row.took == 0
	switch {
	case row.detail == .Whole:
		append(lines, ..whole)
	case !t.developer:
		line, _, _ := strings.partition(thought, "\n")
		if thinking {
			line = thought[strings.last_index_byte(thought, '\n') + 1:]
		}
		// The row keeps its lines, and what fitted cuts is the frame's.
		said := strings.clone(fitted(line, max(width - INDENT - 7, 8)))
		append(lines, Line{spans = with(with(inset, {"Think", name}), {fmt.aprintf(" %s", said), quiet})})
	case thinking:
		append(lines, Line{spans = with(inset, {"Thinking…", name})})
		append(lines, ..whole[max(len(whole) - TAIL, 0):])
	case:
		head := with(inset, {"Thought", name})
		append(lines, Line{spans = with(head, {fmt.aprintf(" for %s", span_of(row.took)), quiet}) if row.took > 0 else head})
	}
}

// lay_call shows a call by its name and what it did, and once it is clicked its
// code and its output between them. Developer has them at once, the output cut
// to a window.
@(private)
lay_call :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	WINDOW, ENDS :: 5, 2
	p := &t.palette
	inset := one("   ", {})
	open := t.developer || row.detail == .Whole
	whole := row.detail == .Whole
	defer lay_steps(row, p, lines, width, whole, headed(row) || open)
	if !t.developer {
		if headed(row) || open {
			mark, style := " ✓ ", p[.Success]
			tail := ""
			if !row.done {
				mark, style, tail = " ● ", p[.User], " running"
			} else if row.cut {
				mark, style, tail = " ■ ", p[.Muted], " stopped"
			} else if row.failed {
				mark, style, tail = " ✕ ", p[.Danger], " failed"
			}
			// The row keeps its lines, and what fitted cuts is the frame's.
			name := strings.clone(fitted(row.title, max(width - INDENT - 1 - width_of(tail), 8)))
			line := Line{spans = with(with(one(mark, style), {name, p[.Foreground]}), {tail, style if row.failed else p[.Muted]})}
			if row.took >= time.Second && width > 40 {
				line.aside = span_of(row.took)
			}
			append(lines, line)
			if why := reason_of(row); why != "" && !open {
				append(lines, ..wrap(one(why, p[.Danger]), width - 1, inset, inset))
			}
		}
		inset = one("     ", {})
	}
	if !open {
		return
	}
	asked, _ := wire.parse(strings.to_string(row.text), false, context.temp_allocator)
	for key in ([]string{"define", "run"}) {
		source := strings.trim_space(wire.str(asked, key))
		if source == "" {
			continue
		}
		comment := false
		for text in strings.split(tabs(source, 4), "\n", context.temp_allocator) {
			append(lines, ..wrap(colored(text, "odin", p, &comment), width - 1, inset, inset))
		}
	}
	for key, value in wire.object(asked, "strings") {
		append(lines, ..wrap(one(fmt.tprintf("%s: %d characters", key, strings.rune_count(value.(string) or_else "")), p[.Muted]), width - 1, inset, inset))
	}
	output := strings.trim_space(row.result)
	if t.developer {
		status := make([dynamic]Span, context.temp_allocator)
		if !row.done {
			append(&status, Span{"  — running", p[.Muted]})
		} else {
			if row.took >= time.Second {
				append(&status, Span{fmt.aprintf(" · %s", span_of(row.took)), p[.Muted]})
			}
			if row.failed {
				append(&status, Span{" failed", p[.Danger]})
			}
		}
		if n := len(lines); n > 0 && len(status) > 0 {
			last := &lines[n - 1]
			for span in status {
				last.spans = with(last.spans, span)
			}
		}
	}
	if output == "" {
		return
	}
	style := p[.Danger] if row.failed else p[.Muted]
	first := with(slice.clone(inset), {"⎿ ", p[.Muted]})
	rest := one(strings.repeat(" ", spans_width(first)), {})
	said := make([dynamic]Line, context.temp_allocator)
	for text, i in strings.split(tabs(output), "\n", context.temp_allocator) {
		append(&said, ..wrap(one(text, style), width - 1, first if i == 0 else rest, rest))
	}
	if whole || len(said) <= WINDOW {
		append(lines, ..said[:])
		return
	}
	append(lines, ..said[:ENDS])
	mark := with(slice.clone(inset), {"⋮ ", p[.Muted]})
	append(lines, Line{spans = with(mark, {fmt.aprintf("+%d lines (click to expand)", len(said) - 2 * ENDS), p[.Muted]})})
	append(lines, ..said[len(said) - ENDS:])
}

// span_of is how long something took, for a person.
span_of :: proc(d: time.Duration) -> string {
	seconds := int(time.duration_seconds(d))
	switch {
	case seconds < 60:
		return fmt.aprintf("%d.%ds", seconds, int(time.duration_milliseconds(d)) % 1000 / 100)
	case seconds < 3600:
		return fmt.aprintf("%dm %02ds", seconds / 60, seconds % 60)
	}
	return fmt.aprintf("%dh %02dm", seconds / 3600, seconds / 60 % 60)
}
