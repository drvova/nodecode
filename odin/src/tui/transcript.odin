package tui

import "../client"
import "../gateway"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:time"

Row_Kind :: enum {
	User,
	Answer,
	Thought,
	Call,
	Note,
	Problem,
	// What a command answered. This shell's alone: no log has it.
	Said,
}

Detail :: enum {
	// As the viewport has it: Standard shows a title, Developer a preview.
	Usual,
	Whole,
	Title,
}

Row :: struct {
	kind:         Row_Kind,
	turn, call:   string,
	// The prompt, the answer, the thought, the note. Of a call, its arguments.
	text:         strings.Builder,
	// Said: the line that was answered. Call: what it does.
	title:        string,
	result:       string,
	done, failed: bool,
	// Still being written.
	live:         bool,
	clock:        string,
	began:        time.Tick,
	// When the log has it begun.
	at:           time.Time,
	took:         time.Duration,
	detail:       Detail,
	// Whether the run of work this row begins is shown whole.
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

// begin_replay empties the transcript for the session's rows to come, and hands
// back what commands answered after the last of the old ones: an undo's answer
// stands under what the undo left.
begin_replay :: proc(t: ^Transcript) -> (kept: []^Row) {
	at := len(t.rows)
	for at > 0 && t.rows[at - 1].kind == .Said {
		at -= 1
	}
	kept = make([]^Row, len(t.rows) - at)
	copy(kept, t.rows[at:])
	for row in t.rows[:at] {
		discard(row)
	}
	clear(&t.rows)
	return
}

// take writes an event of the session down. Of a whole replay it is told `past`,
// and what is not over by its end was cut.
take :: proc(t: ^Transcript, event: client.Event) {
	#partial switch event.kind {
	case .Asked:
		row := add(t, .Note if event.wake else .User, event.turn, event.text)
		row.clock = clock_of(event.at)
	case .Thinking, .Text:
		kind := Row_Kind.Thought if event.kind == .Thinking else .Answer
		row := last_live(t, kind)
		if row == nil {
			row = add(t, kind, event.turn, "")
			row.live = true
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
		settle(t, .Thought, event, event.thinking)
		settle(t, .Answer, event, event.text)
		for row in t.rows {
			row.live = false
		}
	case .Call:
		row := add(t, .Call, event.turn, event.text)
		row.call = strings.clone(event.call)
		row.at, _ = time.rfc3339_to_time_utc(event.at)
		title, _ := gateway.call_title(event.name, event.text)
		row.title = strings.clone(title)
	case .Result:
		// Some providers number their calls anew in every answer.
		#reverse for row in t.rows {
			if row.kind == .Call && row.call == event.call && !row.done {
				row.result = strings.clone(event.text)
				row.done, row.failed = true, event.failed
				row.took = time.tick_since(row.began)
				if event.past {
					ended, _ := time.rfc3339_to_time_utc(event.at)
					row.took = time.diff(row.at, ended)
				}
				row.version += 1
				break
			}
		}
	case .Completed, .Failed, .Cancelled:
		for row in t.rows {
			row.live = false
			if row.kind == .Call && !row.done && row.turn == event.turn {
				row.done = true
				row.version += 1
			}
		}
		if event.kind == .Failed {
			add(t, .Problem, event.turn, event.text)
		} else if event.kind == .Cancelled {
			add(t, .Note, event.turn, "interrupted")
		}
	case .Note:
		add(t, .Note, event.turn, event.text)
	}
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
	row.clock = clock_of(event.at)
	row.version += 1
}

@(private)
clock_of :: proc(at: string) -> string {
	_, _, clock := strings.partition(gateway.local_time(at), " ")
	return strings.clone(clock)
}

// Placed is a part of the transcript as it is shown: a row, or the one line
// that stands for a run of work.
Placed :: struct {
	row:   ^Row,
	fold:  bool,
	lines: []Line,
	// Its first line, counted from the transcript's.
	y:     int,
}

// The text of a block begins here; what marks a row stands two columns before.
@(private)
INDENT :: 3

// lay_out places every row, and answers how many lines they take. What is
// placed is the temp allocator's; the lines are their rows'.
lay_out :: proc(t: ^Transcript, width: int, running: bool) -> (placed: []Placed, height: int) {
	list := make([dynamic]Placed, context.temp_allocator)
	put_row :: proc(t: ^Transcript, list: ^[dynamic]Placed, height: ^int, row: ^Row, width: int, gap: bool) {
		lay_row(t, row, width)
		if len(row.lines) == 0 {
			return
		}
		height^ += 1 if gap && len(list) > 0 else 0
		append(list, Placed{row = row, lines = row.lines, y = height^})
		height^ += len(row.lines)
	}
	is_work :: proc(row: ^Row) -> bool {
		return row.kind == .Call || row.kind == .Thought
	}
	for i := 0; i < len(t.rows); {
		first := t.rows[i]
		if !is_work(first) {
			put_row(t, &list, &height, first, width, true)
			i += 1
			continue
		}
		end := i
		for end < len(t.rows) && is_work(t.rows[end]) && t.rows[end].turn == first.turn {
			end += 1
		}
		// What goes on now stands by itself.
		settled := end - 1 if running && end == len(t.rows) else end
		gap := true
		if !t.developer && settled - i > 1 {
			height += 1 if len(list) > 0 else 0
			append(&list, Placed{row = first, fold = true, lines = fold_line(t, t.rows[i:settled], first.unfolded), y = height})
			height += 1
			gap = false
			if !first.unfolded {
				i = settled
			}
		}
		for row in t.rows[i:end] {
			put_row(t, &list, &height, row, width, gap)
			gap = false
		}
		i = end
	}
	return list[:], height
}

@(private)
fold_line :: proc(t: ^Transcript, rows: []^Row, unfolded: bool) -> []Line {
	context.allocator = context.temp_allocator
	calls, failed := 0, 0
	for row in rows {
		if row.kind == .Call {
			calls += 1
			failed += 1 if row.failed else 0
		}
	}
	muted := t.palette[.Muted]
	spans := make([dynamic]Span)
	append(&spans, Span{" ▾ " if unfolded else " ▸ ", muted})
	append(&spans, Span{fmt.tprintf("Ran %d evaluation%s", calls, "" if calls == 1 else "s") if calls > 0 else "Thought", muted})
	if failed > 0 {
		append(&spans, Span{fmt.tprintf(" · %d failed", failed), t.palette[.Danger]})
	}
	lines := make([]Line, 1)
	lines[0] = {spans = spans[:]}
	return lines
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
	room := width - len(row.clock) - 2 if row.clock != "" && width > 40 else width
	switch row.kind {
	case .User:
		block := p[.User_Block]
		append(&lines, Line{bg = block.bg})
		for line in wrap(one(tabs(strings.trim_space(text)), block), room - 1, inset, inset) {
			painted := line
			painted.bg = block.bg
			append(&lines, painted)
		}
		append(&lines, Line{bg = block.bg})
		if room < width {
			lines[1].aside = row.clock
		}
	case .Answer:
		for line in markdown(text, room - INDENT - 1, p) {
			moved := line
			moved.spans = make([]Span, len(line.spans) + 1)
			moved.spans[0] = inset[0]
			copy(moved.spans[1:], line.spans)
			append(&lines, moved)
		}
		if room < width && len(lines) > 0 {
			lines[0].aside = row.clock
		}
	case .Thought:
		whole := row.detail == .Whole || (row.detail == .Usual && t.developer)
		title := "Thought"
		if row.live && row.took == 0 {
			title = "Thinking"
		} else if row.took >= time.Second {
			title = fmt.aprintf("Thought for %s", span_of(row.took))
		}
		append(&lines, Line{spans = marked(whole, title, p[.Thought], p)})
		if whole {
			style := p[.Muted]
			style.italic = true
			append(&lines, ..wrap(one(tabs(strings.trim_space(text)), style), width - 1, inset, inset))
		}
	case .Call:
		lay_call(t, row, &lines, width)
	case .Note:
		append(&lines, ..wrap(one(tabs(strings.trim_space(text)), p[.Muted]), width - 1, inset, inset))
	case .Problem, .Said:
		block := p[.Error_Block if row.kind == .Problem else .System_Block]
		if row.title != "" {
			for line in wrap(one(row.title, p[.Muted]), width - 1, inset, inset) {
				append(&lines, line)
			}
		}
		for line in wrap(one(tabs(strings.trim_space(text)), block), width - 1, inset, inset) {
			painted := line
			painted.bg = block.bg
			append(&lines, painted)
		}
	}
	row.lines = lines[:]
}

// marked is a row's first line: what opens or closes it, and its title.
@(private)
marked :: proc(open: bool, title: string, style: Style, p: ^Palette) -> []Span {
	spans := make([]Span, 2)
	spans[0] = {" ▾ " if open else " ▸ ", p[.Muted]}
	spans[1] = {title, style}
	return spans
}

@(private)
lay_call :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	CODE_LINES, OUTPUT_LINES :: 12, 5
	p := &t.palette
	open := row.detail == .Whole || (row.detail == .Usual && t.developer)
	// The row keeps its lines, and what fitted cuts is the frame's.
	name := strings.clone(fitted(row.title, max(width - INDENT - 10, 10)))
	title := Line{spans = marked(open, name, p[.Tool] if row.done else p[.Title], p)}
	if row.failed {
		title.spans[1].style = p[.Danger]
	}
	if row.took >= 100 * time.Millisecond && row.done {
		title.aside = span_of(row.took)
	}
	append(lines, title)
	if !open {
		return
	}
	whole := row.detail == .Whole
	inset := one("     ", {})
	more :: proc(lines: ^[dynamic]Line, count: int, p: ^Palette) {
		append(lines, Line{spans = one(fmt.aprintf("     … %d more line%s", count, "" if count == 1 else "s"), p[.Muted])})
	}
	asked, _ := wire.parse(strings.to_string(row.text), false, context.temp_allocator)
	for key in ([]string{"define", "run"}) {
		source := strings.trim_space(wire.str(asked, key))
		if source == "" {
			continue
		}
		code := strings.split(tabs(source, 4), "\n", context.temp_allocator)
		comment := false
		for text, i in code {
			if !whole && i == CODE_LINES {
				more(lines, len(code) - i, p)
				break
			}
			append(lines, ..wrap(colored(text, "odin", p, &comment), width - 1, inset, inset))
		}
	}
	for key, value in wire.object(asked, "strings") {
		append(lines, ..wrap(one(fmt.tprintf("%s: %d characters", key, strings.rune_count(value.(string) or_else "")), p[.Muted]), width - 1, inset, inset))
	}
	if output := strings.trim_space(row.result); output != "" {
		style := p[.Danger] if row.failed else p[.Muted]
		said := strings.split(tabs(output), "\n", context.temp_allocator)
		for text, i in said {
			if !whole && i == OUTPUT_LINES {
				more(lines, len(said) - i, p)
				break
			}
			append(lines, ..wrap(one(text, style), width - 1, one("   ⌎ ", p[.Muted]) if i == 0 else inset, inset))
		}
	}
}

// span_of is how long something took, for a person.
span_of :: proc(d: time.Duration) -> string {
	seconds := int(time.duration_seconds(d))
	switch {
	case d < 10 * time.Second:
		return fmt.aprintf("%.1fs", time.duration_seconds(d))
	case seconds < 60:
		return fmt.aprintf("%ds", seconds)
	case seconds < 3600:
		return fmt.aprintf("%dm %02ds", seconds / 60, seconds % 60)
	}
	return fmt.aprintf("%dh %02dm", seconds / 3600, seconds / 60 % 60)
}
