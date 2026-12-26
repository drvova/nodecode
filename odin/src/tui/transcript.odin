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
	// What came of an errand: one line, or its answer and files too.
	Errand,
	// How a turn ended that did not get to its end.
	Ended,
	// What a turn that got there took.
	Closed,
	// The files a turn changed by no step that tells of it.
	Beside,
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
	// Of a call, what it gave; of a prompt, what was made of a written command, or
	// what was gathered for it.
	result:       string,
	gathered:     bool,
	// Answer: the output limit cut it, and the next one is the rest of it.
	goes_on:      bool,
	// Call: why it failed, in short.
	why:          string,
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
	// Closed, Beside: how many files the turn's edits changed. Closed and Ended: how long it had
	// the person think, which took leaves out.
	changed:      int,
	waited:       time.Duration,
	// The other way than the viewport has it: whole, or not.
	turned:       bool,
	// Closed: how many tokens the turn took, 0 where that is not known.
	tokens:       int,
	// And what it cost at API prices, 0 where some of it has no price.
	dollars:      f64,
	// Closed and Ended: how often a request had to be made again.
	tries:        int,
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
	developer, turned:    bool,
	// Of a call that runs, for how many seconds.
	ticks:                int,
}

Transcript :: struct {
	rows:      [dynamic]^Row,
	developer: bool,
	palette:   Palette,
	// Counts the changes of palette, and of diffs.
	look:      int,
	diffs:     Diff_Layout,
	// Counts the answers.
	round:     int,
	// What the answers of the turn that runs took.
	taken:     int,
	// And cost, and whether one of them has no price.
	cost:      f64,
	unpriced:  bool,
	// How often one of its requests had to be made again.
	tries:     int,
	// The key that switches the viewport, as it is told.
	expand:    string,
	plan:      Plan,
	// The call that runs waits for an answer of the person's.
	asking:    bool,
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
	for text in ([]string{row.turn, row.call, row.title, row.result, row.why, row.clock}) {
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
		t.taken, t.tries, t.cost, t.unpriced = 0, 0, 0, false
		row := add(t, .Note if event.wake else .User, event.turn, event.text)
		row.gathered = event.facts != ""
		row.result = strings.clone(event.facts if row.gathered else event.sent)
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
		} else {
			// Another program's answer goes back and forth between the two.
			row.took = 0
		}
		strings.write_string(&row.text, event.text)
		row.version += 1
	case .Voided:
		for len(t.rows) > 0 && t.rows[len(t.rows) - 1].live {
			discard(pop(&t.rows))
		}
	case .Answer:
		t.round += 1
		t.taken += event.tokens
		t.cost += event.dollars.? or_else 0
		t.unpriced ||= event.dollars == nil
		settle(t, .Thought, event, event.thinking)
		cut := last_answer(t)
		settle(t, .Answer, event, event.text)
		// A row is without the blanks around it; between two parts of one answer they
		// count.
		if whole := event.text; cut != nil && cut.goes_on && cut.turn == event.turn {
			strings.write_string(&cut.text, whole[:len(whole) - len(strings.trim_left_space(whole))])
		}
		if row := last_answer(t); event.goes_on && row != cut {
			row.goes_on = true
			strings.write_string(&row.text, event.text[len(strings.trim_right_space(event.text)):])
		}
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
				if row.failed && !row.cut {
					row.why = strings.clone(why_of(event.text))
				}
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
			outcome := FAILED if event.kind == .Failed else "interrupted"
			row := add(t, .Ended, event.turn, outcome)
			row.clock = clock_of(event.at)
			row.took, row.waited = turn_took(t, event)
			row.tries = t.tries
		} else if took, waited := turn_took(t, event); took > 0 {
			row := add(t, .Closed, event.turn, "")
			row.took, row.waited, row.tokens, row.changed = took, waited, t.taken, len(files_of(t, event.turn))
			row.tries = t.tries
			row.dollars = 0 if t.unpriced else t.cost
		}
	case .Changed:
		row := add(t, .Beside, event.turn, "")
		read_steps(t, row, event.steps)
		row.changed = len(files_of(t, event.turn))
	case .Plan:
		list, _ := wire.parse(event.steps, false, context.temp_allocator)
		for entry in wire.array(list) {
			take_plan(t, entry)
		}
	case .Note:
		if event.retry.of > 0 {
			// The shell counts it down, and the turn's end has the sum.
			t.tries += 1
			return
		}
		add(t, .Note, event.turn, event.text)
	case .Errand:
		row := add(t, .Errand, event.turn, event.text)
		row.title, row.failed = strings.clone(event.name), event.failed
		files, _ := wire.parse(event.steps, false, context.temp_allocator)
		paths := make([dynamic]string, context.temp_allocator)
		for path in wire.array(files) {
			append(&paths, path.(string) or_else "")
		}
		row.result = strings.join(paths[:], "\n")
		// Ahead of what is being written, which has to stay the last.
		for at := len(t.rows) - 1; at > 0 && t.rows[at - 1].live; at -= 1 {
			slice.swap(t.rows[:], at, at - 1)
		}
	}
}

@(private = "file")
last_answer :: proc(t: ^Transcript) -> ^Row {
	#reverse for row in t.rows {
		if row.kind == .Answer {
			return row
		}
	}
	return nil
}

// answer_at is the whole of an answer whose last part stands there: with what the
// output limit cut it into. It is the temp allocator's where that is more than one.
@(private)
answer_at :: proc(rows: []^Row, at: int) -> string {
	parts := make([dynamic]string, context.temp_allocator)
	inject_at(&parts, 0, strings.to_string(rows[at].text))
	#reverse for row in rows[:at] {
		if row.kind == .User || row.kind == .Answer && !row.goes_on {
			break
		}
		if row.kind == .Answer {
			inject_at(&parts, 0, strings.to_string(row.text))
		}
	}
	return parts[0] if len(parts) == 1 else strings.concatenate(parts[:], context.temp_allocator)
}

// ended_early is whether the last turn did not get to its end, and nothing was
// asked since.
@(private)
ended_early :: proc(t: ^Transcript) -> bool {
	last := len(t.rows) - 1
	for last >= 0 && (t.rows[last].kind == .Beside || t.rows[last].kind == .Errand) {
		last -= 1
	}
	return last >= 0 && t.rows[last].kind == .Ended
}

// tried is what a turn's end says of the requests that were made again.
@(private)
tried :: proc(row: ^Row) -> string {
	if row.tries == 0 {
		return ""
	}
	return fmt.aprintf(" · asked again %s", "once" if row.tries == 1 else fmt.tprintf("%d times", row.tries))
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
}

// The text of a block begins here.
@(private)
INDENT :: 1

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
		append(list, Placed{row = row, lines = row.lines, y = height^})
		height^ += len(row.lines)
	}
	of_turn :: proc(row: ^Row) -> bool {
		return row.kind == .Call || row.kind == .Thought || row.kind == .Answer
	}
	for i := 0; i < len(t.rows); {
		first := t.rows[i]
		if t.developer || !of_turn(first) {
			// What a turn took stands right under what it said, and what else it changed
			// under that.
			under := false
			if len(list) > 0 && list[len(list) - 1].row != nil {
				over := list[len(list) - 1].row.kind
				under = first.kind == .Closed && over == .Answer || first.kind == .Beside && (over == .Closed || over == .Ended)
			}
			put_row(t, &list, &height, first, width, !under)
			i += 1
			continue
		}
		end := i
		for end < len(t.rows) && of_turn(t.rows[end]) && t.rows[end].turn == first.turn {
			end += 1
		}
		rows := t.rows[i:end]
		going := running && end == len(t.rows)
		at_it :: proc(t: ^Transcript, row: ^Row, going: bool) -> bool {
			return going && (row.kind == .Call && row.round == t.round || row.kind == .Thought && row.live && row.took == 0)
		}
		work: Work
		said: ^Row
		// Where every call stands below, there is nothing to unfold.
		folds := first.unfolded && first.kind != .Answer
		// It is at something of it now.
		busy := false
		for row in rows {
			#partial switch row.kind {
			case .Call:
				count(&work, row)
				folds |= !at_it(t, row, going)
				busy = !row.done
			case .Thought:
				work.calls += told_steps(strings.to_string(row.text))
				folds = true
				busy = row.live && row.took == 0
			case .Answer:
				said = row
			}
		}
		if folds {
			height += 1 if len(list) > 0 else 0
			append(&list, Placed{row = first, fold = true, lines = fold_line(t, work, first.unfolded, busy, width), y = height})
			height += 1
		}
		for row in rows {
			if row == said || row.kind != .Answer && (first.unfolded || at_it(t, row, going) || changed_files(row)) {
				put_row(t, &list, &height, row, width, true)
			}
		}
		i = end
	}
	return list[:], height
}

// fold_line stands for a turn's work. Where it has not room for all it says, why
// something failed goes first, then what the steps were.
@(private)
fold_line :: proc(t: ^Transcript, work: Work, unfolded, busy: bool, width: int) -> []Line {
	context.allocator = context.temp_allocator
	what := said_of(work) if work.calls > 0 else "Thinking" if busy else "Thought"
	failed := fmt.tprintf(" · %d failed", work.failed) if work.failed > 0 else ""
	// Beside the mark, the ellipsis and the last column.
	room := width - 5 - width_of(failed)
	if work.failed > 0 && width_of(what) > room {
		what = steps_of(work)
	}
	room -= width_of(what)
	spans := one(fmt.tprintf(" %s %s", "▾" if unfolded else "▸", what), t.palette[.Muted])
	cut := false
	if work.failed > 0 {
		spans = with(spans, {failed, t.palette[.Danger]})
		if !unfolded && work.why != "" && room >= TELLING {
			why := fitted(work.why, room - 2)
			spans = with(spans, {fmt.tprintf(": %s", why), t.palette[.Muted]})
			cut = strings.has_suffix(why, "…")
		}
	}
	if busy && !cut {
		spans = with(spans, {"…", t.palette[.Muted]})
	}
	return slice.clone([]Line{{spans = spans}})
}

@(private = "file")
FAILED :: "failed"

GATHERED :: "sent with what git has here"

@(private)
lay_row :: proc(t: ^Transcript, row: ^Row, width: int) {
	ticks := int(time.duration_seconds(time.tick_since(row.began))) if row.kind == .Call && !row.done else 0
	now := Laid{width, row.version, t.look, t.developer, row.turned, ticks}
	if row.laid == now && row.lines != nil {
		return
	}
	row.laid = now
	runtime.arena_free_all(&row.arena)
	context.allocator = runtime.arena_allocator(&row.arena)
	p := &t.palette
	lines := make([dynamic]Line)
	text := strings.to_string(row.text)
	// A prompt has its time beside it, and with everything there is an answer too.
	short := len(row.clock) + 1 if row.clock != "" && (row.kind == .User || t.developer) && width > 40 else 0
	switch row.kind {
	case .User:
		block := p[.User_Block]
		edge := one("▌", {fg = p[.Success].fg, bg = block.bg})
		blank := Line{spans = edge, bg = block.bg, gutter = 2}
		head := with(edge, {" ", block})
		append(&lines, blank)
		append(&lines, ..wrap(one(tabs(strings.trim_space(text)), block), width - 1, head, head, short))
		if row.result != "" {
			quiet := Style{fg = p[.Muted].fg, bg = block.bg}
			if row.gathered {
				append(&lines, ..wrap(one(strings.concatenate({"▾ " if row.turned else "▸ ", GATHERED}), quiet), width - 1, head, head))
				if row.turned {
					append(&lines, ..wrap(one(tabs(row.result), quiet), width - 1, with(edge, {"   ", block}), with(edge, {"   ", block})))
				}
			} else {
				made := wrap(one(tabs(strings.trim_space(row.result)), quiet), width - 1, head, head)
				if t.developer != row.turned {
					append(&lines, ..made)
				} else {
					for line in left_out(t, len(made)) {
						append(&lines, Line{spans = with(head, {line.spans[0].text, quiet})})
					}
				}
			}
		}
		append(&lines, blank)
		for &line in lines {
			line.bg, line.gutter = block.bg, 2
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
	case .Beside:
		lay_beside(t, row, &lines, width)
	case .Note:
		append(&lines, ..wrap(one(tabs(strings.trim_space(text)), p[.Muted]), width - 1, one(" ■ ", p[.Muted]), one("   ", {})))
	case .Problem:
		append(&lines, ..wrap(one(tabs(strings.trim_space(text)), p[.Danger]), width - 1, one(" ✕ ", p[.Danger]), one("   ", {})))
	case .Errand:
		style := p[.Danger if row.failed else .Muted]
		title := tabs(row.title)
		if !row.turned {
			append(&lines, Line{spans = one(fmt.aprintf(" ▸ %s", fitted(title, width - 4)), style)})
			break
		}
		append(&lines, ..wrap(one(title, style), width - 1, one(" ▾ ", style), one("   ", {})))
		append(&lines, ..markdown(text, width, p, 0))
		for path in strings.split_lines(row.result) {
			if path != "" {
				append(&lines, ..wrap(one(tabs(path), p[.Muted]), width - 1, one(" ◇ ", p[.Muted]), one("   ", {})))
			}
		}
	case .Ended:
		b := strings.builder_make()
		if row.took > 0 {
			fmt.sbprintf(&b, " · %s", span_of(row.took))
		}
		strings.write_string(&b, tried(row))
		if row.clock != "" {
			fmt.sbprintf(&b, " · %s", row.clock)
		}
		// The problem above a failed one has the mark.
		mark, tone := " ✕ ", Tone.Danger
		if text == FAILED {
			mark, tone = " ◇ ", .Muted
		}
		append(&lines, Line{spans = with(one(fmt.aprintf("%s%s", mark, text), p[tone]), {strings.to_string(b), p[.Muted]})})
	case .Closed:
		spans := with(one(" ◇ ", p[.Accent]), {span_of(row.took), p[.Muted]})
		if row.tokens > 0 {
			spans = with(spans, {fmt.aprintf(" · %s tokens", short_count(row.tokens)), p[.Muted]})
		}
		if row.dollars >= LEAST_TOLD {
			spans = with(spans, {fmt.aprintf(" · ~%s", gateway.dollars(row.dollars)), p[.Muted]})
		}
		if row.waited >= time.Second {
			spans = with(spans, {fmt.aprintf(" · waited %s for you", span_of(row.waited)), p[.Muted]})
		}
		if row.tries > 0 {
			spans = with(spans, {tried(row), p[.Muted]})
		}
		if row.changed > 0 {
			spans = with(spans, {fmt.aprintf(" · %d file%s changed ", row.changed, "" if row.changed == 1 else "s"), p[.Muted]})
			spans = with(spans, {"/review", p[.Link]})
		}
		append(&lines, Line{spans = spans})
	}
	row.lines = lines[:]
}

// lay_thought: the end of it while it is thought, then its beginning, or all of
// it.
@(private)
lay_thought :: proc(t: ^Transcript, row: ^Row, lines: ^[dynamic]Line, width: int) {
	SHOWN :: 4
	quiet := t.palette[.Muted]
	quiet.italic = true
	inset := one(strings.repeat(" ", INDENT), {})
	made := wrap(one(tabs(strings.trim_space(strings.to_string(row.text))), quiet), width - 1, inset, inset)
	left := len(made) - SHOWN
	switch {
	case t.developer != row.turned || left <= 0:
		append(lines, ..made)
	case row.live && row.took == 0:
		append(lines, ..made[left:])
	case:
		append(lines, ..made[:SHOWN])
		for line in left_out(t, left) {
			append(lines, Line{spans = joined(inset, {{line.spans[0].text, line.spans[0].style, 0}})})
		}
	}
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
