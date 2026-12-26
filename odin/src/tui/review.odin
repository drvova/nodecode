package tui

import "../sys"
import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:unicode/utf8"

// /review: what the session's turns changed, file by file and in the order it
// was done, as the host saw it, or what git has as changed. /plan: the steps of
// the plan. /annotate: the answers, one at a time, or a text file. A comment stands
// under its line, and all of them go to the composer when the sheet closes, however
// it does.

@(private)
Review_Kind :: enum {
	File,
	// One edit of it, headed by what was asked.
	Change,
	Code,
	// Lines left out, or not kept.
	Gap,
	// What is said of files that are not listed.
	Told,
	// One of a plan's; its text is that step's.
	Step,
	// A line of an answer, as it was written.
	Said,
}

@(private)
Review_Of :: enum {
	Changes,
	Plan,
	Answer,
	Text_File,
}

@(private)
Review_Line :: struct {
	kind:           Review_Kind,
	file, turn:     int,
	code:           Diff_Line,
	text:           string,
	added, removed: int,
	note:           string,
	// Said: it is code; a blank line stood before it.
	literal, apart: bool,
	// Its place among the lines where a diff is stacked, and where it has two
	// sides: there a line that went is followed by the one that came for it.
	places:         [2]int,
	// It is of what git has, not of the session.
	git:            bool,
	// File: what is said beside its name, and whether its lines wait to be asked for.
	about:          string,
	folds, folded:  bool,
	// The next line stands beside it, or the last one does. Only with two sides.
	leads, follows: bool,
}

@(private)
Review :: struct {
	using sheet: Sheet,
	files:       []string,
	lines:       []Review_Line,
	// Every change of the session, or those of the last turn that made any.
	whole:       bool,
	last_turn:   int,
	// What git has instead, asked for by this name: see git.comparison.
	git:         bool,
	asked:       string,
	// What is being read, and what is shown of it. Its lines stand behind those of
	// the session, as its files do.
	reading:     ^Reading,
	read_last:   ^Reading,
	own_files:   int,
	// Comments on lines that are gone, as they will be sent.
	orphans:     [dynamic]string,
	// Whose the notes are.
	notes:       runtime.Allocator,
	// The line stood on, by its place.
	chosen:      int,
	rail:        Rail,
	// How wide each side of a diff is, or 0 where it is stacked.
	side:        int,
	// How wide the lines are.
	width:       int,
	// The look is the comment on it.
	writing:     bool,
	of:          Review_Of,
	// Answer: which one is shown. Each is a file of its lines, named by the first
	// words of its prompt.
	at:          int,
	// Text_File: where it is, and its bytes when it was read.
	place, read: string,
}

@(private)
open_review :: proc(app: ^App, path := "", name := "") {
	close_dialog(app)
	v := new(Review)
	v.notes = context.allocator
	read_review(v, app.transcript.rows[:])
	NOTHING :: "nothing was changed in this session"
	if len(v.lines) == 0 {
		if name == "" {
			virtual.arena_destroy(&v.memory)
			free(v)
			notice(app, NOTHING + "; /review . shows what git has")
			return
		}
		v.lines = make([]Review_Line, 1, virtual.arena_allocator(&v.memory))
		v.lines[0] = {kind = .Told, file = -1, text = NOTHING}
	}
	app.dialog.kind, app.dialog.review = .Review, v
	v.asked = strings.clone(name if name != "" else ".", virtual.arena_allocator(&v.memory))
	if name != "" {
		review_scope(app, UNCOMMITTED)
		return
	}
	stand_on_line(v, 0, 1)
	for line, i in v.lines {
		if path != "" && line.kind == .File && line.text == path {
			v.whole, v.chosen, v.top = true, i, i
		}
	}
}

@(private)
open_plan :: proc(app: ^App, step := 0) {
	close_dialog(app)
	if len(app.plan.steps) == 0 {
		notice(app, "there is no plan; ask for one")
		return
	}
	v := new(Review)
	context.allocator = virtual.arena_allocator(&v.memory)
	v.of, v.whole = .Plan, true
	v.lines = make([]Review_Line, len(app.plan.steps))
	for text, i in app.plan.steps {
		v.lines[i] = {kind = .Step, text = strings.clone(text)}
	}
	v.chosen = clamp(step, 0, len(v.lines) - 1)
	app.dialog.kind, app.dialog.review = .Review, v
}

// open_annotate opens the last answer, and with it those before.
@(private)
open_annotate :: proc(app: ^App) {
	close_dialog(app)
	v := new(Review)
	v.of, v.whole = .Answer, true
	arena := virtual.arena_allocator(&v.memory)
	names := make([dynamic]string, arena)
	lines := make([dynamic]Review_Line, context.temp_allocator)
	prompt := ""
	// The last thing said of a turn is its answer; -1 is none.
	said := -1
	take_answer :: proc(v: ^Review, lines: ^[dynamic]Review_Line, names: ^[dynamic]string, rows: []^Row, said: int, prompt: string) {
		if said < 0 {
			return
		}
		before := len(lines)
		read_answer(v, lines, answer_at(rows, said), len(names))
		if len(lines) > before {
			append(names, strings.clone(prompt, names.allocator))
		}
	}
	for row, at in app.rows {
		#partial switch row.kind {
		case .User, .Note:
			if row.kind == .Note && said >= 0 && app.rows[said].goes_on {
				// It says that the answer goes on.
				continue
			}
			take_answer(v, &lines, &names, app.rows[:], said, prompt)
			said = -1
			if row.kind == .User {
				prompt = one_line(strings.to_string(row.text))
			}
		case .Answer:
			said = at
		}
	}
	take_answer(v, &lines, &names, app.rows[:], said, prompt)
	v.files, v.lines = names[:], slice.clone(lines[:], arena)
	if len(v.files) == 0 {
		virtual.arena_destroy(&v.memory)
		free(v)
		notice(app, "there is no answer to comment on yet")
		return
	}
	app.dialog.kind, app.dialog.review = .Review, v
	to_answer(v, len(v.files) - 1)
}

// to_answer shows one of the answers. What is said of the others stays.
@(private)
to_answer :: proc(v: ^Review, at: int) {
	if at < 0 || at >= len(v.files) {
		return
	}
	v.at = at
	stand_on_line(v, 0, 1)
	v.top = v.chosen
}

MOST_ANNOTATED, MOST_ANNOTATED_LINES :: 1 << 20, 20_000

// open_file opens a text file of this machine, as a path in the session's folder,
// a whole one, or one from ~/.
@(private)
open_file :: proc(app: ^App, path: string) {
	close_dialog(app)
	v := new(Review)
	v.of, v.whole = .Text_File, true
	if problem := read_file(v, app.where_ if app.where_ != "" else app.folder, path); problem != "" {
		virtual.arena_destroy(&v.memory)
		free(v)
		notice(app, problem, bad = true)
		return
	}
	app.dialog.kind, app.dialog.review = .Review, v
}

@(private)
read_file :: proc(v: ^Review, folder, path: string) -> (problem: string) {
	place := sys.slashes(path)
	if path == "~" || strings.has_prefix(path, "~/") {
		place = fmt.tprintf("%s%s", sys.own_home(), path[1:])
	} else if !sys.is_absolute(path) {
		place = fmt.tprintf("%s/%s", folder, place)
	}
	info, err := os.stat(place, context.temp_allocator)
	switch {
	case err == .Not_Exist:
		return fmt.tprintf("there is no %s", path)
	case err != nil:
		return fmt.tprintf("%s cannot be read: %v", path, err)
	case info.type == .Directory:
		return fmt.tprintf("%s is a folder", path)
	case info.type != .Regular:
		return fmt.tprintf("%s is no file", path)
	case info.size > MOST_ANNOTATED:
		return fmt.tprintf("%s is too large to annotate (1 MB at most)", path)
	}
	context.allocator = virtual.arena_allocator(&v.memory)
	data, read_err := os.read_entire_file(place, context.allocator)
	if read_err != nil {
		return fmt.tprintf("%s cannot be read: %v", path, read_err)
	}
	text := string(data)
	if strings.index_byte(text, 0) >= 0 || !utf8.valid_string(text) {
		return fmt.tprintf("%s is not text", path)
	}
	count := strings.count(strings.trim_suffix(text, "\n"), "\n") + 1
	switch {
	case text == "":
		return fmt.tprintf("%s is empty", path)
	case count > MOST_ANNOTATED_LINES:
		return fmt.tprintf("%s is too large to annotate (20,000 lines at most)", path)
	}
	v.place, v.read = strings.clone(place), text
	v.files = make([]string, 1)
	v.files[0] = strings.clone(path)
	v.lines = make([]Review_Line, count)
	rest := text
	for &line, i in v.lines {
		said, _, more := strings.partition(rest, "\n")
		rest = more
		line = {kind = .Code, code = {sign = ' ', number = i + 1, was = i + 1, text = marked(strings.trim_suffix(said, "\r")), fresh = true}}
	}
	return
}

// marked is a text with a sign for each character that would steer the terminal.
@(private)
marked :: proc(text: string) -> string {
	steers :: proc(r: rune) -> bool {
		return r != '\t' && r != '\n' && (r < ' ' || r >= 0x7f && r < 0xa0)
	}
	if strings.index_proc(text, steers) < 0 {
		return text
	}
	b := strings.builder_make()
	for r in text {
		switch {
		case !steers(r):
			strings.write_rune(&b, r)
		case r < ' ':
			// Unicode has a picture for each of them: ␛.
			strings.write_rune(&b, 0x2400 + r)
		case:
			strings.write_rune(&b, '␡' if r == 0x7f else '\ufffd')
		}
	}
	return strings.to_string(b)
}

// read_answer has a line for each of the text that says something: not the
// blank ones, a code block's fences, or the rule under a table's head. Their text
// is the review's.
@(private)
read_answer :: proc(v: ^Review, lines: ^[dynamic]Review_Line, text: string, answer := 0) {
	context.allocator = virtual.arena_allocator(&v.memory)
	first := len(lines)
	fence := ""
	apart := false
	source := strings.clone(tabs(text, 4))
	for line in strings.split_lines_iterator(&source) {
		bare := strings.trim_space(line)
		if fence != "" && strings.has_prefix(bare, fence) && strings.trim_left(bare, fence[:1]) == "" {
			fence, apart = "", true
		} else if fence == "" && fence_of(bare) != "" {
			fence, apart = fence_of(bare), true
		} else if bare == "" {
			apart = true
		} else if fence != "" || !is_table_rule(line) {
			append(lines, Review_Line{kind = .Said, file = answer, text = line, literal = fence != "", apart = apart && len(lines) > first})
			apart = false
		}
	}
}

@(private)
QUOTE :: 60

// quoted_line is a line of an answer, short enough to tell which one it is.
@(private)
quoted_line :: proc(line: Review_Line) -> string {
	return fmt.tprintf("\"%s\"", fitted(strings.trim_space(line.text), QUOTE))
}

@(private)
read_review :: proc(v: ^Review, rows: []^Row) {
	context.allocator = virtual.arena_allocator(&v.memory)
	Edit :: struct {
		step:  Step,
		turn:  int,
		asked: string,
	}
	unlisted := make([dynamic]Review_Line, context.temp_allocator)
	files := make([dynamic]string)
	edits := make([dynamic][dynamic]Edit, context.temp_allocator)
	turn, asked := 0, ""
	for row in rows {
		if row.kind == .User {
			turn += 1
			asked = strings.clone(one_line(strings.to_string(row.text)))
		}
		why := asked
		if row.kind == .Beside {
			why = CHANGED_BESIDE
			if row.unlisted > 0 {
				append(&unlisted, Review_Line{kind = .Told, file = -1, turn = turn, text = fmt.aprintf("%d more file%s %s", row.unlisted, "" if row.unlisted == 1 else "s", CHANGED_BESIDE)})
			}
		} else if row.kind != .Call {
			continue
		}
		for step in row.steps {
			if step.kind != .Edited && step.kind != .Created && step.kind != .Deleted {
				continue
			}
			at := -1
			for file, i in files {
				at = i if file == step.what else at
			}
			if at < 0 {
				at = len(files)
				append(&files, strings.clone(step.what))
				append(&edits, make([dynamic]Edit, context.temp_allocator))
			}
			append(&edits[at], Edit{step, turn, why})
			v.last_turn = turn
		}
	}
	lines := make([dynamic]Review_Line)
	for file, i in files {
		// A file's own line goes with the last change of it.
		append(&lines, Review_Line{kind = .File, file = i, turn = edits[i][len(edits[i]) - 1].turn, text = file})
		for edit in edits[i] {
			about := Review_Line{kind = .Change, file = i, turn = edit.turn, added = edit.step.added, removed = edit.step.removed}
			about.text = edit.asked
			if edit.step.kind != .Edited {
				became := "new file" if edit.step.kind == .Created else "deleted"
				about.text = fmt.aprintf("%s · %s", became, edit.asked) if edit.asked != "" else became
			}
			append(&lines, about)
			kept := append_diff(&lines, diff_lines(strings.clone(edit.step.diff)), {file = i, turn = edit.turn}, edit.step.kind == .Created)
			if left := edit.step.added + edit.step.removed - kept; left > 0 {
				append(&lines, Review_Line{kind = .Gap, file = i, turn = edit.turn, text = fmt.aprintf("%d more changed line%s: the log keeps the first of a long change", left, "" if left == 1 else "s")})
			}
		}
	}
	append(&lines, ..unlisted[:])
	number_lines(lines[:])
	v.files, v.lines = files[:], lines[:]
}

// append_diff adds the lines of a diff, each a line as the one given, and says how
// many of them came or went.
@(private)
append_diff :: proc(lines: ^[dynamic]Review_Line, diff: []Diff_Line, like: Review_Line, fresh: bool) -> (kept: int) {
	first := len(lines)
	for code in diff {
		made := like
		made.kind, made.code = .Code if code.sign != 0 else .Gap, code
		made.code.fresh = fresh
		append(lines, made)
		kept += int(code.sign == '+' || code.sign == '-')
	}
	place := first
	for pair in pair_up(diff) {
		both := pair[0] >= 0 && pair[1] >= 0 && pair[0] != pair[1]
		for n, end in pair {
			if n < 0 || end == 1 && !both && pair[0] >= 0 {
				continue
			}
			line := &lines[first + n]
			line.places[1], line.leads, line.follows = place, both && end == 0, both && end == 1
			place += 1
		}
	}
	return
}

// number_lines gives each the place it has now, and the same with two sides
// unless append_diff gave it one.
@(private)
number_lines :: proc(lines: []Review_Line) {
	for &line, i in lines {
		line.places[0] = i
		if line.kind != .Code && line.kind != .Gap || line.text != "" {
			line.places[1] = i
		}
	}
}

// arrange_review has the lines in the order they are read in: with two sides,
// row by row and from the left to the right.
@(private)
arrange_review :: proc(v: ^Review, width, side: int) {
	v.width = width
	was, is := int(v.side > 0), int(side > 0)
	v.side = side
	if was == is || v.of != .Changes {
		return
	}
	v.chosen, v.top = v.lines[v.chosen].places[is], v.lines[v.top].places[is]
	lines := slice.clone(v.lines, context.temp_allocator)
	for line in lines {
		v.lines[line.places[is]] = line
	}
}

// switch_layout goes to the other one, and has it kept.
@(private)
switch_layout :: proc(app: ^App) {
	v := app.dialog.review
	layout := Diff_Layout.Stacked if v.side > 0 else .Side_By_Side
	if layout == .Side_By_Side && side_of(layout, v.width) == 0 {
		notice(app, "the window is too narrow for side by side", bad = true)
		return
	}
	use_layout(app, DIFF_LAYOUTS[layout])
	send(app, .Setting, "change_setting", {"setting", "general." + DIFF_LAYOUT}, {"text", DIFF_LAYOUTS[layout]}, text = "general." + DIFF_LAYOUT)
}

// close_review leaves the comments in the composer, under what was typed there.
@(private)
close_review :: proc(app: ^App) {
	v := app.dialog.review
	if draft := review_draft(v); draft != "" {
		e := &app.editor
		e.at = len(e.text)
		if len(e.text) > 0 {
			insert(e, "\n\n")
		}
		insert(e, draft)
		changed(app)
		app.quiet = true
	}
	for line in v.lines {
		delete(line.note)
	}
	stop_reading(v.reading)
	stop_reading(v.read_last)
	virtual.arena_destroy(&v.memory)
	free(v)
	app.dialog.review = nil
}

@(private)
review_holds :: proc(d: ^Dialog) -> bool {
	return d.review.writing
}

@(private)
review_type :: proc(app: ^App, text: string) {
	if app.dialog.review.writing {
		insert(&app.dialog.look, one_line(text))
	}
}

// review_draft is the comments as the model is to read them, or nothing.
@(private)
review_draft :: proc(v: ^Review) -> string {
	b := strings.builder_make(context.temp_allocator)
	// Of answers: whether more than one has comments, and which the last said was.
	several, answer := false, -1
	if v.of == .Answer {
		for line in v.lines {
			if line.note != "" {
				several ||= answer >= 0 && line.file != answer
				answer = line.file
			}
		}
		// The last one needs no name.
		answer = -1 if several || answer != len(v.files) - 1 else answer
	}
	git := false
	head_git :: proc(b: ^strings.Builder, v: ^Review) {
		what, _, _ := strings.partition(v.read_last.title if v.read_last != nil else "", " · ")
		fmt.sbprintf(b, "%sMy comments on the changes (%s):", "\n\n" if strings.builder_len(b^) > 0 else "", what)
	}
	for line, i in v.lines {
		if line.note == "" {
			continue
		}
		if line.git && !git {
			git = true
			head_git(&b, v)
		} else if strings.builder_len(b) == 0 {
			switch v.of {
			case .Changes:
				strings.write_string(&b, "My comments on your changes:")
			case .Plan:
				strings.write_string(&b, "My comments on your plan:")
			case .Answer:
				if several {
					strings.write_string(&b, "My comments on your answers.")
				} else if answer >= 0 || len(v.files) == 0 {
					strings.write_string(&b, "My comments on your answer:")
					answer = line.file
				}
			case .Text_File:
				fmt.sbprintf(&b, "My comments on %s:", v.files[0])
			}
		}
		if v.of == .Answer && line.file != answer {
			answer = line.file
			fmt.sbprintf(&b, "%sYour answer to \"%s\":" if several else "%sMy comments on your answer to \"%s\":", "\n\n" if several else "", fitted(v.files[answer], QUOTE))
		}
		strings.write_byte(&b, '\n')
		#partial switch v.of {
		case .Plan:
			fmt.sbprintf(&b, "- step %d, `%s`: %s", i + 1, line.text, line.note)
			continue
		case .Answer:
			fmt.sbprintf(&b, "- %s: %s", quoted_line(line), line.note)
			continue
		}
		strings.write_string(&b, noted_line(v, line))
	}
	for line in v.orphans {
		if !git {
			git = true
			head_git(&b, v)
		}
		fmt.sbprintf(&b, "\n%s", line)
	}
	if v.of == .Text_File && strings.builder_len(b) > 0 {
		data, err := os.read_entire_file(v.place, context.temp_allocator)
		if err != nil {
			fmt.sbprintf(&b, "\n%s is gone since I read it.", v.files[0])
		} else if string(data) != v.read {
			fmt.sbprintf(&b, "\n%s has changed since I read it: find the lines by their text.", v.files[0])
		}
	}
	return strings.to_string(b)
}

@(private)
noted_line :: proc(v: ^Review, line: Review_Line) -> string {
	file := v.files[line.file]
	if line.kind == .File {
		return fmt.tprintf("- %s: %s", file, line.note)
	}
	// The number of a line that is gone is the one it had.
	return fmt.tprintf("- %s:%d%s `%s`: %s", file, line.code.number, " (removed)" if line.code.sign == '-' else "", strings.trim_space(line.code.text), line.note)
}

// can_comment says whether a line is one to stand on.
@(private)
can_comment :: proc(kind: Review_Kind) -> bool {
	return kind == .File || kind == .Code || kind == .Step || kind == .Said
}

@(private)
in_review :: proc(v: ^Review, line: Review_Line) -> bool {
	if v.of == .Answer {
		return line.file == v.at
	}
	if line.git || v.git {
		return line.git == v.git && !line.folded
	}
	return v.whole || line.turn == v.last_turn
}

// stand_on_line stands on the first line at or past a place that can be
// commented on, going by a step. Without one it stays.
@(private)
stand_on_line :: proc(v: ^Review, from, step: int) -> bool {
	for at := from; at >= 0 && at < len(v.lines); at += step {
		if line := v.lines[at]; can_comment(line.kind) && in_review(v, line) {
			v.chosen = at
			return true
		}
	}
	return false
}

@(private)
review_move :: proc(app: ^App, by: int) {
	v := app.dialog.review
	if v.writing {
		return
	}
	step := 1 if by > 0 else -1
	for _ in 0 ..< min(abs(by), len(v.lines)) {
		if !stand_on_line(v, v.chosen + step, step) {
			break
		}
	}
}

// review_file goes to the file before or after. Before, that is first the top
// of the one stood in.
@(private)
review_file :: proc(v: ^Review, step: int) {
	for at := v.chosen + step; at >= 0 && at < len(v.lines); at += step {
		if v.lines[at].kind == .File && in_review(v, v.lines[at]) {
			v.chosen = at
			return
		}
	}
}

LAST_TURN, WHOLE_SESSION, UNCOMMITTED :: 0, 1, 2

@(private)
scope_of :: proc(v: ^Review) -> int {
	return UNCOMMITTED if v.git else WHOLE_SESSION if v.whole else LAST_TURN
}

@(private)
review_scope :: proc(app: ^App, scope: int) {
	v := app.dialog.review
	if v.of != .Changes {
		return
	}
	v.git = scope == UNCOMMITTED
	if !v.git {
		v.whole = scope == WHOLE_SESSION
	} else if v.reading == nil && v.read_last == nil {
		review_again(app)
	}
	if in_review(v, v.lines[v.chosen]) {
		return
	}
	// Where there is no line to comment on, it stands on what is said instead.
	if !stand_on_line(v, 0, 1) {
		for line, i in v.lines {
			if in_review(v, line) {
				v.chosen = i
				break
			}
		}
	}
	v.top = v.chosen
}

@(private)
write_note :: proc(app: ^App) {
	v := app.dialog.review
	line := v.lines[v.chosen]
	if !can_comment(line.kind) {
		return
	}
	if closed_file(v) {
		unfold_file(v.lines, line.file)
		return
	}
	v.writing = true
	set_text(&app.dialog.look, line.note)
}

// closed_file is whether the line stood on is a file whose lines wait.
@(private)
closed_file :: proc(v: ^Review) -> bool {
	at := v.chosen
	return v.lines[at].folds && at + 1 < len(v.lines) && v.lines[at + 1].folded
}

@(private)
review_key :: proc(app: ^App, key: Key) {
	v := app.dialog.review
	if v.writing {
		#partial switch key.code {
		case .Enter:
			keep(&v.lines[v.chosen].note, strings.trim_space(said(&app.dialog.look)))
			fallthrough
		case .Escape:
			v.writing = false
			empty(&app.dialog.look)
		case .Up, .Down, .Tab:
		case:
			edit(&app.dialog.look, key)
		}
		return
	}
	page := max(app.dialog.rows - 2, 1)
	#partial switch key.code {
	case .Escape:
		close_dialog(app)
	case .Enter:
		write_note(app)
	case .Delete, .Backspace:
		keep(&v.lines[v.chosen].note, "")
	case .Tab:
		review_scope(app, (scope_of(v) + 1) % 3)
	case .Up:
		review_move(app, -1)
	case .Down:
		review_move(app, 1)
	case .Left, .Right:
		step := -1 if key.code == .Left else 1
		if v.of == .Answer {
			to_answer(v, v.at + step)
		} else {
			review_file(v, step)
		}
	case .Page_Up:
		review_move(app, -page)
	case .Page_Down:
		review_move(app, page)
	case .Home:
		stand_on_line(v, 0, 1)
	case .End:
		stand_on_line(v, len(v.lines) - 1, -1)
	case .Rune:
		if is(&app.keys, key, .Review) {
			close_dialog(app)
		} else if key == SWITCH_LAYOUT && v.of == .Changes {
			switch_layout(app)
		} else if key == READ_AGAIN && v.git {
			review_again(app)
		}
	}
}

@(private)
SWITCH_LAYOUT, READ_AGAIN :: Key{code = .Rune, r = 's'}, Key{code = .Rune, r = 'r'}

// review_click is a click on a tab, a file, or a line: again, it comments.
@(private)
review_click :: proc(app: ^App, r: Region) {
	v := app.dialog.review
	if v.writing && r.target != .Press {
		return
	}
	#partial switch r.target {
	case .Press:
		on_key(app, r.key)
	case .Tab:
		review_scope(app, r.n)
	case .Option:
		v.chosen = r.n
	case .Dialog_Row:
		if v.chosen == r.n {
			write_note(app)
		} else {
			v.chosen = r.n
		}
	}
}

// Tally is what of a file is there, or of them all, in one of the scopes.
@(private)
Tally :: struct {
	files, added, removed, notes: int,
}

// tally counts a file from its first line on, where that is known.
@(private)
tally :: proc(v: ^Review, whole: bool, file := -1, git := false, from := 0) -> (t: Tally) {
	for line in v.lines[from:] {
		if file >= 0 && line.file != file {
			if from > 0 {
				break
			}
			continue
		}
		if line.git != git || !git && !whole && line.turn != v.last_turn {
			continue
		}
		t.files += int(line.kind == .File)
		t.added += line.added
		t.removed += line.removed
		t.notes += int(line.note != "")
	}
	return
}

@(private)
counted :: proc(p: ^Palette, added, removed: int) -> []Span {
	spans := make([dynamic]Span, context.temp_allocator)
	if added > 0 {
		append(&spans, Span{fmt.tprintf(" +%d", added), {fg = p[.Added].fg}})
	}
	if removed > 0 {
		append(&spans, Span{fmt.tprintf(" −%d", removed), {fg = p[.Removed].fg}})
	}
	return spans[:]
}

@(private)
draw_review :: proc(app: ^App) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	context.allocator = context.temp_allocator
	settle_reading(v)
	title := "Changes"
	switch v.of {
	case .Changes:
		if v.git && v.read_last != nil {
			title = v.read_last.title if v.reading == nil else fmt.tprintf("%s · reading the changes ...", v.read_last.title)
		}
	case .Plan:
		title = fmt.tprintf("Plan · %d of %d done", app.plan.done, len(app.plan.steps))
	case .Answer:
		title = fmt.tprintf("Answer %d of %d · %s", v.at + 1, len(v.files), v.files[v.at])
	case .Text_File:
		title = v.files[0]
	}
	roomy := s.height >= ROOMY
	b := draw_box(app, 0, s.height, title, roomy)
	x, y, end := b.x, b.y, b.x + b.width
	bottom := b.y + b.height
	sum := tally(v, v.whole, git = v.git)
	if v.of == .Changes {
		names: [3]string
		for name, i in ([2]string{"Last turn", "Whole session"}) {
			names[i] = fmt.tprintf("%s %d", name, tally(v, i == 1).files)
		}
		names[UNCOMMITTED] = "Uncommitted" if v.asked == "." else fitted(v.asked, 24)
		if v.read_last != nil {
			names[UNCOMMITTED] = fmt.tprintf("%s %d", names[UNCOMMITTED], v.read_last.count)
		}
		// Of git's the title has them.
		counts := counted(p, sum.added, sum.removed) if !v.git else nil
		draw_tabs(app, x, y, end - spans_width(counts) - 1, names[:], scope_of(v))
		draw_spans(app, end - spans_width(counts), y, end, counts)
		y += 1
		if roomy {
			draw_rule(app, y)
			y += 1
		}
	}
	if v.writing {
		// What it is on, and the comment.
		line := v.lines[v.chosen]
		place := fmt.tprintf("step %d", v.chosen + 1) if v.of == .Plan else quoted_line(line) if v.of == .Answer else v.files[line.file] if line.kind == .File else fmt.tprintf("%s:%d", v.files[line.file], line.code.number)
		put(s, x, bottom - 2, fitted(fmt.tprintf("Comment on %s", place), end - x), {fg = p[.Accent].fg, bold = true})
		draw_search(app, x, bottom - 1, end, "What should change here?" if v.of == .Changes else "What should be otherwise?")
		bottom -= 2
		if roomy {
			bottom -= 1
			draw_rule(app, bottom)
		}
	}
	RAIL_FILES :: 30
	if v.of == .Changes && s.width >= WIDE && sum.files > 0 {
		draw_review_files(app, x, y, RAIL_FILES, bottom - y)
		x += RAIL_FILES + 3
	}
	rows := max(bottom - y, 1)
	app.dialog.rows = rows
	draw_review_lines(app, x, y, end - x, rows)

	enter, escape := Key{code = .Enter}, Key{code = .Escape}
	if v.writing {
		draw_hints(app, b, {hint(enter, "keep it"), hint(escape, "back")})
		return
	}
	noted := v.lines[v.chosen].note != ""
	hints := make([dynamic]Hint)
	if can_comment(v.lines[v.chosen].kind) {
		append(&hints, hint(enter, "open" if closed_file(v) else "change comment" if noted else "comment"))
	}
	if noted {
		append(&hints, hint({code = .Delete}, "drop it"))
	}
	append(&hints, Hint{sign = "↑↓", does = "step" if v.of == .Plan else "line"})
	if v.of == .Changes {
		NEXT := [3]string{"whole session", "uncommitted" if v.asked == "." else fitted(v.asked, 24), "last turn"}
		append(&hints, Hint{sign = "←→", does = "file"}, hint({code = .Tab}, NEXT[scope_of(v)]), hint(SWITCH_LAYOUT, "stacked" if v.side > 0 else "side by side"))
	}
	if v.of == .Answer && len(v.files) > 1 {
		append(&hints, Hint{sign = "←→", does = "answer"})
	}
	if v.git {
		append(&hints, hint(READ_AGAIN, "read again"))
	}
	append(&hints, hint(escape, "close" if tally(v, true).notes + tally(v, true, git = true).notes + len(v.orphans) == 0 else "comments to the message"))
	draw_hints(app, b, hints[:])
}

@(private)
draw_review_files :: proc(app: ^App, x, y, width, rows: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	seen := make([dynamic]int, context.temp_allocator)
	at := 0
	for line, i in v.lines {
		if line.kind == .File && in_review(v, line) {
			at = len(seen) if line.file <= v.lines[v.chosen].file else at
			append(&seen, i)
		}
	}
	top := rail_top(app, .Review_Files, &v.rail, at, rows, len(seen))
	end := x + width - 1
	for n, i in seen[top:min(top + rows, len(seen))] {
		line := v.lines[n]
		here := line.file == v.lines[v.chosen].file
		if here {
			put(s, x, y + i, CHOSEN, {fg = p[.Accent].fg})
		}
		sum := tally(v, v.whole, line.file, v.git, n)
		spans := counted(p, sum.added, sum.removed)
		if sum.notes > 0 {
			spans = with(spans, {fmt.tprintf(" ✎%d", sum.notes), {fg = p[.Accent].fg}})
		}
		tail := end - spans_width(spans)
		put(s, x + 2, y + i, tail_of(line.text, tail - x - 2), {fg = p[.Accent if here else .Foreground].fg, bold = here}, tail)
		draw_spans(app, tail, y + i, end, spans)
		append(&app.view.regions, Region{x, y + i, width, 1, .Option, n, {}})
	}
	draw_scroll(app, .Review_Files, x, x + width, y, rows, top, len(seen))
}

// beside_last says whether a line has no rows of its own, but the last one's.
@(private)
beside_last :: proc(v: ^Review, n: int) -> bool {
	return v.side > 0 && v.lines[n].follows
}

// review_rows is a line as it is drawn. Only the one stood on is told whole:
// each of the others has one row, and one for its comment.
@(private)
review_rows :: proc(app: ^App, n, width: int) -> []Line {
	v := app.dialog.review
	line := v.lines[n]
	if v.side == 0 || line.kind != .Code || line.code.fresh {
		return line_rows(app, n, line, width)
	}
	context.allocator = context.temp_allocator
	switch {
	case line.follows:
		// It is on the rows of the one it follows.
		return nil
	case line.leads:
		return abreast(line_rows(app, n, line, v.side), line_rows(app, n + 1, v.lines[n + 1], v.side), v.side)
	case line.code.sign == '-':
		return abreast(line_rows(app, n, line, v.side), nil, v.side)
	case line.code.sign == '+':
		return abreast(nil, line_rows(app, n, line, v.side), v.side)
	}
	was := line
	was.code, was.note = as_was(line.code), ""
	return abreast(line_rows(app, n, was, v.side), line_rows(app, n, line, v.side), v.side)
}

@(private)
line_rows :: proc(app: ^App, n: int, line: Review_Line, width: int) -> []Line {
	p, v := &app.palette, app.dialog.review
	context.allocator = context.temp_allocator
	here := n == v.chosen
	rows := make([dynamic]Line)
	muted := Style{fg = p[.Muted].fg}
	switch line.kind {
	case .File:
		if n > 0 {
			append(&rows, Line{})
		}
		spans := counted(p, line.added, line.removed)
		if line.about != "" {
			spans = with(spans, {fmt.tprintf("  %s", line.about), muted})
		}
		if line.folds {
			closed := n + 1 < len(v.lines) && v.lines[n + 1].folded
			append(&rows, Line{spans = one("▸ " if closed else "▾ ", muted)})
		} else {
			append(&rows, Line{})
		}
		row := &rows[len(rows) - 1]
		// What is said of it gives way before its name does.
		room := max(width - 2 - spans_width(row.spans), 1)
		name := tail_of(line.text, max(room - spans_width(spans), min(width_of(line.text), room / 2)))
		head := with(row.spans, {name, {fg = p[.Accent if here else .Foreground].fg, bold = true}})
		row.spans = slice.concatenate([][]Span{head, spans})
	case .Change:
		spans := counted(p, line.added, line.removed)
		append(&rows, Line{spans = with(spans, {fitted(fmt.tprintf("  %s", line.text), width - spans_width(spans) - 1), muted})})
	case .Gap:
		if line.text == "" {
			append(&rows, ..lay_diff_line(line.code, p, width))
		} else {
			append(&rows, Line{spans = one(fitted(fmt.tprintf("       … %s", line.text), width - 1), muted)})
		}
	case .Told:
		if n > 0 {
			append(&rows, Line{})
		}
		append(&rows, ..wrap(one(tabs(line.text), muted), width - 1))
	case .Step:
		mark, tone, text := plan_mark(n, app.plan.done, app.busy)
		head := with(one(fmt.tprintf("  %s ", mark), {fg = p[tone].fg}), {fmt.tprintf("%2d  ", n + 1), muted})
		append(&rows, ..wrap(one(tabs(line.text), {fg = p[text].fg, bold = here}), width - 1, head, one(strings.repeat(" ", spans_width(head)), {})))
	case .Said:
		if line.apart {
			append(&rows, Line{})
		}
		if line.literal {
			head := one("  ▌ ", p[.Rule])
			append(&rows, ..wrap(one(line.text, {fg = p[.Inline_Code].fg}), width - 1, head, head))
			break
		}
		// The items it stands under are not told, only how far in it is.
		inset := len(line.text) - len(strings.trim_left_space(line.text))
		for made in markdown(line.text, width - inset, p) {
			append(&rows, Line{spans = slice.concatenate([][]Span{one(strings.repeat(" ", inset), {}), made.spans})})
		}
	case .Code:
		name := v.files[line.file]
		made := lay_diff_line(line.code, p, width, name[strings.last_index_byte(name, '.') + 1:])
		if !here && len(made) > 1 {
			made[0].spans = with(made[0].spans, {"…", {fg = p[.Muted].fg, bg = made[0].bg}})
			made = made[:1]
		} else if here {
			made[0].spans[0].style.fg, made[0].spans[0].style.bold = p[.Accent].fg, true
		}
		append(&rows, ..made)
	}
	if line.note != "" {
		style := Style{fg = p[.Foreground].fg}
		head := one("     ✎  ", {fg = p[.Accent].fg})
		made := wrap(one(tabs(line.note), style), width - 1, head, one("        ", style))
		append(&rows, ..(made if here else made[:1]))
	}
	return rows[:]
}

// pull_review has the lines begin with one, and stands on the nearest in view.
@(private)
pull_review :: proc(app: ^App, first, rows, width: int) {
	v := app.dialog.review
	v.top = 0
	left := first
	for line, n in v.lines {
		if in_review(v, line) && !beside_last(v, n) {
			v.top = n
			if left == 0 {
				break
			}
			left -= 1
		}
	}
	last, taken := v.top, 0
	for n in v.top ..< len(v.lines) {
		if in_review(v, v.lines[n]) {
			if taken += len(review_rows(app, n, width)); taken > rows {
				break
			}
			last = n
		}
	}
	// Two over it stay in view.
	if v.chosen < v.top + 2 {
		stand_on_line(v, min(v.top + 2, last), 1)
	} else if v.chosen > last {
		stand_on_line(v, last, -1)
	}
}

@(private)
draw_review_lines :: proc(app: ^App, edge, y, wide, rows: int) {
	s, p, v := &app.screen, &app.palette, app.dialog.review
	// Ahead of the lines is the cursor's column, and behind them the scroll bar's.
	x, width := edge + 2, max(wide - 4, 1)
	arrange_review(v, width, side_of(app.diffs, width) if v.of == .Changes else 0)
	if first, ok := pulled(app, .Review_Lines); ok {
		pull_review(app, first, rows, width)
	}
	// The heading over the one stood on comes with it, where that is near.
	stood := v.chosen - int(beside_last(v, v.chosen))
	v.top = min(v.top, max(stood - 2, 0))
	taken := 0
	for n := stood; n >= v.top; n -= 1 {
		if !in_review(v, v.lines[n]) {
			continue
		}
		if taken += len(review_rows(app, n, width)); taken > rows && n < stood {
			v.top = n + 1
			break
		}
	}
	v.top += int(beside_last(v, v.top))
	row, shown := 0, v.top
	for n in v.top ..< len(v.lines) {
		if !in_review(v, v.lines[n]) {
			continue
		}
		if beside_last(v, n) {
			shown = n
			continue
		}
		made := review_rows(app, n, width)
		// What stands apart needs no room over it at the top, and that room is not its.
		if kind := v.lines[n].kind; len(made) > 1 && (kind == .File || kind == .Said) && len(made[0].spans) == 0 {
			made = made[1:]
			row += int(row > 0)
		}
		if row >= rows {
			break
		}
		from := row
		for line in made {
			if row >= rows {
				break
			}
			if line.bg.set {
				fill(s, x, y + row, width, 1, line.bg)
			}
			draw_spans(app, x, y + row, x + width, line.spans)
			row += 1
		}
		// The sides are lines of their own to stand on, but for an unchanged one's.
		line := v.lines[n]
		right := edge + v.side + SPLIT
		sided := v.side > 0 && line.kind == .Code && !line.code.fresh
		if n == v.chosen {
			put(s, right if sided && line.code.sign == '+' else edge, y + from, CHOSEN, {fg = p[.Accent].fg})
		} else if line.leads && sided && n + 1 == v.chosen {
			put(s, right, y + from, CHOSEN, {fg = p[.Accent].fg})
		}
		if sided && line.leads {
			append(&app.view.regions, Region{edge, y + from, right - edge, row - from, .Dialog_Row, n, {}}, Region{right, y + from, v.side + 2, row - from, .Dialog_Row, n + 1, {}})
		} else if can_comment(line.kind) {
			append(&app.view.regions, Region{edge, y + from, width + 2, row - from, .Dialog_Row, n, {}})
		}
		shown = n
	}
	before, after := 0, 0
	for line, n in v.lines {
		counts := in_review(v, line) && !beside_last(v, n)
		before += int(n < v.top && counts)
		after += int(n > shown && counts)
	}
	if before + after > 0 {
		draw_scroll(app, .Review_Lines, edge, x + width + 1, y, rows, before, max(before + row + after, rows + 1))
	}
}
