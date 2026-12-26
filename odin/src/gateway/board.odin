package gateway

import "../../sdk/nc"
import "../history"
import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// Board is what evaluated code and cells put before the person: questions,
// notices that stand, and lines that stay on the screen. Every change is told
// whole, so a client only ever shows the last it was told.
Board :: struct {
	lock:      sync.Mutex,
	changed:   sync.Cond,
	asked:     int,
	questions: [dynamic]^Question,
	notices:   [dynamic]Standing,
	rows:      [dynamic]Standing,
}

@(private)
Question :: struct {
	id, session, title, detail: string,
	choices:                    []string,
	expires:                    time.Time,
	answer:                     string,
}

// Standing is a notice or a row under its key.
@(private)
Standing :: struct {
	// The cell that put it up; empty for evaluated code.
	cell:       string,
	// The one session it is shown in; empty is all.
	session:    string,
	key, text:  string,
	level:      nc.Level,
	// A row that leads to a session, and since when it tells of something that
	// goes on.
	opens:      string,
	since:      time.Time,
}

@(private)
LEVELS := [nc.Level]string {
	.Info    = "info",
	.Warning = "warning",
	.Error   = "error",
}

// The longest a question may wait.
@(private)
MAX_ASK :: 3600

@(private)
request_of_cell :: proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	return requested((^Gateway)(data), nil, cell, verb, arguments, cancel)
}

@(private)
request_of_session :: proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	live := (^Live)(data)
	return requested(live.g, live, cell, verb, arguments, cancel)
}

// requested carries out what code asked of the process around it. live is nil
// for a cell's own thread, which runs in no session.
@(private)
requested :: proc(g: ^Gateway, live: ^Live, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	#partial switch verb {
	case .Hear, .Outgoing, .Delivered, .Channel_State:
		return of_channel(g, cell, verb, arguments, cancel)
	case .Session:
		return strings.clone(live.past.id) if live != nil else "", ""
	case .Ask:
		return ask(g, live, arguments, cancel), ""
	case .Fork:
		if live == nil {
			return "", "there is no session here to fork"
		}
		return fork(live, arguments, cancel)
	case .Submit:
		if strings.trim_space(arguments[1]) == "" {
			return "", "the prompt is empty"
		}
		id := arguments[0]
		if id == "" {
			if live == nil {
				return "", "no session is behind this: name one, nc.submit(prompt, session)"
			}
			id = live.past.id
		}
		to: ^Live
		if to, problem = find(g, id); problem != "" {
			return
		}
		defer let_go(to)
		answer := enqueue(to, arguments[1])
		if answer.status == .rejected {
			return "", strings.clone(answer.message)
		}
		response, _ := wire.parse(fmt.tprintf("{{%s}}", answer.response), false, context.temp_allocator)
		return strings.clone(wire.str(response, "turn_id")), ""
	case .Session_Begin, .Session_Prompt, .Session_Stop, .Session_About, .Sessions, .Turn_About, .Session_Files:
		return of_sessions(g, cell, verb, arguments), ""
	case .Plan:
		if live != nil {
			done, _ := strconv.parse_int(arguments[0], 10)
			b := strings.builder_make(context.temp_allocator)
			begin(&b, .Plan)
			wire.raw_member(&b, "steps", fmt.tprintf("[%s]", organism.planned(done, arguments[1])))
			strings.write_byte(&b, '}')
			sync.guard(&live.lock)
			broadcast(live, strings.to_string(b))
		}
	case .Notice:
		level, _ := strconv.parse_int(arguments[1], 10)
		notice(g, live, {cell = cell, text = arguments[0], level = nc.Level(clamp(level, 0, 2)), key = arguments[2]})
	case .Row:
		session := arguments[2]
		if session == "" && cell == "" && live != nil {
			session = live.past.id
		}
		// It is one line, whatever it holds.
		line := strings.join(strings.fields(arguments[1], context.temp_allocator), " ", context.temp_allocator)
		show_row(g, {cell = cell, session = session, key = arguments[0], text = line})
	}
	return
}

// show_row puts a row up, or with no text takes it down.
@(private)
show_row :: proc(g: ^Gateway, row: Standing) {
	sync.guard(&g.board.lock)
	put_up(&g.board.rows, row)
	tell_all(g, rows_frame(g))
}

// put_up replaces what is under the key, or with no text takes it down. The
// caller holds the board's lock.
@(private)
put_up :: proc(all: ^[dynamic]Standing, s: Standing) {
	context.allocator = runtime.heap_allocator()
	for &old, i in all {
		if old.cell == s.cell && old.session == s.session && old.key == s.key {
			if s.text == "" {
				discard_standing(old)
				ordered_remove(all, i)
			} else {
				was := old
				old = kept_standing(s)
				discard_standing(was)
			}
			return
		}
	}
	if s.text != "" {
		append(all, kept_standing(s))
	}
}

@(private)
kept_standing :: proc(s: Standing) -> Standing {
	return {strings.clone(s.cell), strings.clone(s.session), strings.clone(s.key), strings.clone(s.text), s.level, strings.clone(s.opens), s.since}
}

@(private)
discard_standing :: proc(s: Standing) {
	for text in ([]string{s.cell, s.session, s.key, s.text, s.opens}) {
		delete(text)
	}
}

@(private)
Side :: enum {
	Cell,
	Session,
}

// take_down removes all that a cell, or a session's code, put up. What leads to
// another session goes with that one's work.
@(private)
take_down :: proc(g: ^Gateway, side: Side, name: string) {
	sync.guard(&g.board.lock)
	for all in ([]^[dynamic]Standing{&g.board.notices, &g.board.rows}) {
		for i := len(all) - 1; i >= 0; i -= 1 {
			if (all[i].cell if side == .Cell else all[i].session) == name && (side == .Cell || all[i].opens == "") {
				discard_standing(all[i])
				ordered_remove(all, i)
			}
		}
	}
	tell_all(g, rows_frame(g))
}

@(private)
cell_stopped :: proc(data: rawptr, cell: string) {
	take_down((^Gateway)(data), .Cell, cell)
}

@(private)
commands_changed :: proc(data: rawptr) {
	tell_all((^Gateway)(data), frame("", typed(.Commands_Changed, "")))
}

@(private)
notice :: proc(g: ^Gateway, live: ^Live, s: Standing) {
	b := strings.builder_make(context.temp_allocator)
	begin(&b, .Notice)
	wire.str_member(&b, "text", s.text)
	wire.str_member(&b, "level", LEVELS[s.level])
	if s.cell != "" {
		wire.str_member(&b, "cell", s.cell)
	}
	if s.key != "" {
		wire.str_member(&b, "key", s.key)
	}
	strings.write_byte(&b, '}')
	if s.key == "" && s.cell == "" && live != nil {
		// Evaluated code speaks to who reads its session.
		sync.guard(&live.lock)
		broadcast(live, strings.to_string(b))
		return
	}
	sync.guard(&g.board.lock)
	if s.key != "" {
		put_up(&g.board.notices, s)
	}
	if s.text != "" {
		tell_all(g, frame("", strings.to_string(b)))
	}
}

// standing_text is the notices that stand, as the model reads them ahead of a prompt.
@(private)
standing_text :: proc(g: ^Gateway) -> string {
	sync.guard(&g.board.lock)
	b := strings.builder_make(context.temp_allocator)
	for s in g.board.notices {
		fmt.sbprintf(&b, "%s: %s%s: %s\n", LEVELS[s.level], s.cell, fmt.tprintf("%s%s", "." if s.cell != "" else "", s.key), s.text)
	}
	return strings.to_string(b)
}

// tell_all sends a line to every client, or to those that put questions to a person.
@(private)
tell_all :: proc(g: ^Gateway, line: string, answering := false) {
	sync.guard(&g.lock)
	for peer in g.peers {
		if !answering || peer.answers {
			send(peer, line)
		}
	}
}

@(private)
rows_frame :: proc(g: ^Gateway) -> string {
	b := strings.builder_make(context.temp_allocator)
	begin(&b, .Rows)
	strings.write_string(&b, `,"rows":[`)
	for row in g.board.rows {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "key", row.key)
		wire.str_member(&b, "text", row.text)
		if row.session != "" {
			wire.str_member(&b, "session_id", row.session)
		}
		if row.opens != "" {
			wire.str_member(&b, "opens", row.opens)
		}
		if row.since != {} {
			wire.raw_member(&b, "seconds", fmt.tprint(int(time.duration_seconds(time.since(row.since)))))
		}
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	return frame("", strings.to_string(b))
}

// asking_sessions is those that wait for an answer. The temp allocator's.
@(private)
asking_sessions :: proc(g: ^Gateway) -> []string {
	ids := make([dynamic]string, context.temp_allocator)
	sync.guard(&g.board.lock)
	for q in g.board.questions {
		if q.answer == "" && q.session != "" {
			append(&ids, strings.clone(q.session, context.temp_allocator))
		}
	}
	return ids[:]
}

@(private)
questions_frame :: proc(g: ^Gateway) -> string {
	at :: proc(t: time.Time) -> string {
		text, _ := time.time_to_rfc3339(t, 0, true, context.temp_allocator)
		return text
	}
	b := strings.builder_make(context.temp_allocator)
	begin(&b, .Questions)
	wire.str_member(&b, "now", at(time.now()))
	strings.write_string(&b, `,"questions":[`)
	for q in g.board.questions {
		if q.answer != "" {
			continue
		}
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "question_id", q.id)
		if q.session != "" {
			wire.str_member(&b, "session_id", q.session)
		}
		wire.str_member(&b, "title", q.title)
		wire.str_member(&b, "detail", q.detail)
		wire.member(&b, "choices")
		strings.write_byte(&b, '[')
		for choice in q.choices {
			wire.comma(&b)
			wire.quote(&b, choice)
		}
		strings.write_byte(&b, ']')
		wire.str_member(&b, "expires_at", at(q.expires))
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	return frame("", strings.to_string(b))
}

// show_board gives a client the board as it is, and every change from then on.
@(private)
show_board :: proc(peer: ^Peer, answers: bool) {
	g := peer.g
	sync.guard(&g.board.lock)
	{
		sync.guard(&g.lock)
		peer.answers = answers
	}
	if len(g.board.rows) > 0 {
		send(peer, rows_frame(g))
	}
	if answers && len(g.board.questions) > 0 {
		send(peer, questions_frame(g))
	}
}

@(private)
someone_answers :: proc(g: ^Gateway) -> bool {
	sync.guard(&g.lock)
	for peer in g.peers {
		if peer.answers {
			return true
		}
	}
	return false
}

// ask puts a question up and waits. Empty is that nobody answered.
@(private)
ask :: proc(g: ^Gateway, live: ^Live, arguments: []string, cancel: ^bool) -> string {
	context.allocator = runtime.heap_allocator()
	if !someone_answers(g) {
		if live != nil {
			on_notice(live, fmt.tprintf("it asked, and nobody answered: %s", arguments[0]))
		}
		return ""
	}
	seconds, _ := strconv.parse_int(arguments[2], 10)
	q := Question {
		session = live.past.id if live != nil else "",
		title   = fmt.aprintf("%s · %s", history.title(live.past), arguments[0]) if live != nil && live.past.errand != "" else arguments[0],
		detail  = arguments[1],
		choices = arguments[3:],
		expires = time.time_add(time.now(), time.Duration(clamp(seconds, 1, MAX_ASK)) * time.Second),
	}
	if len(q.choices) == 0 {
		q.choices = {"Allow", "Deny"}
	}
	pop_question(g, live, q.title)
	b := &g.board
	sync.guard(&b.lock)
	b.asked += 1
	q.id = fmt.tprintf("q-%d", b.asked)
	append(&b.questions, &q)
	tell_all(g, questions_frame(g), answering = true)
	for q.answer == "" && time.diff(time.now(), q.expires) > 0 {
		if sync.atomic_load(cancel) || sync.atomic_load(&g.stopping) || !someone_answers(g) {
			break
		}
		sync.cond_wait_with_timeout(&b.changed, &b.lock, 100 * time.Millisecond)
	}
	for other, i in b.questions {
		if other == &q {
			ordered_remove(&b.questions, i)
			break
		}
	}
	if q.answer == "" {
		tell_all(g, questions_frame(g), answering = true)
	}
	return q.answer
}

@(private)
answer_question :: proc(g: ^Gateway, id, session, answer: string) -> Answer {
	sync.guard(&g.board.lock)
	for q in g.board.questions {
		if q.id != id {
			continue
		}
		if session != "" && q.session != "" && session != q.session {
			return rejected("question_session_mismatch", "that question is another session's")
		}
		if q.answer != "" {
			return rejected("already_answered", "it was answered already")
		}
		for choice in q.choices {
			if choice == answer {
				q.answer = strings.clone(answer, runtime.heap_allocator())
				sync.cond_broadcast(&g.board.changed)
				tell_all(g, questions_frame(g), answering = true)
				return accepted("answered")
			}
		}
		return rejected("unknown_choice", fmt.tprintf("%q is not one of its choices", answer))
	}
	return rejected("unknown_question", "no question with that id waits for an answer")
}
