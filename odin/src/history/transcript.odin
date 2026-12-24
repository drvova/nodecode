package history

import "../engine"
import "../home"
import "../store"
import "../wire"
import "core:fmt"
import "core:mem/virtual"
import "core:strings"

INTERRUPTED :: "[interrupted: nodecode stopped before this evaluation ended. What it had done by then stands]"

// The head, at depth 0, and its ancestors. Its two arguments are both the head.
@(private)
CHAIN :: `with recursive chain(turn, depth) as (
  select ?, 0 where ? <> ''
  union all
  select json_extract(s.payload, '$.parent-turn-id'), depth + 1 from chain join events s on s.turn = chain.turn and s.kind = '` + STARTED + `'
    where json_extract(s.payload, '$.parent-turn-id') is not null) `

// chain_events is what the session shows, by place on the head's line: the
// session's events that belong to no turn, then each turn's. Not by age alone:
// after an undo, state can be set on a turn older than the one redo returns to.
@(private)
chain_events :: proc(s: ^Session, kinds: string) -> (found: []store.Event, problem: string) {
	args := make([dynamic]store.Arg, context.temp_allocator)
	append(&args, s.head, s.head)
	seen := visible(s, &args)
	return store.events(s.log, fmt.tprintf("%s select %s from events e left join chain on chain.turn = e.turn where %s and (e.turn is null or chain.turn is not null) and e.kind in (%s) order by e.turn is not null, depth desc, e.seq", CHAIN, store.EVENT_COLUMNS, seen, kinds), ..args[:])
}

// visible is the condition that an event of e is the session's own, or an
// ancestor's from before the fork.
@(private)
visible :: proc(s: ^Session, args: ^[dynamic]store.Arg) -> string {
	b := strings.builder_make(context.temp_allocator)
	for segment, i in s.lineage {
		strings.write_string(&b, "(" if i == 0 else " or ")
		append(args, segment.session)
		if segment.until == 0 {
			strings.write_string(&b, "e.session = ?")
		} else {
			strings.write_string(&b, "(e.session = ? and e.seq < ?)")
			append(args, segment.until)
		}
	}
	strings.write_byte(&b, ')')
	return strings.to_string(b)
}

// load rebuilds a conversation from the store, and ties it to the session so
// that what happens next is recorded. It answers the state evaluated code kept,
// which lasts until the next load, as all it reads does.
load :: proc(s: ^Session, c: ^engine.Session) -> (state: map[string]string, problem: string) {
	before := s.memory
	s.memory = {}
	defer virtual.arena_destroy(&before)
	heap := context.allocator
	context.allocator = virtual.arena_allocator(&s.memory)
	defer if problem != "" {
		problem = strings.clone(problem, heap)
	}
	found: []store.Event
	found, problem = chain_events(s, "'" + STARTED + "', '" + ANSWER + "', '" + CALL + "', '" + RESULT + "', '" + EVICTED + "', '" + STATE + "'")
	if problem != "" {
		return
	}
	messages := make([dynamic]engine.Message)
	c.floor, c.floor_seq = 0, 0
	for event in found {
		about, _ := wire.parse(event.payload)
		switch event.kind {
		case STARTED:
			settle(&messages)
			append(&messages, engine.Message{role = .User, seq = event.seq, text = event.text, instructions = wire.str(about, "instructions"), aside = wire.str(about, "aside")})
		case ANSWER:
			settle(&messages)
			m := engine.Message{role = .Assistant, seq = event.seq, text = event.text, prefix = wire.str(about, "prefix")}
			for t in wire.array(about, "thinking") {
				append(&m.thinking, engine.Thinking{wire.str(t, "text"), wire.str(t, "signature"), wire.str(t, "redacted")})
			}
			m.usage = {
				input = wire.integer(about, "usage", "input"),
				output = wire.integer(about, "usage", "output"),
				cache_read = wire.integer(about, "usage", "cache-read"),
				cache_write = wire.integer(about, "usage", "cache-write"),
			}
			append(&messages, m)
		case CALL:
			if len(messages) > 0 {
				append(&messages[len(messages) - 1].calls, engine.Tool_Call{wire.str(about, "id"), wire.str(about, "name"), event.text})
			}
		case RESULT:
			append(&messages, engine.Message{role = .Tool, seq = event.seq, text = event.text, call_id = wire.str(about, "id")})
		case EVICTED:
			c.floor = max(c.floor, wire.integer(about, "through"))
			c.floor_seq = max(c.floor_seq, event.seq)
		case STATE:
			state[wire.str(about, "key")] = event.text
		}
	}
	settle(&messages)
	delete(c.messages)
	c.messages = messages

	if problem = learned_window(s.log, &c.provider); problem != "" {
		return
	}
	spent: [][]string
	spent, problem = store.rows(s.log, "select total(json_extract(payload, '$.usage.input')), total(json_extract(payload, '$.usage.output')), total(json_extract(payload, '$.usage.cache-read')), total(json_extract(payload, '$.usage.cache-write')) from events where session = ? and kind = '" + ANSWER + "'", s.id)
	if problem != "" {
		return
	}
	c.usage = {count(spent[0][0]), count(spent[0][1]), count(spent[0][2]), count(spent[0][3])}

	s.conversation = c
	c.journal = {data = s, wrote = wrote, evicted = evicted, too_long = too_long}
	return
}

// learned_window lowers a provider's window to what its refusals taught.
learned_window :: proc(log: ^store.Store, p: ^home.Provider) -> (problem: string) {
	learned: int
	learned, problem = store.number(log, "select json_extract(payload, '$.tokens') from events where kind = '" + WINDOW + "' and json_extract(payload, '$.provider') = ? and json_extract(payload, '$.model') = ? order by seq desc limit 1", p.id, p.model)
	if learned > 0 && (p.window == 0 || learned < p.window) {
		p.window = learned
	}
	return
}

// shown is the events the session shows past a seq: what its messages, calls
// and turns' ends were, in order.
shown :: proc(s: ^Session, after: int) -> (found: []store.Event, problem: string) {
	if found, problem = chain_events(s, "'" + STARTED + "', '" + ANSWER + "', '" + CALL + "', '" + RESULT + "', '" + COMPLETED + "', '" + FAILED + "', '" + CANCELLED + "'"); problem != "" {
		return
	}
	from := 0
	for from < len(found) && found[from].seq <= after {
		from += 1
	}
	return found[from:], ""
}

// can_resume says whether a client that read up to `cursor` holds the start of
// what the session shows: the log goes that far and the head has not moved since.
can_resume :: proc(s: ^Session, cursor: int) -> bool {
	last, problem := store.number(s.log, "select max(seq) from events")
	moves, moves_problem := store.number(s.log, "select count(*) from events where session = ? and seq > ? and kind = '" + HEAD_MOVED + "'", s.id, cursor)
	return cursor > 0 && problem == "" && moves_problem == "" && cursor <= last && moves == 0
}

// settle answers the calls of the last answer that have no result, which is
// how a crash leaves them. Results come in the order of their calls.
@(private)
settle :: proc(messages: ^[dynamic]engine.Message) {
	at := len(messages) - 1
	for at >= 0 && messages[at].role == .Tool {
		at -= 1
	}
	if at < 0 || messages[at].role != .Assistant {
		return
	}
	calls := messages[at].calls[:]
	seq := messages[len(messages) - 1].seq
	for call in calls[min(len(messages) - 1 - at, len(calls)):] {
		append(messages, engine.Message{role = .Tool, seq = seq, call_id = call.id, text = INTERRUPTED})
	}
}
