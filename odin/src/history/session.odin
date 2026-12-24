// history gives sessions their past: it records a conversation in the store as
// it happens, and works out from the store what a session looks like now.
//
// Turns form a tree. Each names the one before it, and a session has one head.
// What a session shows is the head's line of ancestors, and everything else
// about it (its messages, what was evicted, its state) is read off that line.
// So undo only moves the head, a fork is a new session whose first turn names a
// turn of another, and nothing is ever rewritten.
package history

import "../engine"
import "../snapshot"
import "../store"
import "../wire"
import "core:fmt"
import "core:math/rand"
import "core:strings"
import "core:sync"

// The kinds, under the Lisp build's names where it has the same fact.
CREATED :: "session.created"
TITLE :: "session.title"
HEAD_MOVED :: "session.head_moved"
CAPTURED :: "session.workspace_captured"
EVICTED :: "session.context.evicted"
STATE :: "session.state_set"
WINDOW :: "provider.window_observed"
STARTED :: "turn.started"
RESUMED :: "turn.resume_claimed"
ANSWER :: "turn.assistant_message_completed"
CALL :: "turn.tool_call_started"
RESULT :: "turn.tool_result"
COMPLETED :: "turn.completed"
FAILED :: "turn.failed"
CANCELLED :: "turn.cancelled"

@(private)
ENDS :: "('" + COMPLETED + "', '" + FAILED + "', '" + CANCELLED + "')"

// A turn cut off by a crash is taken up again at most this often: it may be what crashes.
MAX_RESUMES :: 3

TITLE_LENGTH :: 64

Session :: struct {
	log:            ^store.Store,
	id, folder:     string,
	// The session and turn it was forked from.
	parent, anchor: string,
	// Whose events it sees, and up to where: itself, then its ancestors.
	lineage:        []Segment,

	// Guards what follows: evaluated code records state from its own threads.
	lock:           sync.Mutex,
	// The seq of its creation, 0 until something is recorded in it.
	created:        int,
	// The turn it stands on; empty before the first.
	head:           string,
	// The turn that is running, or that a crash left open. It is also the head.
	turn:           string,

	// Files are copied here when has_copies; else why_not says why they are not.
	copies:         snapshot.Folder,
	has_copies:     bool,
	why_not:        string,
	before:         string,
	conversation:   ^engine.Session,
	observer:       engine.Observer,
}

@(private)
Segment :: struct {
	session: string,
	// Its events from this seq on are not seen; 0 is no end.
	until:   int,
}

// begin makes a session that is stored once something happens in it.
begin :: proc(log: ^store.Store, folder: string) -> ^Session {
	s := new(Session)
	s.log = log
	s.id = new_id("s-", 8)
	s.folder = strings.clone(folder)
	s.lineage = make([]Segment, 1)
	s.lineage[0] = {s.id, 0}
	return s
}

// fork makes a session that goes on from where `from` stands.
fork :: proc(from: ^Session) -> (s: ^Session, problem: string) {
	if from.turn != "" {
		return nil, "a turn is not finished; let it end first"
	}
	if from.head == "" {
		return nil, "there is nothing to fork yet"
	}
	s = begin(from.log, from.folder)
	s.parent, s.anchor, s.head = from.id, from.head, from.head
	last: int
	if last, problem = store.number(from.log, "select max(seq) from events"); problem != "" {
		return nil, problem
	}
	s.lineage = inherited(s.id, from.lineage, last + 1)
	return s, ""
}

@(private)
inherited :: proc(id: string, from: []Segment, until: int) -> []Segment {
	line := make([]Segment, len(from) + 1)
	line[0] = {id, 0}
	copy(line[1:], from)
	line[1].until = until
	return line
}

@(private)
new_id :: proc(prefix: string, length: int) -> string {
	LETTERS := "0123456789ABCDEFGHJKMNPQRSTVWXYZ"
	b := strings.builder_make()
	strings.write_string(&b, prefix)
	for _ in 0 ..< length {
		strings.write_byte(&b, LETTERS[rand.int_max(len(LETTERS))])
	}
	return strings.to_string(b)
}

// open takes up a stored session, for this process alone.
open :: proc(log: ^store.Store, id: string) -> (s: ^Session, problem: string) {
	line: []Segment
	born: store.Event
	if line, born, problem = lineage(log, id); problem != "" {
		return
	}
	if holder, ok := store.claim(log, born.seq); !ok {
		return nil, fmt.aprintf("%s is open in another nodecode-odin, process %d", id, holder)
	}
	about, _ := wire.parse(born.payload)
	s = new(Session)
	s.log, s.id, s.created, s.lineage = log, born.session, born.seq, line
	s.folder = wire.str(about, "cwd")
	s.parent, s.anchor = wire.str(about, "parent"), wire.str(about, "anchor-turn-id")
	s.head = s.anchor
	last: []store.Event
	if last, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind in ('" + STARTED + "', '" + HEAD_MOVED + "') order by e.seq desc limit 1", id); problem != "" {
		return nil, problem
	}
	if len(last) > 0 {
		s.head = last[0].turn
		if last[0].kind == HEAD_MOVED {
			moved, _ := wire.parse(last[0].payload)
			s.head = wire.str(moved, "target-turn-id")
		} else {
			ended: int
			if ended, problem = store.number(log, "select count(*) from events where turn = ? and kind in " + ENDS, s.head); problem != "" {
				return nil, problem
			}
			if ended == 0 {
				s.turn = s.head
			}
		}
	}
	return s, ""
}

@(private)
lineage :: proc(log: ^store.Store, id: string) -> (line: []Segment, born: store.Event, problem: string) {
	found: []store.Event
	if found, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind = '" + CREATED + "'", id); problem != "" {
		return
	}
	if len(found) == 0 {
		return nil, {}, fmt.aprintf("there is no session %s", id)
	}
	born = found[0]
	about, _ := wire.parse(born.payload)
	parent := wire.str(about, "parent")
	if parent == "" {
		line = make([]Segment, 1)
		line[0] = {born.session, 0}
		return
	}
	above: []Segment
	if above, _, problem = lineage(log, parent); problem != "" {
		return
	}
	// Later forks of one session may be created long after they branched off.
	return inherited(born.session, above, wire.integer(about, "until") or_else born.seq), born, ""
}

// leave lets another process open the session.
leave :: proc(s: ^Session) {
	if s.created != 0 {
		store.release(s.log, s.created)
	}
}

// record appends events to the session, creating it first if need be, and
// answers the seq of the first. The caller holds the lock.
@(private)
record :: proc(s: ^Session, events: ..store.Event) -> (first: int, problem: string) {
	all := make([dynamic]store.Event, context.temp_allocator)
	if s.created == 0 {
		b := strings.builder_make(context.temp_allocator)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "cwd", s.folder)
		if s.parent != "" {
			wire.str_member(&b, "parent", s.parent)
			wire.str_member(&b, "anchor-turn-id", s.anchor)
			wire.member(&b, "until")
			fmt.sbprint(&b, s.lineage[1].until)
		}
		strings.write_byte(&b, '}')
		append(&all, store.Event{kind = CREATED, payload = strings.to_string(b)})
	}
	append(&all, ..events)
	for &event in all {
		event.session = s.id
	}
	if first, problem = store.append_events(s.log, ..all[:]); problem != "" {
		return
	}
	if s.created == 0 {
		s.created = first
		// Nobody else can hold a session that was not there a moment ago.
		store.claim(s.log, first)
		first += 1
	}
	return
}

// note records one event at the turn the session stands on.
@(private)
note :: proc(s: ^Session, kind, text: string, members: ..[2]string) -> (seq: int, problem: string) {
	sync.guard(&s.lock)
	return record(s, {turn = s.turn if s.turn != "" else s.head, kind = kind, text = text, payload = object(..members)})
}

@(private)
object :: proc(members: ..[2]string) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	for member in members {
		if member[1] != "" {
			wire.str_member(&b, member[0], member[1])
		}
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

// set_state keeps a value nc.state_set was given. Undo takes it back with its turn.
set_state :: proc(s: ^Session, key, value: string) -> (problem: string) {
	_, problem = note(s, STATE, value, {"key", key})
	return
}

rename :: proc(s: ^Session, title: string) -> (problem: string) {
	if s.created == 0 {
		return "a session has no name before its first prompt"
	}
	if strings.contains_any(title, "\r\n") || strings.rune_count(title) > TITLE_LENGTH {
		return fmt.aprintf("a name is one line of at most %d characters", TITLE_LENGTH)
	}
	_, problem = note(s, TITLE, title)
	return
}

Entry :: struct {
	id, folder, title, at: string,
	turns:                 string,
	// Its last turn never ended: it is running somewhere, or a crash cut it off.
	open:                  bool,
}

// list is the stored sessions, the most recently used first. An empty folder takes all.
list :: proc(log: ^store.Store, folder: string, limit: int) -> (entries: []Entry, problem: string) {
	found: [][]string
	found, problem = store.rows(log, `
with s as (select session, json_extract(payload, '$.cwd') as cwd,
    (select max(seq) from events where session = c.session) as last
  from events c where kind = '` + CREATED + `')
select session, cwd, coalesce(
    (select nullif(text, '') from (select text from events where session = s.session and kind = '` + TITLE + `' order by seq desc limit 1)),
    (select text from events where session = s.session and kind = '` + STARTED + `' order by seq limit 1), ''),
  (select at from events where seq = s.last),
  (select count(*) from events where session = s.session and kind = '` + STARTED + `'),
  (select count(*) from events t where t.session = s.session and t.kind = '` + STARTED + `'
    and not exists (select 1 from events x where x.turn = t.turn and x.kind in ` + ENDS + `))
from s where ? = '' or cwd = ? order by last desc limit ?`, folder, folder, limit)
	entries = make([]Entry, len(found))
	for row, i in found {
		entries[i] = {row[0], row[1], line_of(row[2], TITLE_LENGTH), row[3], row[4], row[5] != "0"}
	}
	return
}

// line_of is a text's first line, cut to length.
line_of :: proc(text: string, length: int) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	if strings.rune_count(line) <= length {
		return line
	}
	return fmt.aprintf("%s…", strings.cut(line, 0, length - 1))
}
