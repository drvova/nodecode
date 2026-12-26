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
import "core:mem/virtual"
import "core:slice"
import "core:strings"
import "core:sync"

// The kinds, under the Lisp build's names where it has the same fact.
CREATED :: "session.created"
TITLE :: "session.title"
PINNED :: "session.pinned"
HEAD_MOVED :: "session.head_moved"
CAPTURED :: "session.workspace_captured"
EVICTED :: "session.context.evicted"
EDITED :: "session.context.edited"
STATE :: "session.state_set"
// Something the model is to be told with the next prompt.
WORD :: "session.word_left"
// A request beside the conversation, and what it spent.
SIDE_CALL :: "side_call.usage"
// The model a person chose. It belongs to no turn, so no undo takes it back.
SELECTED :: "session.model_selected"
WINDOW :: "provider.window_observed"
STARTED :: "turn.started"
RESUMED :: "turn.resume_claimed"
ANSWER :: "turn.assistant_message_completed"
CALL :: "turn.tool_call_started"
RESULT :: "turn.tool_result"
COMPLETED :: "turn.completed"
FAILED :: "turn.failed"
CANCELLED :: "turn.cancelled"
// Files the turn changed by no step of its own that says so. It comes after the
// turn's end, which waits for nothing.
CHANGED :: "turn.files_changed"
// The process that ran the turn stopped in good order, so taking it up again is no retry.
RELEASED :: "turn.released"
// A prompt that waits its turn. Its turn's id is settled when it is admitted.
QUEUED :: "session.prompt_queued"
WITHDRAWN :: "session.prompt_withdrawn"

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
	// The cell that began it, and whether for a task alone, like a fork.
	cell:           string,
	apart:          bool,
	// The session it is an errand of, and the one that its spending counts to,
	// where that is another and its id does not say so.
	errand, payer:  string,
	// Whose events it sees, and up to where: itself, then its ancestors.
	lineage:        []Segment,

	// Guards what follows: evaluated code records state from its own threads.
	lock:           sync.Mutex,
	// The seq of its creation, 0 until something is recorded in it.
	created:        int,
	// The turn it stands on; empty before the first.
	head:           string,
	// The turn that the folder's files are as of. It is the head, unless the
	// conversation moved without them.
	files:          string,
	// The turn that is running, or that a crash left open. It is also the head.
	turn:           string,

	// Files are copied here when has_copies; else why_not says why they are not.
	copies:         snapshot.Folder,
	has_copies:     bool,
	why_not:        string,
	before:         string,
	// The last turn that ended, until its changes were looked for.
	last:           Span,
	conversation:   ^engine.Session,
	observer:       engine.Observer,
	// What load read, for as long as the conversation is the one it built.
	memory:         virtual.Arena,

	// The model chosen for the session, or for the one it was forked from. Guarded
	// by lock; written with the first prompt when there was none yet.
	pick:           Target,
	unwritten:      bool,
	// The one the session had before that, with its effort; empty without any.
	earlier:        Target,
	// The model the last turn shown was asked of, where that turn named one.
	asked:          Target,
	// What the next prompt's turn is to be: its id, and the command it came by.
	next:           Origin,
	// Told of every event, in order, right after it is stored and under the lock.
	watch:          proc(data: rawptr, events: []store.Event),
	watcher:        rawptr,
	// Nothing more is recorded: the process is stopping.
	frozen:         bool,
}

Origin :: struct {
	turn, command: string,
	// Nobody typed it: a background evaluation's end began this turn.
	wake:          bool,
	// The cell that asked.
	cell:          string,
	// What a person typed, where the prompt was made of it.
	typed:         string,
	// The model for this turn alone; empty is the session's.
	target:        Target,
}

// Target is a model and how hard it is to think. An empty effort is what the
// settings say; "auto" sends none.
Target :: struct {
	provider, model, effort: string,
}

@(private)
Segment :: struct {
	session: string,
	// Its events from this seq on are not seen; 0 is no end.
	until:   int,
}

// begin makes a session that is stored once something happens in it.
begin :: proc(log: ^store.Store, folder: string, id := "") -> ^Session {
	s := new(Session)
	s.log = log
	s.id = strings.clone(id) if id != "" else new_session()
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
	s.parent, s.anchor, s.head, s.files = from.id, from.head, from.head, from.files
	s.pick, s.earlier = from.pick, from.earlier
	last: int
	if last, problem = store.number(from.log, "select max(seq) from events"); problem != "" {
		return nil, problem
	}
	s.lineage = inherited(s.id, from.lineage, last + 1)
	return s, ""
}

// A session the organism made for one task has an id that says so.
FORK_PREFIX :: "s-fork-"

is_fork :: proc(id: string) -> bool {
	return strings.has_prefix(id, FORK_PREFIX)
}

// payer is the session whose spending this one's is: a fork works for its parent,
// and an errand for its sender.
payer :: proc(s: ^Session) -> string {
	if s.payer != "" {
		return s.payer
	}
	return s.parent if is_fork(s.id) else s.id
}

// branch makes such a session from where `from` stands, or `back` turns
// earlier, or at one it shows. Its turn may be open: a call in it that has no
// result yet reads as interrupted there. A blank one begins ahead of the first
// turn. An empty id is one made for the task. With finished an open turn is left out.
branch :: proc(from: ^Session, back := 0, turn := "", id := "", blank := false, finished := false) -> (s: ^Session, problem: string) {
	back := back
	sync.guard(&from.lock)
	line: []string
	if line, problem = chain(from, from.head); problem != "" {
		return
	}
	if turn != "" {
		found: bool
		if back, found = slice.linear_search(line, turn); !found {
			return nil, fmt.aprintf("%s is no turn that %s shows", turn, from.id)
		}
	}
	if blank {
		back = len(line)
	} else if finished && from.turn != "" {
		back += 1
	}
	if back < 0 || back > len(line) {
		return nil, fmt.aprintf("the session shows %d turns, so it cannot go back %d", len(line), back)
	}
	last: int
	if last, problem = store.number(from.log, "select max(seq) from events"); problem != "" {
		return
	}
	s = begin(from.log, from.folder, id if id != "" else new_id(FORK_PREFIX, 8))
	s.parent, s.anchor = from.id, strings.clone(line[back]) if back < len(line) else ""
	s.head, s.files = s.anchor, strings.clone(from.files)
	s.pick, s.earlier = from.pick, from.earlier
	s.payer = from.payer if is_fork(s.id) else ""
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

new_session :: proc() -> string {
	return new_id("s-", 8)
}

new_turn :: proc() -> string {
	return new_id("t-", 16)
}

// is_id says whether a client may name a new session this way.
is_id :: proc(text: string) -> bool {
	if !strings.has_prefix(text, "s-") || len(text) < 3 || len(text) > 64 {
		return false
	}
	for c in text[2:] {
		switch c {
		case '0' ..= '9', 'A' ..= 'Z', 'a' ..= 'z', '-', '_':
		case:
			return false
		}
	}
	return true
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

// open takes up a stored session. Its caller owns the store.
open :: proc(log: ^store.Store, id: string) -> (s: ^Session, problem: string) {
	line: []Segment
	born: store.Event
	if line, born, problem = lineage(log, id); problem != "" {
		return
	}
	about, _ := wire.parse(born.payload)
	s = new(Session)
	s.log, s.id, s.created, s.lineage = log, born.session, born.seq, line
	s.folder = wire.str(about, "cwd")
	s.parent, s.anchor = wire.str(about, "parent"), wire.str(about, "anchor-turn-id")
	s.head, s.files = s.anchor, files_in(about, FILES, s.anchor)
	s.cell, s.apart = wire.str(about, "cell"), wire.str(about, "apart") != ""
	s.errand, s.payer = wire.str(about, "errand"), wire.str(about, "payer")
	last: []store.Event
	if last, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind in ('" + STARTED + "', '" + HEAD_MOVED + "') order by e.seq desc limit 1", id); problem != "" {
		return nil, problem
	}
	if len(last) > 0 {
		s.head, s.files = last[0].turn, last[0].turn
		if last[0].kind == HEAD_MOVED {
			moved, _ := wire.parse(last[0].payload)
			s.head = wire.str(moved, "target-turn-id")
			s.files = files_in(moved, FILES, s.head)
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

// freeze records nothing from here on, and says that a turn it cuts is not at fault.
freeze :: proc(s: ^Session) {
	sync.guard(&s.lock)
	if s.turn != "" {
		record(s, {turn = s.turn, kind = RELEASED})
	}
	s.frozen = true
}

// close frees what the session read. Nothing may use its conversation after.
close :: proc(s: ^Session) {
	virtual.arena_destroy(&s.memory)
}

// queue stores a prompt that waits, so that a restart does not lose it.
queue :: proc(s: ^Session, w: Waiting) -> (problem: string) {
	sync.guard(&s.lock)
	_, problem = record(s, {turn = w.origin.turn, kind = QUEUED, text = w.text, payload = asked({"command-id", w.origin.command}, {"wake", "yes" if w.origin.wake else ""}, {"cell", w.origin.cell}, {"typed", w.origin.typed}, {"facts", w.facts}, target = w.origin.target, images = w.images)})
	return
}

withdraw :: proc(s: ^Session, turn: string) -> (problem: string) {
	sync.guard(&s.lock)
	_, problem = record(s, {turn = turn, kind = WITHDRAWN})
	return
}

Waiting :: struct {
	origin: Origin,
	text:   string,
	images: []engine.Image,
	// Told to the model ahead of the text.
	facts:  string,
}

// queued is the prompts that never got their turn, in order.
queued :: proc(s: ^Session) -> (waiting: []Waiting, problem: string) {
	found: []store.Event
	found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind = '" + QUEUED + "' and not exists (select 1 from events x where x.turn = e.turn and x.kind in ('" + STARTED + "', '" + WITHDRAWN + "')) order by e.seq", s.id)
	waiting = make([]Waiting, len(found))
	for event, i in found {
		about, _ := wire.parse(event.payload)
		waiting[i] = {{turn = event.turn, command = wire.str(about, "command-id"), wake = wire.str(about, "wake") != "", cell = wire.str(about, "cell"), typed = wire.str(about, "typed"), target = target_of(about)}, event.text, images_of(about), wire.str(about, "facts")}
	}
	return
}

// unfinished is the sessions with a turn or a prompt that a stop left behind.
unfinished :: proc(log: ^store.Store) -> (ids: []string, problem: string) {
	found: [][]string
	found, problem = store.rows(log, "select distinct session from events e where (e.kind = '" + STARTED + "' and not exists (select 1 from events x where x.turn = e.turn and x.kind in " + ENDS + ")) or (e.kind = '" + QUEUED + "' and not exists (select 1 from events x where x.turn = e.turn and x.kind in ('" + STARTED + "', '" + WITHDRAWN + "')))")
	ids = make([]string, len(found))
	for row, i in found {
		ids[i] = row[0]
	}
	return
}

// missed is the prompt of the turn the session stands at, when that came to
// nothing: it failed, or was stopped.
missed :: proc(s: ^Session) -> (text, typed: string, images: []engine.Image, problem: string) {
	found: []store.Event
	if found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.turn = ? and e.session = ? and e.kind in ('" + STARTED + "', '" + COMPLETED + "', '" + FAILED + "', '" + CANCELLED + "') order by e.seq", s.head, s.id); problem != "" {
		return
	}
	over: bool
	about: wire.Value
	for event in found {
		switch event.kind {
		case STARTED:
			text = event.text
			about, _ = wire.parse(event.payload)
		case FAILED, CANCELLED:
			over = true
		}
	}
	if !over || wire.str(about, "wake") != "" {
		return "", "", nil, "the last turn neither failed nor was stopped: there is nothing to try again"
	}
	return text, wire.str(about, "typed"), images_of(about), ""
}

// Outcome is what became of a prompt.
Outcome :: struct {
	stage:          Stage,
	// Its last answer, and why it failed.
	answer, reason: string,
	// Nobody asked it: background work ended.
	wake:           bool,
}

Stage :: enum {
	// The log has nothing of it.
	Unknown,
	Waiting,
	Withdrawn,
	Running,
	Completed,
	Failed,
	Cancelled,
}

outcome :: proc(log: ^store.Store, turn: string) -> (o: Outcome, problem: string) {
	onward: bool
	found: []store.Event
	if found, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where turn = ? and kind in ('" + QUEUED + "', '" + WITHDRAWN + "', '" + STARTED + "', '" + ANSWER + "', '" + COMPLETED + "', '" + FAILED + "', '" + CANCELLED + "') order by seq", turn); problem != "" {
		return
	}
	for event in found {
		switch event.kind {
		case QUEUED:
			o.stage = .Waiting
		case WITHDRAWN:
			o.stage = .Withdrawn
		case STARTED:
			o.stage = .Running
			about, _ := wire.parse(event.payload, false, context.temp_allocator)
			o.wake = wire.str(about, "wake") != ""
		case ANSWER:
			// Behind the parts that ended at the output limit.
			o.answer = strings.concatenate({o.answer, event.text}) if onward else event.text
			about, _ := wire.parse(event.payload, false, context.temp_allocator)
			onward = wire.str(about, "onward") != ""
		case COMPLETED:
			o.stage = .Completed
		case FAILED:
			o.stage, o.reason = .Failed, event.text
		case CANCELLED:
			o.stage = .Cancelled
		}
	}
	return
}

// last_end is how the last turn of the session's own that ended did, and why.
last_end :: proc(s: ^Session) -> (kind, detail: string) {
	found, _ := store.rows(s.log, "select kind, text from events where session = ? and kind in " + ENDS + " order by seq desc limit 1", s.id)
	return (found[0][0] if len(found) > 0 else ""), (found[0][1] if len(found) > 0 else "")
}

// record appends events to the session, creating it first if need be, and
// answers the seq of the first. The caller holds the lock.
@(private)
record :: proc(s: ^Session, events: ..store.Event) -> (first: int, problem: string) {
	if s.frozen {
		return 0, "nodecode is stopping"
	}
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
			if s.files != s.anchor {
				wire.str_member(&b, FILES, s.files)
			}
		}
		if s.cell != "" {
			wire.str_member(&b, "cell", s.cell)
		}
		if s.apart {
			wire.str_member(&b, "apart", "yes")
		}
		if s.errand != "" {
			wire.str_member(&b, "errand", s.errand)
		}
		if s.payer != "" {
			wire.str_member(&b, "payer", s.payer)
		}
		strings.write_byte(&b, '}')
		append(&all, store.Event{kind = CREATED, payload = strings.to_string(b)})
	}
	append(&all, ..events)
	for &event in all {
		event.session = s.id
	}
	if first, problem = store.append_events(s.log, all[:]); problem != "" {
		return
	}
	if s.created == 0 {
		s.created = first
		first += 1
	}
	if s.watch != nil {
		s.watch(s.watcher, all[:])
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

// asked is object with a prompt's model and images.
@(private)
asked :: proc(members: ..[2]string, target: Target = {}, images: []engine.Image = nil) -> string {
	all := make([dynamic][2]string, context.temp_allocator)
	append(&all, ..members)
	append(&all, [2]string{"provider", target.provider}, [2]string{"model", target.model}, [2]string{"effort", target.effort})
	text := object(..all[:])
	if len(images) == 0 {
		return text
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, text[:len(text) - 1])
	wire.member(&b, "images")
	strings.write_byte(&b, '[')
	for image in images {
		wire.comma(&b)
		strings.write_string(&b, object({"file", image.file}, {"media", image.media}))
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

@(private)
target_of :: proc(about: wire.Value) -> Target {
	return {wire.str(about, "provider"), wire.str(about, "model"), wire.str(about, "effort")}
}

@(private)
images_of :: proc(about: wire.Value) -> []engine.Image {
	listed := wire.array(about, "images")
	images := make([]engine.Image, len(listed))
	for image, i in listed {
		images[i] = {wire.str(image, "file"), wire.str(image, "media")}
	}
	return images
}

// select keeps the model a person chose, from the next turn on. from is the one
// that would have run otherwise: earlier_model goes back to it.
select :: proc(s: ^Session, target: Target, from: Target = {}) -> (problem: string) {
	sync.guard(&s.lock)
	earlier := s.earlier
	if from.model != "" && !same_model(from, target) {
		earlier = {strings.clone(from.provider), strings.clone(from.model), strings.clone(from.effort)}
	}
	if s.created == 0 {
		// A session nobody prompts leaves no trace, so this waits for the prompt.
		s.unwritten = true
	} else if _, problem = record(s, selected(target, earlier)); problem != "" {
		return
	}
	s.pick = {strings.clone(target.provider), strings.clone(target.model), strings.clone(target.effort)}
	s.earlier = earlier
	return
}

@(private)
selected :: proc(target, earlier: Target) -> store.Event {
	return {kind = SELECTED, payload = asked({"earlier-provider", earlier.provider}, {"earlier-model", earlier.model}, {"earlier-effort", earlier.effort}, target = target)}
}

same_model :: proc(a, b: Target) -> bool {
	return a.provider == b.provider && a.model == b.model
}

// earlier_model is the one the session had before it was given another.
earlier_model :: proc(s: ^Session) -> Target {
	sync.guard(&s.lock)
	return s.earlier
}

// picked is the session's model, empty for the default.
picked :: proc(s: ^Session) -> Target {
	sync.guard(&s.lock)
	return s.pick
}

// set_state keeps a value nc.state_set was given. Undo takes it back with its turn.
set_state :: proc(s: ^Session, key, value: string) -> (problem: string) {
	_, problem = note(s, STATE, value, {"key", key})
	return
}

// leave_word has the model told something with the session's next prompt.
leave_word :: proc(s: ^Session, text: string) -> (problem: string) {
	_, problem = note(s, WORD, text)
	return
}

// unheard is the words left that no turn the session shows was told.
unheard :: proc(s: ^Session) -> (texts: []string, problem: string) {
	found: [][]string
	found, problem = store.rows(s.log, CHAIN + "select e.text from events e where e.session = ? and e.kind = '" + WORD + `' and not exists (select 1 from chain join events x on x.turn = chain.turn and x.kind = '` + STARTED + `'
    where x.seq > e.seq and instr(coalesce(json_extract(x.payload, '$.aside'), ''), e.text) > 0) order by e.seq`, s.head, s.head, s.id)
	texts = make([]string, len(found))
	for row, i in found {
		texts[i] = row[0]
	}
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

// pin has a session stand ahead of the others in a list, or no longer. It
// answers which.
pin :: proc(s: ^Session) -> (pinned: bool, problem: string) {
	if s.created == 0 {
		return false, "a session can be pinned after its first prompt"
	}
	was: int
	if was, problem = store.number(s.log, "select count(*) from (select text from events where session = ? and kind = '" + PINNED + "' order by seq desc limit 1) where text <> ''", s.id); problem != "" {
		return
	}
	pinned = was == 0
	_, problem = note(s, PINNED, "pinned" if pinned else "")
	return
}

// name gives a session the title a model wrote, unless one was given meanwhile.
name :: proc(s: ^Session, title: string) -> (problem: string) {
	sync.guard(&s.lock)
	given: int
	if given, problem = store.number(s.log, "select count(*) from events where session = ? and kind = '" + TITLE + "'", s.id); problem != "" || given > 0 {
		return
	}
	_, problem = record(s, {turn = s.head, kind = TITLE, text = title})
	return
}

// prompted is how many prompts the session itself was given.
prompted :: proc(s: ^Session) -> int {
	count, _ := store.number(s.log, "select count(*) from events where session = ? and kind = '" + STARTED + "'", s.id)
	return count
}

// TYPED is a turn's prompt as the person typed it.
@(private)
TYPED :: "coalesce(json_extract(payload, '$.typed'), text)"

// title is the session's name: the last one given, else its first prompt's line.
title :: proc(s: ^Session) -> string {
	return title_of(s.log, s.id)
}

title_of :: proc(log: ^store.Store, id: string) -> string {
	found, _ := store.rows(log, "select coalesce((select nullif(text, '') from (select text from events where session = ? and kind = '" + TITLE + "' order by seq desc limit 1)), (select " + TYPED + " from events where session = ? and kind = '" + STARTED + "' order by seq limit 1), '')", id, id)
	return line_of(found[0][0], TITLE_LENGTH) if len(found) > 0 else ""
}

// last_seq is the newest place in the log, whoever's it is.
last_seq :: proc(s: ^Session) -> int {
	last, _ := store.number(s.log, "select max(seq) from events")
	return last
}

known :: proc(log: ^store.Store, id: string) -> (bool, string) {
	count, problem := store.number(log, "select count(*) from events where session = ? and kind = '" + CREATED + "'", id)
	return count > 0, problem
}

Entry :: struct {
	id, folder, title, at: string,
	turns:                 string,
	// The cell that began it, and the session it was forked from.
	cell, parent:          string,
	// It is a fork, or a cell began it for a task alone.
	apart:                 bool,
	// Its last turn never ended: it is running somewhere, or a crash cut it off.
	open:                  bool,
	// How the last turn that ended did: the kind of its end, or nothing.
	ended:                 string,
	pinned:                bool,
}

// list is the stored sessions, the most recently used first. An empty folder
// takes all. own leaves out the ones that no person began.
list :: proc(log: ^store.Store, folder: string, limit: int, own := false) -> (entries: []Entry, problem: string) {
	found: [][]string
	found, problem = store.rows(log, `
with s as (select session, json_extract(payload, '$.cwd') as cwd, coalesce(json_extract(payload, '$.cell'), '') as cell,
    coalesce(json_extract(payload, '$.parent'), '') as parent, json_extract(payload, '$.apart') is not null as apart,
    (select max(seq) from events where session = c.session and kind <> '` + PINNED + `') as last
  from events c where kind = '` + CREATED + `')
select session, cwd, coalesce(
    (select nullif(text, '') from (select text from events where session = s.session and kind = '` + TITLE + `' order by seq desc limit 1)),
    (select ` + TYPED + ` from events where session = s.session and kind = '` + STARTED + `' order by seq limit 1), ''),
  (select at from events where seq = s.last),
  (select count(*) from events where session = s.session and kind = '` + STARTED + `'),
  (select count(*) from events t where t.session = s.session and t.kind = '` + STARTED + `'
    and not exists (select 1 from events x where x.turn = t.turn and x.kind in ` + ENDS + `)), cell,
  coalesce((select kind from events where session = s.session and kind in ` + ENDS + ` order by seq desc limit 1), ''),
  coalesce((select text from events where session = s.session and kind = '` + PINNED + `' order by seq desc limit 1), ''), parent, apart
from s where (? = '' or cwd = ?) and (? = 0 or (cell = '' and session not like '` + FORK_PREFIX + `%')) order by 4 desc, last desc limit ?`, folder, folder, 1 if own else 0, limit)
	entries = make([]Entry, len(found))
	for row, i in found {
		entries[i] = {
			id = row[0], folder = row[1], title = line_of(row[2], TITLE_LENGTH), at = row[3], turns = row[4], open = row[5] != "0", cell = row[6],
			ended = row[7], pinned = row[8] != "", parent = row[9], apart = row[10] == "1" || is_fork(row[0]),
		}
	}
	return
}

// prompts is what people asked last, in any session, the newest first and none twice.
prompts :: proc(log: ^store.Store, limit: int) -> (texts: []string, problem: string) {
	found: [][]string
	found, problem = store.rows(log, "select " + TYPED + " as said from events where kind = '" + STARTED + "' and text <> '' and json_extract(payload, '$.wake') is null group by said order by max(at) desc, max(seq) desc limit ?", limit)
	texts = make([]string, len(found))
	for row, i in found {
		texts[i] = row[0]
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
