package history

import "../snapshot"
import "../store"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

Turn :: struct {
	id, prompt: string,
	// Its place in turns, from 1; 0 is the start.
	number, parent: int,
	// On the line the session shows.
	shown, head: bool,
	// When it began, how many calls it made, how it ended ("" while it has
	// not) and how long it took.
	at, state:   string,
	calls:       int,
	took:        time.Duration,
}

// turns is every turn a session can go to, oldest first: those it shows, and
// those that undo and /tree left behind.
turns :: proc(s: ^Session) -> (found: []Turn, problem: string) {
	line: []string
	if line, problem = chain(s, s.head); problem != "" {
		return
	}
	args := make([dynamic]store.Arg, context.temp_allocator)
	seen := visible(s, &args)
	events: []store.Event
	if events, problem = store.events(s.log, fmt.tprintf("select %s from events e where %s and e.kind = '%s' order by e.seq", store.EVENT_COLUMNS, seen, STARTED), ..args[:]); problem != "" {
		return
	}
	found = make([]Turn, len(events))
	numbers := make(map[string]int, context.temp_allocator)
	for event, i in events {
		about, _ := wire.parse(event.payload)
		numbers[event.turn] = i + 1
		found[i] = {
			id = event.turn, prompt = asked_as(event, about), number = i + 1, parent = numbers[wire.str(about, "parent-turn-id")],
			shown = slice.contains(line, event.turn), head = event.turn == s.head, at = event.at,
		}
	}
	tallies: [][]string
	if tallies, problem = store.rows(s.log, strings.concatenate({"select e.turn, sum(e.kind = '" + CALL + "'), max(case when e.kind in " + ENDS + " then e.kind else '' end), max(case when e.kind in " + ENDS + " then e.at else '' end) from events e where ", seen, " group by e.turn"}, context.temp_allocator), ..args[:]); problem != "" {
		return
	}
	for tally in tallies {
		number := numbers[tally[0]] or_continue
		turn := &found[number - 1]
		turn.calls, _ = strconv.parse_int(tally[1], 10)
		turn.state = strings.trim_prefix(tally[2], "turn.")
		if began, read := time.rfc3339_to_time_utc(turn.at); read > 0 && turn.state != "" {
			ended, _ := time.rfc3339_to_time_utc(tally[3])
			turn.took = time.diff(began, ended)
		}
	}
	return
}

// chain is a turn and its ancestors, newest first; over FILES_CHAIN those whose
// changes are in its files.
@(private)
chain :: proc(s: ^Session, turn: string, over := CHAIN) -> (line: []string, problem: string) {
	found: [][]string
	found, problem = store.rows(s.log, strings.concatenate({over, "select turn from chain order by depth"}, context.temp_allocator), turn, turn)
	line = make([]string, len(found))
	for row, i in found {
		line[i] = row[0]
	}
	return
}

// files_in is the turn an event names under a key, or `otherwise` where the log
// is from before files could be elsewhere than the head.
@(private)
files_in :: proc(about: wire.Value, key, otherwise: string) -> string {
	return wire.at(about, key).(string) or_else otherwise
}

// asked_as is a turn's prompt as the person typed it.
@(private)
asked_as :: proc(event: store.Event, about: wire.Value) -> string {
	typed := wire.str(about, "typed")
	return typed if typed != "" else event.text
}

Move :: struct {
	restored, left_alone: []string,
	// Why files stayed as they are, when they did.
	note:                 string,
}

// undo steps back to before the last turn, and answers its prompt.
undo :: proc(s: ^Session) -> (move: Move, prompt, problem: string) {
	if s.head == "" {
		return {}, "", "there is nothing to undo"
	}
	found: []store.Event
	if found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.turn = ? and e.kind = '" + STARTED + "'", s.head); problem != "" {
		return
	}
	about, _ := wire.parse(found[0].payload)
	parent := wire.str(about, "parent-turn-id")
	if s.has_copies && s.files != s.head {
		// They were left where they are when the conversation moved, and stay there.
		move, problem = shift(s, parent, s.files)
		move.note = "files were not touched: they were not as this turn left them"
	} else {
		move, problem = shift(s, parent, files_in(about, FILES, parent))
	}
	return move, asked_as(found[0], about), problem
}

// redo returns to where the last undo or /tree came from, and to the files there were.
redo :: proc(s: ^Session) -> (move: Move, problem: string) {
	found: []store.Event
	if found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.session = ? and e.kind = '" + HEAD_MOVED + "' order by e.seq desc limit 1", s.id); problem != "" {
		return
	}
	line: []string
	if line, problem = chain(s, s.head); problem != "" {
		return
	}
	about: wire.Value
	if len(found) > 0 {
		about, _ = wire.parse(found[0].payload)
	}
	back := wire.str(about, "previous-turn-id")
	if back == "" || slice.contains(line, back) {
		return {}, "there is nothing to redo"
	}
	return shift(s, back, files_in(about, PREVIOUS_FILES, back))
}

@(private)
PREVIOUS_FILES :: "previous-files-turn-id"

// go_to moves the head to a turn, or to the start when it is empty, and turns
// the files with it unless they are to stay. The caller loads the conversation again.
go_to :: proc(s: ^Session, target: string, with_files := true) -> (move: Move, problem: string) {
	return shift(s, target, target if with_files else s.files)
}

// shift moves the head to one turn and the files to what another left: back
// through the turns between, then forward.
@(private)
shift :: proc(s: ^Session, target, files: string) -> (move: Move, problem: string) {
	if s.turn != "" {
		return {}, "a turn is not finished; let it end first"
	}
	files := files
	if !s.has_copies && files != s.files {
		move.note = fmt.aprintf("files were not touched: %s", s.why_not)
		files = s.files
	}
	if target == s.head && files == s.files {
		return
	}
	from, to: []string
	if from, problem = chain(s, s.files, FILES_CHAIN); problem != "" {
		return
	}
	if to, problem = chain(s, files, FILES_CHAIN); problem != "" {
		return
	}
	// The log first: files can be put back again, a head that never moved cannot be told.
	{
		sync.guard(&s.lock)
		b := strings.builder_make(context.temp_allocator)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "target-turn-id", target)
		wire.str_member(&b, "previous-turn-id", s.head)
		wire.str_member(&b, FILES, files)
		wire.str_member(&b, PREVIOUS_FILES, s.files)
		strings.write_byte(&b, '}')
		if _, problem = record(s, {turn = s.head, kind = HEAD_MOVED, payload = strings.to_string(b)}); problem != "" {
			return
		}
		s.head, s.files = target, files
	}

	restored, theirs := make(map[string]bool), make(map[string]bool)
	notes := make([dynamic]string, context.temp_allocator)
	for turn in from {
		if !slice.contains(to, turn) {
			carry_files(s, turn, "end", "start", &restored, &theirs, &notes)
		}
	}
	#reverse for turn in to {
		if !slice.contains(from, turn) {
			carry_files(s, turn, "start", "end", &restored, &theirs, &notes)
		}
	}
	for path in theirs {
		delete_key(&restored, path)
	}
	move.restored, _ = slice.map_keys(restored)
	move.left_alone, _ = slice.map_keys(theirs)
	slice.sort(move.restored)
	slice.sort(move.left_alone)
	if len(notes) > 0 {
		move.note = strings.join(notes[:], "\n")
	}
	return
}

// folder_of is where a turn worked: a fork may go on in another folder.
@(private)
folder_of :: proc(s: ^Session, turn: string) -> string {
	found, _ := store.rows(s.log, "select json_extract(c.payload, '$.cwd') from events t join events c on c.session = t.session and c.kind = '" + CREATED + "' where t.turn = ? and t.kind = '" + STARTED + "'", turn)
	return found[0][0] if len(found) > 0 else ""
}

@(private)
carry_files :: proc(s: ^Session, turn, from, to: string, restored, theirs: ^map[string]bool, notes: ^[dynamic]string) {
	say :: proc(notes: ^[dynamic]string, text: string) {
		if !slice.contains(notes[:], text) {
			append(notes, text)
		}
	}
	if folder := folder_of(s, turn); folder != "" && folder != s.folder {
		say(notes, fmt.tprintf("files were not touched: that turn worked in %s", folder))
		return
	}
	trees, problem := captured(s, turn)
	if problem == "" && (trees[from] == "" || trees[to] == "") {
		problem = "this turn's files were not copied"
	}
	if problem == "" {
		done, foreign_paths: []string
		done, foreign_paths, problem = snapshot.revert(s.copies, trees[from], trees[to])
		for path in done {
			restored[path] = true
		}
		for path in foreign_paths {
			theirs[path] = true
		}
	}
	if problem != "" {
		say(notes, fmt.tprintf("files were not all restored: %s", problem))
	}
}
