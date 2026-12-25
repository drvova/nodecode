// store is the event log every session lives in: one SQLite table that only
// grows. What a session looks like now is worked out from it by history;
// nothing here is ever updated or deleted.
package store

import "../sys"
import "core:c"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

SCHEMA_VERSION :: 1

@(private)
SCHEMA :: `
create table if not exists events (
  seq integer primary key autoincrement,
  session text not null,
  turn text,
  kind text not null,
  at text not null,
  text text not null,
  payload text not null check (json_valid(payload)));
create index if not exists events_by_session on events (session, seq);
create index if not exists events_by_turn on events (turn, seq);
create index if not exists events_by_kind on events (kind, session, seq);
create unique index if not exists one_start_per_turn on events (turn) where kind = 'turn.started';
create unique index if not exists one_end_per_turn on events (turn)
  where kind in ('turn.completed', 'turn.failed', 'turn.cancelled');
create unique index if not exists one_creation_per_session on events (session) where kind = 'session.created';
`

Event :: struct {
	seq:     int,
	session: string,
	// Empty for what belongs to no turn.
	turn:    string,
	kind:    string,
	// UTC, ISO 8601 with milliseconds.
	at:      string,
	// What a person or the model said or read. Recall searches this.
	text:    string,
	// A JSON object with the rest.
	payload: string,
}

Store :: struct {
	// SQLite's extended code for the last trouble.
	code:  c.int,
	db:    Db,
	// One statement sequence at a time: evaluated code reads from its own threads.
	lock:  sync.Mutex,
	// Held open for the process's life, and never opened twice.
	locks: sys.FD,
}

Arg :: union {
	int,
	string,
}

// open readies the log at path, or one that only this process sees when path is empty.
open :: proc(path: string) -> (s: ^Store, problem: string) {
	s = new(Store)
	s.locks = sys.NONE
	name := strings.clone_to_cstring(path if path != "" else ":memory:", context.temp_allocator)
	if path != "" {
		// Private, and before SQLite makes it: the log holds whatever the model
		// read, and its -wal and -shm files take this file's mode.
		file := sys.append_to(path)
		if file == sys.NONE {
			return nil, fmt.aprintf("%s cannot be opened: %s", path, sys.failure())
		}
		sys.close(file)
		s.locks = sys.open_lock(fmt.tprintf("%s.locks", path))
		if s.locks == sys.NONE {
			return nil, fmt.aprintf("%s.locks cannot be opened: %s", path, sys.failure())
		}
	}
	began := time.tick_now()
	for {
		if problem = ready(s, name); problem == "" {
			return s, ""
		}
		if s.code & 0xff != IO_ERROR || time.tick_since(began) > LETTING_GO {
			break
		}
		close_v2(s.db)
		s.db = nil
		time.sleep(20 * time.Millisecond)
	}
	problem = fmt.aprintf("%s cannot be used: %s", path, problem)
	close(s)
	return nil, problem
}

// LETTING_GO is how long a log that cannot be read is tried again. Windows has
// what a process shared of it mapped for a moment after the process ended, and
// SQLite cannot begin that file anew until then.
@(private)
LETTING_GO :: 2 * time.Second

@(private)
ready :: proc(s: ^Store, name: cstring) -> (problem: string) {
	s.code = OK
	if open_v2(name, &s.db, OPEN_READWRITE | OPEN_CREATE | OPEN_FULLMUTEX, nil) != OK {
		return trouble(s)
	}
	busy_timeout(s.db, 5000)
	version := 0
	if version, problem = number(s, "pragma user_version"); problem == "" && version > SCHEMA_VERSION {
		return "it was written by a newer nodecode-odin"
	}
	if problem == "" {
		problem = script(s, "pragma journal_mode = wal; pragma synchronous = normal")
	}
	if problem == "" && version < SCHEMA_VERSION {
		problem = script(s, fmt.ctprintf("begin immediate; %s pragma user_version = %d; commit", SCHEMA, SCHEMA_VERSION))
	}
	return
}

// look opens a database that is another program's, to read and nothing else.
look :: proc(path: string) -> (s: ^Store, problem: string) {
	s = new(Store)
	s.locks = sys.NONE
	if open_v2(strings.clone_to_cstring(path, context.temp_allocator), &s.db, OPEN_READONLY | OPEN_FULLMUTEX, nil) != OK {
		problem = fmt.aprintf("cannot be opened: %s", trouble(s))
		close(s)
		return nil, problem
	}
	busy_timeout(s.db, 2000)
	return s, ""
}

// peek opens the log at path to read, for a moment and without a trace: no
// file is made or written, and it does not wait for who holds the log.
peek :: proc(path: string) -> (s: ^Store, problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, "file:")
	if !strings.has_prefix(path, "/") {
		// A drive's letter.
		strings.write_byte(&b, '/')
	}
	for c in transmute([]byte)path {
		switch c {
		case '%', '?', '#':
			fmt.sbprintf(&b, "%%%02X", c)
		case:
			strings.write_byte(&b, c)
		}
	}
	// Without a -wal nobody has it open and all is in the file itself. SQLite
	// would still make that and a -shm to read it, unless told that it cannot change.
	strings.write_string(&b, "?readonly_shm=1" if os.exists(fmt.tprintf("%s-wal", path)) else "?immutable=1")
	s = new(Store)
	s.locks = sys.NONE
	if open_v2(strings.to_cstring(&b) or_else nil, &s.db, OPEN_READONLY | OPEN_FULLMUTEX | OPEN_URI, nil) != OK {
		problem = fmt.aprintf("cannot be opened: %s", trouble(s))
		close(s)
		return nil, problem
	}
	return s, ""
}

// holder is the process that owns the log at path, 0 when none does. Never of
// a log this process owns: the look would end that.
holder :: proc(path: string) -> int {
	return sys.locked_by(fmt.tprintf("%s.locks", path))
}

// copy_to writes the log as it is to a new file, while its owner goes on.
copy_to :: proc(path, to: string) -> (problem: string) {
	s: ^Store
	if s, problem = open(path); problem != "" {
		return
	}
	defer close(s)
	quoted, _ := strings.replace_all(to, "'", "''", context.temp_allocator)
	return script(s, fmt.ctprintf("vacuum into '%s'", quoted))
}

close :: proc(s: ^Store) {
	close_v2(s.db)
	if s.locks != sys.NONE {
		sys.close(s.locks)
	}
	free(s)
}

// trouble is what SQLite says went wrong, with its number where that tells more
// than the words: a disk I/O error is one of some thirty.
@(private)
trouble :: proc(s: ^Store) -> string {
	s.code = extended_errcode(s.db)
	return fmt.tprintf("%s (%d)", errmsg(s.db), s.code) if s.code > 0xff else string(errmsg(s.db))
}

@(private)
script :: proc(s: ^Store, sql: cstring) -> (problem: string) {
	if exec(s.db, sql, nil, nil, nil) != OK {
		problem = fmt.aprintf("%s", trouble(s))
		// Outside a transaction this only fails.
		exec(s.db, "rollback", nil, nil, nil)
	}
	return
}

// append_events writes events in order, all or none, and answers the first
// one's seq. It fills in each one's seq, and the time now where at says none.
append_events :: proc(s: ^Store, events: []Event) -> (first: int, problem: string) {
	sync.guard(&s.lock)
	now := time.now()
	year, month, day := time.date(now)
	hour, minute, second, nanos := time.precise_clock_from_time(now)
	at := fmt.aprintf("%04d-%02d-%02dT%02d:%02d:%02d.%03dZ", year, int(month), day, hour, minute, second, nanos / 1_000_000)
	if problem = script(s, "begin immediate"); problem != "" {
		return
	}
	for &event in events {
		if event.at == "" {
			event.at = at
		}
		stmt: Stmt
		stmt, problem = prepared(s, "insert into events (session, turn, kind, at, text, payload) values (?, nullif(?, ''), ?, ?, ?, ?)",
			event.session, event.turn, event.kind, event.at, event.text, event.payload if event.payload != "" else "{}")
		if problem == "" && step(stmt) != DONE {
			problem = fmt.aprintf("%s", trouble(s))
		}
		finalize(stmt)
		if problem != "" {
			exec(s.db, "rollback", nil, nil, nil)
			return 0, problem
		}
		event.seq = int(last_insert_rowid(s.db))
		if first == 0 {
			first = event.seq
		}
	}
	return first, script(s, "commit")
}

@(private)
prepared :: proc(s: ^Store, sql: string, args: ..Arg) -> (stmt: Stmt, problem: string) {
	if prepare_v2(s.db, strings.clone_to_cstring(sql, context.temp_allocator), -1, &stmt, nil) != OK {
		return nil, fmt.aprintf("%s", trouble(s))
	}
	for arg, i in args {
		code: c.int
		switch value in arg {
		case int:
			code = bind_int64(stmt, c.int(i + 1), i64(value))
		case string:
			// A nil pointer would bind NULL.
			empty: [1]byte
			code = bind_text(stmt, c.int(i + 1), raw_data(value) if len(value) > 0 else &empty[0], c.int(len(value)), TRANSIENT)
		}
		if code != OK {
			problem = fmt.aprintf("%s", trouble(s))
			finalize(stmt)
			return nil, problem
		}
	}
	return stmt, ""
}

// rows answers a query as text, NULL as empty.
rows :: proc(s: ^Store, sql: string, args: ..Arg) -> (found: [][]string, problem: string) {
	sync.guard(&s.lock)
	stmt: Stmt
	if stmt, problem = prepared(s, sql, ..args); problem != "" {
		return
	}
	defer finalize(stmt)
	out := make([dynamic][]string)
	for {
		switch step(stmt) {
		case ROW:
			row := make([]string, column_count(stmt))
			for &column, i in row {
				// The text first: it settles the encoding the length is of.
				text := column_text(stmt, c.int(i))
				column = strings.clone(string(text[:column_bytes(stmt, c.int(i))]) if text != nil else "")
			}
			append(&out, row)
		case DONE:
			return out[:], ""
		case:
			return nil, fmt.aprintf("%s", trouble(s))
		}
	}
}

// number is a query's one integer, 0 for no row or NULL.
number :: proc(s: ^Store, sql: string, args: ..Arg) -> (value: int, problem: string) {
	sync.guard(&s.lock)
	stmt: Stmt
	if stmt, problem = prepared(s, sql, ..args); problem != "" {
		return
	}
	defer finalize(stmt)
	switch step(stmt) {
	case ROW:
		return int(column_int64(stmt, 0)), ""
	case DONE:
		return 0, ""
	}
	return 0, fmt.aprintf("%s", trouble(s))
}

// EVENT_COLUMNS is what events reads, for a query that names the table e.
EVENT_COLUMNS :: "e.seq, e.session, e.turn, e.kind, e.at, e.text, e.payload"

// events runs a query that selects EVENT_COLUMNS.
events :: proc(s: ^Store, sql: string, args: ..Arg) -> (found: []Event, problem: string) {
	sync.guard(&s.lock)
	stmt: Stmt
	if stmt, problem = prepared(s, sql, ..args); problem != "" {
		return
	}
	defer finalize(stmt)
	column :: proc(stmt: Stmt, i: c.int) -> string {
		text := column_text(stmt, i)
		return strings.clone(string(text[:column_bytes(stmt, i)])) if text != nil else ""
	}
	out := make([dynamic]Event)
	for {
		switch step(stmt) {
		case ROW:
			append(&out, Event{
				seq = int(column_int64(stmt, 0)), session = column(stmt, 1), turn = column(stmt, 2),
				kind = column(stmt, 3), at = column(stmt, 4), text = column(stmt, 5), payload = column(stmt, 6),
			})
		case DONE:
			return out[:], ""
		case:
			return nil, fmt.aprintf("%s", trouble(s))
		}
	}
}

// own makes this process the one that writes the log, until it exits, however
// it ends. holder is who has it instead.
own :: proc(s: ^Store) -> (holder: int, ok: bool) {
	if s.locks == sys.NONE {
		return 0, true
	}
	return sys.lock(s.locks)
}
