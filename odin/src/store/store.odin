// store is the event log every session lives in: one SQLite table that only
// grows. What a session looks like now is worked out from it by history;
// nothing here is ever updated or deleted.
package store

import "core:c"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:sys/posix"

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
	db:    Db,
	// One statement sequence at a time: evaluated code reads from its own threads.
	lock:  sync.Mutex,
	// Held open for the process's life. Closing any descriptor of a file drops
	// all of the process's locks on it, so it is never opened twice.
	locks: posix.FD,
}

Arg :: union {
	int,
	string,
}

// open readies the log at path, or one that only this process sees when path is empty.
open :: proc(path: string) -> (s: ^Store, problem: string) {
	s = new(Store)
	s.locks = -1
	name := strings.clone_to_cstring(path if path != "" else ":memory:", context.temp_allocator)
	if path != "" {
		// Private, and before SQLite makes it: the log holds whatever the model
		// read, and its -wal and -shm files take this file's mode.
		file := posix.open(name, {.RDWR, .CREAT, .CLOEXEC}, {.IRUSR, .IWUSR})
		if file == -1 {
			return nil, fmt.aprintf("%s cannot be opened: %s", path, posix.strerror(posix.errno()))
		}
		posix.close(file)
		s.locks = posix.open(fmt.ctprintf("%s.locks", path), {.RDWR, .CREAT, .CLOEXEC}, {.IRUSR, .IWUSR})
		if s.locks == -1 {
			return nil, fmt.aprintf("%s.locks cannot be opened: %s", path, posix.strerror(posix.errno()))
		}
	}
	if open_v2(name, &s.db, OPEN_READWRITE | OPEN_CREATE | OPEN_FULLMUTEX, nil) != OK {
		problem = fmt.aprintf("%s cannot be opened: %s", path, errmsg(s.db))
		close(s)
		return nil, problem
	}
	busy_timeout(s.db, 5000)
	version := 0
	if version, problem = number(s, "pragma user_version"); problem == "" && version > SCHEMA_VERSION {
		problem = fmt.aprintf("%s was written by a newer nodecode-odin", path)
	}
	if problem == "" {
		problem = script(s, "pragma journal_mode = wal; pragma synchronous = normal")
	}
	if problem == "" && version < SCHEMA_VERSION {
		problem = script(s, fmt.ctprintf("begin immediate; %s pragma user_version = %d; commit", SCHEMA, SCHEMA_VERSION))
	}
	if problem != "" {
		problem = fmt.aprintf("%s cannot be used: %s", path, problem)
		close(s)
		return nil, problem
	}
	return s, ""
}

close :: proc(s: ^Store) {
	close_v2(s.db)
	if s.locks != -1 {
		posix.close(s.locks)
	}
	free(s)
}

@(private)
script :: proc(s: ^Store, sql: cstring) -> (problem: string) {
	if exec(s.db, sql, nil, nil, nil) != OK {
		problem = fmt.aprintf("%s", errmsg(s.db))
		// Outside a transaction this only fails.
		exec(s.db, "rollback", nil, nil, nil)
	}
	return
}

// append_events writes events in order, all or none, and answers the first
// one's seq. The store sets seq and at.
append_events :: proc(s: ^Store, events: ..Event) -> (first: int, problem: string) {
	sync.guard(&s.lock)
	if problem = script(s, "begin immediate"); problem != "" {
		return
	}
	for event in events {
		stmt: Stmt
		stmt, problem = prepared(s, "insert into events (session, turn, kind, at, text, payload) values (?, nullif(?, ''), ?, strftime('%Y-%m-%dT%H:%M:%fZ', 'now'), ?, ?)",
			event.session, event.turn, event.kind, event.text, event.payload if event.payload != "" else "{}")
		if problem == "" && step(stmt) != DONE {
			problem = fmt.aprintf("%s", errmsg(s.db))
		}
		finalize(stmt)
		if problem != "" {
			exec(s.db, "rollback", nil, nil, nil)
			return 0, problem
		}
		if first == 0 {
			first = int(last_insert_rowid(s.db))
		}
	}
	return first, script(s, "commit")
}

@(private)
prepared :: proc(s: ^Store, sql: string, args: ..Arg) -> (stmt: Stmt, problem: string) {
	if prepare_v2(s.db, strings.clone_to_cstring(sql, context.temp_allocator), -1, &stmt, nil) != OK {
		return nil, fmt.aprintf("%s", errmsg(s.db))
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
			problem = fmt.aprintf("%s", errmsg(s.db))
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
			return nil, fmt.aprintf("%s", errmsg(s.db))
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
	return 0, fmt.aprintf("%s", errmsg(s.db))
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
			return nil, fmt.aprintf("%s", errmsg(s.db))
		}
	}
}

// claim takes the session whose creation is at seq for this process, until
// release or exit, however the process ends. holder is who has it instead.
claim :: proc(s: ^Store, seq: int) -> (holder: int, ok: bool) {
	if s.locks == -1 {
		return 0, true
	}
	// The byte at an event's seq is the session's lock; the file stays empty.
	lock := posix.flock{l_type = .WRLCK, l_start = posix.off_t(seq), l_len = 1}
	if posix.fcntl(s.locks, .SETLK, &lock) != -1 {
		return 0, true
	}
	lock = {l_type = .WRLCK, l_start = posix.off_t(seq), l_len = 1}
	posix.fcntl(s.locks, .GETLK, &lock)
	return int(lock.l_pid), false
}

release :: proc(s: ^Store, seq: int) {
	if s.locks != -1 {
		lock := posix.flock{l_type = .UNLCK, l_start = posix.off_t(seq), l_len = 1}
		posix.fcntl(s.locks, .SETLK, &lock)
	}
}
