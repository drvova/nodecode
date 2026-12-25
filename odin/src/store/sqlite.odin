package store

import "core:c"

// The few SQLite calls the store makes. SQLite's C interface has been stable
// since 3.0, so the system's library serves whatever its version.
when ODIN_OS == .Windows {
	// The system's own.
	foreign import sqlite "system:winsqlite3.lib"
} else {
	foreign import sqlite "system:sqlite3"
}

@(private)
Db :: distinct rawptr
@(private)
Stmt :: distinct rawptr

@(private)
OK :: 0
@(private)
IO_ERROR :: 10
@(private)
ROW :: 100
@(private)
DONE :: 101
@(private)
OPEN_READONLY :: 0x1
@(private)
OPEN_READWRITE :: 0x2
@(private)
OPEN_CREATE :: 0x4
@(private)
OPEN_URI :: 0x40
@(private)
OPEN_FULLMUTEX :: 0x10000

// Tells sqlite3_bind_text to copy the text before it returns.
@(private)
TRANSIENT := transmute(rawptr)(~uintptr(0))

@(private, default_calling_convention = "c", link_prefix = "sqlite3_")
foreign sqlite {
	open_v2 :: proc(path: cstring, db: ^Db, flags: c.int, vfs: cstring) -> c.int ---
	close_v2 :: proc(db: Db) -> c.int ---
	errmsg :: proc(db: Db) -> cstring ---
	extended_errcode :: proc(db: Db) -> c.int ---
	busy_timeout :: proc(db: Db, ms: c.int) -> c.int ---
	exec :: proc(db: Db, sql: cstring, callback, data: rawptr, error: ^cstring) -> c.int ---
	prepare_v2 :: proc(db: Db, sql: cstring, bytes: c.int, stmt: ^Stmt, tail: ^cstring) -> c.int ---
	step :: proc(stmt: Stmt) -> c.int ---
	finalize :: proc(stmt: Stmt) -> c.int ---
	bind_text :: proc(stmt: Stmt, index: c.int, text: [^]byte, bytes: c.int, free: rawptr) -> c.int ---
	bind_int64 :: proc(stmt: Stmt, index: c.int, value: i64) -> c.int ---
	bind_null :: proc(stmt: Stmt, index: c.int) -> c.int ---
	column_text :: proc(stmt: Stmt, column: c.int) -> [^]byte ---
	column_bytes :: proc(stmt: Stmt, column: c.int) -> c.int ---
	column_int64 :: proc(stmt: Stmt, column: c.int) -> i64 ---
	column_count :: proc(stmt: Stmt) -> c.int ---
	last_insert_rowid :: proc(db: Db) -> i64 ---
}
