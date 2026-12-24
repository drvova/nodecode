// sys is what the operating systems do each in their own way: connections,
// locks, the terminal, and what a path looks like. What is the same everywhere
// comes from core:os.
//
// A path has slashes between its parts on every system: begin turns those that
// come by the environment, and slashes any other that a system gave.
package sys

import "core:os"
import "core:strings"
import "core:time"

// The descriptors wait looks at, by their place.
Ready :: bit_set[0 ..< 8]

Signal :: enum {
	// Ctrl-C.
	Interrupt,
	// The process is to end: a kill, or its terminal or login goes.
	End,
}

// Machine is what this one says of itself.
Machine :: struct {
	name, system, release, arch: string,
}

// make_folders makes a folder and those it is in. nil also when it is there
// already. core:os gives up with .Exist, the rest not made, when another
// process makes one of the parts first; each time that happens one more part is
// there, which bounds the attempts.
make_folders :: proc(path: string, mode := os.Permissions_Default_Directory) -> (err: os.Error) {
	for _ in 0 ..= strings.count(path, "/") {
		err = os.make_directory_all(path, mode)
		if err == nil || os.is_directory(path) {
			return nil
		}
		if err != .Exist {
			return
		}
	}
	return
}

// write_all is false when the other end is gone.
write_all :: proc "contextless" (fd: FD, text: string) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n := write(fd, rest)
		if n <= 0 {
			return false
		}
		rest = rest[n:]
	}
	return true
}

// Bell wakes a loop that waits for descriptors: from is one of them.
Bell :: struct {
	from, to: FD,
}

// ring is async-signal-safe, and never waits.
ring :: proc "contextless" (b: Bell) {
	write(b.to, transmute([]byte)string("."))
}

hush :: proc(b: Bell) {
	drained: [256]byte
	for read(b.from, drained[:]) == len(drained) {
	}
}

// own_home is the account's folder, in temporary memory.
own_home :: proc() -> string {
	return slashes(os.get_env("HOME", context.temp_allocator))
}

// from_home puts HOME where a path has ~ for it, in temporary memory.
from_home :: proc(path: string) -> string {
	if path == "~" || strings.has_prefix(path, "~/") {
		return strings.concatenate({own_home(), path[1:]}, context.temp_allocator)
	}
	return path
}

@(private)
milliseconds :: proc(limit: time.Duration) -> i32 {
	return -1 if limit < 0 else i32(min((limit + time.Millisecond - 1) / time.Millisecond, time.Duration(max(i32))))
}

// own_program is this program's file, in temporary memory.
own_program :: proc() -> (path: string, ok: bool) {
	said, err := os.get_executable_path(context.temp_allocator)
	return slashes(said), err == nil
}

working_folder :: proc(allocator := context.temp_allocator) -> (path: string, ok: bool) {
	said, err := os.get_working_directory(context.temp_allocator)
	return strings.clone(slashes(said), allocator), err == nil
}
