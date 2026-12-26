package sys

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import win "core:sys/windows"
import "core:time"

// FD is a socket, or a file's or a pipe's handle with FILE set in it: handles
// are multiples of four, and the two are read in different ways. The standard
// ones are looked up as they are used.
FD :: distinct uintptr
NONE :: ~FD(0)
STDIN :: NONE - 1
STDOUT :: NONE - 2
STDERR :: NONE - 3

@(private)
FILE :: FD(1)

SOCKET_PATH :: len(Socket_Address{}.path) - 1

@(private)
Socket_Address :: struct {
	family: u16,
	path:   [108]u8,
}

@(private)
AF_UNIX :: 1

foreign import kernel32 "system:Kernel32.lib"
@(private, default_calling_convention = "system")
foreign kernel32 {
	SetStdHandle :: proc(which: win.DWORD, handle: win.HANDLE) -> win.BOOL ---
}

begin :: proc() {
	win.ensure_winsock_initialized()
	home := os.get_env("HOME", context.temp_allocator)
	if home == "" {
		home = os.get_env("USERPROFILE", context.temp_allocator)
	}
	os.set_env("HOME", slashes(home))
	for name in ([]string{"NODECODE_HOME", "NODECODE_ODIN", "XDG_CACHE_HOME", "XDG_CONFIG_HOME", "XDG_DATA_HOME", "TEMP", "TMP"}) {
		if value := os.get_env(name, context.temp_allocator); value != "" {
			os.set_env(name, slashes(value))
		}
	}
	win.SetConsoleOutputCP(.UTF8)
}

// slashes is in temporary memory when there is something to change.
slashes :: proc(path: string) -> string {
	turned, _ := strings.replace_all(path, "\\", "/", context.temp_allocator)
	return turned
}

// native is a path for the few calls that want backslashes, in temporary memory.
native :: proc(path: string) -> string {
	turned, _ := strings.replace_all(path, "/", "\\", context.temp_allocator)
	return turned
}

is_absolute :: proc(path: string) -> bool {
	is_letter := len(path) > 2 && (path[0] | 32 >= 'a' && path[0] | 32 <= 'z')
	// One without its drive is on the current one's.
	return is_letter && path[1] == ':' && (path[2] == '/' || path[2] == '\\') || len(path) > 0 && (path[0] == '/' || path[0] == '\\')
}

real_path :: proc(path: string) -> (whole: string, ok: bool) {
	handle := win.CreateFileW(wide(path), 0, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, win.OPEN_EXISTING, win.FILE_FLAG_BACKUP_SEMANTICS, nil)
	if handle == win.INVALID_HANDLE_VALUE {
		return "", false
	}
	defer win.CloseHandle(handle)
	said: [32768]u16
	n := win.GetFinalPathNameByHandleW(handle, cstring16(&said[0]), len(said), 0)
	if n == 0 || n >= len(said) {
		return "", false
	}
	whole, _ = win.utf16_to_utf8(said[:n], context.temp_allocator)
	whole = slashes(whole)
	if strings.has_prefix(whole, "//?/UNC/") {
		return strings.concatenate({"//", whole[8:]}, context.temp_allocator), true
	}
	return strings.trim_prefix(whole, "//?/"), true
}

wide :: proc(text: string) -> win.LPCWSTR {
	return win.utf8_to_wstring(text, context.temp_allocator)
}

failure :: proc() -> string {
	return fmt.tprintf("%v", win.System_Error(win.GetLastError()))
}

// handle_of is a file's or a pipe's handle; false for a socket.
handle_of :: proc "contextless" (fd: FD) -> (handle: win.HANDLE, is_file: bool) {
	switch fd {
	case STDIN:
		return win.GetStdHandle(win.STD_INPUT_HANDLE), true
	case STDOUT:
		return win.GetStdHandle(win.STD_OUTPUT_HANDLE), true
	case STDERR:
		return win.GetStdHandle(win.STD_ERROR_HANDLE), true
	}
	return win.HANDLE(uintptr(fd &~ FILE)), fd & FILE != 0
}

of_handle :: proc "contextless" (handle: win.HANDLE) -> FD {
	return NONE if handle == nil || handle == win.INVALID_HANDLE_VALUE else FD(uintptr(handle)) | FILE
}

read :: proc "contextless" (fd: FD, into: []byte) -> int {
	handle, is_file := handle_of(fd)
	if !is_file {
		return int(win.recv(win.SOCKET(fd), raw_data(into), i32(min(len(into), 1 << 20)), 0))
	}
	n: win.DWORD
	if !win.ReadFile(handle, raw_data(into), win.DWORD(min(len(into), 1 << 20)), &n, nil) {
		// The other end of a pipe is gone, which is how one ends.
		return 0 if win.GetLastError() == win.ERROR_BROKEN_PIPE else -1
	}
	return int(n)
}

write :: proc "contextless" (fd: FD, bytes: []byte) -> int {
	handle, is_file := handle_of(fd)
	if !is_file {
		return int(win.send(win.SOCKET(fd), raw_data(bytes), i32(min(len(bytes), 1 << 20)), 0))
	}
	n: win.DWORD
	if !win.WriteFile(handle, raw_data(bytes), win.DWORD(min(len(bytes), 1 << 20)), &n, nil) {
		return -1
	}
	return int(n)
}

close :: proc(fd: FD) {
	if handle, is_file := handle_of(fd); is_file {
		win.CloseHandle(handle)
	} else {
		win.closesocket(win.SOCKET(fd))
	}
}

hang_up :: proc(fd: FD) {
	win.shutdown(win.SOCKET(fd), win.SD_BOTH)
	// A read that waits already does not see that by itself.
	win.CancelIoEx(win.HANDLE(uintptr(fd)), nil)
}

finish :: proc(fd: FD) {
	win.shutdown(win.SOCKET(fd), win.SD_SEND)
}

// keep has nothing to do for what is made here: no handle is inherited unless
// start is told so. A socket of core:net's is.
keep :: proc(fd: FD) {
	handle, _ := handle_of(fd)
	win.SetHandleInformation(handle, win.HANDLE_FLAG_INHERIT, 0)
}

pipe :: proc() -> (from, to: FD, ok: bool) {
	out, into: win.HANDLE
	if !win.CreatePipe(&out, &into, nil, 0) {
		return NONE, NONE, false
	}
	return of_handle(out), of_handle(into), true
}

// pair has the two ends meet at a path that is there no longer than that takes.
pair :: proc() -> (one, other: FD, ok: bool) {
	@(static)
	count: int
	path := fmt.tprintf("%s/nc-%d-%d.sock", os.get_env("TEMP", context.temp_allocator), os.get_pid(), sync.atomic_add(&count, 1))
	listener, problem := listen(path)
	if problem != "" {
		return NONE, NONE, false
	}
	defer close(listener)
	defer os.remove(path)
	if one = dial(path); one == NONE {
		return NONE, NONE, false
	}
	if other = accept(listener); other == NONE {
		close(one)
		return NONE, NONE, false
	}
	return one, other, true
}

make_bell :: proc() -> (b: Bell, ok: bool) {
	b.from, b.to = pair() or_return
	for fd in ([]FD{b.from, b.to}) {
		yes: win.c_ulong = 1
		win.ioctlsocket(win.SOCKET(fd), transmute(win.c_long)win.FIONBIO, &yes)
	}
	return b, true
}

nowhere :: proc() -> FD {
	return of_handle(win.CreateFileW(wide("NUL"), win.GENERIC_READ | win.GENERIC_WRITE, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE, nil, win.OPEN_EXISTING, win.FILE_ATTRIBUTE_NORMAL, nil))
}

// append_to makes a file with the rights its folder hands down, and a home lies
// in the account's own.
append_to :: proc(path: string) -> FD {
	return of_handle(win.CreateFileW(wide(path), win.FILE_APPEND_DATA | win.SYNCHRONIZE, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, win.OPEN_ALWAYS, win.FILE_ATTRIBUTE_NORMAL, nil))
}

// take_input is for a process that was handed a socket for its input, and NONE
// when it was not.
take_input :: proc() -> FD {
	fd := FD(uintptr(win.GetStdHandle(win.STD_INPUT_HANDLE)))
	SO_TYPE :: 0x1008
	kind: i32
	size := i32(size_of(kind))
	win.ensure_winsock_initialized()
	if win.getsockopt(win.SOCKET(fd), win.SOL_SOCKET, SO_TYPE, ([^]byte)(&kind), &size) != 0 {
		return NONE
	}
	keep(fd)
	null, _ := handle_of(nowhere())
	SetStdHandle(win.STD_INPUT_HANDLE, null)
	return fd
}

let_output_go :: proc() {
	before := win.GetStdHandle(win.STD_OUTPUT_HANDLE)
	null, _ := handle_of(nowhere())
	SetStdHandle(win.STD_OUTPUT_HANDLE, null)
	win.CloseHandle(before)
}

@(private)
PIPE_LOOK :: 20 * time.Millisecond

wait :: proc(fds: []FD, limit: time.Duration) -> (ready: Ready) {
	input := -1
	for fd, i in fds {
		if fd == STDIN {
			input = i
		}
	}
	if input < 0 {
		return wait_sockets(fds, limit)
	}
	stdin, _ := handle_of(STDIN)
	if win.GetFileType(stdin) != win.FILE_TYPE_CHAR {
		return wait_pipe(fds, input, limit)
	}
	mode: win.DWORD
	if win.GetConsoleMode(stdin, &mode) && mode & win.ENABLE_LINE_INPUT != 0 {
		return wait_pipe(fds, input, limit)
	}
	handles: [8]win.HANDLE
	for fd, i in fds {
		if i == input {
			handles[i] = stdin
		} else {
			event := win.WSACreateEvent()
			win.WSAEventSelect(win.SOCKET(fd), event, win.FD_READ | win.FD_CLOSE)
			handles[i] = win.HANDLE(event)
		}
	}
	at := win.WaitForMultipleObjects(win.DWORD(len(fds)), &handles[0], false, win.DWORD(milliseconds(limit)))
	for fd, i in fds {
		if i != input {
			win.WSAEventSelect(win.SOCKET(fd), nil, 0)
			win.WSACloseEvent(win.WSAEVENT(handles[i]))
		}
	}
	// Only the first is told. Another is found by the next call.
	if int(at) < len(fds) {
		ready += {int(at)}
	}
	return
}

@(private)
wait_sockets :: proc(fds: []FD, limit: time.Duration) -> (ready: Ready) {
	watched: [8]win.WSA_POLLFD
	for fd, i in fds {
		watched[i] = {fd = win.SOCKET(fd), events = win.POLLIN}
	}
	if win.WSAPoll(&watched[0], win.c_ulong(len(fds)), milliseconds(limit)) > 0 {
		for i in 0 ..< len(fds) {
			if watched[i].revents != 0 {
				ready += {i}
			}
		}
	}
	return
}

// has_input says whether a read of standard input would not wait: at a pipe's
// end too, and in a console that takes lines only once one is whole.
@(private)
has_input :: proc() -> bool {
	handle, _ := handle_of(STDIN)
	if win.GetFileType(handle) != win.FILE_TYPE_CHAR {
		there: u32
		return !win.PeekNamedPipe(handle, nil, 0, nil, &there, nil) || there > 0
	}
	records: [512]win.INPUT_RECORD
	came: win.DWORD
	if !win.PeekConsoleInputW(handle, &records[0], len(records), &came) {
		return true
	}
	for record in records[:came] {
		if record.EventType == .KEY_EVENT && record.Event.KeyEvent.bKeyDown && record.Event.KeyEvent.uChar.UnicodeChar == '\r' {
			return true
		}
	}
	return int(came) == len(records)
}

// wait_pipe looks again and again: nothing tells when a pipe has something, or
// a console a line.
@(private)
wait_pipe :: proc(fds: []FD, input: int, limit: time.Duration) -> (ready: Ready) {
	started := time.tick_now()
	for {
		if has_input() {
			ready += {input}
		}
		others: [8]FD
		places: [8]int
		n := 0
		for fd, i in fds {
			if i != input {
				others[n], places[n] = fd, i
				n += 1
			}
		}
		pause := PIPE_LOOK if ready == {} else 0
		if n == 0 {
			time.sleep(pause)
		} else {
			for i in wait_sockets(others[:n], pause) {
				ready += {places[i]}
			}
		}
		if ready != {} || limit >= 0 && time.tick_since(started) >= limit {
			return
		}
	}
}

listen :: proc(path: string) -> (fd: FD, problem: string) {
	at, fits := address(path)
	if !fits {
		return NONE, fmt.aprintf("%s is too long a path for a socket (%d bytes at most): use a home with a shorter one", path, SOCKET_PATH)
	}
	os.remove(path)
	fd = new_socket()
	if win.bind(win.SOCKET(fd), (^win.SOCKADDR_STORAGE_LH)(&at), size_of(at)) != 0 || win.listen(win.SOCKET(fd), 64) != 0 {
		problem = fmt.aprintf("%s cannot be opened: error %d", path, win.WSAGetLastError())
		close(fd)
		return NONE, problem
	}
	return
}

dial :: proc(path: string) -> FD {
	at, fits := address(path)
	if !fits {
		return NONE
	}
	fd := new_socket()
	if win.connect(win.SOCKET(fd), (^win.SOCKADDR_STORAGE_LH)(&at), size_of(at)) != 0 {
		close(fd)
		return NONE
	}
	return fd
}

accept :: proc(listener: FD) -> FD {
	fd := FD(win.accept(win.SOCKET(listener), nil, nil))
	if fd != NONE {
		keep(fd)
	}
	return fd
}

@(private)
new_socket :: proc() -> FD {
	win.ensure_winsock_initialized()
	fd := FD(win.socket(AF_UNIX, win.SOCK_STREAM, 0))
	keep(fd)
	return fd
}

@(private)
address :: proc(path: string) -> (at: Socket_Address, ok: bool) {
	at.family = AF_UNIX
	if len(path) > SOCKET_PATH {
		return at, false
	}
	copy(at.path[:], native(path))
	return at, true
}

// A lock is on a byte far behind the file's end, so that its holder's number
// can be read, which stands at the start.
@(private)
LOCKED_BYTE :: 1 << 32

@(private)
open_shared :: proc(path: string, how: win.DWORD) -> FD {
	return of_handle(win.CreateFileW(wide(path), win.GENERIC_READ | win.GENERIC_WRITE, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, how, win.FILE_ATTRIBUTE_NORMAL, nil))
}

open_lock :: proc(path: string) -> FD {
	return open_shared(path, win.OPEN_ALWAYS)
}

lock :: proc(fd: FD) -> (holder: int, ok: bool) {
	handle, _ := handle_of(fd)
	at := win.OVERLAPPED{OffsetFull = LOCKED_BYTE}
	number: [20]u8
	if !win.LockFileEx(handle, win.LOCKFILE_EXCLUSIVE_LOCK | win.LOCKFILE_FAIL_IMMEDIATELY, 0, 1, 0, &at) {
		return holder_of(handle), false
	}
	fmt.bprintf(number[:], "%d", os.get_pid())
	start: win.OVERLAPPED
	n: win.DWORD
	win.WriteFile(handle, &number[0], len(number), &n, &start)
	return 0, true
}

// holder_of reads who wrote its number into a lock's file last.
@(private)
holder_of :: proc(handle: win.HANDLE) -> (holder: int) {
	number: [20]u8
	start: win.OVERLAPPED
	n: win.DWORD
	win.ReadFile(handle, &number[0], len(number), &n, &start)
	for c in number[:n] {
		if c < '0' || c > '9' {
			break
		}
		holder = holder * 10 + int(c - '0')
	}
	return
}

locked_by :: proc(path: string) -> int {
	fd := open_shared(path, win.OPEN_EXISTING)
	if fd == NONE {
		return 0
	}
	defer close(fd)
	handle, _ := handle_of(fd)
	at := win.OVERLAPPED{OffsetFull = LOCKED_BYTE}
	// Shared, so that two that look at once see each other's look as none.
	if win.LockFileEx(handle, win.LOCKFILE_FAIL_IMMEDIATELY, 0, 1, 0, &at) {
		win.UnlockFileEx(handle, 0, 1, 0, &at)
		return 0
	}
	return holder_of(handle)
}

machine :: proc() -> Machine {
	version: win.OSVERSIONINFOEXW
	version.dwOSVersionInfoSize = size_of(version)
	win.RtlGetVersion(&version)
	return {
		os.get_env("COMPUTERNAME", context.temp_allocator),
		"Windows",
		fmt.tprintf("%d.%d.%d", version.dwMajorVersion, version.dwMinorVersion, version.dwBuildNumber),
		"x86_64" when ODIN_ARCH == .amd64 else "arm64",
	}
}

// on_signal's handler runs on a thread of the system's.
on_signal :: proc(signals: bit_set[Signal], handler: proc "c" ()) {
	@(static)
	handlers: [Signal]proc "c" ()
	for signal in signals {
		handlers[signal] = handler
	}
	if .Interrupt in signals {
		// Whoever started this may have had Ctrl-C ignored, which is inherited.
		win.SetConsoleCtrlHandler(nil, false)
	}
	win.SetConsoleCtrlHandler(proc "system" (event: win.DWORD) -> win.BOOL {
			switch event {
			case win.CTRL_C_EVENT, win.CTRL_BREAK_EVENT:
				if handlers[.Interrupt] == nil {
					return false
				}
				handlers[.Interrupt]()
			case:
				if handlers[.End] == nil {
					return false
				}
				handlers[.End]()
				// The process ends as soon as this returns. The system gives it five seconds.
				win.Sleep(win.INFINITE)
			}
			return true
		}, true)
}

// exit ends the process at once, whatever its threads do. ExitProcess does not: it ends
// the threads and then runs the end of every library, a cell's too, which waits for
// ever on a lock that one of them held.
exit :: proc(code: int) -> ! {
	win.TerminateProcess(win.GetCurrentProcess(), win.UINT(code))
	win.ExitProcess(win.UINT(code))
}

// replace has a program run on this one's terminal, and ends as it does: no
// process here takes another's place.
replace :: proc(argv: []string) -> (problem: string) {
	process: Process
	if process, problem = start(argv, "", {STDIN, STDOUT, STDERR}, {.With_Us}); problem != "" {
		return
	}
	win.SetConsoleCtrlHandler(nil, true)
	code: win.DWORD
	win.WaitForSingleObject(process.handle, win.INFINITE)
	win.GetExitCodeProcess(process.handle, &code)
	exit(int(code))
}

PROGRAM_SUFFIX :: ".exe"

// shared_folders are those many programs keep things in, so no folder of work.
shared_folders :: proc() -> []string {
	all := make([dynamic]string, context.temp_allocator)
	for name in ([]string{"SystemRoot", "ProgramData", "ProgramFiles", "ProgramFiles(x86)", "PUBLIC", "TEMP", "APPDATA", "LOCALAPPDATA"}) {
		append(&all, os.get_env(name, context.temp_allocator))
	}
	for drive in 'A' ..= 'Z' {
		append(&all, fmt.tprintf("%c:/", drive))
	}
	return all[:]
}

// browser is the command that shows a page.
browser :: proc(address: string) -> []string {
	// As xdg-open has it elsewhere.
	if own := os.get_env("BROWSER", context.temp_allocator); own != "" {
		return slice.clone([]string{own, address}, context.temp_allocator)
	}
	return slice.clone([]string{"rundll32", "url.dll,FileProtocolHandler", address}, context.temp_allocator)
}

// PICTURE_READERS are commands that print the clipboard's image as a PNG.
PICTURE_READERS := [][]string{{"powershell", "-NoProfile", "-STA", "-Command", "Add-Type -AssemblyName System.Windows.Forms; $i = [Windows.Forms.Clipboard]::GetImage(); if ($i) { $m = New-Object IO.MemoryStream; $i.Save($m, 'Png'); $o = [Console]::OpenStandardOutput(); $m.WriteTo($o); $o.Flush() }"}}
// What a message adds, since there may be none of them.
NO_READER :: ""

// link has the path `to` lead to `at`, a whole path to what is there. A
// junction does it for a folder. For a file it takes a right that few accounts
// have, or developer mode.
link :: proc(at, to: string) -> bool {
	if !os.is_directory(at) {
		UNPRIVILEGED :: 2
		return bool(win.CreateSymbolicLinkW(wide(native(to)), wide(native(at)), UNPRIVILEGED))
	}
	if os.make_directory(to) != nil {
		return false
	}
	Mount_Point :: struct #packed {
		tag:                                                 u32,
		size, reserved:                                      u16,
		target_at, target_size, printed_at, printed_size:    u16,
	}
	target := win.utf8_to_utf16(fmt.tprintf(`\??\%s`, native(at)), context.temp_allocator)
	length := len(target) * 2
	// After the head the target and an empty text to print, each with its end.
	data := make([]u8, size_of(Mount_Point) + length + 4, context.temp_allocator)
	(^Mount_Point)(raw_data(data))^ = {
		tag         = win.IO_REPARSE_TAG_MOUNT_POINT,
		size        = u16(len(data) - 8),
		target_size = u16(length),
		printed_at  = u16(length + 2),
	}
	copy(data[size_of(Mount_Point):], slice.to_bytes(target))
	handle := win.CreateFileW(wide(native(to)), win.GENERIC_WRITE, 0, nil, win.OPEN_EXISTING, win.FILE_FLAG_BACKUP_SEMANTICS | win.FILE_FLAG_OPEN_REPARSE_POINT, nil)
	made := false
	if handle != win.INVALID_HANDLE_VALUE {
		said: win.DWORD
		made = bool(win.DeviceIoControl(handle, win.FSCTL_SET_REPARSE_POINT, raw_data(data), win.DWORD(len(data)), nil, 0, &said, nil))
		win.CloseHandle(handle)
	}
	if !made {
		os.remove(to)
	}
	return made
}
