package sys

import "core:c"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sys/posix"
import "core:time"

FD :: posix.FD
NONE :: FD(-1)
STDIN :: FD(posix.STDIN_FILENO)
STDOUT :: FD(posix.STDOUT_FILENO)
STDERR :: FD(posix.STDERR_FILENO)

// How long a socket's path may be.
SOCKET_PATH :: len(posix.sockaddr_un{}.sun_path) - 1

// begin readies the process. It comes before anything else does.
begin :: proc() {
	// A client that goes away is an error to write to, not a signal.
	posix.signal(.SIGPIPE, auto_cast posix.SIG_IGN)
}

slashes :: proc(path: string) -> string {
	return path
}

is_absolute :: proc(path: string) -> bool {
	return strings.has_prefix(path, "/")
}

// real_path is where a path leads once every link in it is followed, in
// temporary memory. false when nothing is there.
real_path :: proc(path: string) -> (whole: string, ok: bool) {
	said := posix.realpath(strings.clone_to_cstring(path, context.temp_allocator), nil)
	if said == nil {
		return "", false
	}
	defer posix.free(rawptr(said))
	return strings.clone(string(said), context.temp_allocator), true
}

// failure is why the last call here did not work.
failure :: proc() -> string {
	return string(posix.strerror(posix.errno()))
}

// read gives 0 at the end, and less when the descriptor broke.
read :: proc "contextless" (fd: FD, into: []byte) -> int {
	for {
		n := posix.read(fd, raw_data(into), len(into))
		if n >= 0 || posix.errno() != .EINTR {
			return int(n)
		}
	}
}

write :: proc "contextless" (fd: FD, bytes: []byte) -> int {
	for {
		n := posix.write(fd, raw_data(bytes), len(bytes))
		if n >= 0 || posix.errno() != .EINTR {
			return int(n)
		}
	}
}

close :: proc(fd: FD) {
	posix.close(fd)
}

// hang_up ends a connection for both sides. Whoever reads from it here comes to its end.
hang_up :: proc(fd: FD) {
	posix.shutdown(fd, .RDWR)
}

// finish has the other side come to the end of what it reads.
finish :: proc(fd: FD) {
	posix.shutdown(fd, .WR)
}

// keep has no process that is started get a descriptor.
keep :: proc(fd: FD) {
	posix.fcntl(fd, .SETFD, posix.FD_CLOEXEC)
}

// pipe is one for a process that is started, to be handed its end by detach.
pipe :: proc() -> (from, to: FD, ok: bool) {
	ends: [2]FD
	if posix.pipe(&ends) != .OK {
		return NONE, NONE, false
	}
	keep(ends[0])
	keep(ends[1])
	return ends[0], ends[1], true
}

// pair is two ends of one connection.
pair :: proc() -> (one, other: FD, ok: bool) {
	ends: [2]FD
	if posix.socketpair(.UNIX, .STREAM, .IP, &ends) != .OK {
		return NONE, NONE, false
	}
	keep(ends[0])
	keep(ends[1])
	return ends[0], ends[1], true
}

make_bell :: proc() -> (b: Bell, ok: bool) {
	b.from, b.to, ok = pipe()
	for fd in ([]FD{b.from, b.to}) {
		posix.fcntl(fd, .SETFL, posix.O_Flags{.NONBLOCK})
	}
	return
}

// nowhere takes everything and has nothing.
nowhere :: proc() -> FD {
	return posix.open("/dev/null", {.RDWR, .CLOEXEC})
}

// append_to opens a file of this account's alone, to write behind what it has.
append_to :: proc(path: string) -> FD {
	return posix.open(strings.clone_to_cstring(path, context.temp_allocator), {.WRONLY, .CREAT, .APPEND, .CLOEXEC}, {.IRUSR, .IWUSR})
}

// take_input makes standard input a descriptor of this process alone, and
// leaves an empty one in its place. It is NONE when that is no socket.
take_input :: proc() -> FD {
	kind: i32
	size := posix.socklen_t(size_of(kind))
	if posix.getsockopt(STDIN, posix.SOL_SOCKET, .TYPE, &kind, &size) != .OK {
		return NONE
	}
	fd := posix.dup(STDIN)
	keep(fd)
	replace_standard(STDIN)
	return fd
}

// let_output_go has whoever reads standard output come to its end.
let_output_go :: proc() {
	replace_standard(STDOUT)
}

@(private)
replace_standard :: proc(fd: FD) {
	empty := nowhere()
	posix.dup2(empty, fd)
	posix.close(empty)
}

// wait is there as soon as one of the descriptors can be read, or has ended.
// Below 0 the limit is none.
wait :: proc(fds: []FD, limit: time.Duration) -> (ready: Ready) {
	watched: [8]posix.pollfd
	for fd, i in fds {
		watched[i] = {fd = fd, events = {.IN}}
	}
	if posix.poll(&watched[0], posix.nfds_t(len(fds)), milliseconds(limit)) > 0 {
		for i in 0 ..< len(fds) {
			if watched[i].revents != {} {
				ready += {i}
			}
		}
	}
	return
}

// listen opens a socket at a path, in place of what is there. problem is why not.
listen :: proc(path: string) -> (fd: FD, problem: string) {
	at, fits := address(path)
	if !fits {
		return NONE, fmt.aprintf("%s is too long a path for a socket (%d bytes at most): use a home with a shorter one", path, SOCKET_PATH)
	}
	posix.unlink(strings.clone_to_cstring(path, context.temp_allocator))
	fd = posix.socket(.UNIX, .STREAM)
	keep(fd)
	// The folder is private already; so is the socket, from its first moment.
	mask := posix.umask({.IXUSR, .IRGRP, .IWGRP, .IXGRP, .IROTH, .IWOTH, .IXOTH})
	bound := posix.bind(fd, (^posix.sockaddr)(&at), size_of(at))
	posix.umask(mask)
	if bound != .OK || posix.listen(fd, 64) != .OK {
		problem = fmt.aprintf("%s cannot be opened: %s", path, failure())
		close(fd)
		return NONE, problem
	}
	return
}

// dial is NONE when nobody listens at the path.
dial :: proc(path: string) -> FD {
	at, fits := address(path)
	if !fits {
		return NONE
	}
	fd := posix.socket(.UNIX, .STREAM)
	keep(fd)
	if posix.connect(fd, (^posix.sockaddr)(&at), size_of(at)) != .OK {
		close(fd)
		return NONE
	}
	return fd
}

accept :: proc(listener: FD) -> FD {
	fd := posix.accept(listener, nil, nil)
	if fd != NONE {
		keep(fd)
	}
	return fd
}

@(private)
address :: proc(path: string) -> (at: posix.sockaddr_un, ok: bool) {
	at.sun_family = .UNIX
	if len(path) > SOCKET_PATH {
		return at, false
	}
	copy(at.sun_path[:], transmute([]c.char)path)
	return at, true
}

// open_lock opens a file that is there to be locked. The lock is the
// process's, and goes when it closes any descriptor of the file, or ends.
open_lock :: proc(path: string) -> FD {
	return posix.open(strings.clone_to_cstring(path, context.temp_allocator), {.RDWR, .CREAT, .CLOEXEC}, {.IRUSR, .IWUSR})
}

// lock does not wait. holder is the process that has it instead.
lock :: proc(fd: FD) -> (holder: int, ok: bool) {
	whole := posix.flock{l_type = .WRLCK}
	if posix.fcntl(fd, .SETLK, &whole) != -1 {
		return 0, true
	}
	whole = {l_type = .WRLCK}
	posix.fcntl(fd, .GETLK, &whole)
	return int(whole.l_pid), false
}

// locked_by is the process that holds a file's lock, 0 when none does. Never
// ask of one that this process holds: the look would end that.
locked_by :: proc(path: string) -> int {
	fd := posix.open(strings.clone_to_cstring(path, context.temp_allocator), {.RDWR, .CLOEXEC})
	if fd == NONE {
		return 0
	}
	defer posix.close(fd)
	whole := posix.flock{l_type = .WRLCK}
	if posix.fcntl(fd, .GETLK, &whole) == -1 || whole.l_type == .UNLCK {
		return 0
	}
	return int(whole.l_pid)
}

machine :: proc() -> Machine {
	said: posix.utsname
	posix.uname(&said)
	text :: proc(field: []c.char) -> string {
		return strings.clone(string(cstring(raw_data(field))), context.temp_allocator)
	}
	return {text(said.nodename[:]), text(said.sysname[:]), text(said.release[:]), text(said.machine[:])}
}

// on_signal has a handler called in place of what a signal does. It may only
// ring a bell, and set what is read atomically.
on_signal :: proc(signals: bit_set[Signal], handler: proc "c" ()) {
	@(static)
	handlers: [Signal]proc "c" ()
	action: posix.sigaction_t
	action.sa_flags = {.RESTART}
	action.sa_handler = proc "c" (signal: posix.Signal) {
		handlers[.Interrupt if signal == .SIGINT else .End]()
	}
	for signal in signals {
		handlers[signal] = handler
		switch signal {
		case .Interrupt:
			posix.sigaction(.SIGINT, &action, nil)
		case .End:
			posix.sigaction(.SIGTERM, &action, nil)
			posix.sigaction(.SIGHUP, &action, nil)
		}
	}
}

// exit ends the process at once, whatever its threads do.
exit :: proc(code: int) -> ! {
	posix._exit(c.int(code))
}

// replace runs a program in this process's place. It comes back only to say why not.
replace :: proc(argv: []string) -> (problem: string) {
	words := words_of(argv)
	posix.execvp(words[0], words)
	return fmt.aprintf("%s cannot be run: %s", argv[0], failure())
}

// words_of is a list of words as the system takes one, in temporary memory.
words_of :: proc(words: []string) -> [^]cstring {
	list := make([]cstring, len(words) + 1, context.temp_allocator)
	for word, i in words {
		list[i] = strings.clone_to_cstring(word, context.temp_allocator)
	}
	return raw_data(list)
}

PROGRAM_SUFFIX :: ""

native :: proc(path: string) -> string {
	return path
}

// shared_folders are those many programs keep things in, so no folder of work.
shared_folders :: proc() -> []string {
	@(static, rodata)
	SHARED := []string{"/tmp", "/var/tmp", "/dev/shm", "/var", "/usr", "/etc", "/opt", "/srv", "/mnt", "/media", "/boot", "/run", "/proc", "/sys", "/dev", "/home"}
	all := make([dynamic]string, context.temp_allocator)
	append(&all, ..SHARED)
	append(&all, os.get_env("TMPDIR", context.temp_allocator))
	return all[:]
}

// browser is the command that shows a page, nil where there is no screen.
browser :: proc(address: string) -> []string {
	if os.get_env("DISPLAY", context.temp_allocator) == "" && os.get_env("WAYLAND_DISPLAY", context.temp_allocator) == "" {
		return nil
	}
	return slice.clone([]string{"xdg-open", address}, context.temp_allocator)
}

// PICTURE_READERS are commands that print the clipboard's image as a PNG.
PICTURE_READERS := [][]string{{"wl-paste", "-t", "image/png"}, {"xclip", "-selection", "clipboard", "-t", "image/png", "-o"}}
// What a message adds, since there may be none of them.
NO_READER :: ", or neither wl-paste nor xclip to read it"

// link has the path `to` lead to `at`, a whole path to what is there.
link :: proc(at, to: string) -> bool {
	return os.symlink(at, to) == nil
}

// has_program says whether a program can be run by its name.
has_program :: proc(name: string) -> bool {
	_, found := program_of(name, true)
	return found
}

// program_of finds a program by its name. What the path has relative to where this
// process stands, which may be a stranger's project, counts only with `here`.
program_of :: proc(name: string, here := false) -> (path: string, found: bool) {
	runs :: proc(path: string) -> bool {
		return os.is_file(path) && posix.access(strings.clone_to_cstring(path, context.temp_allocator), {.X_OK}) == .OK
	}
	if strings.contains_rune(name, '/') {
		return name, runs(name)
	}
	folders := os.get_env("PATH", context.temp_allocator)
	for folder in strings.split_iterator(&folders, ":") {
		path = strings.join({folder if folder != "" else ".", name}, "/", context.temp_allocator)
		if (here || strings.has_prefix(folder, "/")) && runs(path) {
			return path, true
		}
	}
	return "", false
}
