package mcp

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/linux"
import "core:sys/posix"

INHERITED := []string{"PATH", "HOME", "USER", "LANG", "LC_ALL", "LC_CTYPE", "TMPDIR", "TMP", "TEMP", "SHELL", "TERM", "COLORTERM", "NO_COLOR", "TZ"}
NEEDED := []string{}

// Child is a server's program: a process group of its own, whose errors go to a
// file and whose input and output are pipes.
Child :: struct {
	pid:           posix.pid_t,
	input, output: posix.FD,
	reaped:        bool,
	// What it ended with; over 128 the signal that ended it.
	code:          int,
}

@(private = "file")
program_of :: proc(name, folders: string) -> string {
	if strings.contains_rune(name, '/') {
		return name if os.is_file(name) else ""
	}
	rest := folders
	for part in strings.split_iterator(&rest, ":") {
		path := fmt.tprintf("%s/%s", part if part != "" else ".", name)
		if os.is_file(path) && posix.access(strings.clone_to_cstring(path, context.temp_allocator), {.X_OK}) == .OK {
			return path
		}
	}
	return ""
}

@(private = "file")
words_of :: proc(words: []string) -> [^]cstring {
	list := make([]cstring, len(words) + 1, context.temp_allocator)
	for word, i in words {
		list[i] = strings.clone_to_cstring(word, context.temp_allocator)
	}
	return raw_data(list)
}

child_start :: proc(argv, environment: []string, log: string, dir := "") -> (c: Child, problem: Maybe(string)) {
	folders := ""
	for each in environment {
		if strings.has_prefix(each, "PATH=") {
			folders = each[len("PATH="):]
		}
	}
	program := program_of(fmt.tprintf("%s/%s", dir, argv[0]) if dir != "" && strings.contains_rune(argv[0], '/') && !os.is_absolute_path(argv[0]) else argv[0], folders)
	if program == "" {
		return {}, fmt.tprintf("there is no program %s", argv[0])
	}
	path := strings.clone_to_cstring(program, context.temp_allocator)
	words, variables := words_of(argv), words_of(environment)
	at := strings.clone_to_cstring(dir if dir != "" else ".", context.temp_allocator)
	errors := posix.open(strings.clone_to_cstring(log, context.temp_allocator), {.WRONLY, .APPEND, .CREAT, .CLOEXEC}, posix.mode_t{.IRUSR, .IWUSR})
	if errors == -1 {
		return {}, fmt.tprintf("%s cannot be written: %s", log, posix.strerror())
	}
	defer posix.close(errors)
	into, from: [2]linux.Fd
	if linux.pipe2(&into, {.CLOEXEC}) != .NONE {
		return {}, "there is no pipe for it"
	}
	if linux.pipe2(&from, {.CLOEXEC}) != .NONE {
		linux.close(into[0])
		linux.close(into[1])
		return {}, "there is no pipe for it"
	}
	pid := posix.fork()
	if pid == 0 {
		// Only what is safe after a fork from many threads.
		posix.setpgid(0, 0)
		posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
		posix.dup2(posix.FD(into[0]), posix.STDIN_FILENO)
		posix.dup2(posix.FD(from[1]), posix.STDOUT_FILENO)
		posix.dup2(errors, posix.STDERR_FILENO)
		// Not every descriptor of the host's closes by itself.
		linux.syscall(linux.SYS_close_range, uintptr(3), uintptr(max(u32)), uintptr(0))
		posix.chdir(at)
		posix.execve(path, words, variables)
		message := "it cannot be run\n"
		posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
		posix._exit(127)
	}
	linux.close(into[0])
	linux.close(from[1])
	c = {pid = pid, input = posix.FD(into[1]), output = posix.FD(from[0])}
	if pid < 0 {
		posix.close(c.input)
		posix.close(c.output)
		return {}, fmt.tprintf("%s cannot be started: %s", argv[0], posix.strerror())
	}
	// Both sides do, so that neither the exec nor a kill comes first.
	posix.setpgid(pid, pid)
	posix.fcntl(c.input, .SETFL, posix.O_NONBLOCK)
	return
}

// child_read waits about a second for what a program writes. n may be 0.
child_read :: proc(c: ^Child, into: []byte) -> (n: int, open: bool) {
	watch := posix.pollfd{fd = c.output, events = {.IN}}
	if posix.poll(&watch, 1, 1000) <= 0 {
		return 0, true
	}
	n = int(posix.read(c.output, raw_data(into), len(into)))
	if n < 0 {
		return 0, posix.errno() == .EINTR
	}
	return n, n > 0
}

// child_write is false when the program takes nothing more, or was given up
// while it took nothing.
child_write :: proc(c: ^Child, text: string, given_up: ^bool) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n := posix.write(c.input, raw_data(rest), len(rest))
		if n >= 0 {
			rest = rest[n:]
			continue
		}
		#partial switch posix.errno() {
		case .EAGAIN:
			if sync.atomic_load(given_up) {
				return false
			}
			watch := posix.pollfd{fd = c.input, events = {.OUT}}
			posix.poll(&watch, 1, 200)
		case .EINTR:
		case:
			return false
		}
	}
	return true
}

// child_hush ends a program's input, by which it knows to go.
child_hush :: proc(c: ^Child) {
	posix.close(c.input)
}

// child_end tells a program and all it started to go, or ends them.
child_end :: proc(c: ^Child, forced: bool) {
	if !c.reaped {
		posix.kill(-c.pid, .SIGKILL if forced else .SIGTERM)
	}
}

// child_exited says whether a program has ended, and then ends what it left behind.
child_exited :: proc(c: ^Child) -> bool {
	if c.reaped {
		return true
	}
	info: posix.siginfo_t
	if posix.waitid(.P_PID, posix.id_t(c.pid), &info, {.EXITED, .NOHANG, .NOWAIT}) != 0 || info.si_pid != c.pid {
		return false
	}
	// Before it is waited for, when its number is still its own.
	posix.kill(-c.pid, .SIGKILL)
	status: i32
	posix.waitpid(c.pid, &status, {})
	c.reaped = true
	c.code = int(posix.WEXITSTATUS(status)) if posix.WIFEXITED(status) else 128 + int(posix.WTERMSIG(status))
	return true
}

child_let_go :: proc(c: ^Child) {
	posix.close(c.output)
}

// show_page hands an address to a browser, where there is one to see.
show_page :: proc(url: string) -> bool {
	browser := os.get_env("BROWSER", context.temp_allocator)
	if browser == "" {
		if os.get_env("DISPLAY", context.temp_allocator) == "" && os.get_env("WAYLAND_DISPLAY", context.temp_allocator) == "" {
			return false
		}
		browser = "xdg-open"
	}
	browser, _, _ = strings.partition(browser, ":")
	given := strings.fields(browser, context.temp_allocator)
	if len(given) == 0 {
		return false
	}
	argv := make([dynamic]string, context.temp_allocator)
	placed := false
	for word in given {
		append(&argv, url if word == "%s" else word)
		placed ||= word == "%s"
	}
	if !placed {
		append(&argv, url)
	}
	program := program_of(argv[0], os.get_env("PATH", context.temp_allocator))
	if program == "" {
		return false
	}
	path := strings.clone_to_cstring(program, context.temp_allocator)
	words := words_of(argv[:])
	pid := posix.fork()
	if pid == 0 {
		// The child of nobody here, so that nobody has to wait for it.
		posix.setsid()
		if posix.fork() != 0 {
			posix._exit(0)
		}
		null := posix.open("/dev/null", {.RDWR})
		for fd in 0 ..< 3 {
			posix.dup2(null, posix.FD(fd))
		}
		linux.syscall(linux.SYS_close_range, uintptr(3), uintptr(max(u32)), uintptr(0))
		posix.signal(.SIGPIPE, auto_cast posix.SIG_DFL)
		posix.execv(path, words)
		posix._exit(127)
	}
	status: i32
	return pid > 0 && posix.waitpid(pid, &status, {}) == pid
}
