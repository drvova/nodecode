package sys

import "core:sys/posix"

@(private)
before: posix.termios
@(private)
raw: bool
@(private)
farewell: string

@(private)
on_resize: proc "c" ()

// take_terminal has the terminal give up its own ways, until give_terminal_back
// or the process's end, however that comes: then it is told `last` first.
// resized is called as a signal's handler is. What was typed ahead is still there to
// be read: a start may have taken a while.
take_terminal :: proc(last: string, resized: proc "c" ()) -> (problem: string) {
	if posix.tcgetattr(STDIN, &before) != .OK {
		return "standard input is no terminal"
	}
	mode := before
	mode.c_iflag -= {.ICRNL, .IXON, .INLCR, .IGNCR, .ISTRIP, .BRKINT}
	mode.c_lflag -= {.ICANON, .ECHO, .ISIG, .IEXTEN}
	mode.c_cc[.VMIN], mode.c_cc[.VTIME] = 1, 0
	if posix.tcsetattr(STDIN, .TCSANOW, &mode) != .OK {
		return "the terminal cannot be put in raw mode"
	}
	raw, farewell, on_resize = true, last, resized

	action: posix.sigaction_t
	action.sa_handler = proc "c" (signal: posix.Signal) {
		on_resize()
	}
	action.sa_flags = {.RESTART}
	posix.sigaction(posix.Signal(SIGWINCH), &action, nil)
	ended: posix.sigaction_t
	ended.sa_handler = proc "c" (signal: posix.Signal) {
		give_terminal_back()
		posix.signal(signal, auto_cast posix.SIG_DFL)
		posix.raise(signal)
	}
	for signal in ([]posix.Signal{.SIGTERM, .SIGHUP, .SIGSEGV, .SIGBUS, .SIGABRT, .SIGILL, .SIGTRAP, .SIGFPE}) {
		posix.sigaction(signal, &ended, nil)
	}
	return ""
}

@(private)
SIGWINCH :: 28

give_terminal_back :: proc "contextless" () {
	if raw {
		raw = false
		write_all(STDOUT, farewell)
		posix.tcsetattr(STDIN, .TCSAFLUSH, &before)
	}
}

// read_keys gives what was typed, once wait says that there is something. It
// may turn out to be nothing. false is the terminal's end.
read_keys :: proc(into: []byte) -> (n: int, ok: bool) {
	n = read(STDIN, into)
	return n, n > 0
}

// show_typing turns a terminal's echo off, or on again. false when there is none.
show_typing :: proc(on: bool) -> bool {
	mode: posix.termios
	if posix.tcgetattr(STDIN, &mode) != .OK {
		return false
	}
	if on {
		mode.c_lflag += {.ECHO}
	} else {
		mode.c_lflag -= {.ECHO}
	}
	return posix.tcsetattr(STDIN, .TCSANOW if on else .TCSAFLUSH, &mode) == .OK
}
