package tui

import "core:strings"
import "core:sys/posix"

// The alternate screen, pasted text marked as such, clicks and drags told with
// cell positions, and keys told apart that would arrive as one (kitty's
// protocol; a terminal without it ignores the request). Last, a question: what
// the background is.
@(private)
ENTER :: "\x1b[?1049h\x1b[?2004h\x1b[?1000h\x1b[?1002h\x1b[?1006h\x1b[>1u\x1b]11;?\x1b\\"
@(private)
LEAVE :: "\x1b[<1u\x1b[?1006l\x1b[?1002l\x1b[?1000l\x1b[?2004l\x1b[?2026l\x1b[?25h\x1b[0m\x1b[?1049l"

@(private)
before: posix.termios
@(private)
raw: bool
// A byte in it wakes the loop: news from the link, or a new size.
@(private)
wake: [2]posix.FD

// take_terminal has the terminal give up its own ways. problem when it is none.
@(private)
take_terminal :: proc() -> (problem: string) {
	if posix.tcgetattr(posix.STDIN_FILENO, &before) != .OK {
		return "standard input is no terminal"
	}
	if posix.pipe(&wake) != .OK {
		return "the system has no pipe to give"
	}
	for fd in wake {
		posix.fcntl(fd, .SETFD, posix.FD_CLOEXEC)
		posix.fcntl(fd, .SETFL, posix.O_NONBLOCK)
	}
	mode := before
	mode.c_iflag -= {.ICRNL, .IXON, .INLCR, .IGNCR, .ISTRIP, .BRKINT}
	mode.c_lflag -= {.ICANON, .ECHO, .ISIG, .IEXTEN}
	mode.c_cc[.VMIN], mode.c_cc[.VTIME] = 1, 0
	if posix.tcsetattr(posix.STDIN_FILENO, .TCSAFLUSH, &mode) != .OK {
		return "the terminal cannot be put in raw mode"
	}
	raw = true

	resized: posix.sigaction_t
	resized.sa_handler = proc "c" (signal: posix.Signal) {
		nudge()
	}
	resized.sa_flags = {.RESTART}
	posix.sigaction(posix.Signal(SIGWINCH), &resized, nil)
	// However it ends, the terminal is the shell's again.
	ended: posix.sigaction_t
	ended.sa_handler = proc "c" (signal: posix.Signal) {
		give_back()
		posix.signal(signal, auto_cast posix.SIG_DFL)
		posix.raise(signal)
	}
	for signal in ([]posix.Signal{.SIGTERM, .SIGHUP, .SIGSEGV, .SIGBUS, .SIGABRT, .SIGILL, .SIGTRAP, .SIGFPE}) {
		posix.sigaction(signal, &ended, nil)
	}
	write(ENTER)
	return ""
}

// The same number on Linux, macOS and the BSDs.
@(private)
SIGWINCH :: 28

@(private)
give_back :: proc "contextless" () {
	if raw {
		raw = false
		posix.write(posix.STDOUT_FILENO, raw_data(string(LEAVE)), len(LEAVE))
		posix.tcsetattr(posix.STDIN_FILENO, .TCSAFLUSH, &before)
	}
}

@(private)
nudge :: proc "contextless" () {
	posix.write(wake[1], raw_data(string(".")), 1)
}

@(private)
write :: proc(text: string) {
	rest := text
	for len(rest) > 0 {
		n := posix.write(posix.STDOUT_FILENO, raw_data(rest), len(rest))
		if n > 0 {
			rest = rest[n:]
		} else if posix.errno() != .EINTR {
			return
		}
	}
}

// What the keyboard and the mouse say.

Code :: enum {
	Rune,
	Enter,
	Tab,
	Backspace,
	Escape,
	Up,
	Down,
	Left,
	Right,
	Home,
	End,
	Page_Up,
	Page_Down,
	Delete,
	Insert,
	Function,
}

Mod :: enum {
	Shift,
	Alt,
	Ctrl,
}

Key :: struct {
	code: Code,
	// Rune: which. Function: its number.
	r:    rune,
	mods: bit_set[Mod],
}

Paste :: distinct string

Mouse_Kind :: enum {
	Press,
	Drag,
	Release,
	Wheel_Up,
	Wheel_Down,
}

Mouse :: struct {
	kind: Mouse_Kind,
	x, y: int,
}

// Ground is the terminal's background colour, which it was asked for.
Ground :: distinct Color

Input :: union {
	Key,
	Paste,
	Mouse,
	Ground,
}

@(private)
PASTE_END :: "\x1b[201~"

// read_input takes one input off the front of what was typed. used is 0 when
// it has only begun; `over` says that no more is on its way, so that a lone
// escape is the key. An input that means nothing here is nil.
read_input :: proc(text: string, over: bool) -> (input: Input, used: int) {
	if len(text) == 0 {
		return
	}
	c := text[0]
	if c != 0x1b {
		return plain_key(text, over)
	}
	if len(text) == 1 {
		return Key{code = .Escape} if over else nil, 1 if over else 0
	}
	switch text[1] {
	case '[':
		return control_sequence(text, over)
	case 'O':
		if len(text) < 3 {
			return Key{.Rune, 'O', {.Alt}} if over else nil, 2 if over else 0
		}
		return letter_key(text[2], {}), 3
	case ']', 'P', '_', '^':
		// A string from the terminal, which BEL or ST ends.
		for i in 2 ..< len(text) {
			if text[i] == 0x07 {
				return terminal_said(text[2:i]), i + 1
			}
			if text[i] == 0x1b && i + 1 < len(text) && text[i + 1] == '\\' {
				return terminal_said(text[2:i]), i + 2
			}
		}
		return nil, len(text) if over else 0
	case 0x1b:
		return Key{code = .Escape}, 1
	}
	key: Input
	key, used = plain_key(text[1:], over)
	if used == 0 {
		return nil, 0
	}
	if pressed, ok := key.(Key); ok {
		pressed.mods += {.Alt}
		key = pressed
	}
	return key, used + 1
}

@(private)
plain_key :: proc(text: string, over: bool) -> (Input, int) {
	c := text[0]
	switch c {
	case '\r':
		return Key{code = .Enter}, 1
	case '\t':
		return Key{code = .Tab}, 1
	case 0x7f:
		return Key{code = .Backspace}, 1
	case 0x08:
		return Key{code = .Backspace, mods = {.Ctrl}}, 1
	case 0:
		return Key{.Rune, ' ', {.Ctrl}}, 1
	case 1 ..= 26:
		return Key{.Rune, rune('a' + c - 1), {.Ctrl}}, 1
	case 27 ..= 31:
		return nil, 1
	}
	size := 1 if c < 0x80 else 2 if c < 0xe0 else 3 if c < 0xf0 else 4
	if len(text) < size {
		return nil, len(text) if over else 0
	}
	for r in text[:size] {
		return Key{code = .Rune, r = r}, size
	}
	return nil, size
}

@(private)
control_sequence :: proc(text: string, over: bool) -> (Input, int) {
	end := 2
	for end < len(text) && (text[end] < 0x40 || text[end] > 0x7e) {
		end += 1
	}
	if end == len(text) {
		return nil, len(text) if over else 0
	}
	last, used := text[end], end + 1
	body := text[2:end]
	if strings.has_prefix(body, "<") {
		return mouse_of(body[1:], last), used
	}
	numbers := numbers_of(body)
	mods := mods_of(numbers[1])
	switch last {
	case '~':
		switch numbers[0] {
		case 200:
			whole := strings.index(text[used:], PASTE_END)
			if whole < 0 {
				return nil, 0
			}
			return Paste(text[used:][:whole]), used + whole + len(PASTE_END)
		case 27:
			// xterm's own form of a key with modifiers.
			return coded_key(numbers[2], mods), used
		case 1, 7:
			return Key{code = .Home, mods = mods}, used
		case 4, 8:
			return Key{code = .End, mods = mods}, used
		case 2:
			return Key{code = .Insert, mods = mods}, used
		case 3:
			return Key{code = .Delete, mods = mods}, used
		case 5:
			return Key{code = .Page_Up, mods = mods}, used
		case 6:
			return Key{code = .Page_Down, mods = mods}, used
		case 11 ..= 15:
			return Key{.Function, rune(numbers[0] - 10), mods}, used
		case 17 ..= 21:
			return Key{.Function, rune(numbers[0] - 11), mods}, used
		case 23, 24:
			return Key{.Function, rune(numbers[0] - 12), mods}, used
		}
		return nil, used
	case 'u':
		return coded_key(numbers[0], mods), used
	case 'Z':
		return Key{code = .Tab, mods = {.Shift}}, used
	}
	return letter_key(last, mods), used
}

@(private)
letter_key :: proc(letter: u8, mods: bit_set[Mod]) -> Input {
	switch letter {
	case 'A':
		return Key{code = .Up, mods = mods}
	case 'B':
		return Key{code = .Down, mods = mods}
	case 'C':
		return Key{code = .Right, mods = mods}
	case 'D':
		return Key{code = .Left, mods = mods}
	case 'H':
		return Key{code = .Home, mods = mods}
	case 'F':
		return Key{code = .End, mods = mods}
	case 'P' ..= 'S':
		return Key{.Function, rune(letter - 'P' + 1), mods}
	}
	return nil
}

// coded_key is a key told by its number, as kitty's protocol and xterm's do.
@(private)
coded_key :: proc(number: int, mods: bit_set[Mod]) -> Input {
	switch number {
	case 13, 57414:
		return Key{code = .Enter, mods = mods}
	case 9:
		return Key{code = .Tab, mods = mods}
	case 27:
		return Key{code = .Escape, mods = mods}
	case 8, 127:
		return Key{code = .Backspace, mods = mods}
	case 32 ..< 0xe000:
		return Key{.Rune, rune(number), mods}
	}
	return nil
}

@(private)
mods_of :: proc(number: int) -> (mods: bit_set[Mod]) {
	bits := max(number - 1, 0)
	if bits & 1 != 0 {
		mods += {.Shift}
	}
	if bits & 2 != 0 {
		mods += {.Alt}
	}
	if bits & 4 != 0 {
		mods += {.Ctrl}
	}
	return
}

// numbers_of is a sequence's parameters. Of one with parts, the first counts.
@(private)
numbers_of :: proc(body: string) -> (numbers: [3]int) {
	at, part := 0, 0
	for c in body {
		switch c {
		case ';':
			at, part = at + 1, 0
		case ':':
			part += 1
		case '0' ..= '9':
			if at < len(numbers) && part == 0 {
				numbers[at] = min(numbers[at] * 10 + int(c - '0'), 1 << 24)
			}
		}
	}
	return
}

@(private)
mouse_of :: proc(body: string, last: u8) -> Input {
	numbers := numbers_of(body)
	button := numbers[0]
	m := Mouse{x = numbers[1] - 1, y = numbers[2] - 1}
	switch {
	case button & 64 != 0:
		m.kind = .Wheel_Down if button & 1 != 0 else .Wheel_Up
	case button & 3 != 0:
		return nil
	case last == 'm':
		m.kind = .Release
	case button & 32 != 0:
		m.kind = .Drag
	case:
		m.kind = .Press
	}
	return m
}

// terminal_said reads the answer to what the background is: 11;rgb:RRRR/GGGG/BBBB.
@(private)
terminal_said :: proc(text: string) -> Input {
	at := strings.index(text, "rgb:")
	if !strings.has_prefix(text, "11;") || at < 0 {
		return nil
	}
	c: [3]int
	channel, digits := 0, 0
	for r in text[at + 4:] {
		digit: int
		switch r {
		case '/':
			channel, digits = channel + 1, 0
			continue
		case '0' ..= '9':
			digit = int(r - '0')
		case 'a' ..= 'f':
			digit = int(r - 'a') + 10
		case 'A' ..= 'F':
			digit = int(r - 'A') + 10
		case:
			return nil
		}
		if channel > 2 {
			return nil
		}
		// The two leading digits are the colour to the precision that is kept.
		if digits < 2 {
			c[channel] = c[channel] * 16 + digit
		}
		digits += 1
	}
	return Ground(rgb(c))
}
