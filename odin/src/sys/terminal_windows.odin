package sys

import "core:fmt"
import "core:os"
import win "core:sys/windows"

@(private)
before: struct {
	input, output: win.DWORD,
}
@(private)
raw: bool
@(private)
farewell: string
@(private)
on_resize: proc "c" ()
// The first half of a character that came without its second.
@(private)
half: u16

// Without it the console ignores that selecting by mouse is off.
@(private)
EXTENDED_FLAGS :: 0x0080

take_terminal :: proc(last: string, resized: proc "c" ()) -> (problem: string) {
	input, _ := handle_of(STDIN)
	output, _ := handle_of(STDOUT)
	if !win.GetConsoleMode(input, &before.input) || !win.GetConsoleMode(output, &before.output) {
		return "standard input is no terminal"
	}
	// Keys as a terminal elsewhere sends them, and with no selecting by mouse.
	if !win.SetConsoleMode(input, win.ENABLE_VIRTUAL_TERMINAL_INPUT | win.ENABLE_WINDOW_INPUT | win.ENABLE_MOUSE_INPUT | EXTENDED_FLAGS) {
		return "this console is too old: Windows Terminal, or Windows 10 of 2018 or later, has what is needed"
	}
	win.SetConsoleMode(output, before.output | win.ENABLE_PROCESSED_OUTPUT | win.ENABLE_VIRTUAL_TERMINAL_PROCESSING | win.DISABLE_NEWLINE_AUTO_RETURN)
	raw, farewell, on_resize = true, last, resized
	win.SetUnhandledExceptionFilter(proc "system" (_: ^win.EXCEPTION_POINTERS) -> win.LONG {
		give_terminal_back()
		return win.EXCEPTION_CONTINUE_SEARCH
	})
	return ""
}

give_terminal_back :: proc "contextless" () {
	if raw {
		raw = false
		write_all(STDOUT, farewell)
		input, _ := handle_of(STDIN)
		output, _ := handle_of(STDOUT)
		win.SetConsoleMode(input, before.input)
		win.SetConsoleMode(output, before.output)
	}
}

// read_keys takes the console's events apart: letting go of a key is one too,
// and a plain read would wait for the next that has a character.
read_keys :: proc(into: []byte) -> (n: int, ok: bool) {
	input, _ := handle_of(STDIN)
	records: [256]win.INPUT_RECORD
	came: win.DWORD
	if !win.ReadConsoleInputW(input, &records[0], win.DWORD(min(len(records), len(into) / 4)), &came) {
		return 0, false
	}
	units: [257]u16
	count := 0
	if half != 0 {
		units[0], half, count = half, 0, 1
	}
	keylog := os.get_env("NC_KEYLOG", context.temp_allocator)
	told: [dynamic]u8
	defer if keylog != "" {
		append(&told, "|")
		file, _ := os.open(keylog, {.Write, .Create, .Append})
		os.write(file, told[:])
		os.close(file)
	}
	for record in records[:came] {
		if keylog != "" && record.EventType == .KEY_EVENT {
			key := record.Event.KeyEvent
			append(&told, fmt.tprintf("%s%xx%d ", "+" if key.bKeyDown else "-", u16(key.uChar.UnicodeChar), key.wRepeatCount))
		}
		#partial switch record.EventType {
		case .WINDOW_BUFFER_SIZE_EVENT:
			on_resize()
		case .KEY_EVENT:
			key := record.Event.KeyEvent
			// A character typed by its number comes as Alt is let go.
			if unit := u16(key.uChar.UnicodeChar); unit != 0 && (key.bKeyDown || key.wVirtualKeyCode == win.VK_MENU) {
				units[count] = unit
				count += 1
			}
		}
	}
	if count > 0 && units[count - 1] >= 0xd800 && units[count - 1] < 0xdc00 {
		count -= 1
		half = units[count]
	}
	return len(win.utf16_to_utf8(into, units[:count])), true
}

show_typing :: proc(on: bool) -> bool {
	input, _ := handle_of(STDIN)
	mode: win.DWORD
	if !win.GetConsoleMode(input, &mode) {
		return false
	}
	return bool(win.SetConsoleMode(input, mode | win.ENABLE_ECHO_INPUT if on else mode &~ win.ENABLE_ECHO_INPUT))
}
