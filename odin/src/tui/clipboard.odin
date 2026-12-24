package tui

import "../client"
import "../proc_run"
import "core:encoding/base64"
import "core:fmt"
import "core:strings"
import "core:time"

// copy_text has the terminal put a text in the clipboard, over ssh as well.
@(private)
copy_text :: proc(text: string) {
	write(fmt.tprintf("\x1b]52;c;%s\x07", base64.encode(transmute([]byte)text, allocator = context.temp_allocator)))
}

@(private)
MAX_PICTURE :: 20 * 1024 * 1024

@(private)
PNG :: "\x89PNG\r\n\x1a\n"

// clipboard_picture is the image in the clipboard of the machine the shell runs on.
@(private)
clipboard_picture :: proc() -> (picture: client.Picture, problem: string) {
	for argv in ([][]string{{"wl-paste", "-t", "image/png"}, {"xclip", "-selection", "clipboard", "-t", "image/png", "-o"}}) {
		r := proc_run.run({argv = argv, timeout = 3 * time.Second, stdout_only = true, limit = MAX_PICTURE}, context.temp_allocator)
		if r.ending == .Exited && r.exit_code == 0 && strings.has_prefix(r.output, PNG) {
			data := base64.encode(transmute([]byte)r.output)
			return {media = "image/png", data = data}, ""
		}
	}
	return {}, "there is no image in the clipboard, or neither wl-paste nor xclip to read it"
}
