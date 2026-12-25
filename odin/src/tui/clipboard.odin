package tui

import "../client"
import "../proc_run"
import "../sys"
import "core:encoding/base64"
import "core:fmt"
import "core:strings"
import "core:time"

// copy_text has the terminal put a text in the clipboard, over ssh as well. No
// control character goes along: pasted in a shell, one could steer it.
@(private)
copy_text :: proc(text: string) {
	b := strings.builder_make(context.temp_allocator)
	for sign in text {
		if sign == '\n' || sign == '\t' || sign >= ' ' && (sign < 0x7f || sign > 0x9f) {
			strings.write_rune(&b, sign)
		}
	}
	write(fmt.tprintf("\x1b]52;c;%s\x07", base64.encode(b.buf[:], allocator = context.temp_allocator)))
}

// copy_answer copies the last answer as it was written, or the last code in one.
@(private)
copy_answer :: proc(app: ^App, code: bool) {
	#reverse for row in app.rows {
		if row.kind != .Answer {
			continue
		}
		text := strings.trim_space(strings.to_string(row.text))
		if code {
			text = ""
			lines: []Line
			{
				context.allocator = context.temp_allocator
				lines = markdown(strings.to_string(row.text), app.view.width, &app.palette)
			}
			#reverse for line in lines {
				if line.source != "" {
					text = line.source
					break
				}
			}
		}
		if text != "" {
			copy_text(text)
			notice(app, "copied the code" if code else "copied the answer")
			return
		}
	}
	notice(app, "no code to copy yet" if code else "no answer to copy yet", bad = true)
}

@(private)
MAX_PICTURE :: 20 * 1024 * 1024

@(private)
PNG :: "\x89PNG\r\n\x1a\n"

// clipboard_picture is the image in the clipboard of the machine the shell runs on.
@(private)
clipboard_picture :: proc() -> (picture: client.Picture, problem: string) {
	for argv in sys.PICTURE_READERS {
		r := proc_run.run({argv = argv, timeout = 10 * time.Second, stdout_only = true, limit = MAX_PICTURE}, context.temp_allocator)
		if r.ending == .Exited && r.exit_code == 0 && strings.has_prefix(r.output, PNG) {
			data := base64.encode(transmute([]byte)r.output)
			return {media = "image/png", data = data}, ""
		}
	}
	return {}, "there is no image in the clipboard" + sys.NO_READER
}
