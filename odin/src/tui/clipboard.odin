package tui

import "../client"
import "../organism"
import "../proc_run"
import "../sys"
import "core:encoding/base64"
import "core:fmt"
import "core:os"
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

// clipboard_picture is the image in the clipboard of the machine the shell runs on.
@(private)
clipboard_picture :: proc() -> (picture: client.Picture, problem: string) {
	for argv in sys.PICTURE_READERS {
		r := proc_run.run({argv = argv, timeout = 10 * time.Second, stdout_only = true, limit = MAX_PICTURE}, context.temp_allocator)
		if r.ending != .Exited || r.exit_code != 0 {
			continue
		}
		if picture, problem = picture_of(transmute([]byte)r.output); picture.media != "" || problem != "" {
			return
		}
	}
	return {}, "there is no image in the clipboard" + sys.NO_READER
}

// picture_of is an image to send. What is none gives nothing, and no problem.
@(private)
picture_of :: proc(data: []byte) -> (picture: client.Picture, problem: string) {
	media: string
	if media, _, problem = organism.image_kind(data, context.temp_allocator); media == "" {
		return {}, ""
	} else if problem != "" {
		return {}, problem
	}
	return {media = media, data = base64.encode(data)}, ""
}

// pasted_picture is the image whose path is all of a pasted text. A terminal
// writes a file that is dropped on it bare, in quotes, with its blanks escaped
// or as file://. problem is why an image cannot be sent.
@(private)
pasted_picture :: proc(pasted: string) -> (picture: client.Picture, name, problem: string) {
	text := strings.trim_space(pasted)
	if len(text) > 4096 || strings.contains(text, "\n") {
		return
	}
	// Bare first: a name may have blanks and quotes of its own.
	for written in ([]string{text, shell_word(text)}) {
		path := sys.from_home(sys.slashes(client.path_of(written)))
		if !sys.is_absolute(path) || ODIN_OS == .Windows && strings.has_prefix(path, "//") {
			// Another machine is not asked for what may be no more than text.
			continue
		}
		info, err := os.stat(path, context.temp_allocator)
		if err != nil || info.type != .Regular || info.size == 0 || info.size > MAX_PICTURE {
			continue
		}
		data, failed := os.read_entire_file(path, context.temp_allocator)
		if failed != nil {
			continue
		}
		if picture, problem = picture_of(data); picture.media != "" || problem != "" {
			return picture, path[strings.last_index_byte(path, '/') + 1:], problem
		}
	}
	return
}

// shell_word is the one word a shell reads in a text, "" when there are more.
@(private)
shell_word :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	quote: u8
	for i := 0; i < len(text); i += 1 {
		c := text[i]
		switch {
		case quote != 0 && c == quote:
			quote = 0
		case quote == 0 && (c == '\'' || c == '"'):
			quote = c
		case quote == 0 && c == '\\' && ODIN_OS != .Windows && i + 1 < len(text):
			i += 1
			strings.write_byte(&b, text[i])
		case quote == 0 && (c == ' ' || c == '\t'):
			return ""
		case:
			strings.write_byte(&b, c)
		}
	}
	return strings.to_string(b) if quote == 0 else ""
}
