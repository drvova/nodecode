package tui

import "core:strings"

// parting is the last prompt and its answer, for the terminal's own scrollback
// once the screen is given back. It is in the terminal's colours: a theme's may
// not be readable on them. Of what is long the end stays, to fit `height` rows.
@(private)
parting :: proc(t: ^Transcript, width, height: int) -> string {
	context.allocator = context.temp_allocator
	PROMPT :: 3
	prompt: ^Row
	answer := ""
	#reverse for row, at in t.rows {
		if row.kind == .User {
			prompt = row
			break
		}
		if row.kind == .Answer && answer == "" {
			answer = answer_at(t.rows[:], at)
		}
	}
	if prompt == nil {
		return ""
	}
	b := strings.builder_make()
	strings.write_byte(&b, '\n')
	asked := wrap(one(tabs(strings.trim_space(strings.to_string(prompt.text))), {}), width - 1, one("> ", {}), one("  ", {}))
	for line in asked[:min(len(asked), PROMPT)] {
		write_plain(&b, line)
	}
	if len(asked) > PROMPT {
		strings.write_string(&b, "  …\n")
	}
	if answer != "" {
		strings.write_byte(&b, '\n')
		plain: Palette
		lines := markdown(answer, width, &plain)
		if most := max(height - 10, 5); len(lines) > most {
			strings.write_string(&b, " …\n")
			lines = lines[len(lines) - most:]
		}
		for line in lines {
			write_plain(&b, line)
		}
	}
	strings.write_byte(&b, '\n')
	return strings.to_string(b)
}

// write_plain keeps of the styles what has no colour, and lets no control
// character of the text through.
@(private)
write_plain :: proc(b: ^strings.Builder, line: Line) {
	for span in line.spans {
		style := span.style
		style.fg, style.bg = {}, {}
		styled := style.bold || style.italic || style.underline || style.struck
		if styled {
			write_style(b, style, .None)
		}
		for sign in span.text {
			if sign >= ' ' && (sign < 0x7f || sign > 0x9f) {
				strings.write_rune(b, sign)
			}
		}
		if styled {
			strings.write_string(b, "\x1b[0m")
		}
	}
	strings.write_byte(b, '\n')
}
