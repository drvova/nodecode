package tui

import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:unicode/utf8"

Color :: struct {
	r, g, b: u8,
	// Without it the terminal's own colour is meant.
	set:     bool,
}

Style :: struct {
	fg, bg:                          Color,
	bold, italic, underline, struck: bool,
	// Which of `links` a click goes to; 0 is none.
	link:                            int,
}

// links are the addresses that lines show, each once and for good: a cell only
// holds its number. The shell's one thread has them.
@(private)
links: [dynamic]string

@(private)
link_to :: proc(address: string) -> int {
	if !strings.has_prefix(address, "http://") && !strings.has_prefix(address, "https://") && !strings.has_prefix(address, "file://") {
		return 0
	}
	for i in 0 ..< len(address) {
		if address[i] <= ' ' || address[i] >= 0x7f {
			return 0
		}
	}
	for known, i in links {
		if known == address {
			return i + 1
		}
	}
	if links == nil {
		links = make([dynamic]string, runtime.heap_allocator())
	}
	append(&links, strings.clone(address, runtime.heap_allocator()))
	return len(links)
}

// A longer cluster, such as a family of emoji, shows as its first rune.
GLYPH_BYTES :: 28

Cell :: struct {
	glyph: [GLYPH_BYTES]u8,
	len:   u8,
	// 0 is the right half of the wide glyph before it.
	width: u8,
	style: Style,
}

// Profile is what the terminal can show of a colour.
Profile :: enum {
	Truecolor,
	Ansi256,
	Ansi,
	None,
}

// Screen is what is to be shown and what is. Only flush writes to the terminal,
// and only what differs.
Screen :: struct {
	width, height:      int,
	cells, there:       []Cell,
	// Where the cursor stands; hidden when x is negative.
	cursor_x, cursor_y: int,
	profile:            Profile,
	out:                strings.Builder,
}

resize :: proc(s: ^Screen, width, height: int) {
	delete(s.cells)
	delete(s.there)
	s.width, s.height = max(width, 1), max(height, 1)
	s.cells, s.there = make([]Cell, s.width * s.height), make([]Cell, s.width * s.height)
	strings.write_string(&s.out, "\x1b[0m\x1b[2J")
}

clear_screen :: proc(s: ^Screen, bg: Color) {
	blank := Cell{len = 1, width = 1, style = {bg = bg}}
	blank.glyph[0] = ' '
	for &cell in s.cells {
		cell = blank
	}
	s.cursor_x = -1
}

fill :: proc(s: ^Screen, x, y, width, height: int, bg: Color) {
	for row in max(y, 0) ..< min(y + height, s.height) {
		for column in max(x, 0) ..< min(x + width, s.width) {
			cell := &s.cells[row * s.width + column]
			cell^ = {len = 1, width = 1, style = {bg = bg}}
			cell.glyph[0] = ' '
		}
	}
}

// hidden says whether a rune would steer the terminal, or turn the text around
// it, in place of showing. Neither a model nor a command's output may.
hidden :: proc(r: rune) -> bool {
	switch r {
	case 0 ..< 0x20, 0x7f ..< 0xa0, 0xad, 0x061c, 0x200b, 0x200e, 0x200f, 0x2028 ..= 0x202e, 0x2060 ..= 0x206f, 0xfeff:
		return true
	}
	return false
}

// put writes text from column x on and answers the column after it. It stops
// before `end`. A style with no background keeps the one that is there.
put :: proc(s: ^Screen, x, y: int, text: string, style: Style, end: int = max(int)) -> int {
	x := x
	limit := min(end, s.width)
	it := glyphs(text)
	for glyph, width in next_glyph(&it) {
		if x + width > limit {
			break
		}
		if y >= 0 && y < s.height && x >= 0 {
			under := s.cells[y * s.width + x].style.bg
			for i in 0 ..< width {
				cell := &s.cells[y * s.width + x + i]
				cell^ = {style = style}
				if !style.bg.set {
					cell.style.bg = under
				}
				if i == 0 {
					cell.width, cell.len = u8(width), u8(copy(cell.glyph[:], glyph))
				}
			}
		}
		x += width
	}
	return x
}

Glyphs :: struct {
	text: string,
	at:   int,
	// Where in text the glyph handed out last begins.
	from: int,
	it:   utf8.Grapheme_Iterator,
	wide: bool,
}

// glyphs walks what of a text shows, a cluster at a time. A tab is one blank:
// whoever lays out lines has made it several.
glyphs :: proc(text: string) -> (g: Glyphs) {
	g.text = text
	for i in 0 ..< len(text) {
		if text[i] >= 0x80 {
			g.wide, g.it = true, utf8.decode_grapheme_iterator_make(text)
			break
		}
	}
	return
}

next_glyph :: proc(g: ^Glyphs) -> (glyph: string, width: int, ok: bool) {
	if !g.wide {
		for g.at < len(g.text) {
			at := g.at
			g.at, g.from = at + 1, at
			if g.text[at] == '\t' {
				return " ", 1, true
			}
			if !hidden(rune(g.text[at])) {
				return g.text[at:g.at], 1, true
			}
		}
		return
	}
	for {
		text, cluster := utf8.decode_grapheme_iterate(&g.it) or_return
		first, size := utf8.decode_rune(text)
		g.from = cluster.byte_index
		switch {
		case first == '\t':
			return " ", 1, true
		case hidden(first) || cluster.width == 0:
			continue
		case len(text) > GLYPH_BYTES:
			text = text[:size]
		}
		for r in text[size:] {
			// The joiner that makes one sign of several is what a cluster is for.
			if hidden(r) {
				text = text[:size]
				break
			}
		}
		return text, min(cluster.width, 2), true
	}
}

width_of :: proc(text: string) -> (width: int) {
	it := glyphs(text)
	for _, wide in next_glyph(&it) {
		width += wide
	}
	return
}

// fitted is a text cut to a width, with an ellipsis where it was.
fitted :: proc(text: string, width: int) -> string {
	if width_of(text) <= width {
		return text
	}
	if width <= 0 {
		return ""
	}
	b := strings.builder_make(context.temp_allocator)
	used := 0
	it := glyphs(text)
	for glyph, wide in next_glyph(&it) {
		if used + wide > width - 1 {
			break
		}
		strings.write_string(&b, glyph)
		used += wide
	}
	strings.write_string(&b, "…")
	return strings.to_string(b)
}

// flush brings the terminal to what is to be shown. The answer is what to
// write to it, which lasts until the next one.
flush :: proc(s: ^Screen) -> string {
	b := &s.out
	strings.write_string(b, "\x1b[?2026h\x1b[?25l")
	style: Style
	styled := false
	// Where the terminal's cursor is; negative when that is not sure.
	at_x, at_y := -1, -1
	for y in 0 ..< s.height {
		for x := 0; x < s.width; x += 1 {
			i := y * s.width + x
			cell := &s.cells[i]
			if cell.width == 0 && (x == 0 || s.cells[i - 1].width < 2) {
				// The left half was painted over.
				cell.glyph[0], cell.len, cell.width = ' ', 1, 1
			}
			if cell.width == 2 && (x + 1 == s.width || s.cells[i + 1].width != 0) {
				cell.glyph[0], cell.len, cell.width = ' ', 1, 1
			}
			if cell^ == s.there[i] || cell.width == 0 {
				continue
			}
			if at_x != x || at_y != y {
				fmt.sbprintf(b, "\x1b[%d;%dH", y + 1, x + 1)
			}
			if link := cell.style.link; link != style.link || !styled && link != 0 {
				fmt.sbprintf(b, "\x1b]8;;%s\x1b\\", links[link - 1] if link != 0 else "")
			}
			if !styled || style != cell.style {
				write_style(b, cell.style, s.profile)
				style, styled = cell.style, true
			}
			strings.write_bytes(b, cell.glyph[:cell.len])
			// Terminals disagree on how wide some of these are, so each is placed anew.
			at_x, at_y = x + int(cell.width) if cell.len == 1 else -1, y
		}
	}
	copy(s.there, s.cells)
	if style.link != 0 {
		strings.write_string(b, "\x1b]8;;\x1b\\")
	}
	strings.write_string(b, "\x1b[0m")
	if s.cursor_x >= 0 {
		fmt.sbprintf(b, "\x1b[%d;%dH\x1b[?25h", s.cursor_y + 1, s.cursor_x + 1)
	}
	strings.write_string(b, "\x1b[?2026l")
	return strings.to_string(b^)
}

@(private)
write_style :: proc(b: ^strings.Builder, style: Style, profile: Profile) {
	strings.write_string(b, "\x1b[0")
	if style.bold {
		strings.write_string(b, ";1")
	}
	if style.italic {
		strings.write_string(b, ";3")
	}
	if style.underline {
		strings.write_string(b, ";4")
	}
	if style.struck {
		strings.write_string(b, ";9")
	}
	for color, i in ([2]Color{style.fg, style.bg}) {
		if !color.set {
			continue
		}
		base := 38 + 10 * i
		switch profile {
		case .Truecolor:
			fmt.sbprintf(b, ";%d;2;%d;%d;%d", base, color.r, color.g, color.b)
		case .Ansi256:
			fmt.sbprintf(b, ";%d;5;%d", base, ansi256(color))
		case .Ansi:
			index := ansi16(color)
			fmt.sbprintf(b, ";%d", 30 + 10 * i + index if index < 8 else 90 + 10 * i + index - 8)
		case .None:
		}
	}
	strings.write_byte(b, 'm')
}

@(private)
distance :: proc(a, b: Color) -> int {
	r, g, bl := int(a.r) - int(b.r), int(a.g) - int(b.g), int(a.b) - int(b.b)
	return r * r + g * g + bl * bl
}

// ansi256 is the nearest of the 6x6x6 cube and the grey ramp.
@(private)
ansi256 :: proc(c: Color) -> int {
	LEVELS := [6]u8{0, 0x5f, 0x87, 0xaf, 0xd7, 0xff}
	step :: proc(v: u8) -> int {
		return 0 if v < 48 else 1 if v < 115 else min(5, (int(v) - 35) / 40)
	}
	r, g, b := step(c.r), step(c.g), step(c.b)
	grey := min(23, (int(c.r) + int(c.g) + int(c.b) + 6) / 30)
	level := u8(8 + 10 * grey)
	if distance(c, {LEVELS[r], LEVELS[g], LEVELS[b], true}) <= distance(c, {level, level, level, true}) {
		return 16 + 36 * r + 6 * g + b
	}
	return 232 + grey
}

@(private)
ansi16 :: proc(c: Color) -> (index: int) {
	COLORS := [16][3]u8{
		{0, 0, 0}, {205, 0, 0}, {0, 205, 0}, {205, 205, 0}, {0, 0, 205}, {205, 0, 205}, {0, 205, 205}, {229, 229, 229},
		{127, 127, 127}, {255, 0, 0}, {0, 255, 0}, {255, 255, 0}, {92, 92, 255}, {255, 0, 255}, {0, 255, 255}, {255, 255, 255},
	}
	best := max(int)
	for rgb, i in COLORS {
		if far := distance(c, {rgb[0], rgb[1], rgb[2], true}); far < best {
			best, index = far, i
		}
	}
	return
}
