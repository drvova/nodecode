package tui

import "../client"
import "core:fmt"
import "core:strings"
import "core:unicode"
import "core:unicode/utf8"

// Editor is a text being written, and where the cursor stands in it.
Editor :: struct {
	text:     [dynamic]u8,
	at:       int,
	// Long pastes and images are a chip in the text, [Paste #1 · 40 lines] or
	// [Image #1], that stands for the whole until it is sent.
	pastes:   [dynamic]string,
	pictures: [dynamic]client.Picture,
	// The files that were picked, as they stand in the text: @src/a.odin.
	files:    [dynamic]string,
}

said :: proc(e: ^Editor) -> string {
	return string(e.text[:])
}

set_text :: proc(e: ^Editor, text: string) {
	clear(&e.text)
	append(&e.text, text)
	e.at = len(e.text)
}

empty :: proc(e: ^Editor) {
	clear(&e.text)
	e.at = 0
	for text in e.pastes {
		delete(text)
	}
	for picture in e.pictures {
		delete(picture.data)
	}
	for file in e.files {
		delete(file)
	}
	clear(&e.pastes)
	clear(&e.pictures)
	clear(&e.files)
}

insert :: proc(e: ^Editor, text: string) {
	b := strings.builder_make(context.temp_allocator)
	for r in uncolored(text) {
		if r == '\n' || r == '\t' || !hidden(r) {
			strings.write_rune(&b, r)
		}
	}
	inject_at(&e.text, e.at, strings.to_string(b))
	e.at += strings.builder_len(b)
}

PASTE_LINES :: 10
PASTE_LENGTH :: 1000

paste :: proc(e: ^Editor, pasted: string) {
	text, _ := strings.replace_all(pasted, "\r\n", "\n", context.temp_allocator)
	text, _ = strings.replace_all(text, "\r", "\n", context.temp_allocator)
	if strings.count(text, "\n") < PASTE_LINES && strings.rune_count(text) <= PASTE_LENGTH {
		insert(e, text)
		return
	}
	append(&e.pastes, strings.clone(text))
	insert(e, paste_chip(e, len(e.pastes) - 1))
}

@(private)
paste_chip :: proc(e: ^Editor, i: int) -> string {
	text := strings.trim_space(e.pastes[i])
	if lines := strings.count(text, "\n") + 1; lines > 1 {
		return fmt.tprintf("[Paste #%d · %d lines]", i + 1, lines)
	}
	return fmt.tprintf("[Paste #%d · %d characters]", i + 1, strings.rune_count(text))
}

paste_picture :: proc(e: ^Editor, picture: client.Picture) {
	append(&e.pictures, picture)
	insert(e, fmt.tprintf("[Image #%d]", len(e.pictures)))
}

// add_file puts a file that was picked in the text.
add_file :: proc(e: ^Editor, name: string) {
	append(&e.files, strings.clone(name))
	insert(e, name)
}

// whole is what is sent: the text with its pastes in place, and the images it
// still names, in the order they came.
whole :: proc(e: ^Editor) -> (text: string, pictures: []client.Picture) {
	text = said(e)
	shown := make([dynamic]client.Picture, context.temp_allocator)
	for picture, i in e.pictures {
		if strings.contains(text, fmt.tprintf("[Image #%d]", i + 1)) {
			append(&shown, picture)
		}
	}
	for full, i in e.pastes {
		text, _ = strings.replace(text, paste_chip(e, i), full, 1, context.temp_allocator)
	}
	return strings.trim_space(text), shown[:]
}

// chips are where the pastes, the images and the picked files stand in the text.
// A file's name is one only by itself: written on, it is another's.
@(private)
chips :: proc(e: ^Editor) -> []Extent {
	context.allocator = context.temp_allocator
	names := make([dynamic]string)
	for _, i in e.pastes {
		append(&names, paste_chip(e, i))
	}
	for i in 1 ..= len(e.pictures) {
		append(&names, fmt.tprintf("[Image #%d]", i))
	}
	append(&names, ..e.files[:])
	BLANKS :: " \t\n"
	text := said(e)
	found := make([dynamic]Extent)
	for name in names {
		from := 0
		for {
			at := strings.index(text[from:], name)
			if at < 0 {
				break
			}
			chip := Extent{from + at, from + at + len(name)}
			from = chip.to
			if name[0] == '@' && (chip.from > 0 && !strings.contains_rune(BLANKS, rune(text[chip.from - 1])) || chip.to < len(text) && !strings.contains_rune(BLANKS, rune(text[chip.to]))) {
				continue
			}
			append(&found, chip)
		}
	}
	return found[:]
}

// chip_beside is one that ends at `at`, or begins there: it goes as one.
@(private)
chip_beside :: proc(e: ^Editor, at: int, before: bool) -> (from, to: int) {
	for chip in chips(e) {
		if at == (chip.to if before else chip.from) {
			return chip.from, chip.to
		}
	}
	return at, at
}

@(private)
previous :: proc(e: ^Editor, at: int) -> int {
	if from, to := chip_beside(e, at, true); from != to {
		return from
	}
	// A cluster never spans lines.
	line := strings.last_index_byte(said(e)[:at], '\n') + 1
	if line == at {
		return max(at - 1, 0)
	}
	last := line
	it := utf8.decode_grapheme_iterator_make(said(e)[line:at])
	for _, cluster in utf8.decode_grapheme_iterate(&it) {
		last = line + cluster.byte_index
	}
	return last
}

@(private)
next :: proc(e: ^Editor, at: int) -> int {
	if from, to := chip_beside(e, at, false); from != to {
		return to
	}
	if at >= len(e.text) {
		return at
	}
	it := utf8.decode_grapheme_iterator_make(said(e)[at:])
	for cluster, _ in utf8.decode_grapheme_iterate(&it) {
		return at + len(cluster)
	}
	return len(e.text)
}

@(private)
word_at :: proc(e: ^Editor, at: int) -> bool {
	r, _ := utf8.decode_rune(e.text[at:])
	return r == '_' || unicode.is_alpha(r) || unicode.is_digit(r)
}

@(private)
word_before :: proc(e: ^Editor, at: int) -> int {
	at := at
	for at > 0 && !word_at(e, previous(e, at)) {
		if from, to := chip_beside(e, at, true); from != to {
			return from
		}
		at = previous(e, at)
	}
	for at > 0 && word_at(e, previous(e, at)) {
		at = previous(e, at)
	}
	return at
}

@(private)
word_after :: proc(e: ^Editor, at: int) -> int {
	at := at
	for at < len(e.text) && !word_at(e, at) {
		if from, to := chip_beside(e, at, false); from != to {
			return to
		}
		at = next(e, at)
	}
	for at < len(e.text) && word_at(e, at) {
		at = next(e, at)
	}
	return at
}

@(private)
line_start :: proc(e: ^Editor) -> int {
	return strings.last_index_byte(said(e)[:e.at], '\n') + 1
}

@(private)
line_end :: proc(e: ^Editor) -> int {
	end := strings.index_byte(said(e)[e.at:], '\n')
	return e.at + end if end >= 0 else len(e.text)
}

@(private)
cut :: proc(e: ^Editor, from, to: int) {
	remove_range(&e.text, from, to)
	e.at = from
}

// edit takes a key that writes or moves within the text. false when it is none.
edit :: proc(e: ^Editor, key: Key) -> bool {
	ctrl, alt := .Ctrl in key.mods, .Alt in key.mods
	#partial switch key.code {
	case .Left:
		e.at = word_before(e, e.at) if ctrl || alt else previous(e, e.at)
	case .Right:
		e.at = word_after(e, e.at) if ctrl || alt else next(e, e.at)
	case .Home:
		e.at = 0 if ctrl else line_start(e)
	case .End:
		e.at = len(e.text) if ctrl else line_end(e)
	case .Backspace:
		cut(e, word_before(e, e.at) if ctrl || alt else previous(e, e.at), e.at)
	case .Delete:
		at := e.at
		cut(e, at, word_after(e, at) if ctrl || alt else next(e, at))
	case .Rune:
		if ctrl && !alt {
			return edit_control(e, key.r)
		}
		if alt && !ctrl {
			return edit_word(e, key.r)
		}
		if ctrl {
			return false
		}
		glyph, size := utf8.encode_rune(key.r)
		insert(e, string(glyph[:size]))
	case:
		return false
	}
	return true
}

@(private)
edit_control :: proc(e: ^Editor, r: rune) -> bool {
	switch r {
	case 'a':
		e.at = line_start(e)
	case 'e':
		e.at = line_end(e)
	case 'b':
		e.at = previous(e, e.at)
	case 'f':
		e.at = next(e, e.at)
	case 'd':
		cut(e, e.at, next(e, e.at))
	case 'h':
		cut(e, previous(e, e.at), e.at)
	case 'w':
		cut(e, word_before(e, e.at), e.at)
	case 'k':
		end := line_end(e)
		// At a line's end it joins the next one.
		cut(e, e.at, end if end > e.at else next(e, e.at))
	case 'u':
		start := line_start(e)
		cut(e, start if start < e.at else previous(e, e.at), e.at)
	case 't':
		at := e.at if e.at < len(e.text) else previous(e, e.at)
		before, after := previous(e, at), next(e, at)
		if before < at && at < after {
			swapped := strings.concatenate({said(e)[at:after], said(e)[before:at]}, context.temp_allocator)
			copy(e.text[before:after], swapped)
			e.at = after
		}
	case:
		return false
	}
	return true
}

@(private)
edit_word :: proc(e: ^Editor, r: rune) -> bool {
	from, to := e.at, word_after(e, e.at)
	switch r {
	case 'b':
		e.at = word_before(e, e.at)
		return true
	case 'f':
		e.at = to
		return true
	case 'd':
		cut(e, from, to)
		return true
	case 'c', 'l', 'u':
	case:
		return false
	}
	for from < to && !word_at(e, from) {
		from = next(e, from)
	}
	old := said(e)[from:to]
	word := strings.to_upper(old, context.temp_allocator)
	if r != 'u' {
		lower := strings.to_lower(old, context.temp_allocator)
		if r == 'c' && old != "" {
			_, size := utf8.decode_rune(word)
			_, skipped := utf8.decode_rune(lower)
			word = strings.concatenate({word[:size], lower[skipped:]}, context.temp_allocator)
		} else {
			word = lower
		}
	}
	remove_range(&e.text, from, to)
	inject_at(&e.text, from, word)
	e.at = from + len(word)
	return true
}

// Extent is a row of the text as it is shown.
Extent :: struct {
	from, to: int,
}

// flow breaks a text into rows of a width, between words where it can.
flow :: proc(text: string, width: int) -> []Extent {
	rows := make([dynamic]Extent, context.temp_allocator)
	room := max(width, 4)
	start := 0
	for start <= len(text) {
		end := strings.index_byte(text[start:], '\n')
		end = start + end if end >= 0 else len(text)
		from, used, space := start, 0, -1
		it := glyphs(text[start:end])
		for glyph, wide in next_glyph(&it) {
			at := start + it.from
			if used + wide > room {
				to := space if space > from else at
				append(&rows, Extent{from, to})
				used = width_of(text[to:at])
				from, space = to, -1
			}
			used += wide
			if glyph == " " {
				space = at + 1
			}
		}
		append(&rows, Extent{from, end})
		start = end + 1
	}
	return rows[:]
}

// row_of is which row the cursor is on. On the break between two it is on the later.
row_of :: proc(rows: []Extent, at: int) -> int {
	#reverse for row, i in rows {
		if at >= row.from {
			return i
		}
	}
	return 0
}

// up_or_down moves a row, keeping the column. false when there is no such row.
up_or_down :: proc(e: ^Editor, width, by: int) -> bool {
	text := said(e)
	rows := flow(text, width)
	at := row_of(rows, e.at)
	if at + by < 0 || at + by >= len(rows) {
		return false
	}
	column := width_of(text[rows[at].from:e.at])
	to := rows[at + by]
	e.at = to.from
	for e.at < to.to && width_of(text[to.from:next(e, e.at)]) <= column {
		e.at = next(e, e.at)
	}
	if e.at == to.to && at + by + 1 < len(rows) && rows[at + by + 1].from == to.to && e.at > to.from {
		// Its end is the next row's start.
		e.at = previous(e, e.at)
	}
	return true
}
