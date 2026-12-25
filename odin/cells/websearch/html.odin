package websearch

import "core:encoding/entity"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:unicode/utf8"

// HTML as text a person could read, without a tree: what is never prose goes,
// the page narrows to its main part, links stay as "text (url)", the end of a
// block ends a line. Each pass is linear, whatever the page is.

// A page with less text than this and more scripts than that is presumed to be
// built by the scripts.
SHELL_TEXT :: 500
SHELL_SCRIPTS :: 3

@(private, rodata)
SILENT := []string{"script", "style", "noscript", "svg", "head"}
@(private, rodata)
SCOPES := []string{"main", "article", "body"}
@(private, rodata)
BLOCKS := []string{"p", "div", "li", "h1", "h2", "h3", "h4", "h5", "h6", "tr", "blockquote", "section", "pre", "table", "ul", "ol", "dd", "dt"}
// These wrap a run of text within a line, and leave no space.
@(private, rodata)
INLINE := []string{"a", "b", "i", "u", "s", "em", "strong", "span", "code", "small", "sup", "sub", "abbr", "cite", "q", "mark", "time", "label", "font", "wbr"}

Tag :: struct {
	// In small letters. Empty for a comment or a declaration.
	name:       string,
	closing:    bool,
	// What stands between the name and the >.
	attributes: string,
	start, end: int,
}

Tags :: struct {
	text:         string,
	at:           int,
	// Known to be nowhere ahead, so that it is looked for once only.
	no_more:      map[string]bool,
	past_comment: bool,
}

// next_tag finds the next tag. A < that begins none is text.
@(private)
next_tag :: proc(tags: ^Tags) -> (tag: Tag, found: bool) {
	text := tags.text
	for {
		open := strings.index_byte(text[tags.at:], '<')
		if open < 0 {
			return
		}
		tag = Tag{start = tags.at + open}
		tags.at = tag.start + 1
		i := tags.at
		if strings.has_prefix(text[i:], "!--") && !tags.past_comment {
			if end := strings.index(text[i + 1:], "-->"); end >= 0 {
				tags.at = i + 1 + end + 3
				tag.end = tags.at
				return tag, true
			}
			tags.past_comment = true
		}
		if i < len(text) && (text[i] == '!' || text[i] == '?') {
			end := strings.index_byte(text[i:], '>')
			if end < 0 {
				return {}, false
			}
			tags.at = i + end + 1
			tag.end = tags.at
			return tag, true
		}
		if i < len(text) && text[i] == '/' {
			tag.closing = true
			i += 1
		}
		size := name_size(text[i:])
		if size == 0 {
			continue
		}
		tag.name = strings.to_lower(text[i:i + size])
		i += size
		from := i
		for i < len(text) && text[i] != '>' {
			// A quoted value may hold a >.
			if text[i] == '=' && i + 1 < len(text) && (text[i + 1] == '"' || text[i + 1] == '\'') {
				if close := strings.index_byte(text[i + 2:], text[i + 1]); close >= 0 {
					i += 2 + close
				}
			}
			i += 1
		}
		if i >= len(text) {
			return {}, false
		}
		tag.attributes = text[from:i]
		tags.at = i + 1
		tag.end = tags.at
		return tag, true
	}
}

@(private)
name_size :: proc(text: string) -> (size: int) {
	for size < len(text) {
		switch text[size] {
		case 'a' ..= 'z', 'A' ..= 'Z':
		case '0' ..= '9', '-', ':', '_':
			if size == 0 {
				return
			}
		case:
			return
		}
		size += 1
	}
	return
}

// inside is what stands up to the first tag that closes `name`, and goes past it.
@(private)
inside :: proc(tags: ^Tags, name: string) -> (inner: string, found: bool) {
	if tags.no_more[name] {
		return
	}
	text := tags.text
	at := tags.at
	for {
		open := strings.index(text[at:], "</")
		if open < 0 {
			break
		}
		start := at + open
		at = start + 2
		if size := name_size(text[at:]); size != len(name) || !strings.equal_fold(text[at:at + size], name) {
			continue
		}
		end := strings.index_byte(text[at:], '>')
		if end < 0 {
			break
		}
		inner = text[tags.at:start]
		tags.at = at + end + 1
		return inner, true
	}
	tags.no_more[name] = true
	return
}

// inner_line is inside as one line of plain text, or empty.
@(private)
inner_line :: proc(tags: ^Tags, name: string) -> string {
	inner, _ := inside(tags, name)
	return one_line(decoded(untagged(inner)))
}

// element is what the first element of a name holds, and where it ends.
@(private)
element :: proc(text, name: string) -> (inner: string, end: int, found: bool) {
	tags := Tags{text = text}
	for tag in next_tag(&tags) {
		if tag.name == name && !tag.closing {
			inner, found = inside(&tags, name)
			return inner, tags.at, found
		}
	}
	return
}

@(private)
attribute :: proc(tag: Tag, name: string) -> string {
	rest := tag.attributes
	for {
		rest = strings.trim_left(rest, " \t\r\n/")
		if rest == "" {
			return ""
		}
		end := strings.index_any(rest, "= \t\r\n")
		if end < 0 {
			return ""
		}
		key := rest[:end]
		rest = strings.trim_left_space(rest[end:])
		if !strings.has_prefix(rest, "=") {
			continue
		}
		rest = strings.trim_left_space(rest[1:])
		value: string
		if rest != "" && (rest[0] == '"' || rest[0] == '\'') {
			value, _, rest = strings.partition(rest[1:], rest[:1])
		} else {
			stop := strings.index_any(rest, " \t\r\n")
			value = rest if stop < 0 else rest[:stop]
			rest = rest[len(value):]
		}
		if strings.equal_fold(key, name) {
			return strings.trim_space(value)
		}
	}
}

@(private)
untagged :: proc(text: string) -> string {
	b := strings.builder_make()
	tags := Tags{text = text}
	at := 0
	for tag in next_tag(&tags) {
		strings.write_string(&b, text[at:tag.start])
		strings.write_byte(&b, ' ')
		at = tag.end
	}
	strings.write_string(&b, text[at:])
	return strings.to_string(b)
}

// readable is a page's text and title, and whether it is a shell that scripts
// were to fill.
@(private)
readable :: proc(html: string) -> (text, title: string, is_shell: bool) {
	if inner, _, found := element(html, "title"); found {
		title = one_line(decoded(untagged(inner)))
	}
	scripts := 0
	prose := strings.builder_make(0, len(html))
	{
		tags := Tags{text = html}
		at := 0
		for tag in next_tag(&tags) {
			scripts += int(tag.name == "script" && !tag.closing)
			if tag.name != "" && (tag.closing || !slice.contains(SILENT, tag.name)) {
				continue
			}
			if tag.name != "" {
				inner, found := inside(&tags, tag.name)
				if !found {
					continue
				}
				if tag.name == "head" {
					scripts += strings.count(strings.to_lower(inner), "<script")
				}
			}
			strings.write_string(&prose, html[at:tag.start])
			at = tags.at
		}
		strings.write_string(&prose, html[at:])
	}
	page := strings.to_string(prose)
	for name in SCOPES {
		if inner, _, found := element(page, name); found {
			page = inner
			break
		}
	}

	b := strings.builder_make(0, len(page))
	tags := Tags{text = page}
	at := 0
	for tag in next_tag(&tags) {
		strings.write_string(&b, page[at:tag.start])
		at = tag.end
		if tag.name == "a" && !tag.closing {
			if href := attribute(tag, "href"); is_web(href) {
				if inner, found := inside(&tags, "a"); found {
					// A picture alone says nothing.
					if label := one_line(untagged(inner)); label != "" {
						strings.write_string(&b, label)
						strings.write_string(&b, " (")
						strings.write_string(&b, href)
						strings.write_byte(&b, ')')
					}
					at = tags.at
				}
			}
			continue
		}
		switch {
		case tag.name == "br", tag.closing && slice.contains(BLOCKS, tag.name):
			strings.write_byte(&b, '\n')
		case !slice.contains(INLINE, tag.name):
			strings.write_byte(&b, ' ')
		}
	}
	strings.write_string(&b, page[at:])
	text = tidy(decoded(strings.to_string(b)))
	return text, title, scripts > SHELL_SCRIPTS && utf8.rune_count_in_string(text) < SHELL_TEXT
}

// tidy leaves one space for several, and at most one empty line in a row.
@(private)
tidy :: proc(text: string) -> string {
	b := strings.builder_make(0, len(text))
	lines := without_controls(text)
	empty := 0
	for line in strings.split_lines_iterator(&lines) {
		words := line
		begun := false
		for word in strings.fields_iterator(&words) {
			if begun {
				strings.write_byte(&b, ' ')
			} else if strings.builder_len(b) > 0 {
				strings.write_string(&b, "\n\n" if empty > 0 else "\n")
			}
			begun = true
			strings.write_string(&b, word)
		}
		empty = 0 if begun else empty + 1
	}
	return strings.to_string(b)
}

// decoded has the characters that entities stand for. An unknown one stays as it
// is written.
@(private)
decoded :: proc(text: string) -> string {
	LONGEST :: 32
	if strings.index_byte(text, '&') < 0 {
		return text
	}
	b := strings.builder_make(0, len(text))
	rest := text
	for {
		at := strings.index_byte(rest, '&')
		if at < 0 {
			strings.write_string(&b, rest)
			return strings.to_string(b)
		}
		strings.write_string(&b, rest[:at])
		rest = rest[at:]
		end := strings.index_byte(rest[:min(len(rest), LONGEST + 2)], ';')
		runes: [2]rune
		count: int
		if end > 1 {
			runes, count = character_of(rest[1:end])
		}
		if count == 0 {
			strings.write_byte(&b, '&')
			rest = rest[1:]
			continue
		}
		for r in runes[:count] {
			strings.write_rune(&b, ' ' if r == '\u00a0' else r)
		}
		rest = rest[end + 1:]
	}
}

@(private)
character_of :: proc(name: string) -> (runes: [2]rune, count: int) {
	if name[0] != '#' {
		runes, count, _ = entity.named_xml_entity_to_rune(name)
		return
	}
	digits, base := name[1:], 10
	if strings.has_prefix(digits, "x") || strings.has_prefix(digits, "X") {
		digits, base = digits[1:], 16
	}
	code, ok := strconv.parse_uint(digits, base)
	if !ok || code == 0 || code > utf8.MAX_RUNE || code >= 0xd800 && code < 0xe000 {
		return
	}
	return {windows_1252(byte(code)) if code < 256 else rune(code), 0}, 1
}

// What 0x80 to 0x9f mean on the web, where Latin-1 is read as Windows-1252.
@(private, rodata)
WINDOWS_1252 := [32]rune {
	'€', 0x81, '‚', 'ƒ', '„', '…', '†', '‡', 'ˆ', '‰', 'Š', '‹', 'Œ', 0x8d, 'Ž', 0x8f,
	0x90, '‘', '’', '“', '”', '•', '–', '—', '˜', '™', 'š', '›', 'œ', 0x9d, 'ž', 'Ÿ',
}

@(private)
windows_1252 :: proc(c: byte) -> rune {
	return WINDOWS_1252[c - 0x80] if c >= 0x80 && c < 0xa0 else rune(c)
}

// as_utf8 reads a body in the character set it names, or its HTML does. problem
// says which it cannot.
@(private)
as_utf8 :: proc(body, content_type: string, is_html: bool) -> (text: string, problem: Problem) {
	body := body
	body = strings.trim_prefix(body, "\ufeff")
	charset := charset_in(content_type)
	if charset == "" && is_html {
		charset = charset_in(body[:min(len(body), 1024)])
	}
	switch charset {
	case "", "utf-8", "utf8", "us-ascii", "ascii":
		// One that only says it is UTF-8 is read as that, with a mark for what is not.
		if charset != "" || utf8.valid_string(body) {
			return strings.to_valid_utf8(body, "\uFFFD"), nil
		}
	case "iso-8859-1", "latin1", "latin-1", "windows-1252", "cp1252", "iso-8859-15":
	case:
		return "", strings.concatenate({"its characters are ", charset, ", which is not read here"})
	}
	b := strings.builder_make(0, len(body) + len(body) / 8)
	for i in 0 ..< len(body) {
		strings.write_rune(&b, windows_1252(body[i]))
	}
	return strings.to_string(b), nil
}

@(private)
charset_in :: proc(text: string) -> string {
	small := strings.to_lower(strings.to_valid_utf8(text, " "))
	at := strings.index(small, "charset=")
	if at < 0 {
		return ""
	}
	rest := strings.trim_left(small[at + len("charset="):], "\"' ")
	end := strings.index_any(rest, "\"' ;,/>\t\r\n")
	return rest if end < 0 else rest[:end]
}
