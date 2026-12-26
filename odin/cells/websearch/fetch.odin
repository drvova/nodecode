package websearch

import "base:runtime"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "core:unicode/utf8"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:sys"
import "nodecode:wire"

Reader :: enum {
	Http,
	Firecrawl,
	Exa,
	Jina,
}

// The readers a page goes through until one can. jina is only ever named: it is
// a third party that then knows what is read, as the other two are, whom a note
// names when they were asked.
@(private, rodata)
CHAIN := []Reader{.Http, .Firecrawl, .Exa}

LEAST_LIMIT :: 200
MOST_LIMIT :: 7000
// How much of a page Exa is asked for: several parts of it, and no whole book.
EXA_CHARACTERS :: 60_000
MAX_PAGES :: 64
PAGE_AGE :: time.Hour

Page :: struct {
	url, title, text: string,
	reader:           Reader,
	// Who could not read it, one to a line.
	notes:                    string,
	read_at:                  time.Time,
}

// The newest last. Their memory is the heap's.
pages: [dynamic]Page
pages_lock: sync.Mutex

// fetch answers with a part of a page's text. offset and limit count characters.
fetch :: proc(s: Settings, url: string, offset, limit: int, reader: Maybe(Reader)) -> (text: string, problem: Problem) {
	url := url
	url = strings.trim_space(url)
	if !is_web(url) {
		return "", fmt.tprintf("only http and https addresses are read, not %q", url)
	}
	chosen := reader.? or_else s.reader
	if chosen != CHAIN[0] && !s.share_local && is_local(url) {
		return "", fmt.tprintf("%s is on this machine or its network, and %s is not told of such; the reader http reads it here", url, wire.word_of(chosen))
	}
	page, found := kept(url, chosen)
	if !found {
		page = read(s, url, chosen) or_return
		keep(page)
	}
	total := utf8.rune_count_in_string(page.text)
	if offset > 0 && offset >= total {
		return "", fmt.tprintf("offset %d is past the end: the page has %d characters", offset, total)
	}
	end := min(offset + clamp(limit, LEAST_LIMIT, MOST_LIMIT), total)
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s\n%s\n", page.title, page.url)
	notes := page.notes
	for note in strings.split_lines_iterator(&notes) {
		fmt.sbprintf(&b, "[%s]\n", note)
	}
	fmt.sbprintf(&b, "\n%s", strings.cut(page.text, offset, end - offset) if total > 0 else "(no text)")
	if end < total {
		fmt.sbprintf(&b, "\n\nShowing %d-%d of %d characters; to read on: web_fetch {{\"url\":%s,\"offset\":%d", offset, end, total, cell.quoted(page.url), end)
		if reader != nil {
			fmt.sbprintf(&b, ",\"reader\":%s", cell.quoted(wire.word_of(chosen)))
		}
		strings.write_byte(&b, '}')
	}
	return strings.to_string(b), nil
}

@(private)
is_web :: proc(url: string) -> bool {
	scheme, mark, rest := strings.partition(url, "://")
	return mark != "" && rest != "" && !strings.contains_any(rest[:1], "/?#") && (strings.equal_fold(scheme, "http") || strings.equal_fold(scheme, "https"))
}

// is_local says that an address is of this machine or of a network around it,
// by what it is called. No name is looked up.
is_local :: proc(url: string) -> bool {
	_, _, rest := strings.partition(url, "://")
	if end := strings.index_any(rest, "/?#\\"); end >= 0 {
		rest = rest[:end]
	}
	host := strings.to_lower(rest[strings.last_index_byte(rest, '@') + 1:])
	if strings.has_prefix(host, "[") {
		address, ok := net.parse_ip6_address(strings.trim(host[:strings.index_byte(host, ']') + 1], "[]"))
		first := u16(address[0])
		// Of the rest only what is given out to the world: 2000::/3.
		return !ok || first & 0xe000 != 0x2000
	}
	host, _, _ = strings.partition(host, ":")
	host = strings.trim_suffix(host, ".")
	if a, ok := net.parse_ip4_address(host); ok {
		return a[0] == 0 || a[0] == 10 || a[0] == 127 || a[0] == 169 && a[1] == 254 || a[0] == 172 && a[1] & 0xf0 == 16 || a[0] == 192 && a[1] == 168 || a[0] == 100 && a[1] & 0xc0 == 64
	}
	if last := host[strings.last_index_byte(host, '.') + 1:]; last != "" && last[0] >= '0' && last[0] <= '9' {
		// An address in one of its other forms, as 127.1 or 0x7f000001. No name ends so.
		return true
	}
	for end in ([]string{".localhost", ".local", ".internal", ".lan", ".home", ".home.arpa", ".intranet", ".corp"}) {
		if strings.has_suffix(host, end) {
			return true
		}
	}
	return !strings.contains_rune(host, '.')
}

@(private)
readers_from :: proc(reader: Reader) -> []Reader {
	if reader == CHAIN[0] {
		return CHAIN
	}
	alone := make([]Reader, 1)
	alone[0] = reader
	return alone
}

Reading :: struct {
	title, text: string,
	// Why it could not be read, or empty. text may be the little that came.
	problem:     string,
	// There is no such page, whoever asks.
	missing:     bool,
}

@(private)
read :: proc(s: Settings, url: string, reader: Reader) -> (page: Page, problem: Problem) {
	notes := make([dynamic]string)
	little: Reading
	page = {url = url, reader = reader}
	readers := readers_from(reader)
	if !s.share_local && is_local(url) {
		readers = readers[:1]
	}
	for each in readers {
		r: Reading
		switch each {
		case .Http:
			r = read_here(s, url)
		case .Firecrawl:
			r = read_firecrawl(s, url)
		case .Exa:
			r = read_exa(s, url)
		case .Jina:
			r = read_jina(s, url)
		}
		if r.missing {
			return {}, r.problem
		}
		if r.problem == "" {
			if len(notes) > 0 {
				last := &notes[len(notes) - 1]
				last^ = fmt.tprintf("%s; read by %s", last^, wire.word_of(each))
			}
			page.title, page.text = r.title, r.text
			break
		}
		if r.text != "" {
			little = r
		}
		append(&notes, fmt.tprintf("%s: %s", wire.word_of(each), clip(one_line(r.problem), 200)))
	}
	if page.title == "" {
		hint := "; the chrome cell, which is on, can open it as a browser does" if browser_is_on() else ""
		if little.text == "" {
			return {}, fmt.tprintf("no reader could read %s: %s%s", url, strings.join(notes[:], "; "), hint)
		}
		page.title, page.text = little.title, little.text
		append(&notes, fmt.tprintf("the little text that came is what there is%s", hint))
	}
	page.notes = strings.join(notes[:], "\n")
	return
}

@(private)
browser_is_on :: proc() -> bool {
	lines := nc.cells()
	for line in strings.split_lines_iterator(&lines) {
		if words := strings.fields(line); len(words) > 1 && words[0] == "chrome" {
			return words[1] == "on"
		}
	}
	return false
}

@(private)
read_here :: proc(s: Settings, url: string) -> (r: Reading) {
	answer := nc.http(as_sent(url), headers = browser_headers("text/html,application/xhtml+xml,application/xml;q=0.9,application/pdf;q=0.8,text/plain;q=0.8,*/*;q=0.5"), seconds = 30)
	switch answer.status {
	case 200:
	case 0:
		return {problem = answer.failure}
	case 404:
		return {problem = fmt.tprintf("HTTP 404: there is no page at %s", url), missing = true}
	case:
		return {problem = fmt.tprintf("HTTP %d", answer.status)}
	}
	if coding := strings.to_lower(nc.header(answer, "content-encoding")); coding != "" && coding != "identity" {
		return {problem = fmt.tprintf("it came compressed, as %s, though that was not asked for", one_line(coding))}
	}
	content_type := nc.header(answer, "content-type")
	type := strings.to_lower(content_type)
	body := answer.body
	if strings.contains(type, "application/pdf") || strings.has_prefix(body, "%PDF-") && (type == "" || strings.contains(type, "octet-stream")) {
		r.title = "(pdf)"
		text, problem := pdf_text(body)
		if why, failed := problem.?; failed {
			return {problem = fmt.tprintf("a PDF, and %s", why)}
		}
		r.text = text
		return
	}
	is_html := strings.contains(type, "text/html") || strings.contains(type, "application/xhtml")
	if type == "" {
		head := strings.to_lower(strings.to_valid_utf8(body[:min(len(body), 1024)], " "))
		is_html = strings.contains(head, "<html") || strings.contains(head, "<!doctype")
	}
	if !is_html && type != "" && !is_text(type) {
		return {problem = fmt.tprintf("%s, which is not text", one_line(content_type))}
	}
	cut := len(body) > s.max_bytes
	if cut {
		end := s.max_bytes
		for end > 0 && s.max_bytes - end < 3 && body[end] & 0xc0 == 0x80 {
			end -= 1
		}
		body = body[:end]
	}
	text, problem := as_utf8(body, content_type, is_html)
	if why, failed := problem.?; failed {
		return {problem = why}
	}
	if is_html {
		is_shell: bool
		r.text, r.title, is_shell = readable(text)
		if r.title == "" {
			r.title = "(untitled)"
		}
		if is_shell {
			r.problem = "JavaScript builds the page, and little text came here"
			return
		}
	} else {
		r.title, r.text = "(text)", strings.trim_space(without_controls(text))
	}
	if cut {
		r.text = fmt.tprintf("%s\n\n[cut at %d bytes, cells.websearch.max_bytes: the page is longer]", r.text, s.max_bytes)
	}
	return
}

// as_sent is an address as a request takes it: without its fragment, and with
// what is no ASCII, or a space, escaped.
@(private)
as_sent :: proc(url: string) -> string {
	whole, _, _ := strings.partition(url, "#")
	scheme, _, rest := strings.partition(whole, "://")
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s://", scheme)
	has_path := false
	for i in 0 ..< len(rest) {
		c := rest[i]
		if c == '?' && !has_path {
			strings.write_byte(&b, '/')
		}
		has_path ||= c == '/' || c == '?'
		if c <= ' ' || c >= 0x7f {
			fmt.sbprintf(&b, "%%%02X", c)
		} else {
			strings.write_byte(&b, c)
		}
	}
	return strings.to_string(b)
}

@(private)
is_text :: proc(type: string) -> bool {
	if strings.has_prefix(type, "text/") || strings.contains(type, "+json") || strings.contains(type, "+xml") {
		return true
	}
	for each in ([]string{"json", "xml", "javascript"}) {
		if strings.contains(type, fmt.tprintf("application/%s", each)) {
			return true
		}
	}
	return false
}

NO_CONVERTER :: 99
// It runs in a folder that holds in.pdf and nothing else.
PDF_TO_TEXT :: `if command -v pdftotext >/dev/null 2>&1; then
	pdftotext -layout -enc UTF-8 in.pdf out.txt
elif command -v python3 >/dev/null 2>&1 && python3 -c 'import pypdf' >/dev/null 2>&1; then
	python3 -c 'import pypdf
open("out.txt", "w", encoding="utf-8", errors="replace").write("\n".join((page.extract_text() or "") for page in pypdf.PdfReader("in.pdf").pages))'
else
	exit 99
fi`

@(private)
pdf_folder :: proc() -> string {
	return fmt.tprintf("%s/pdf", nc.data())
}

@(private)
pdf_text :: proc(body: string) -> (text: string, problem: Problem) {
	sys.make_folders(pdf_folder())
	folder, err := os.make_directory_temp(pdf_folder(), "page-*", context.allocator)
	if err != nil {
		return "", fmt.tprintf("no folder can be made to convert it in: %v", err)
	}
	defer os.remove_all(folder)
	if err = os.write_entire_file(fmt.tprintf("%s/in.pdf", folder), body); err != nil {
		return "", fmt.tprintf("it cannot be written down to convert it: %v", err)
	}
	said, code := nc.sh_status(PDF_TO_TEXT, folder)
	if code == NO_CONVERTER {
		return "", "nothing here converts one: that takes pdftotext, of poppler, or python3 with pypdf"
	}
	out, _ := os.read_entire_file(fmt.tprintf("%s/out.txt", folder), context.allocator)
	text = strings.trim_space(without_controls(strings.to_valid_utf8(string(out), "\uFFFD")))
	if text == "" {
		return "", fmt.tprintf("its conversion gave no text%s%s", ": " if said != "" else "", said)
	}
	return
}

@(private)
read_firecrawl :: proc(s: Settings, url: string) -> (r: Reading) {
	object, problem := api(address(s.firecrawl_api, "/v2/scrape"), s.firecrawl_key, fmt.tprintf(`{{"url":%s,"formats":["markdown"]}}`, cell.quoted(url)), 40)
	if why, failed := problem.?; failed {
		return {problem = why}
	}
	if !(wire.at(object, "success").(bool) or_else false) {
		said := wire.str(object, "error")
		return {problem = said if said != "" else "it failed, and did not say why"}
	}
	if status := wire.integer(object, "data", "metadata", "statusCode"); status >= 400 {
		return {problem = fmt.tprintf("HTTP %d at the page", status)}
	}
	return as_read(wire.str(object, "data", "metadata", "title"), wire.str(object, "data", "markdown"))
}

@(private)
read_exa :: proc(s: Settings, url: string) -> (r: Reading) {
	text, problem := exa_tool(s, "web_fetch_exa", fmt.tprintf(`{{"urls":[%s],"maxCharacters":%d}}`, cell.quoted(url), EXA_CHARACTERS), 40)
	if why, failed := problem.?; failed {
		return {problem = why}
	}
	// It may begin with "# TITLE" and lines on the page, up to an empty one.
	first, _, _ := strings.partition(text, "\n")
	if !strings.has_prefix(first, "# ") {
		return as_read("", text)
	}
	_, blank, body := strings.partition(text, "\n\n")
	return as_read(first[2:], body if blank != "" else text)
}

@(private)
read_jina :: proc(s: Settings, url: string) -> (r: Reading) {
	text, problem := asked(address(s.jina_api, fmt.tprintf("/%s", as_sent(url))), "GET", {{"accept", "text/markdown"}, {"user-agent", USER_AGENT}}, "", 30)
	if why, failed := problem.?; failed {
		return {problem = why}
	}
	head, mark, body := strings.partition(text, "Markdown Content:")
	title: string
	for line in strings.split_lines_iterator(&head) {
		if strings.has_prefix(line, "Title:") {
			title = line[len("Title:"):]
			break
		}
	}
	return as_read(title, body if mark != "" else text)
}

@(private)
as_read :: proc(title, text: string) -> Reading {
	name := one_line(strings.to_valid_utf8(title, "\uFFFD"))
	body := strings.trim_space(without_controls(strings.to_valid_utf8(text, "\uFFFD")))
	if body == "" {
		return {problem = "no text came back"}
	}
	return {title = name if name != "" else "(untitled)", text = body}
}

@(private)
copied :: proc(page: Page, allocator: runtime.Allocator) -> Page {
	page := page
	for text in ([]^string{&page.url, &page.title, &page.text, &page.notes}) {
		text^ = strings.clone(text^, allocator)
	}
	return page
}

@(private)
drop :: proc(at: int) {
	page := pages[at]
	for text in ([]string{page.url, page.title, page.text, page.notes}) {
		delete(text, runtime.heap_allocator())
	}
	ordered_remove(&pages, at)
}

@(private)
kept :: proc(url: string, reader: Reader) -> (page: Page, found: bool) {
	sync.guard(&pages_lock)
	drop_old()
	for each in pages {
		if each.url == url && each.reader == reader {
			return copied(each, context.allocator), true
		}
	}
	return
}

@(private)
keep :: proc(page: Page) {
	sync.guard(&pages_lock)
	for each, i in pages {
		if each.url == page.url && each.reader == page.reader {
			drop(i)
			break
		}
	}
	if len(pages) == MAX_PAGES {
		drop(0)
	}
	if pages.allocator.procedure == nil {
		pages.allocator = runtime.heap_allocator()
	}
	append(&pages, copied(page, runtime.heap_allocator()))
	pages[len(pages) - 1].read_at = time.now()
}

@(private)
drop_old :: proc() {
	for len(pages) > 0 && time.since(pages[0].read_at) > PAGE_AGE {
		drop(0)
	}
}

@(private)
kept_pages :: proc() -> int {
	sync.guard(&pages_lock)
	drop_old()
	return len(pages)
}
