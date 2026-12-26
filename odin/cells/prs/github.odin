package prs

import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// What is asked of GitHub's REST API, and what is kept of the answers.

// Problem is why something was not done, in words for whoever asked; nil when it was.
Problem :: Maybe(string)

Answer :: struct {
	value:      wire.Value,
	status:     int,
	etag, next: string,
	// When a spent limit is over.
	limited_until: string,
}

// api makes one call. An answer that is neither 2xx nor 304 is a problem, in
// GitHub's own words. Without a token only what is public can be read.
api :: proc(method, path: string, body := "", etag := "") -> (a: Answer, problem: Problem) {
	s := cell.settings(Settings)
	if method != "GET" {
		token_there() or_return
	}
	base := strings.trim_right(s.api, "/")
	headers := make([dynamic]nc.Header)
	append(&headers, ..headers_now())
	if etag != "" {
		append(&headers, nc.Header{"if-none-match", etag})
	}
	if body != "" {
		append(&headers, nc.Header{"content-type", "application/json"})
	}
	r: nc.Response
	for _ in 0 ..< 2 {
		r = nc.http(fmt.tprintf("%s%s", base, path) if strings.has_prefix(path, "/") else path, method, headers[:], body, 30)
		// A read that failed there may work a moment later. A write is never sent twice.
		if method != "GET" || r.status < 500 {
			break
		}
	}
	a = {status = r.status, etag = nc.header(r, "etag"), next = next_page(nc.header(r, "link"), base), limited_until = limited_until(r)}
	switch {
	case r.status == 0:
		return a, hidden(fmt.tprintf("GitHub did not answer %s %s: %s", method, path, r.failure))
	case r.status == 304:
		return
	case r.status < 200 || r.status > 299:
		return a, hidden(fmt.tprintf("GitHub answered %d to %s %s: %s", r.status, method, path, complaint(r.body)))
	}
	if strings.trim_space(r.body) != "" {
		read: bool
		if a.value, read = wire.parse(r.body); !read {
			return a, fmt.tprintf("GitHub's answer to %s %s is not JSON", method, path)
		}
	}
	return
}

headers_now :: proc() -> []nc.Header {
	headers := make([dynamic]nc.Header)
	if token := cell.settings(Settings).token; token != "" {
		append(&headers, nc.Header{"authorization", fmt.tprintf("Bearer %s", token)})
	}
	append(&headers, nc.Header{"accept", "application/vnd.github+json"}, nc.Header{"x-github-api-version", "2022-11-28"}, nc.Header{"user-agent", "nodecode-prs"})
	return headers[:]
}

token_there :: proc() -> (problem: Problem) {
	if cell.settings(Settings).token == "" {
		return "there is no GitHub token: name its file with cells.prs.token_file in config.jsonc, or its variable with token_env"
	}
	return nil
}

// graphql is where the same API answers queries.
graphql :: proc() -> string {
	base := strings.trim_right(cell.settings(Settings).api, "/")
	return fmt.tprintf("%s/graphql", strings.trim_suffix(base, "/v3"))
}

// all_of reads every page of a list. The answer is the first page's.
all_of :: proc(path: string, etag := "") -> (items: []wire.Value, first: Answer, problem: Problem) {
	first = api("GET", path, etag = etag) or_return
	all := make([dynamic]wire.Value)
	append(&all, ..wire.array(first.value))
	for next := first.next; next != ""; {
		page := api("GET", next) or_return
		append(&all, ..wire.array(page.value))
		next = page.next
	}
	return all[:], first, nil
}

// next_page is where a Link header says the list goes on. The token goes there,
// so nowhere but to the API itself.
next_page :: proc(link, base: string) -> string {
	rest := link
	for part in strings.split_iterator(&rest, ",") {
		if strings.contains(part, `rel="next"`) {
			_, _, url := strings.partition(part, "<")
			url, _, _ = strings.partition(url, ">")
			return url if strings.has_prefix(url, fmt.tprintf("%s/", base)) else ""
		}
	}
	return ""
}

// complaint is what GitHub said was wrong.
complaint :: proc(body: string) -> string {
	said, read := wire.parse(body)
	if !read || !wire.is_object(said) {
		return line_of(body, 300)
	}
	b := strings.builder_make()
	strings.write_string(&b, wire.str(said, "message"))
	for each in wire.array(said, "errors") {
		strings.write_string(&b, "; ")
		if text := wire.str(each, "message"); text != "" {
			strings.write_string(&b, text)
		} else {
			wire.encode(&b, each)
		}
	}
	return strings.to_string(b)
}

Pull :: struct {
	number, added, removed:                               int,
	title, author, association, head, label, base, state: string,
	created, updated, body, mergeable:                    string,
	draft:                                                bool,
	labels:                                               []string,
}

pull_of :: proc(v: wire.Value) -> Pull {
	labels := make([dynamic]string)
	for label in wire.array(v, "labels") {
		append(&labels, wire.str(label, "name"))
	}
	return {
		number      = wire.integer(v, "number"),
		added       = wire.integer(v, "additions"),
		removed     = wire.integer(v, "deletions"),
		title       = wire.str(v, "title"),
		author      = wire.str(v, "user", "login"),
		association = strings.to_lower(wire.str(v, "author_association")),
		head        = wire.str(v, "head", "sha"),
		label       = wire.str(v, "head", "label"),
		base        = wire.str(v, "base", "ref"),
		state       = wire.str(v, "state"),
		created     = wire.str(v, "created_at"),
		updated     = wire.str(v, "updated_at"),
		body        = wire.str(v, "body"),
		mergeable   = wire.str(v, "mergeable_state"),
		draft       = wire.yes(v, "draft"),
		labels      = labels[:],
	}
}

pull_at :: proc(repo: string, n: int) -> (pull: Pull, problem: Problem) {
	a := api("GET", fmt.tprintf("/repos/%s/pulls/%d", repo, n)) or_return
	if pull = pull_of(a.value); len(pull.head) < 7 {
		return pull, fmt.tprintf("GitHub's answer has no head for %s", key_of(repo, n))
	}
	return
}

// open_pulls lists a repository's, oldest first.
open_pulls :: proc(repo: string) -> (pulls: []Pull, problem: Problem) {
	items, _ := all_of(fmt.tprintf("/repos/%s/pulls?state=open&sort=created&direction=asc&per_page=100", repo)) or_return
	return pulls_of(items), nil
}

pulls_of :: proc(items: []wire.Value) -> []Pull {
	pulls := make([]Pull, len(items))
	for item, i in items {
		pulls[i] = pull_of(item)
	}
	return pulls
}

File :: struct {
	name, status, patch: string,
	added, removed:      int,
}

files_of :: proc(repo: string, n: int) -> (files: []File, problem: Problem) {
	items, _ := all_of(fmt.tprintf("/repos/%s/pulls/%d/files?per_page=100", repo, n)) or_return
	files = make([]File, len(items))
	for v, i in items {
		files[i] = {wire.str(v, "filename"), wire.str(v, "status"), wire.str(v, "patch"), wire.integer(v, "additions"), wire.integer(v, "deletions")}
	}
	return
}

// A head never changes, so what is read at one is read once. Both are by
// owner/name#n, and hold for the head beside them.

// names_at are the files a pull request touches at a head, a line each.
names_at :: proc(repo: string, n: int, head: string) -> (names: string, problem: Problem) {
	key := key_of(repo, n)
	{
		sync.guard(&lock)
		if at, found := touched[key]; found && at.head == head {
			return strings.clone(at.names), nil
		}
	}
	files := files_of(repo, n) or_return
	names = names_in(files)
	sync.guard(&lock)
	context.allocator = runtime.heap_allocator()
	if old, found := touched[key]; found {
		cell.drop(old.head)
		cell.drop(old.names)
		touched[key] = {cell.kept(head), cell.kept(names)}
	} else {
		touched[cell.kept(key)] = {cell.kept(head), cell.kept(names)}
	}
	return
}

names_in :: proc(files: []File) -> string {
	b := strings.builder_make()
	for file in files {
		fmt.sbprintf(&b, "%s\n", file.name)
	}
	return strings.to_string(b)
}

Touched :: struct {
	head, names: string,
}
touched: map[string]Touched

// Mark is a rank that was given. GitHub is the record of it: the review that
// gave it ends with a line that says so, whoever posted it, and from where.
Mark :: struct {
	sha, rank, text, url: string,
}

Marked :: struct {
	head: string,
	mark: Mark,
}
marks: map[string]Marked

MARKER :: "<!-- nodecode-prs "

marker :: proc(sha, rank: string) -> string {
	return fmt.tprintf("%ssha=%s rank=%s -->", MARKER, sha, rank)
}

// mark_in reads the marker a review ends with, and the review without it.
mark_in :: proc(body: string) -> (mark: Mark, found: bool) {
	at := strings.last_index(body, MARKER)
	if at < 0 {
		return
	}
	line, _, _ := strings.partition(body[at + len(MARKER):], " -->")
	sha, _, rank := strings.partition(line, " ")
	mark.sha, mark.rank = strings.trim_prefix(sha, "sha="), strings.trim_prefix(rank, "rank=")
	mark.text = strings.trim_space(body[:at])
	return mark, len(mark.sha) == 40 && is_sha(mark.sha) && is_rank(mark.rank) && line == fmt.tprintf("sha=%s rank=%s", mark.sha, mark.rank)
}

is_rank :: proc(text: string) -> bool {
	return len(text) == 2 && text[0] == 'p' && text[1] >= '0' && text[1] <= '3'
}

// is_sha says whether a text names a commit, whole or its first seven and more.
is_sha :: proc(text: string) -> bool {
	for c in transmute([]byte)text {
		if !(c >= '0' && c <= '9' || c >= 'a' && c <= 'f') {
			return false
		}
	}
	return len(text) >= 7 && len(text) <= 40
}

// mark_at is the newest rank a pull request has, read once at each of its heads.
mark_at :: proc(repo: string, n: int, head: string) -> (mark: Mark, problem: Problem) {
	key := key_of(repo, n)
	{
		sync.guard(&lock)
		if at, found := marks[key]; found && at.head == head {
			m := at.mark
			return {strings.clone(m.sha), strings.clone(m.rank), strings.clone(m.text), strings.clone(m.url)}, nil
		}
	}
	me := login() or_return
	reviews, _ := all_of(fmt.tprintf("/repos/%s/pulls/%d/reviews?per_page=100", repo, n)) or_return
	for review in reviews {
		if !counts(review, me) {
			continue
		}
		if m, found := mark_in(wire.str(review, "body")); found {
			mark = m
			mark.url = wire.str(review, "html_url")
		}
	}
	keep_mark(key, head, mark)
	return
}

// counts says whether a review may carry a rank: anybody can write a marker, and
// one of a stranger's would keep a pull request from being read.
counts :: proc(review: wire.Value, me: string) -> bool {
	if wire.str(review, "user", "login") == me {
		return true
	}
	switch wire.str(review, "author_association") {
	case "OWNER", "MEMBER", "COLLABORATOR":
		return true
	}
	return false
}

keep_mark :: proc(key, head: string, mark: Mark) {
	forget_mark(key)
	sync.guard(&lock)
	context.allocator = runtime.heap_allocator()
	marks[cell.kept(key)] = {cell.kept(head), {cell.kept(mark.sha), cell.kept(mark.rank), cell.kept(cell.clip(mark.text, 1500, "")), cell.kept(mark.url)}}
}

forget_mark :: proc(key: string) {
	sync.guard(&lock)
	if name, at := delete_key(&marks, key); name != "" {
		for text in ([]string{name, at.head, at.mark.sha, at.mark.rank, at.mark.text, at.mark.url}) {
			cell.drop(text)
		}
	}
}

// login is whose the token is.
login :: proc() -> (name: string, problem: Problem) {
	@(static) mine: string
	{
		sync.guard(&lock)
		if mine != "" {
			return strings.clone(mine), nil
		}
	}
	token_there() or_return
	a := api("GET", "/user") or_return
	if name = wire.str(a.value, "login"); name == "" {
		return "", "GitHub does not say whose the token is"
	}
	sync.guard(&lock)
	if mine == "" {
		mine = cell.kept(name)
	}
	return
}
