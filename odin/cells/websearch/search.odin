package websearch

import own "declared:websearch"
import "core:fmt"
import "core:net"
import "core:slice"
import "core:strings"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

@(private, rodata)
PROVIDERS := []string{"brave", "exa", "tavily", "deepseek", "duckduckgo", "firecrawl", "arxiv"}

// These answer alone, with a key. Exa is also one of the floor, without.
@(private, rodata)
KEYED := []string{"brave", "exa", "tavily", "deepseek"}

// These need no key and are all asked. A page that more of them name goes first,
// and between equals the order here decides.
@(private, rodata)
FLOOR := []string{"duckduckgo", "firecrawl", "exa"}

// What each of the floor is asked for, however few are wanted: agreement shows
// only in breadth.
FLOOR_COUNT :: 10
MAX_COUNT :: 10
ANSWER_LIMIT :: 3000
TITLE_LIMIT :: 90
SNIPPET_LIMIT :: 160

Hit :: struct {
	title, url, snippet, date: string,
}

// search answers with the notes on who failed, the provider's own answer when it
// gives one, and the hits. It is a problem only when nobody answered.
search :: proc(s: own.Settings, query: string, count: int, provider: string) -> (text: string, problem: Problem) {
	n := clamp(count, 1, MAX_COUNT)
	first := first_provider(s, provider)
	notes := make([dynamic]string)
	if first == "arxiv" {
		// Papers. Among pages they would only stand in the way, so it is never merged.
		hits, failure := arxiv(s, query, n)
		if failure == nil {
			return rendered(query, "", hits, nil), nil
		}
		append(&notes, fmt.tprintf("arxiv: %s", failure.?))
	}
	for each in keyed_in_turn(s, first) {
		if key_of(s, each) == "" {
			append(&notes, fmt.tprintf("%s has no key, and this is answered without it; the operator can %s", each, how_to_key(each)))
			continue
		}
		answer, hits, failure := ask(s, each, query, n)
		if failure == nil && (len(hits) > 0 || answer != "") {
			return rendered(query, answer, hits, notes[:]), nil
		}
		append(&notes, fmt.tprintf("%s: %s", each, failure.? or_else "no results"))
	}

	floor := make([dynamic]string)
	if slice.contains(FLOOR, first) {
		append(&floor, first)
	}
	for each in FLOOR {
		if each != first {
			append(&floor, each)
		}
	}
	found := make([dynamic][]Hit)
	for each in floor {
		_, hits, failure := ask(s, each, query, FLOOR_COUNT)
		if why, failed := failure.?; failed {
			append(&notes, fmt.tprintf("%s: %s", each, why))
		} else {
			append(&found, hits)
		}
	}
	if len(found) == 0 {
		return "", fmt.tprintf("nobody answered %q: %s", query, strings.join(notes[:], "; "))
	}
	return rendered(query, "", merged(found[:], n), notes[:]), nil
}

@(private)
first_provider :: proc(s: own.Settings, named: string) -> string {
	if named != "" {
		return named
	}
	if configured, is_set := s.provider.?; is_set {
		return configured
	}
	for each in KEYED {
		if key_of(s, each) != "" {
			return each
		}
	}
	return FLOOR[0]
}

// keyed_in_turn is who is asked ahead of the floor: the first, which may lack its
// key, and then those that have one. Whoever names one of the floor wants that.
@(private)
keyed_in_turn :: proc(s: own.Settings, first: string) -> []string {
	turn := make([dynamic]string)
	if slice.contains(FLOOR, first) && !(first == "exa" && key_of(s, first) != "") {
		return nil
	}
	if slice.contains(KEYED, first) {
		append(&turn, first)
	}
	for each in KEYED {
		if each != first && key_of(s, each) != "" {
			append(&turn, each)
		}
	}
	return turn[:]
}

@(private)
ask :: proc(s: own.Settings, provider, query: string, n: int) -> (answer: string, hits: []Hit, problem: Problem) {
	key := key_of(s, provider)
	object: wire.Value
	switch provider {
	case "duckduckgo":
		hits, problem = duckduckgo(s, query, n)
		return
	case "deepseek":
		return deepseek(s, query, n)
	case "brave":
		url := address(s.brave_api, fmt.tprintf("/res/v1/web/search?q=%s&count=%d", net.percent_encode(query), n))
		said := asked(url, "GET", {{"accept", "application/json"}, {"x-subscription-token", key}}, "", 30) or_return
		object = as_json(said) or_return
		return "", hits_of(wire.array(object, "web", "results"), "description", "page_age", n), nil
	case "tavily":
		object = api(address(s.tavily_api, "/search"), key, fmt.tprintf(`{{"query":%s,"max_results":%d,"include_answer":"basic"}}`, cell.quoted(query), n), 30) or_return
		return wire.str(object, "answer"), hits_of(wire.array(object, "results"), "content", "published_date", n), nil
	case "firecrawl":
		object = api(address(s.firecrawl_api, "/v2/search"), key, fmt.tprintf(`{{"query":%s,"limit":%d,"sources":[{{"type":"web"}}]}}`, cell.quoted(query), n), 30) or_return
		if why := wire.str(object, "error"); why != "" && !(wire.at(object, "success").(bool) or_else false) {
			return "", nil, why
		}
		return "", hits_of(wire.array(object, "data", "web"), "description", "date", n), nil
	case "exa":
		if key == "" {
			arguments := fmt.tprintf(`{{"query":%s,"objective":%s,"numResults":%d}}`, cell.quoted(query), cell.quoted(query), n)
			said := exa_tool(s, "web_search_exa", arguments, 30) or_return
			return "", exa_hits(said, n), nil
		}
		object = api(address(s.exa_api, "/answer"), "", fmt.tprintf(`{{"query":%s}}`, cell.quoted(query)), 30, nc.Header{"x-api-key", key}) or_return
		return wire.str(object, "answer"), hits_of(wire.array(object, "citations"), "text", "publishedDate", n), nil
	}
	return "", nil, "there is no such provider"
}

@(private)
hits_of :: proc(rows: []wire.Value, snippet, date: string, n: int) -> []Hit {
	hits := make([dynamic]Hit)
	for row in rows {
		if len(hits) < n {
			add(&hits, wire.str(row, "title"), wire.str(row, "url"), wire.str(row, snippet), wire.str(row, date))
		}
	}
	return hits[:]
}

// add takes a result as it came. One without an address is none.
@(private)
add :: proc(hits: ^[dynamic]Hit, title, url, snippet, date: string) {
	link, name := one_line(url), one_line(title)
	if link == "" {
		return
	}
	append(hits, Hit{clip(name if name != "" else link, TITLE_LIMIT), link, clip(one_line(snippet), SNIPPET_LIMIT), day_of(date)})
}

// day_of is the YYYY-MM-DD that a date begins with, or empty.
@(private)
day_of :: proc(date: string) -> string {
	if len(date) < 10 {
		return ""
	}
	for i in 0 ..< 10 {
		is_dash := i == 4 || i == 7
		if is_dash && date[i] != '-' || !is_dash && (date[i] < '0' || date[i] > '9') {
			return ""
		}
	}
	return date[:10]
}

DEEPSEEK_MODEL :: "deepseek-v4-flash"
DEEPSEEK_ANSWER_LIMIT :: 800
DEEPSEEK_PROMPT :: `Search the web for: %s

Then answer from the search results only, in this shape and nothing else:
ANSWER: the answer in at most three sentences
then one line per result that bears on the search, most relevant first, each line one JSON object: {{"url": the result's url exactly as the search returned it, "summary": one sentence on what the page says, "date": its publication date as YYYY-MM-DD, or ""}}`

// deepseek has a model of DeepSeek's search with the tool its service runs. Only
// what that tool found is a hit, never an address the model wrote by itself.
@(private)
deepseek :: proc(s: own.Settings, query: string, n: int) -> (answer: string, hits: []Hit, problem: Problem) {
	body := fmt.tprintf(
		`{{"model":"%s","max_tokens":2048,"thinking":{{"type":"disabled"}},"tools":[{{"type":"web_search_20250305","name":"web_search","max_uses":2}}],"messages":[{{"role":"user","content":%s}}]}}`,
		DEEPSEEK_MODEL, cell.quoted(fmt.tprintf(DEEPSEEK_PROMPT, query)))
	object := api(address(s.deepseek_api, "/anthropic/v1/messages"), "", body, 90, nc.Header{"x-api-key", s.deepseek_key.? or_else ""}, nc.Header{"anthropic-version", "2023-06-01"}) or_return

	rows := make([dynamic]wire.Value)
	errors := make([dynamic]string)
	closing := strings.builder_make()
	searched := false
	for block in wire.array(object, "content") {
		switch wire.str(block, "type") {
		case "web_search_tool_result":
			// What was said ahead of a search is not the answer.
			strings.builder_reset(&closing)
			searched = true
			for row in wire.array(block, "content") {
				if wire.str(row, "type") == "web_search_result" && wire.str(row, "url") != "" {
					append(&rows, row)
				}
			}
			if code := wire.str(block, "content", "error_code"); code != "" {
				append(&errors, code)
			}
		case "text":
			fmt.sbprintln(&closing, wire.str(block, "text"))
		}
	}
	if !searched {
		return "", nil, "it ran no web search"
	}
	if len(rows) == 0 && len(errors) > 0 {
		return "", nil, fmt.tprintf("its web search failed: %s", strings.join(errors[:], ", "))
	}

	found := make([dynamic]Hit)
	take :: proc(found: ^[dynamic]Hit, rows: []wire.Value, url, summary, date: string) {
		for hit in found {
			if hit.url == one_line(url) {
				return
			}
		}
		for row in rows {
			if wire.str(row, "url") == url {
				add(found, wire.str(row, "title"), url, summary, date if day_of(date) != "" else wire.str(row, "page_age"))
				return
			}
		}
	}
	lines := strings.to_string(closing)
	listed := false
	for each in strings.split_lines_iterator(&lines) {
		line := strings.trim(each, " \t`-*")
		switch {
		case line == "":
		case line[0] == '{':
			if one, ok := wire.parse(line); ok && wire.str(one, "url") != "" {
				listed = true
				take(&found, rows[:], wire.str(one, "url"), wire.str(one, "summary"), wire.str(one, "date"))
			}
		case answer == "" && len(line) > 7 && strings.equal_fold(line[:7], "answer:"):
			answer = strings.trim_space(line[7:])
		case answer != "" && !listed:
			answer = fmt.tprintf("%s %s", answer, line)
		}
	}
	for row in rows {
		take(&found, rows[:], wire.str(row, "url"), "", "")
	}
	return clip(answer, DEEPSEEK_ANSWER_LIMIT), found[:min(n, len(found))], nil
}

// exa_tool calls a tool of Exa's MCP server, which asks for no key, and answers
// with its text. arguments is JSON.
@(private)
exa_tool :: proc(s: own.Settings, tool, arguments: string, seconds: int) -> (text: string, problem: Problem) {
	body := fmt.tprintf(`{{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{{"name":"%s","arguments":%s}}}}`, tool, arguments)
	headers := []nc.Header{{"accept", "application/json, text/event-stream"}, {"content-type", "application/json"}}
	said := asked(address(s.exa_mcp, fmt.tprintf("/mcp?tools=%s", tool)), "POST", headers, body, seconds) or_return
	object := as_json(last_event(said)) or_return
	if content := wire.array(object, "result", "content"); len(content) > 0 {
		text = wire.str(content[0], "text")
	}
	if why := wire.str(object, "error", "message"); why != "" {
		return "", why
	}
	if wire.at(object, "result", "isError").(bool) or_else false {
		return "", text if text != "" else "its tool failed"
	}
	return
}

// last_event is the data of the last server-sent event, or a body that has none.
@(private)
last_event :: proc(body: string) -> string {
	last, lines := body, body
	data := make([dynamic]string)
	for line in strings.split_lines_iterator(&lines) {
		if strings.has_prefix(line, "data:") {
			append(&data, strings.trim_prefix(line[5:], " "))
		} else if line == "" && len(data) > 0 {
			last = strings.join(data[:], "\n")
			clear(&data)
		}
	}
	return strings.join(data[:], "\n") if len(data) > 0 else last
}

// exa_hits reads what the search tool says: JSON, or blocks of Title:, URL:,
// Published: and Highlights: between lines of ---.
@(private)
exa_hits :: proc(text: string, n: int) -> []Hit {
	hits := make([dynamic]Hit)
	if strings.has_prefix(strings.trim_space(text), "{") {
		if object, ok := wire.parse(text); ok {
			for row in wire.array(object, "results") {
				said := make([dynamic]string)
				for each in wire.array(row, "highlights") {
					append(&said, each.(string) or_else "")
				}
				add(&hits, wire.str(row, "title"), wire.str(row, "url"), strings.join(said[:], " ") if len(said) > 0 else wire.str(row, "text"), wire.str(row, "publishedDate"))
			}
			return hits[:min(n, len(hits))]
		}
	}
	title, url, date: string
	said := strings.builder_make()
	in_highlights := false
	lines := strings.concatenate({text, "\n---"})
	for line in strings.split_lines_iterator(&lines) {
		switch {
		case strings.trim_right_space(line) == "---":
			add(&hits, title, url, strings.to_string(said), date)
			title, url, date, in_highlights = "", "", "", false
			said = strings.builder_make()
		case in_highlights:
			if line != "..." {
				fmt.sbprintln(&said, line)
			}
		case strings.has_prefix(line, "Title:"):
			title = line[len("Title:"):]
		case strings.has_prefix(line, "URL:"):
			url, _, _ = strings.partition(strings.trim_space(line[len("URL:"):]), " ")
		case strings.has_prefix(line, "Published:"):
			date = strings.trim_space(line[len("Published:"):])
		case strings.has_prefix(line, "Highlights:"):
			in_highlights = true
			fmt.sbprintln(&said, line[len("Highlights:"):])
		}
	}
	return hits[:min(n, len(hits))]
}

@(private)
arxiv :: proc(s: own.Settings, query: string, n: int) -> (hits: []Hit, problem: Problem) {
	url := address(s.arxiv_api, fmt.tprintf("/api/query?search_query=%s&start=0&max_results=%d", net.percent_encode(arxiv_query(query)), n))
	feed := asked(url, "GET", {{"user-agent", USER_AGENT}, {"accept", "application/atom+xml,application/xml;q=0.9,*/*;q=0.8"}}, "", 30) or_return
	return arxiv_hits(feed, n), nil
}

// arxiv_query asks for every word, where arXiv would read plain words as any of
// them. A query in arXiv's own syntax, as au:einstein, goes as it is.
@(private)
arxiv_query :: proc(query: string) -> string {
	words := strings.fields(query)
	for word in words {
		field, colon, _ := strings.partition(strings.trim_left(word, "("), ":")
		switch strings.to_lower(field) {
		case "au", "ti", "abs", "co", "jr", "cat", "rn", "all", "id", "doi":
			if colon != "" {
				return strings.trim_space(query)
			}
		}
	}
	for &word in words {
		word = fmt.tprintf("all:%s", word)
	}
	return strings.join(words, " AND ")
}

@(private)
arxiv_hits :: proc(feed: string, n: int) -> []Hit {
	hits := make([dynamic]Hit)
	rest := feed
	for len(hits) < n {
		entry, after, found := element(rest, "entry")
		if !found {
			break
		}
		rest = rest[after:]
		of :: proc(entry, name: string) -> string {
			text, _, _ := element(entry, name)
			return decoded(text)
		}
		url := one_line(of(entry, "id"))
		if strings.has_prefix(url, "http://") {
			url = fmt.tprintf("https://%s", url[len("http://"):])
		}
		add(&hits, of(entry, "title"), url, of(entry, "summary"), strings.trim_space(of(entry, "published")))
	}
	return hits[:]
}

@(private)
duckduckgo :: proc(s: own.Settings, query: string, n: int) -> (hits: []Hit, problem: Problem) {
	headers := browser_headers("text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8", {"content-type", "application/x-www-form-urlencoded"}, {"referer", "https://html.duckduckgo.com/"})
	r := nc.http(address(s.duckduckgo_api, "/html/"), "POST", headers, fmt.tprintf("q=%s&kl=us-en", net.percent_encode(query)), 20)
	switch r.status {
	case 200:
		return duckduckgo_hits(strings.to_valid_utf8(r.body, "\uFFFD"), n), nil
	case 0:
		return nil, r.failure
	case 202:
		return nil, "HTTP 202, its challenge to bots"
	}
	return nil, fmt.tprintf("HTTP %d", r.status)
}

@(private)
duckduckgo_hits :: proc(page: string, n: int) -> []Hit {
	hits := make([dynamic]Hit)
	title, url, snippet: string
	is_ad := true
	put :: proc(hits: ^[dynamic]Hit, title, url, snippet: string) {
		for hit in hits {
			if hit.url == url {
				return
			}
		}
		add(hits, title, url, snippet, "")
	}
	tags := Tags{text = page}
	for tag in next_tag(&tags) {
		class := attribute(tag, "class")
		switch {
		case tag.closing:
		case tag.name == "div" && strings.has_prefix(class, "result ") && strings.contains(class, "results_links"):
			put(&hits, title, url, snippet)
			title, url, snippet = "", "", ""
			is_ad = strings.contains(class, "result--ad")
		case is_ad || tag.name != "a":
		case class == "result__a" && url == "":
			url = duckduckgo_target(decoded(attribute(tag, "href")))
			title = inner_line(&tags, "a")
		case class == "result__snippet" && snippet == "":
			snippet = inner_line(&tags, "a")
		}
	}
	put(&hits, title, url, snippet)
	return hits[:min(n, len(hits))]
}

// duckduckgo_target is where a result leads: mostly the uddg of an address of
// DuckDuckGo's own. Empty when that is no page.
@(private)
duckduckgo_target :: proc(href: string) -> string {
	target := href
	_, _, query := strings.partition(href, "?")
	for pair in strings.split_iterator(&query, "&") {
		if strings.has_prefix(pair, "uddg=") {
			if plain, ok := net.percent_decode(pair[len("uddg="):]); ok {
				target = plain
			}
			break
		}
	}
	return target if is_web(target) else ""
}

// page_key is the same for two spellings of one page's address: without the
// scheme, the fragment, a slash at the end and what only counts visitors.
@(private)
page_key :: proc(url: string) -> string {
	_, _, rest := strings.partition(url, "://")
	rest, _, _ = strings.partition(rest, "#")
	place, _, query := strings.partition(rest, "?")
	slash := strings.index_byte(place, '/')
	host, path := place, ""
	if slash >= 0 {
		host, path = place[:slash], strings.trim_right(place[slash:], "/")
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s%s", strings.to_lower(host), path)
	mark := "?"
	for pair in strings.split_iterator(&query, "&") {
		if pair != "" && !strings.has_prefix(pair, "utm_") {
			fmt.sbprintf(&b, "%s%s", mark, pair)
			mark = "&"
		}
	}
	return strings.to_string(b)
}

// merged ranks a page by how many named it, then by the best place any gave it,
// then by who was asked first. The longest snippet stays, and any date.
@(private)
merged :: proc(lists: [][]Hit, n: int) -> []Hit {
	Tally :: struct {
		hit:                Hit,
		key:                string,
		named, best, order: int,
	}
	tallies := make([dynamic]Tally)
	for hits in lists {
		each: for hit, place in hits {
			key := page_key(hit.url)
			for &t in tallies {
				if t.key == key {
					t.named += 1
					t.best = min(t.best, place)
					if len(hit.snippet) > len(t.hit.snippet) {
						t.hit.snippet = hit.snippet
					}
					if t.hit.date == "" {
						t.hit.date = hit.date
					}
					continue each
				}
			}
			append(&tallies, Tally{hit, key, 1, place, len(tallies)})
		}
	}
	slice.sort_by(tallies[:], proc(a, b: Tally) -> bool {
		if a.named != b.named {
			return a.named > b.named
		}
		return a.best < b.best if a.best != b.best else a.order < b.order
	})
	found := make([dynamic]Hit)
	for t in tallies[:min(n, len(tallies))] {
		append(&found, t.hit)
	}
	return found[:]
}

@(private)
rendered :: proc(query, answer: string, hits: []Hit, notes: []string) -> string {
	b := strings.builder_make()
	for note in notes {
		fmt.sbprintf(&b, "[%s]\n", one_line(note))
	}
	if len(notes) > 0 {
		strings.write_byte(&b, '\n')
	}
	if said := strings.trim_space(without_controls(answer)); said != "" {
		fmt.sbprintf(&b, "%s\n\n", said)
	}
	for hit, i in hits {
		fmt.sbprintf(&b, "%s%d. %s", "\n\n" if i > 0 else "", i + 1, hit.title)
		if hit.snippet != "" {
			fmt.sbprintf(&b, " — %s", hit.snippet)
		}
		if hit.date != "" {
			fmt.sbprintf(&b, " (%s)", hit.date)
		}
		fmt.sbprintf(&b, "\n   %s", hit.url)
	}
	if len(hits) == 0 {
		fmt.sbprintf(&b, "No results for %q.", query)
	}
	return clip(strings.to_string(b), ANSWER_LIMIT)
}
