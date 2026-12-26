package websearch

import "core:fmt"
import "core:strings"
import "core:testing"
import "core:time"

@(test)
test_readable :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for pair in ([][2]string {
			{"<body>all<article>part</article><main id=m>the <i>main</i>.</main></body>", "the main."},
			{"<body>all<article>part</article></body>", "part"},
			{"<head><title>T</title></head><script>if (a<b) x('</div>')</script><style>p{}</style><!-- <p>no</p> --><svg><text>no</text></svg>kept<noscript>no</noscript>", "kept"},
			{"<header>top</header><p>kept", "top kept"},
			{"&amp; &lt;b&gt; &quot; &#39; &copy; &#169; &#x92; &eacute;&nbsp;&zzz; &#0; & a", "& <b> \" ' © © ’ é &zzz; &#0; & a"},
			{`<a href="https://x/y?a=1&amp;b=2">Doc</a>`, "Doc (https://x/y?a=1&b=2)"},
			{"<a href='/rel'>Rel</a> <a href=mailto:a@b>M</a>", "Rel M"},
			{"<a class=c href=http://h/ id=i><b>Bold</b> link</a>", "Bold link (http://h/)"},
			{`before <a href="https://h/"><img src=logo.png></a> after`, "before after"},
			{`<div x-on="a > b" y='>'>text</div>`, "text"},
			{"<p>a</p><p>b</p>x<br/>y", "a\nb\nx\ny"},
			{"<table><tr><td>a</td><td>b</td></tr></table>", "a b"},
			{"one\n\n\n \n\ttwo  \r\n three\x07", "one\n\ntwo\nthree"},
			{"<b>M</b>. 1 < 2 <p", "M. 1 < 2 <p"},
			{"<script>never closed", "never closed"},
		}) {
		text, _, _ := readable(pair[0])
		testing.expect_value(t, text, pair[1])
	}
	_, title, _ := readable("<title\n > A &amp;\n B </title\n>body")
	testing.expect_value(t, title, "A & B")
	Shell :: struct {
		text, scripts: int,
		is_shell:      bool,
	}
	for c in ([]Shell{{300, 4, true}, {300, 3, false}, {800, 6, false}}) {
		_, _, is_shell := readable(fmt.tprintf("<head>%s</head>%s", strings.repeat("<script src=x></script>", c.scripts), strings.repeat("x", c.text)))
		testing.expect_value(t, is_shell, c.is_shell)
	}
}

// Each of these has many things that never end, which must not make a pass start
// over for each one.
@(test)
test_a_hostile_page_takes_no_longer :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for piece in ([]string{"<!--", "<script>", `<a href="http://x">`, "<a b=\"", "<main>", "&", "<", "</"}) {
		page := strings.repeat(piece, 2_000_000 / len(piece))
		began := time.tick_now()
		readable(page)
		took := time.tick_since(began)
		// About a second. Starting over would take a minute at the least.
		testing.expectf(t, took < 30 * time.Second, "%q took %v", piece, took)
		free_all(context.temp_allocator)
	}
}

@(test)
test_character_sets :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Case :: struct {
		body, type, text: string,
		read:             bool,
	}
	for c in ([]Case {
			{"é", "text/html; charset=UTF-8", "é", true},
			{"\xe9\x93", "text/html", "é“", true},
			{"\xe9", "text/html; charset=\"ISO-8859-1\"", "é", true},
			{"<meta charset=windows-1252>\xe9", "text/html", "<meta charset=windows-1252>é", true},
			{"a\xffb", "text/html; charset=utf-8", "a\uFFFDb", true},
			{"\x82\xa0", "text/html; charset=Shift_JIS", "", false},
		}) {
		text, problem := as_utf8(c.body, c.type, true)
		testing.expect_value(t, text, c.text)
		testing.expect_value(t, problem == nil, c.read)
	}
}

@(test)
test_only_web_addresses :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for url in ([]string{"file:///etc/passwd", "ftp://h/x", "javascript:alert(1)", "h/x", "http://", "http:///x", "://x", ""}) {
		testing.expectf(t, !is_web(url), "%q is none", url)
	}
	testing.expect(t, is_web("HTTPS://h") && is_web("http://h/x"))
	testing.expect_value(t, as_sent("https://h?q=a b#part"), "https://h/?q=a%20b")
	testing.expect_value(t, as_sent("https://h/é%20/?a=/?"), "https://h/%C3%A9%20/?a=/?")
}

@(test)
test_merged_goes_by_agreement :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	one := []Hit{{"A", "https://a/", "a", ""}, {"B", "https://b/", "b", ""}, {"C", "https://C.example/doc/", "c", ""}}
	two := []Hit{{"D", "https://d/", "d", ""}, {"C2", "http://c.example/doc?utm_source=x#top", "c, the longer", "2026-05-05"}}
	three := []Hit{{"C3", "https://c.example/doc", "", ""}, {"A2", "https://a", "", ""}}
	said := make([dynamic]string)
	hits := merged({one, two, three}, 10)
	for hit in hits {
		append(&said, hit.title)
	}
	testing.expect_value(t, strings.join(said[:], " "), "C A D B")
	testing.expect_value(t, hits[0], Hit{"C", "https://C.example/doc/", "c, the longer", "2026-05-05"})
	testing.expect_value(t, len(merged({one, two}, 2)), 2)
	testing.expect(t, page_key("https://h/p?id=1") != page_key("https://h/p?id=2"))
}

@(test)
test_duckduckgo_hits :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	hits := duckduckgo_hits(`<div class="result results_links results_links_deep result--ad"><a class="result__a" href="https://ads.example/">Ad</a></div>
<div class="result results_links web-result"><h2><a rel="nofollow" class="result__a" href="//duckduckgo.com/l/?uddg=https%3A%2F%2Fcloud.example%2Fblog%3Fa%3D1&amp;rut=abc">The <b>clock</b> &amp; sync</a></h2>
<a class="result__url" href="x">cloud</a><a class="result__snippet" href="x">A <b>clock</b>.</a></div>
<div class="result results_links web-result"><a class="result__a" href="https://cloud.example/blog?a=1">Again</a></div>
<div class="result results_links web-result"><a class="result__a" href="/relative">None</a></div>`, 10)
	if testing.expect_value(t, len(hits), 1) {
		testing.expect_value(t, hits[0], Hit{"The clock & sync", "https://cloud.example/blog?a=1", "A clock .", ""})
	}
}

@(test)
test_local_addresses :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for url in ([]string{"http://localhost:3000/x", "http://127.0.0.1", "https://10.1.2.3/a", "http://172.20.0.1/", "http://192.168.1.1:80", "http://169.254.169.254/latest", "http://[::1]:8080/", "http://[fd00::1]/", "http://u:p@nas/", "http://printer.local/", "http://2130706433/", "http://127.1/", "http://0x7f.0.0.1/", "http://build.corp?x"}) {
		testing.expect(t, is_local(url), url)
	}
	for url in ([]string{"https://example.com/", "http://172.32.0.1/", "https://8.8.8.8", "http://[2606:4700::1]/", "https://a.b/?u=http://localhost/"}) {
		testing.expect(t, !is_local(url), url)
	}
}

@(test)
test_exa_hits :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	blocks := "Title: AP\nURL: https://ap/\nPublished: 2026-02-24T00:00:00.000Z\nAuthor: N/A\nHighlights:\nOne.\n...\nTwo.\n\n---\n\nTitle: \nURL: https://b/\nPublished: N/A\nHighlights:\n"
	hits := exa_hits(blocks, 10)
	if testing.expect_value(t, len(hits), 2) {
		testing.expect_value(t, hits[0], Hit{"AP", "https://ap/", "One. Two.", "2026-02-24"})
		testing.expect_value(t, hits[1], Hit{"https://b/", "https://b/", "", ""})
	}
	hits = exa_hits(`{"results":[{"title":"J","url":"https://j/","highlights":["h1","h2"],"publishedDate":"2026-03-01"}]}`, 10)
	if testing.expect_value(t, len(hits), 1) {
		testing.expect_value(t, hits[0], Hit{"J", "https://j/", "h1 h2", "2026-03-01"})
	}
	testing.expect_value(t, last_event("event: a\ndata: {1}\n\nevent: b\ndata: {2\ndata: }\n\n"), "{2\n}")
	testing.expect_value(t, last_event(`{"plain":1}`), `{"plain":1}`)
}

@(test)
test_arxiv :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	testing.expect_value(t, arxiv_query(" clock  sync "), "all:clock AND all:sync")
	testing.expect_value(t, arxiv_query("au:lamport AND ti:clocks"), "au:lamport AND ti:clocks")
	testing.expect_value(t, arxiv_query("c++ std:vector"), "all:c++ AND all:std:vector")
	hits := arxiv_hits(`<feed><title>query</title><entry><id>http://arxiv.org/abs/1</id><title>A
  &amp; B</title><summary> About it. </summary><published>2024-01-02T00:00:00Z</published></entry><entry><title>no id</title></entry></feed>`, 5)
	if testing.expect_value(t, len(hits), 1) {
		testing.expect_value(t, hits[0], Hit{"A & B", "https://arxiv.org/abs/1", "About it.", "2024-01-02"})
	}
}

@(test)
test_kept_pages :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for i in 0 ..= MAX_PAGES {
		keep({url = fmt.tprint(i), reader = .Http, text = "x"})
	}
	testing.expect_value(t, kept_pages(), MAX_PAGES)
	_, found := kept("0", .Http)
	testing.expect(t, !found, "the oldest goes first")
	_, found = kept("1", .Exa)
	testing.expect(t, !found, "another reader's page is another")
	page: Page
	page, found = kept("1", .Http)
	testing.expect(t, found && page.text == "x")
	pages[0].read_at = time.time_add(time.now(), -PAGE_AGE - time.Second)
	_, found = kept("1", .Http)
	testing.expect(t, !found, "an hour is over")
	for len(pages) > 0 {
		drop(0)
	}
	delete(pages)
}
