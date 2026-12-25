// websearch gives the model the web as two tools. web_search asks a provider
// with a key, or else three without one, whose results are merged (search.odin).
// web_fetch reads a page here, and has a service read what it cannot (fetch.odin).
package websearch

import own "declared:websearch"
import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:strings"
import "core:unicode/utf8"
import "nodecode:nc"
import "nodecode:wire"

// A bare library's name is refused by enough sites to matter.
USER_AGENT :: "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36 nodecode-websearch"

run :: proc() {
	// What a conversion that was stopped left behind.
	os.remove_all(pdf_folder())
}

tool_web_search :: proc(call: own.Web_Search_Call) -> string {
	return answered(proc(call: own.Web_Search_Call, s: own.Settings) -> (string, Problem) {
		return search(s, call.query, call.count.? or_else s.max_results, call.provider.? or_else "")
	}, call)
}

tool_web_fetch :: proc(call: own.Web_Fetch_Call) -> string {
	return answered(proc(call: own.Web_Fetch_Call, s: own.Settings) -> (string, Problem) {
		return fetch(s, call.url, call.offset, call.limit.? or_else s.limit, call.reader.? or_else "")
	}, call)
}

command_websearch :: proc(args: string) -> string {
	return answered(proc(args: string, s: own.Settings) -> (string, Problem) {
		return state(s), nil
	}, args)
}

// Why something was not done; nil when it was.
Problem :: Maybe(string)

// answered does a call's work in memory of its own, for a page and what is made
// of it take many times its size. No key leaves here, whosever message has it.
@(private)
answered :: proc(work: proc(call: $T, s: own.Settings) -> (text: string, problem: Problem), call: T) -> string {
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	context.allocator = virtual.arena_allocator(&arena)
	context.temp_allocator = context.allocator
	s := own.settings()
	text, problem := work(call, s)
	if why, failed := problem.?; failed {
		text = fmt.tprintf("ERROR: %s", why)
	}
	return strings.clone(without_keys(s, text), runtime.heap_allocator())
}

@(private)
without_keys :: proc(s: own.Settings, text: string) -> string {
	text := text
	for provider in PROVIDERS {
		if key := key_of(s, provider); key != "" {
			text, _ = strings.replace_all(text, key, "[redacted]")
		}
	}
	return text
}

@(private)
key_of :: proc(s: own.Settings, provider: string) -> string {
	switch provider {
	case "brave":
		return s.brave_key.? or_else ""
	case "exa":
		return s.exa_key.? or_else ""
	case "tavily":
		return s.tavily_key.? or_else ""
	case "deepseek":
		return s.deepseek_key.? or_else ""
	case "firecrawl":
		return s.firecrawl_key.? or_else ""
	}
	return ""
}

@(private)
state :: proc(s: own.Settings) -> string {
	b := strings.builder_make()
	first := first_provider(s, "")
	asked := make([dynamic]string)
	if first == "arxiv" {
		append(&asked, "arxiv")
	}
	for each in keyed_in_turn(s, first) {
		if key_of(s, each) != "" {
			append(&asked, fmt.tprintf("%s with its key", each))
		} else {
			fmt.sbprintf(&b, "provider is %s, which has no key: %s\n", each, how_to_key(each))
		}
	}
	append(&asked, "DuckDuckGo, Firecrawl and Exa together")
	fmt.sbprintf(&b, "A search asks %s.\n", strings.join(asked[:], ", then "))
	fmt.sbprintf(&b, "A page is read by %s, %d characters at a time. %d are kept.", strings.join(readers_from(s.reader), ", then "), s.limit, kept_pages())
	return strings.to_string(b)
}

@(private)
how_to_key :: proc(provider: string) -> string {
	return fmt.tprintf("name its file with cells.websearch.%s_key_file, or its variable with %s_key_env", provider, provider)
}

// What a browser sends with a page it opens. Without it some answer with a
// challenge, or refuse.
@(private)
browser_headers :: proc(accept: string, more: ..nc.Header) -> []nc.Header {
	headers := make([dynamic]nc.Header)
	append(&headers,
		nc.Header{"user-agent", USER_AGENT},
		nc.Header{"accept", accept},
		nc.Header{"accept-encoding", "identity"},
		nc.Header{"accept-language", "en-US,en;q=0.9"},
		nc.Header{"sec-fetch-dest", "document"},
		nc.Header{"sec-fetch-mode", "navigate"},
		nc.Header{"sec-fetch-site", "none"},
		nc.Header{"sec-fetch-user", "?1"},
		nc.Header{"sec-ch-ua-mobile", "?0"},
		nc.Header{"upgrade-insecure-requests", "1"},
	)
	append(&headers, ..more)
	return headers[:]
}

// asked is the body of a 200. Anything else is a problem.
@(private)
asked :: proc(url, method: string, headers: []nc.Header, body: string, seconds: int) -> (text: string, problem: Problem) {
	r := nc.http(url, method, headers, body, seconds)
	switch r.status {
	case 200:
		return r.body, nil
	case 0:
		return "", r.failure
	}
	return "", fmt.tprintf("HTTP %d: %s", r.status, clip(one_line(strings.to_valid_utf8(r.body, "\uFFFD")), 300))
}

// api posts JSON, with the key as a bearer unless it is empty.
@(private)
api :: proc(url, key, body: string, seconds: int, more: ..nc.Header) -> (object: wire.Value, problem: Problem) {
	headers := make([dynamic]nc.Header)
	append(&headers, nc.Header{"accept", "application/json"}, nc.Header{"content-type", "application/json"})
	if key != "" {
		append(&headers, nc.Header{"authorization", fmt.tprintf("Bearer %s", key)})
	}
	append(&headers, ..more)
	text := asked(url, "POST", headers[:], body, seconds) or_return
	return as_json(text)
}

@(private)
as_json :: proc(text: string) -> (value: wire.Value, problem: Problem) {
	ok: bool
	if value, ok = wire.parse(text); !ok || !wire.is_object(value) {
		return nil, "it answered with something that is not JSON"
	}
	return
}

@(private)
quoted :: proc(text: string) -> string {
	b := strings.builder_make()
	wire.quote(&b, text)
	return strings.to_string(b)
}

@(private)
address :: proc(base, path: string) -> string {
	return fmt.tprintf("%s%s", strings.trim_right(base, "/"), path)
}

@(private)
one_line :: proc(text: string) -> string {
	return strings.join(strings.fields(without_controls(text)), " ")
}

@(private)
without_controls :: proc(text: string) -> string {
	b := strings.builder_make(0, len(text))
	for i in 0 ..< len(text) {
		if c := text[i]; c >= ' ' && c != 0x7f || c == '\n' || c == '\t' {
			strings.write_byte(&b, c)
		} else if c == '\r' && (i + 1 == len(text) || text[i + 1] != '\n') {
			strings.write_byte(&b, '\n')
		}
	}
	return strings.to_string(b)
}

// clip leaves at most `limit` characters, the last an ellipsis when it cut.
@(private)
clip :: proc(text: string, limit: int) -> string {
	if len(text) <= limit || utf8.rune_count_in_string(text) <= limit {
		return text
	}
	return fmt.tprintf("%s…", strings.trim_right_space(strings.cut(text, 0, limit - 1)))
}
