package web

import "../http"
import "core:strings"

// The page's files, in the program itself.
@(private)
FILES := #load_directory("page")

Reply :: struct {
	status:  int,
	headers: []http.Header,
	body:    string,
}

// POLICY lets a page load and reach its own origin only, so that nothing a
// model wrote can call out from it.
POLICY :: "default-src 'none'; connect-src 'self'; img-src 'self' data: blob:; style-src 'self'; script-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"

// page answers a GET of a path, for whoever was let in.
page :: proc(path: string) -> Reply {
	name, _, _ := strings.partition(path, "?")
	switch name {
	case "/", "/web":
		return {302, headers({"location", "/web/"}), ""}
	case "/web/":
		name = "/web/index.html"
	}
	if strings.has_prefix(name, "/web/") {
		for file in FILES {
			if file.name == name[len("/web/"):] {
				return document(file.name, string(file.data))
			}
		}
	}
	return plain(404)
}

// document is a file of a page with the headers it needs.
document :: proc(name, text: string) -> Reply {
	kind := "text/html; charset=utf-8"
	switch {
	case strings.has_suffix(name, ".js"):
		kind = "text/javascript; charset=utf-8"
	case strings.has_suffix(name, ".css"):
		kind = "text/css; charset=utf-8"
	case strings.has_suffix(name, ".svg"):
		kind = "image/svg+xml"
	}
	return {200, headers({"content-type", kind}, {"content-security-policy", POLICY}), text}
}

plain :: proc(status: int, text := "") -> Reply {
	return {status, headers({"content-type", "text/plain; charset=utf-8"}), text}
}

headers :: proc(more: ..http.Header) -> []http.Header {
	all := make([dynamic]http.Header, context.temp_allocator)
	append(&all, ..more)
	append(&all, http.Header{"cache-control", "no-store"}, http.Header{"x-content-type-options", "nosniff"}, http.Header{"referrer-policy", "no-referrer"})
	return all[:]
}
