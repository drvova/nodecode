package mcp

import "core:fmt"
import "core:net"
import "core:strconv"
import "core:strings"

// Address is an http or https one taken apart.
Address :: struct {
	secure:            bool,
	host, path, query: string,
	port:              int,
}

address_of :: proc(url: string) -> (a: Address, ok: bool) {
	scheme, mark, rest := strings.partition(url, "://")
	if mark == "" || strings.contains_any(url, " \"\r\n\t") {
		return
	}
	switch strings.to_lower(scheme, context.temp_allocator) {
	case "https":
		a.secure, a.port = true, 443
	case "http":
		a.port = 80
	case:
		return
	}
	rest, _, _ = strings.partition(rest, "#")
	rest, _, a.query = strings.partition(rest, "?")
	slash := strings.index_byte(rest, '/')
	a.host = rest if slash < 0 else rest[:slash]
	a.path = "/" if slash < 0 else rest[slash:]
	a.host = a.host[strings.last_index_byte(a.host, '@') + 1:]
	if colon := strings.last_index_byte(a.host, ':'); colon >= 0 && strings.index_byte(a.host[colon:], ']') < 0 {
		a.port = strconv.parse_int(a.host[colon + 1:], 10) or_return
		a.host = a.host[:colon]
	}
	a.host = strings.to_lower(a.host, context.temp_allocator)
	return a, a.host != ""
}

is_web :: proc(url: string) -> bool {
	_, ok := address_of(url)
	return ok
}

is_here :: proc(host: string) -> bool {
	return host == "localhost" || host == "127.0.0.1" || host == "[::1]"
}

// is_safe says whether a code or a secret may go to an address: by https, or
// to this machine.
is_safe :: proc(url: string) -> bool {
	a, ok := address_of(url)
	return ok && (a.secure || is_here(a.host))
}

origin_of :: proc(url: string) -> string {
	a, _ := address_of(url)
	port := "" if a.port == (443 if a.secure else 80) else fmt.tprintf(":%d", a.port)
	return fmt.tprintf("%s://%s%s", "https" if a.secure else "http", a.host, port)
}

// shown is an address as a message may have it: what is ahead of its host or
// behind its path can be a key.
shown :: proc(url: string) -> string {
	a, ok := address_of(url)
	return fmt.tprintf("%s%s", origin_of(url), a.path) if ok else "(no address)"
}

escaped :: proc(text: string) -> string {
	return net.percent_encode(text, context.temp_allocator)
}

// form writes names and values as a query or a form's body has them. One with
// an empty value is left out.
form :: proc(pairs: [][2]string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for pair in pairs {
		if pair[1] != "" {
			fmt.sbprintf(&b, "%s%s=%s", "&" if strings.builder_len(b) > 0 else "", escaped(pair[0]), escaped(pair[1]))
		}
	}
	return strings.to_string(b)
}

parameter :: proc(query, name: string) -> string {
	rest := query
	for each in strings.split_iterator(&rest, "&") {
		key, _, value := strings.partition(each, "=")
		if key == name {
			spaced, _ := strings.replace_all(value, "+", " ", context.temp_allocator)
			decoded, _ := net.percent_decode(spaced, context.temp_allocator)
			return decoded
		}
	}
	return ""
}
