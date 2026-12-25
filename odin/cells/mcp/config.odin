package mcp

import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// Spec is one member of the servers setting. A value of env or headers is kept
// as it is written: what a ${...} in it names is read as a connection is made,
// so that a secret changed since is the new one, and is in no message.
Spec :: struct {
	name:         string,
	// Why it cannot be used. The others can.
	problem:      string,
	command, url: string,
	args:         []string,
	env, headers: []nc.Header,
	oauth:        Oauth,
	// What its program gets of nodecode's variables; empty for the usual ones.
	inherited:    []string,
	is_http:      bool,
	enabled:      bool,
	// Not started until it is called, once its tools are known.
	lazy:         bool,
	timeout:      time.Duration,
	origin:       Origin,
	// Its files and switch are under this name, which holds the project's too.
	file:         string,
	// Of a project: its folder, in which the program runs, its digest, and what
	// it asks for.
	project:      string,
	digest, asks: string,
}

// Oauth is what a server's sign-in needs to be told, all of it optional.
Oauth :: struct {
	off:                                           bool,
	client_id, client_secret, scope, metadata_url: string,
	// auto, dcr or cimd.
	registration:                                  string,
	port:                                          int,
}

DEFAULT_TIMEOUT :: 30 * time.Second

// spec_of reads an entry, whose text it goes on using.
spec_of :: proc(name: string, entry: wire.Value, lazy: bool) -> (s: Spec) {
	s.name = name
	s.problem = read_spec(&s, entry, lazy).? or_else ""
	return
}

@(private = "file")
read_spec :: proc(s: ^Spec, entry: wire.Value, lazy: bool) -> (problem: Maybe(string)) {
	if s.name != "" && !is_name(s.name) {
		return fmt.aprintf("its name may have only letters, digits, - and _")
	}
	if s.name == "" || !wire.is_object(entry) {
		return fmt.aprintf("it must be an object under a name")
	}
	text_at(entry, "command", &s.command) or_return
	text_at(entry, "url", &s.url) or_return
	s.is_http = s.url != "" && s.command == ""
	if said, found := wire.given(entry, "transport"); found {
		type := said.(string) or_else wire.str(said, "type")
		switch strings.to_lower(type, context.temp_allocator) {
		case "stdio":
			s.is_http = false
		case "http", "streamable-http", "streamable_http":
			s.is_http = true
		case:
			return fmt.aprintf("transport must be stdio or http, not %q", type)
		}
	}
	if s.is_http && !is_web(s.url) {
		return fmt.aprintf("it needs a url that begins with http:// or https://")
	}
	if !s.is_http && s.command == "" {
		return fmt.aprintf("it needs a command or a url")
	}
	if args, found := wire.given(entry, "args"); found {
		words := make([dynamic]string)
		for each in wire.array(args) {
			append(&words, each.(string) or_else "\x00")
		}
		s.args = words[:]
		if _, is_list := args.(json.Array); !is_list || strings.contains(strings.join(s.args, "", context.temp_allocator), "\x00") {
			return fmt.aprintf("args must be a list of strings")
		}
	}
	pairs_at(entry, "env", &s.env) or_return
	pairs_at(entry, "headers", &s.headers) or_return
	for h in s.headers {
		if h.name == "" || strings.contains_any(h.name, " :\r\n") {
			return fmt.aprintf("%q cannot be the name of a header", h.name)
		}
	}
	s.timeout = DEFAULT_TIMEOUT
	if said, found := wire.given(entry, "timeout_ms"); found {
		ms, is_number := wire.integer(said)
		if !is_number || ms < 0 {
			return fmt.aprintf("timeout_ms must be a number of milliseconds")
		}
		if ms > 0 {
			s.timeout = time.Duration(ms) * time.Millisecond
		}
	}
	s.enabled, s.lazy = true, lazy
	flag_at(entry, "enabled", &s.enabled) or_return
	flag_at(entry, "lazy", &s.lazy) or_return
	return read_oauth(s, entry)
}

@(private = "file")
read_oauth :: proc(s: ^Spec, entry: wire.Value) -> (problem: Maybe(string)) {
	s.oauth.registration = "auto"
	said, found := wire.given(entry, "oauth")
	if on, is_flag := said.(bool); is_flag {
		s.oauth.off = !on
		return nil
	}
	if !found {
		return nil
	}
	if !wire.is_object(said) {
		return fmt.aprintf("oauth must be false or an object")
	}
	text_at(said, "client_id", &s.oauth.client_id) or_return
	text_at(said, "client_secret", &s.oauth.client_secret) or_return
	text_at(said, "scope", &s.oauth.scope) or_return
	text_at(said, "client_registration", &s.oauth.registration) or_return
	text_at(said, "auth_server_metadata_url", &s.oauth.metadata_url) or_return
	switch s.oauth.registration {
	case "auto", "dcr", "cimd":
	case:
		return fmt.aprintf("oauth.client_registration must be auto, dcr or cimd")
	}
	if s.oauth.metadata_url != "" && !is_safe(s.oauth.metadata_url) {
		return fmt.aprintf("oauth.auth_server_metadata_url must be https")
	}
	if port, has_port := wire.given(said, "callback_port"); has_port {
		is_number: bool
		if s.oauth.port, is_number = wire.integer(port); !is_number || s.oauth.port < 0 || s.oauth.port > 65535 {
			return fmt.aprintf("oauth.callback_port must be a port")
		}
	}
	_, problem = resolved(s.oauth.client_secret, "oauth.client_secret", look = false)
	return
}

@(private = "file")
text_at :: proc(entry: wire.Value, key: string, into: ^string) -> (problem: Maybe(string)) {
	if said, found := wire.given(entry, key); found {
		is_text: bool
		if into^, is_text = said.(string); !is_text {
			return fmt.aprintf("%s must be a string", key)
		}
	}
	return nil
}

@(private = "file")
flag_at :: proc(entry: wire.Value, key: string, into: ^bool) -> (problem: Maybe(string)) {
	if said, found := wire.given(entry, key); found {
		is_flag: bool
		if into^, is_flag = said.(bool); !is_flag {
			return fmt.aprintf("%s must be true or false", key)
		}
	}
	return nil
}

@(private = "file")
pairs_at :: proc(entry: wire.Value, key: string, into: ^[]nc.Header) -> (problem: Maybe(string)) {
	said, found := wire.given(entry, key)
	if !found {
		return nil
	}
	if !wire.is_object(said) {
		return fmt.aprintf("%s must be an object", key)
	}
	pairs := make([dynamic]nc.Header)
	for name in names_of(said) {
		value, is_text := wire.at(said, name).(string)
		if !is_text {
			return fmt.aprintf("%s.%s must be a string", key, name)
		}
		if _, problem = resolved(value, fmt.tprintf("%s.%s", key, name), look = false); problem != nil {
			return
		}
		append(&pairs, nc.Header{name, value})
	}
	into^ = pairs[:]
	return nil
}

// resolved puts in the place of each ${...} in a text what it names: a variable
// as ${NAME} or ${env:NAME}, with what stands in for one that is not set as in
// ${NAME:-other}, or a file as ${file:PATH}. Without look it only
// says whether they are well formed. A problem never quotes a value.
resolved :: proc(text, where_: string, one_line := true, look := true) -> (value: string, problem: Maybe(string)) {
	b := strings.builder_make()
	rest := text
	for {
		open := strings.index(rest, "${")
		if open < 0 {
			strings.write_string(&b, rest)
			break
		}
		strings.write_string(&b, rest[:open])
		rest = rest[open + 2:]
		end := strings.index_byte(rest, '}')
		if end < 0 {
			return "", fmt.aprintf("%s: a ${{ is not closed", where_)
		}
		name := rest[:end]
		rest = rest[end + 1:]
		found, other: string
		has_other := false
		if strings.has_prefix(name, "file:") {
			path := name[len("file:"):]
			if !strings.has_prefix(path, "~/") && !os.is_absolute_path(path) {
				return "", fmt.aprintf("%s: ${{%s}} needs a whole path, or one that begins with ~/", where_, name)
			}
			if !look {
				continue
			}
			if strings.has_prefix(path, "~/") {
				path = fmt.tprintf("%s%s", own_home(), path[1:])
			}
			data, err := os.read_entire_file(path, context.allocator)
			if err != nil {
				return "", fmt.aprintf("%s: ${{%s}} cannot be read: %v", where_, name, err)
			}
			found = string(data)
		} else {
			variable, sign, rest_of_it := strings.partition(strings.trim_prefix(name, "env:"), ":-")
			has_other, other = sign != "", rest_of_it
			if !is_variable(variable) {
				return "", fmt.aprintf("%s: ${{%s}} is none of ${{NAME}}, ${{env:NAME}} and ${{file:PATH}}", where_, name)
			}
			if !look {
				continue
			}
			found = os.get_env(variable, context.allocator)
		}
		found = strings.trim_space(found)
		if found == "" && has_other {
			found = other
		}
		switch {
		case found == "" && !has_other:
			return "", fmt.aprintf("%s: ${{%s}} is empty or not set where nodecode runs", where_, name)
		case strings.contains_rune(found, 0), one_line && strings.contains_any(found, "\r\n"):
			return "", fmt.aprintf("%s: what ${{%s}} names is not one line of text", where_, name)
		}
		strings.write_string(&b, found)
	}
	value = strings.to_string(b)
	if one_line && strings.contains_any(value, "\r\n\x00") {
		return "", fmt.aprintf("%s has a line break", where_)
	}
	return
}

@(private)
is_variable :: proc(name: string) -> bool {
	for c, i in name {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '_':
		case '0' ..= '9':
			if i == 0 {
				return false
			}
		case:
			return false
		}
	}
	return name != ""
}

@(private = "file")
own_home :: proc() -> string {
	home := os.get_env("HOME", context.temp_allocator)
	return home if home != "" else os.get_env("USERPROFILE", context.temp_allocator)
}

// child_environment is all that a server's program gets: of nodecode's own
// variables those allowed, and what its entry says.
child_environment :: proc(s: Spec) -> (environment: []string, problem: Maybe(string)) {
	all := make([dynamic]string)
	own := make([dynamic]string, context.temp_allocator)
	for pair in s.env {
		value: string
		value, problem = resolved(pair.value, fmt.tprintf("env.%s", pair.name), one_line = false)
		if problem != nil {
			return
		}
		append(&own, pair.name)
		append(&all, fmt.aprintf("%s=%s", pair.name, value))
	}
	for list in ([2][]string{s.inherited if len(s.inherited) > 0 else INHERITED, NEEDED}) {
		next: for name in list {
			for other in own {
				if other == name || ODIN_OS == .Windows && strings.equal_fold(other, name) {
					continue next
				}
			}
			// A shell's function is no variable.
			if value, found := os.lookup_env(name, context.temp_allocator); found && !strings.has_prefix(value, "() {") {
				append(&own, name)
				append(&all, fmt.aprintf("%s=%s", name, value))
			}
		}
	}
	return all[:], nil
}
