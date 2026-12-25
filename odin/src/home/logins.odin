package home

import "../http"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// The accounts of the providers. auth.json has the key in use of each under
// api_keys.ID, as the Lisp build does, with the name it goes by; the others are
// under other_keys.ID.NAME. So each key is in one place, and a switch moves two.

Login :: struct {
	id, name:   string,
	// How many of its models can run a turn, as the catalog has it.
	models:     int,
	// Where the key in use comes from when it is not a saved one: a file of the
	// home, or a variable as $NAME.
	from:       string,
	// The names of the saved ones, the one in use first. With a from none is.
	accounts:   []string,
	// Whether the first of them is in use.
	in_use:     bool,
	// What its address needs beside the key.
	blanks:     []string,
	// The page that tells of its models, and often of its keys.
	page:       string,
}

// The account a key without a name is.
@(private)
UNNAMED :: "default"

// logins is every provider that can be reached with a key: what the catalog has
// in a dialect that is spoken here, and what the config names. only leaves one.
logins :: proc(home: Home, only := "") -> []Login {
	found := make([dynamic]Login)
	ids := make([dynamic]string, context.temp_allocator)
	sync.guard(&catalog_lock)
	c := catalog()
	for v in c.vendors {
		append(&ids, v.id)
	}
	for id in wire.object(home.config, "providers") {
		if vendor(c, id) == nil {
			append(&ids, id)
		}
	}
	for id in ids {
		if only != "" && id != only {
			continue
		}
		entry, sold_by := wire.at(home.config, "providers", id), vendor(c, id)
		if _, problem := dialect_of(id, entry, nil, sold_by); problem != "" {
			continue
		}
		l := Login{id = strings.clone(id), name = strings.clone(id)}
		if sold_by != nil {
			if sold_by.name != "" {
				l.name = strings.clone(sold_by.name)
			}
			l.page = strings.clone(sold_by.doc)
			for m in sold_by.models {
				l.models += int(m.works)
			}
			if wire.str(entry, "base_url") == "" {
				l.blanks = blanks_of(sold_by.api)
			}
		}
		l.models = max(l.models, len(wire.array(entry, "models")))
		l.accounts, l.in_use = accounts_of(home, id)
		l.from = source_of(c, home, id)
		l.in_use &= l.from == ""
		append(&found, l)
	}
	slice.sort_by(found[:], proc(a, b: Login) -> bool {return a.id < b.id})
	return found[:]
}

@(private)
accounts_of :: proc(home: Home, id: string) -> (names: []string, first: bool) {
	list := make([dynamic]string)
	if wire.str(home.auth, "api_keys", id, "key") != "" {
		append(&list, strings.clone(account_in_use(home, id)))
		first = true
	}
	for name in wire.object(home.auth, "other_keys", id) {
		append(&list, strings.clone(name))
	}
	slice.sort(list[int(first):])
	return list[:], first
}

@(private)
account_in_use :: proc(home: Home, id: string) -> string {
	return first_set(wire.str(home.auth, "api_keys", id, "account"), UNNAMED)
}

// source_of is where a key comes from that is ahead of the saved one, or that
// stands in for it when there is none. It goes by credential's order. The
// caller holds the catalog's lock.
@(private)
source_of :: proc(c: ^Catalog, home: Home, id: string) -> string {
	if env("NODECODE_API_KEY") != "" {
		return "$NODECODE_API_KEY"
	}
	if wire.str(home.config, "providers", id, "api_key") != "" {
		return CONFIG
	}
	if slice.contains(listed_secrets(home), id) {
		return fmt.aprintf("secrets/providers.%s.api_key", id)
	}
	if wire.str(home.auth, "api_keys", id, "key") != "" {
		return ""
	}
	for name in key_variables(c, id) {
		if env(name) != "" {
			return fmt.aprintf("$%s", name)
		}
	}
	return ""
}

// blanks_of is the names of the ${NAME} blanks of an address.
@(private)
blanks_of :: proc(address: string) -> []string {
	names := make([dynamic]string)
	rest := address
	for {
		open := strings.index(rest, "${")
		length := strings.index_byte(rest[max(open, 0):], '}')
		if open < 0 || length < 0 {
			return names[:]
		}
		append(&names, strings.clone(rest[open + 2:open + length]))
		rest = rest[open + length + 1:]
	}
}

// Blank is one of them, filled in.
Blank :: struct {
	name, value: string,
}

// save_account keeps a key under a name and puts it to use; the one that was in
// use stays among the others. A name that is taken has its key replaced.
save_account :: proc(home: Home, id, account, key: string, blanks: []Blank) -> (problem: string) {
	name := first_set(account, UNNAMED)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "key", key)
	write_blanks(&b, blanks)
	wire.str_member(&b, "account", name)
	strings.write_byte(&b, '}')
	return put_to_use(home, id, name, strings.to_string(b))
}

use_account :: proc(home: Home, id, account: string) -> (problem: string) {
	entry := wire.at(home.auth, "other_keys", id, account)
	if wire.str(entry, "key") == "" {
		if account == account_in_use(home, id) {
			return ""
		}
		return fmt.aprintf("%s has no account %q", id, account)
	}
	return put_to_use(home, id, account, as_kept(entry, account))
}

// drop_account forgets a key. In the place of the one in use comes the next.
drop_account :: proc(home: Home, id, account: string) -> (problem: string) {
	names, first := accounts_of(home, id)
	switch {
	case !slice.contains(names, account):
		return fmt.aprintf("%s has no account %q", id, account)
	case !first || names[0] != account:
		return save(home, AUTH, {path = {"other_keys", id, account}})
	case len(names) == 1:
		return save(home, AUTH, {path = {"api_keys", id}})
	}
	next := names[1]
	return save(home, AUTH, {{"api_keys", id}, as_kept(wire.at(home.auth, "other_keys", id, next), next)}, {path = {"other_keys", id, next}})
}

@(private)
put_to_use :: proc(home: Home, id, name, entry: string) -> (problem: string) {
	changes := make([dynamic]Change, context.temp_allocator)
	was := wire.at(home.auth, "api_keys", id)
	before := account_in_use(home, id)
	if wire.str(was, "key") != "" && before != name {
		append(&changes, Change{slice.clone([]string{"other_keys", id, before}, context.temp_allocator), as_kept(was, before)})
	}
	if wire.at(home.auth, "other_keys", id, name) != nil {
		append(&changes, Change{path = slice.clone([]string{"other_keys", id, name}, context.temp_allocator)})
	}
	append(&changes, Change{slice.clone([]string{"api_keys", id}, context.temp_allocator), entry})
	return save(home, AUTH, ..changes[:])
}

@(private)
as_kept :: proc(entry: wire.Value, name: string) -> string {
	blanks := make([dynamic]Blank, context.temp_allocator)
	for blank, value in wire.object(entry, "vars") {
		append(&blanks, Blank{blank, wire.str(value)})
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "key", wire.str(entry, "key"))
	write_blanks(&b, blanks[:])
	wire.str_member(&b, "account", name)
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

@(private)
write_blanks :: proc(b: ^strings.Builder, blanks: []Blank) {
	if len(blanks) == 0 {
		return
	}
	wire.member(b, "vars")
	strings.write_byte(b, '{')
	for blank in blanks {
		wire.str_member(b, blank.name, blank.value)
	}
	strings.write_byte(b, '}')
}

// refused_key asks a provider for its models with a key, and says whether it
// does not know the key. Only that is told: some list their models to anybody,
// some do not list them, and a key may be good for less than all there is.
refused_key :: proc(h: Home, id, key: string, blanks: []Blank) -> bool {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	write_blanks(&b, blanks)
	strings.write_byte(&b, '}')
	trial := h
	entry, _ := wire.parse(fmt.tprintf("%s%s:%s%s", `{"api_keys":{`, quoted(id), strings.to_string(b), "}}"), false, context.temp_allocator)
	trial.auth = entry
	// The model says nothing of the address.
	p, problem := described(trial, id, "any", true)
	if problem != "" {
		return false
	}
	address := strings.trim_suffix(p.endpoint, LANES[p.dialect].path)
	headers := make([dynamic]http.Header, context.temp_allocator)
	append(&headers, http.Header{"Accept", "application/json"}, http.Header{"User-Agent", "nodecode-odin"})
	#partial switch p.dialect {
	case .Anthropic:
		append(&headers, http.Header{"x-api-key", key}, http.Header{"anthropic-version", "2023-06-01"})
	case .Google:
		append(&headers, http.Header{"x-goog-api-key", key})
	case:
		append(&headers, http.Header{"Authorization", fmt.tprintf("Bearer %s", key)})
	}
	response := http.send({
		method = "GET", url = fmt.tprintf("%s/models", address), headers = headers[:], idle = 10 * time.Second, proxy = p.proxy,
		on_body = proc(data: rawptr, piece: []byte) -> bool {return true},
	})
	return response.failure == .None && response.status == 401
}
