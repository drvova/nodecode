package home

import "../http"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"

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
	// What each filled the blanks of the address with.
	places:     []string,
	// Whether the first of them is in use.
	in_use:     bool,
	// What its address needs beside the key.
	blanks:     []string,
	// The page that tells of its models, and often of its keys.
	page:       string,
	// What its key is, when it is more than a word to copy.
	key:        string,
	// Whether it makes one for whoever signs in on its page.
	browser:    bool,
	// The program that has the sign-in, and takes no key from here. "" when keys do.
	program:    string,
	// Whether that program is on this machine.
	there:      bool,
	// What is to be known of that program: how to get it, or what its vendor asks.
	mind:       string,
}

// Page is how a provider's own page hands a key to this program.
Page :: enum {
	None,
	// The person allows a code there, and the key is asked for until they did.
	Code,
	// The page leads back to this machine with a code to trade.
	Return,
}

browser_page :: proc(id: string) -> Page {
	switch id {
	case "kilo":
		return .Code
	case "openrouter":
		return .Return
	}
	return .None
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
		dialect, problem := dialect_of(id, entry, nil, sold_by)
		if problem != "" {
			continue
		}
		if dialect == .Acp {
			if a := agent_named(id); a != nil {
				append(&found, agent_login(a^))
			}
			continue
		}
		l := Login{id = strings.clone(id), name = strings.clone(id), browser = browser_page(id) != .None}
		if sold_by != nil {
			if sold_by.name != "" {
				l.name = strings.clone(sold_by.name)
			}
			l.page = strings.clone(sold_by.doc)
			for m in models_of(sold_by) {
				l.models += int(m.works)
			}
			if wire.str(entry, "base_url") == "" {
				l.blanks = blanks_of(sold_by.api)
				if k := known_vendor(id); k != nil {
					l.key = strings.clone(k.key)
				}
			}
		}
		l.models = max(l.models, len(wire.array(entry, "models")))
		l.accounts, l.in_use = accounts_of(home, id)
		l.places = make([]string, len(l.accounts))
		for name, i in l.accounts {
			kept := wire.at(home.auth, "api_keys", id) if i == 0 && l.in_use else wire.at(home.auth, "other_keys", id, name)
			filled := make([dynamic]string, context.temp_allocator)
			for blank in l.blanks {
				if value := wire.str(kept, "vars", blank); value != "" {
					append(&filled, value)
				}
			}
			l.places[i] = strings.join(filled[:], " · ")
		}
		l.from = source_of(c, home, id)
		l.in_use &= l.from == ""
		append(&found, l)
	}
	slice.sort_by(found[:], proc(a, b: Login) -> bool {return a.id < b.id})
	return found[:]
}

@(private)
agent_login :: proc(a: Agent) -> (l: Login) {
	l.id, l.name, l.page, l.program = strings.clone(a.id), strings.clone(a.name), strings.clone(a.page), strings.clone(a.signs[0])
	l.mind = strings.clone(a.mind)
	l.there = is_there(a)
	switch {
	case !l.there:
		l.mind = strings.clone(how_to_get(a))
	case is_met(a):
		l.from = fmt.aprintf("its own program, %s", a.signs[0])
	}
	return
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
		if held_by(name) != "" {
			return fmt.aprintf("$%s", name)
		}
	}
	_, from := lying_about(home, vendor(c, id))
	return strings.clone(from)
}

// blanks_of is the names of the ${NAME} blanks of an address.
@(private)
blanks_of :: proc(address: string, allocator := context.allocator) -> []string {
	names := make([dynamic]string, allocator)
	rest := address
	for {
		open := strings.index(rest, "${")
		length := strings.index_byte(rest[max(open, 0):], '}')
		if open < 0 || length < 0 {
			return names[:]
		}
		if name := rest[open + 2:open + length]; name == VERTEX_HOST {
			// It follows from the location.
		} else {
			append(&names, strings.clone(name, allocator))
		}
		rest = rest[open + length + 1:]
	}
}

// free_name is one that no account of a provider goes by yet.
free_name :: proc(home: Home, id: string) -> string {
	names, _ := accounts_of(home, id)
	name: string = UNNAMED
	for n := 2; slice.contains(names, name); n += 1 {
		name = fmt.tprintf("account %d", n)
	}
	return name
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

// refused_key tries a key, and says why it is not to be saved. A provider is
// asked for its models, and only that it does not know the key counts: some list
// them to anybody, some do not list them, and a key may be good for less than all
// there is. One that is traded for a token has to buy one.
refused_key :: proc(h: Home, id, key: string, blanks: []Blank) -> (why: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	write_blanks(&b, blanks)
	strings.write_byte(&b, '}')
	trial := h
	entry, _ := wire.parse(fmt.tprintf("%s%s:%s%s", `{"api_keys":{`, wire.quoted(id), strings.to_string(b), "}}"), false, context.temp_allocator)
	trial.auth = entry
	// The model says nothing of the address.
	p, problem := described(trial, id, "any", true)
	if problem != "" {
		return ""
	}
	p.key = key
	#partial switch p.way {
	case .Aws:
		// Its lists are another service's.
		return ""
	case .Vertex, .Watsonx, .Gitlab, .Sap:
		headers := make([dynamic]http.Header, context.temp_allocator)
		_, refusal := authorize(p, p.endpoint, "", &headers)
		return refusal.why if refusal.status >= 400 && refusal.status < 500 else ""
	}
	status, text := fetch_listing(p)
	switch status {
	case 200:
		keep_listing(id, text)
	case 401:
		return "it does not know that key"
	}
	return ""
}
