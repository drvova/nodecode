package gateway

import "../home"
import "../messages"
import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// The accounts of the providers, for a client that lets a person sign in. A key
// goes in here and never comes out again: only its name is told.

@(private)
list_logins :: proc(g: ^Gateway, only: string) -> Answer {
	h, problem := home.open(g.root)
	if problem != "" {
		return rejected("not_done", problem)
	}
	if !home.has_catalog() {
		// As for list_models: without it a machine knows no provider.
		if problem = home.fetch_catalog(); problem != "" {
			return rejected("not_done", problem)
		}
	}
	return logins_answer(h, only, "")
}

@(private)
logins_answer :: proc(h: home.Home, only, text: string) -> Answer {
	context.allocator = context.temp_allocator
	list :: proc(b: ^strings.Builder, name: string, words: []string) {
		wire.member(b, name)
		strings.write_byte(b, '[')
		for word in words {
			wire.comma(b)
			wire.quote(b, word)
		}
		strings.write_byte(b, ']')
	}
	b := strings.builder_make()
	wire.str_member(&b, "text", text)
	wire.str_member(&b, "only", only)
	wire.member(&b, "logins")
	strings.write_byte(&b, '[')
	for l in home.logins(h, only) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", l.id)
		wire.str_member(&b, "name", l.name)
		wire.raw_member(&b, "models", fmt.tprint(l.models))
		wire.str_member(&b, "from", l.from)
		wire.str_member(&b, "page", l.page)
		wire.raw_member(&b, "browser", "true" if l.browser else "false")
		wire.raw_member(&b, "in_use", "true" if l.in_use else "false")
		wire.str_member(&b, "key", l.key)
		wire.str_member(&b, "program", l.program)
		wire.str_member(&b, "mind", l.mind)
		wire.raw_member(&b, "there", "true" if l.there else "false")
		list(&b, "accounts", l.accounts)
		list(&b, "places", l.places)
		list(&b, "blanks", l.blanks)
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("logins", strings.to_string(b))
}

// change_login saves a key, puts another account to use, or forgets one, and
// answers with how all of them stand then.
@(private)
change_login :: proc(g: ^Gateway, kind: messages.Ask, command: wire.Value) -> Answer {
	h, problem := home.open(g.root)
	if problem != "" {
		return rejected("not_done", problem)
	}
	id, account := wire.str(command, "provider"), strings.trim_space(wire.str(command, "account"))
	known := home.logins(h, id) if id != "" else nil
	if len(known) == 0 {
		return rejected("unknown_provider", fmt.tprintf("there is no provider %q that a key can be saved for", id))
	}
	it := known[0]
	if it.program != "" {
		return rejected("not_done", fmt.tprintf("%s signs in through its own program, %s: nodecode-odin login %s", it.name, it.program, id))
	}
	said: string
	#partial switch kind {
	case .save_login:
		key := strings.trim_space(wire.str(command, "key"))
		if key == "" || (strings.contains_any(key, " \t\r\n") && !os.is_file(sys.from_home(key))) {
			return rejected("invalid_request", "a key is one word")
		}
		blanks := make([dynamic]home.Blank, context.temp_allocator)
		for name in it.blanks {
			value := strings.trim_space(wire.str(command, "vars", name))
			if value == "" {
				return rejected("invalid_request", fmt.tprintf("%s needs %s", it.name, name))
			}
			append(&blanks, home.Blank{name, value})
		}
		if why := home.refused_key(h, id, key, blanks[:]); why != "" {
			return rejected("refused_key", fmt.tprintf("%s: %s; nothing was saved", it.name, why))
		}
		problem = home.save_account(h, id, account, key, blanks[:])
		said = fmt.tprintf("%s is ready", it.name)
		if it.from != "" && (!strings.has_prefix(it.from, "$") || it.from == "$NODECODE_API_KEY") {
			said = fmt.tprintf("saved, but the key of %s comes first; take that out to use this one", it.from)
		}
	case .use_login:
		problem = home.use_account(h, id, account)
		said = fmt.tprintf("%s: %s from the next turn on", it.name, account)
	case .drop_login:
		problem = home.drop_account(h, id, account)
		said = fmt.tprintf("%s: %s is forgotten here; the key itself is still good", it.name, account)
		if problem == "" && len(it.accounts) > 1 && it.accounts[0] == account && it.in_use {
			said = fmt.tprintf("%s, and %s is in use", said, slice.last(it.accounts[:2]))
		}
	}
	if problem != "" {
		return rejected("not_done", problem)
	}
	home.keys_changed()
	if h, problem = home.open(g.root); problem != "" {
		return rejected("not_done", problem)
	}
	return logins_answer(h, "", said)
}
