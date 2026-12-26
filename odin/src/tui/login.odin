package tui

import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"

// Signing in: every provider in one list, the accounts of one, and the lines a
// key is typed into.

// The account's own service, which signs in with a browser.
@(private)
OWN_SERVICE :: "nodecode"
// What it calls the key of its free models. It comes and goes with the other.
@(private)
OWN_FREE :: "nodecode-free"

// Shown before anything is typed, with those there is a key for. The others are
// found by their names.
@(private)
FIRST_PROVIDERS := []string{OWN_SERVICE, "anthropic", "openai", "google", "openrouter", "deepseek", "groq", "mistral", "xai"}

// Key_Form is what is asked for to add an account, a line at a time: the blanks
// of the address, the key, and a name when there is an account already.
@(private)
Key_Form :: struct {
	provider, name, page: string,
	// What the key is, when it is more than a word to copy.
	about:                string,
	// Whether Enter on nothing signs in with a browser instead.
	browser:              bool,
	asks, got:            [dynamic]string,
}

@(private)
ASK_KEY :: "key"
@(private)
ASK_NAME :: "account"

@(private)
close_key_form :: proc(f: ^Key_Form) {
	delete(f.provider)
	delete(f.name)
	delete(f.page)
	delete(f.about)
	for list in ([][]string{f.asks[:], f.got[:]}) {
		for text in list {
			delete(text)
		}
	}
	delete(f.asks)
	delete(f.got)
	f^ = {}
}

// asking is what the line that is typed into is for.
@(private)
asking :: proc(d: ^Dialog) -> string {
	return d.form.asks[len(d.form.got)] if len(d.form.got) < len(d.form.asks) else ""
}

@(private)
key_look :: proc(d: ^Dialog) -> string {
	switch ask := asking(d); ask {
	case ASK_KEY:
		return "Paste the API key" if !d.form.browser else "Paste the API key, or press Enter to sign in"
	case ASK_NAME:
		return "Name this account, such as work"
	case "":
		return ""
	case:
		return fmt.tprintf("Type %s", ask)
	}
}

@(private)
open_accounts :: proc(app: ^App, provider: string) {
	// It may be the dialog's own.
	id, title := strings.clone(provider), strings.clone(provider)
	close_dialog(app)
	d := &app.dialog
	d.kind, d.loading = .Accounts, true
	d.id, d.title = id, title
	send(app, .Logins, "list_logins", {"provider", id})
}

@(private)
open_key_form :: proc(app: ^App, login: wire.Value, first: bool) {
	close_dialog(app)
	d := &app.dialog
	d.kind = .Key
	f := &d.form
	f.provider, f.name, f.page = strings.clone(wire.str(login, "id")), strings.clone(wire.str(login, "name")), strings.clone(wire.str(login, "page"))
	f.about, f.browser = strings.clone(wire.str(login, "key")), wire.at(login, "browser").(bool) or_else false
	for blank in wire.array(login, "blanks") {
		append(&f.asks, strings.clone(wire.str(blank)))
	}
	append(&f.asks, strings.clone(ASK_KEY))
	if !first {
		append(&f.asks, strings.clone(ASK_NAME))
	}
}

// take_key keeps the line that was typed, and sends them all after the last.
@(private)
take_key :: proc(app: ^App) {
	d := &app.dialog
	f := &d.form
	typed := strings.trim_space(said(&d.look))
	if typed == "" && !d.loading && f.browser && asking(d) == ASK_KEY {
		id := strings.clone(f.provider, context.temp_allocator)
		close_dialog(app)
		sign_in(app, id)
		return
	}
	if typed == "" || d.loading || len(f.got) == len(f.asks) {
		return
	}
	append(&f.got, strings.clone(typed))
	empty(&d.look)
	if len(f.got) < len(f.asks) {
		return
	}
	d.loading = true
	b := strings.builder_make(context.temp_allocator)
	key, account: string
	strings.write_string(&b, `"vars":{`)
	for ask, i in f.asks {
		switch ask {
		case ASK_KEY:
			key = f.got[i]
		case ASK_NAME:
			account = f.got[i]
		case:
			wire.str_member(&b, ask, f.got[i])
		}
	}
	strings.write_byte(&b, '}')
	send(app, .Login, "save_login", {"provider", f.provider}, {"account", account}, {"key", key}, raw = strings.to_string(b), text = f.provider)
}

// ask_key_again begins the form anew after a key was not taken.
@(private)
ask_key_again :: proc(app: ^App, provider: string) {
	d := &app.dialog
	if d.kind != .Key || d.form.provider != provider {
		return
	}
	d.loading = false
	for text in d.form.got {
		delete(text)
	}
	clear(&d.form.got)
}

// login_changed goes back to the list after an account was added or dropped, or
// with the first model still to be picked, on to those of the provider.
@(private)
login_changed :: proc(app: ^App, provider: string, response: wire.Value) {
	notice(app, wire.str(response, "text"))
	kind := app.dialog.kind
	if kind != .Key && kind != .Accounts {
		return
	}
	if kind == .Key && app.model == "" {
		open_dialog(app, .Models)
		set_text(&app.dialog.look, fmt.tprintf("%s/", provider))
		return
	}
	if kind == .Accounts {
		for login in wire.array(response, "logins") {
			if wire.str(login, "id") == provider && has_key(login) {
				fill_accounts(app, login)
				return
			}
		}
	}
	close_dialog(app)
	app.dialog.kind = .Login
	fill_dialog(app, .Logins, response)
}

@(private)
has_key :: proc(login: wire.Value) -> bool {
	return len(wire.array(login, "accounts")) > 0 || wire.str(login, "from") != ""
}

// answer_accounts has the accounts of the one provider that was asked for, or
// what makes the first of them.
@(private)
answer_accounts :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	only := wire.str(response, "only")
	if only == "" || app.dialog.id != only {
		return false
	}
	for login in wire.array(response, "logins") {
		if has_key(login) {
			fill_accounts(app, login)
		} else if wire.str(login, "program") != "" {
			sign_in_by_program(app, login)
		} else {
			open_key_form(app, login, true)
		}
		return true
	}
	close_dialog(app)
	notice(app, fmt.tprintf("no key can be saved for %s", only), bad = true)
	return true
}

@(private)
fill_logins :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
	if wire.str(response, "only") != "" {
		return false
	}
	stood := strings.clone(d.items[d.at].value if d.at < len(d.items) else "", context.temp_allocator)
	clear_items(d)
	own := false
	row :: proc(d: ^Dialog, login: wire.Value) {
		id, name := wire.str(login, "id"), wire.str(login, "name")
		if id == OWN_SERVICE {
			offer(d, id, "nodecode.ai", "signed in" if has_key(login) else "your account, in a browser", here = has_key(login))
			return
		}
		program := wire.str(login, "program")
		about := fmt.tprintf("its own program, %s", program) if program != "" else "in a browser, or with a key" if wire.at(login, "browser").(bool) or_else false else ""
		if accounts := wire.array(login, "accounts"); wire.str(login, "from") != "" {
			about = fmt.tprintf("%s%s", "" if program != "" else "key from ", wire.str(login, "from"))
		} else if len(accounts) == 1 {
			name_of_one := wire.str(accounts[0])
			// One that nobody gave a name.
			about = "1 account" if name_of_one == "default" else name_of_one
		} else if len(accounts) > 1 {
			about = fmt.tprintf("%s · %d accounts", wire.str(accounts[0]), len(accounts))
		}
		item := offer(d, id, name, about, here = has_key(login))
		item.there = wire.at(login, "there").(bool) or_else false
		if models := wire.integer(login, "models"); models > 0 {
			item.aside = fmt.aprintf("%d model%s", models, "" if models == 1 else "s")
		}
	}
	for login in wire.array(response, "logins") {
		own |= wire.str(login, "id") == OWN_SERVICE
		if wire.str(login, "id") != OWN_FREE {
			row(d, login)
		}
	}
	if !own {
		offer(d, OWN_SERVICE, "nodecode.ai", "your account, in a browser")
	}
	delete(d.beside)
	ready := 0
	for &item in d.items {
		ready += int(item.here)
		item.group = strings.clone("Ready" if item.here else "Add one")
	}
	d.beside = fmt.aprintf("%d ready", ready)
	// Those there is a key for, those whose program is here, those most know, the
	// rest. The account's own service leads its half: Enter on what comes first
	// is not to start another vendor's program.
	slice.stable_sort_by(d.items[:], proc(a, b: Item) -> bool {
		place :: proc(item: Item) -> int {
			if item.here {
				return 0 if item.value == OWN_SERVICE else 1
			}
			if item.value == OWN_SERVICE {
				return 2
			}
			if item.there {
				return 3
			}
			at, first := slice.linear_search(FIRST_PROVIDERS, item.value)
			return 4 + (at if first else len(FIRST_PROVIDERS))
		}
		return place(a) < place(b)
	})
	d.at = 0
	for n, i in fitting(d) {
		if d.items[n].value == stood {
			d.at = i
		}
	}
	return true
}

// arrange_logins hides those that few know until they are looked for.
@(private)
arrange_logins :: proc(d: ^Dialog, found: ^[dynamic]int, words: []string) {
	if len(words) > 0 {
		rank_menu(d, found[:], words[0])
		return
	}
	for at := len(found) - 1; at >= 0; at -= 1 {
		if item := d.items[found[at]]; !item.here && !item.there && !slice.contains(FIRST_PROVIDERS, item.value) {
			ordered_remove(found, at)
		}
	}
}

// Those that are looked for come by how well they fit.
@(private)
logins_heading :: proc(d: ^Dialog, item: Item) -> string {
	return item.group if len(sought_words(d)) == 0 else ""
}

@(private)
logins_look :: proc(d: ^Dialog) -> string {
	return fmt.tprintf("Search all %d providers", len(d.items)) if len(d.items) > 0 else DIALOGS[.Login].look
}

@(private)
choose_login :: proc(app: ^App) {
	if item := stood_item(&app.dialog); item != nil && item.value != OWN_SERVICE {
		open_accounts(app, item.value)
	} else if item != nil {
		close_dialog(app)
		sign_in(app)
	}
}

@(private)
back_to_logins :: proc(app: ^App) {
	open_dialog(app, .Login)
}

// fill_accounts has an account's name as its row's value; the others have none.
@(private)
fill_accounts :: proc(app: ^App, login: wire.Value) {
	d := &app.dialog
	d.loading = false
	keep(&d.title, wire.str(login, "name"))
	clear_items(d)
	in_use := wire.at(login, "in_use").(bool) or_else false
	if from := wire.str(login, "from"); from != "" {
		offer(d, "", from, "in use; it is changed there, not here", here = true).still = true
	}
	if wire.str(login, "program") != "" {
		offer(d, SIGN_IN_AGAIN, "+ Sign in again", "")
		keep(&d.beside, wire.str(login, "page"))
		d.at = 1
		return
	}
	places := wire.array(login, "places")
	for account, i in wire.array(login, "accounts") {
		now := i == 0 && in_use
		offer(d, wire.str(account), wire.str(account), wire.str(places[i]) if i < len(places) else "", here = now).aside = strings.clone("in use" if now else "")
	}
	offer(d, "", "+ Add an account", "")
	keep(&d.beside, wire.str(login, "page"))
	d.at = 0
	stand_on_here(d)
}

// The value of the row that has a program sign in; no account's name begins so.
@(private)
SIGN_IN_AGAIN :: "\x00again"

// sign_in_by_program leaves the terminal to a vendor's own program, if it is there.
@(private)
sign_in_by_program :: proc(app: ^App, login: wire.Value) {
	id, how := wire.str(login, "id"), wire.str(login, "mind")
	there := wire.at(login, "there").(bool) or_else false
	close_dialog(app)
	if there {
		sign_in(app, id)
	} else {
		notice(app, how, bad = true)
	}
}

@(private)
stood_account :: proc(d: ^Dialog) -> (name: string, ok: bool) {
	if d.at >= len(d.items) || d.items[d.at].value == "" || d.items[d.at].value == SIGN_IN_AGAIN {
		return
	}
	return d.items[d.at].value, true
}

@(private)
choose_account :: proc(app: ^App) {
	d := &app.dialog
	if d.at < len(d.items) && d.items[d.at].value == SIGN_IN_AGAIN {
		id := strings.clone(d.id, context.temp_allocator)
		close_dialog(app)
		sign_in(app, id)
	} else if name, is_account := stood_account(d); is_account {
		if !d.items[d.at].here {
			send(app, .Login, "use_login", {"provider", d.id}, {"account", name}, text = d.id)
		}
	} else if d.at < len(d.items) && !d.items[d.at].still {
		send(app, .Add_Login, "list_logins", {"provider", d.id})
	}
}

// drop_account forgets the account stood on, at the second press.
@(private)
drop_account :: proc(app: ^App) {
	d := &app.dialog
	name, is_account := stood_account(d)
	if !is_account {
		return
	}
	if d.detail != name {
		keep(&d.detail, name)
		return
	}
	keep(&d.detail, "")
	send(app, .Login, "drop_login", {"provider", d.id}, {"account", name}, text = d.id)
}

@(private)
accounts_title :: proc(app: ^App) -> string {
	return fmt.tprintf("Accounts · %s", app.dialog.title)
}

@(private)
accounts_key :: proc(app: ^App, key: Key) -> bool {
	if is_forget(key) {
		drop_account(app)
	}
	return true
}

@(private)
accounts_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	_, on := stood_account(&app.dialog)
	if on {
		append(hints, hint(FORGET, "forget"))
	}
	append(hints, hint({code = .Enter}, "use it" if on else "add"))
}

@(private)
told_accounts :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	d, p := &app.dialog, &app.palette
	told := make([dynamic]Line)
	if name, on := stood_account(d); on && d.detail == name {
		append(&told, ..wrap(one(fmt.tprintf("Press Ctrl+X again to forget %s here. The key itself stays good.", name), {fg = p[.Danger].fg}), width))
	} else if d.beside != "" {
		append(&told, ..wrap(one(fmt.tprintf("About its models and keys: %s", d.beside), {fg = p[.Muted].fg}), width))
	}
	if roomy && len(told) > 0 {
		append(&told, Line{})
	}
	return told[:min(len(told), max(rows, 0))]
}

@(private)
key_title :: proc(app: ^App) -> string {
	return fmt.tprintf("Add a key · %s", app.dialog.form.name)
}

@(private)
key_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	f := &app.dialog.form
	append(hints, hint({code = .Enter}, "save" if len(f.got) + 1 >= len(f.asks) else "next"))
}

// back_from_key goes to the accounts, if there are any.
@(private)
back_from_key :: proc(app: ^App) {
	if f := &app.dialog.form; slice.contains(f.asks[:], ASK_NAME) {
		open_accounts(app, f.provider)
	} else {
		open_dialog(app, .Login)
	}
}

@(private)
told_key :: proc(app: ^App, width, rows: int, _: bool) -> []Line {
	d, p := &app.dialog, &app.palette
	f := &d.form
	told := make([dynamic]Line)
	muted := Style{fg = p[.Muted].fg}
	if d.loading {
		append(&told, ..wrap(one(fmt.tprintf("Asking %s whether it knows the key…", f.name), muted), width))
	} else {
		if len(f.asks) > 1 {
			append(&told, ..wrap(one(fmt.tprintf("%d of %d", len(f.got) + 1, len(f.asks)), muted), width))
		}
		if asking(d) == ASK_KEY {
			if f.about != "" {
				append(&told, ..wrap(one(fmt.tprintf("It is %s.", f.about), {fg = p[.Foreground].fg}), width))
			}
			if f.page != "" {
				append(&told, ..wrap(one(fmt.tprintf("About its models and keys: %s", f.page), muted), width))
			}
			append(&told, ..wrap(one("It is kept in auth.json, for your eyes alone, and is not shown again.", muted), width))
		}
	}
	return told[:min(len(told), max(rows, 0))]
}
