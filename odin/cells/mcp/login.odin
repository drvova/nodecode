package mcp

import "base:runtime"
import "core:crypto"
import "core:fmt"
import "core:mem/virtual"
import "core:net"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:programs"
import "nodecode:sys"

// Sign_In is one that waits for a person: for their browser to come to a
// listener of this machine, or for the address it landed on, when the browser
// was on another.
Sign_In :: struct {
	server:                                   ^Server,
	// The texts of a sign-in are in it.
	arena:                                    virtual.Arena,
	// Fixed.
	key, redirect, state, verifier, scope:    string,
	client:                                   Client,
	authority:                                Authority,
	listener:                                 net.TCP_Socket,

	// The rest is guarded by lock, as is the arena from here on.
	landed:                                   Landed,
	outcome:                                  string,
	has_landed, over, succeeded:              bool,
	holders:                                  int,
}

// Landed is what the browser brought back.
Landed :: struct {
	code, iss, refusal: string,
}

// landing reads an address that a browser came to after a sign-in, which must
// be the one that was waited for.
landing :: proc(address, redirect, state: string) -> (l: Landed, problem: Maybe(string)) {
	text := strings.trim(address, " <>\r\n\t")
	if !strings.contains(text, "://") {
		text = fmt.tprintf("http://%s", text)
	}
	a, ok := address_of(text)
	wanted, _ := address_of(redirect)
	if !ok || a.secure || !is_here(a.host) || a.port != wanted.port || a.path != wanted.path {
		return {}, fmt.tprintf("that is not the address the sign-in waits for, %s?code=...", redirect)
	}
	if parameter(a.query, "state") != state {
		return {}, "that address belongs to another sign-in"
	}
	l = {code = parameter(a.query, "code"), iss = parameter(a.query, "iss")}
	if refused := parameter(a.query, "error"); refused != "" {
		about := parameter(a.query, "error_description")
		l.refusal = one_line(about if about != "" else refused)
	}
	if l.code == "" && l.refusal == "" {
		return {}, "that address has no code"
	}
	return
}

note_challenge :: proc(s: ^Server, c: Challenge) {
	delete(s.challenge.metadata, runtime.heap_allocator())
	delete(s.challenge.scope, runtime.heap_allocator())
	s.challenge = {strings.clone(c.metadata, runtime.heap_allocator()), strings.clone(c.scope, runtime.heap_allocator()), c.more}
}

login :: proc(name, address: string) -> string {
	s: ^Server
	{
		sync.guard(&lock)
		problem: Maybe(string)
		if s, problem = find_server(name); problem != nil {
			return problem.?
		}
		if is_held(s) {
			return line_of(s)
		}
	}
	switch {
	case !s.spec.is_http:
		return login_program(s, address)
	case s.spec.oauth.off:
		return fmt.tprintf("%s has oauth: false in its entry, so there is no sign-in", name)
	case !signs_in(s.spec):
		return fmt.tprintf("%s has an authorization header in its entry, so there is no sign-in", name)
	case address != "":
		return paste(s, address)
	}
	forsake(s)
	kept, _, problem := stored(key_of(s.spec))
	if problem != nil {
		return problem.?
	}
	challenge: Challenge
	{
		sync.guard(&lock)
		challenge = {strings.clone(s.challenge.metadata, context.temp_allocator), strings.clone(s.challenge.scope, context.temp_allocator), s.challenge.more}
	}
	if kept.tokens.refresh != "" && !challenge.more {
		if renewed, _ := renew_token(s.spec, kept.tokens.access); renewed {
			sync.lock(&lock)
			begin(s)
			sync.unlock(&lock)
			return fmt.tprintf("the sign-in of before still holds. %s", settled(name))
		}
	}
	f: ^Sign_In
	page: string
	if f, page, problem = prepare(s, kept, challenge); problem != nil {
		return fmt.tprintf("%s cannot be signed in to: %s", name, problem.?)
	}
	redirect := strings.clone(f.redirect, context.temp_allocator)
	{
		sync.guard(&lock)
		f.holders = 2
		s.sign_in = f
	}
	spawn(f, finish)
	opened := show_page(page)
	return fmt.tprintf(
		"%s to sign in to %s:\n%s\nIt waits 10 minutes at %s. From a browser on another machine, /mcp login %s ADDRESS takes the address it landed on.",
		"A browser opens this address" if opened else "Open this address",
		name,
		page,
		redirect,
		name,
	)
}

// prepare finds out where to sign in and as whom, and listens for the answer.
@(private = "file")
prepare :: proc(s: ^Server, kept: Kept, challenge: Challenge) -> (f: ^Sign_In, page: string, problem: Maybe(string)) {
	authority := discover(s.spec, challenge.metadata) or_return
	// The address goes to what opens pages, which starts files as well.
	if !is_web(authority.authorize) {
		return nil, "", "it names no address to sign in at"
	}
	scope := joined(s.spec.oauth.scope, kept.tokens.scope if challenge.more else "", challenge.scope)
	if scope == "" {
		scope = joined(..authority.scopes)
	}
	port := s.spec.oauth.port
	if port == 0 && kept.client.via == "registered" && len(kept.client.redirects) > 0 {
		// The registration holds for this one.
		before, _ := address_of(kept.client.redirects[0])
		port = before.port
	}
	listener, err := net.listen_tcp({net.IP4_Loopback, port}, 8)
	if err != nil && port != 0 && s.spec.oauth.port == 0 {
		listener, err = net.listen_tcp({net.IP4_Loopback, 0}, 8)
	}
	if err != nil {
		return nil, "", fmt.tprintf("the port %d of this machine cannot be listened on: %v", port, err)
	}
	defer if problem != nil {
		net.close(listener)
	}
	bound, _ := net.bound_endpoint(listener)
	net.set_blocking(listener, false)
	redirect := fmt.tprintf("http://127.0.0.1:%d/callback", bound.port)
	client := choose_client(s.spec, authority, kept.client, redirect, scope) or_return
	if client.via == "registered" && client.id != kept.client.id {
		// Now, so that another attempt does not register one more.
		store(key_of(s.spec), Kept{client = client, authority = authority}) or_return
	}
	random: [32]byte
	crypto.rand_bytes(random[:])

	f = new(Sign_In, runtime.heap_allocator())
	context.allocator = virtual.arena_allocator(&f.arena)
	f.server, f.listener = s, listener
	f.key, f.redirect, f.scope = strings.clone(key_of(s.spec)), strings.clone(redirect), strings.clone(scope)
	f.state, f.verifier = strings.clone(nonce()), strings.clone(url_base64(random[:]))
	f.client = client
	for text in ([]^string{&f.client.id, &f.client.secret, &f.client.auth, &f.client.via}) {
		text^ = strings.clone(text^)
	}
	f.client.redirects = cloned(client.redirects)
	f.authority = authority
	for text in ([]^string{&f.authority.issuer, &f.authority.authorize, &f.authority.token, &f.authority.register, &f.authority.revoke, &f.authority.resource}) {
		text^ = strings.clone(text^)
	}
	f.authority.scopes, f.authority.auth_methods = cloned(authority.scopes), cloned(authority.auth_methods)
	query := form(
		{
			{"response_type", "code"},
			{"client_id", client.id},
			{"code_challenge", url_base64(digest(f.verifier))},
			{"code_challenge_method", "S256"},
			{"redirect_uri", redirect},
			{"state", f.state},
			{"scope", scope},
			{"prompt", "consent" if has(strings.fields(scope, context.temp_allocator), "offline_access") else ""},
			{"resource", authority.resource},
		},
	)
	return f, fmt.tprintf("%s%s%s", authority.authorize, "&" if strings.contains(authority.authorize, "?") else "?", query), nil
}

@(private = "file")
cloned :: proc(list: []string) -> []string {
	copy := make([]string, len(list))
	for each, i in list {
		copy[i] = strings.clone(each)
	}
	return copy
}

// joined is all the words of some scopes, each once.
joined :: proc(scopes: ..string) -> string {
	words := make([dynamic]string, context.temp_allocator)
	for scope in scopes {
		for word in strings.fields(scope, context.temp_allocator) {
			if !has(words[:], word) {
				append(&words, word)
			}
		}
	}
	return strings.join(words[:], " ", context.temp_allocator)
}

// forsake ends a sign-in that waits.
forsake :: proc(s: ^Server) {
	sync.guard(&lock)
	s.sign_in = nil
	sync.cond_broadcast(&changed)
}

// release is for who held a sign-in. The caller holds the lock.
@(private = "file")
release :: proc(f: ^Sign_In) {
	f.holders -= 1
	if f.holders == 0 {
		virtual.arena_destroy(&f.arena)
		free(f, runtime.heap_allocator())
	}
}

// finish waits for the browser, and turns its code into tokens.
@(private = "file")
finish :: proc(data: rawptr) {
	f := (^Sign_In)(data)
	s := f.server
	until := time.tick_add(time.tick_now(), SIGN_IN_WAIT)
	problem: Maybe(string)
	for {
		free_all(context.temp_allocator)
		{
			sync.guard(&lock)
			if f.has_landed || is_given_up(f) {
				break
			}
		}
		if left_until(until) <= 0 {
			problem = "nobody came back from the browser within 10 minutes"
			break
		}
		if visitor, _, err := net.accept_tcp(f.listener); err == nil {
			receive(f, visitor)
			net.close(visitor)
			continue
		}
		sync.guard(&lock)
		pause(50 * time.Millisecond)
	}
	net.close(f.listener)
	if problem == nil {
		problem = exchange(f)
	}
	name, given_up := s.spec.name, false
	{
		sync.guard(&lock)
		context.allocator = virtual.arena_allocator(&f.arena)
		given_up = is_given_up(f)
		f.over, f.succeeded = true, problem == nil
		f.outcome = strings.clone(problem.? or_else "")
		if !given_up {
			s.sign_in = nil
			if problem == nil {
				note_challenge(s, {})
				begin(s)
			}
		}
		sync.cond_broadcast(&changed)
		// This thread's, and that of the server.
		release(f)
		release(f)
	}
	if given_up {
		return
	}
	if problem != nil {
		nc.notice(fmt.tprintf("mcp: the sign-in to %s failed: %s", name, problem.?), .Warning)
	} else {
		nc.notice(fmt.tprintf("mcp: signed in to %s", name))
	}
}

// is_given_up says whether another login, a logout or an off came first. The
// caller holds the lock.
@(private = "file")
is_given_up :: proc(f: ^Sign_In) -> bool {
	return f.server.sign_in != f || f.server.state == .Off || cell.ending()
}

@(private = "file")
exchange :: proc(f: ^Sign_In) -> (problem: Maybe(string)) {
	l: Landed
	{
		sync.guard(&lock)
		if is_given_up(f) {
			return "it was given up"
		}
		l = f.landed
	}
	if l.refusal != "" {
		return fmt.tprintf("it was refused: %s", l.refusal)
	}
	// A code of another server is never sent to this one.
	if (l.iss != "" || f.authority.names_itself) && (!f.authority.known || l.iss != f.authority.issuer) {
		return "the answer came from somebody else than who was asked"
	}
	answer, _ := ask_token(f.authority, f.client, {{"grant_type", "authorization_code"}, {"code", l.code}, {"code_verifier", f.verifier}, {"redirect_uri", f.redirect}}) or_return
	{
		sync.guard(&lock)
		if is_given_up(f) {
			return "it was given up"
		}
	}
	client := f.client
	if client.via == "config" {
		client.secret = ""
	}
	return store(f.key, Kept{client, f.authority, tokens_of(answer, {scope = f.scope}, time.to_unix_seconds(time.now()))})
}

// land has a sign-in go on with what came back. The caller holds the lock.
@(private = "file")
land :: proc(f: ^Sign_In, l: Landed) {
	if f.has_landed {
		return
	}
	context.allocator = virtual.arena_allocator(&f.arena)
	f.landed = {strings.clone(l.code), strings.clone(l.iss), strings.clone(l.refusal)}
	f.has_landed = true
	sync.cond_broadcast(&changed)
}

// receive answers one request of a browser.
@(private = "file")
receive :: proc(f: ^Sign_In, visitor: net.TCP_Socket) {
	net.set_blocking(visitor, true)
	net.set_option(visitor, .Receive_Timeout, 2 * time.Second)
	net.set_option(visitor, .Send_Timeout, 2 * time.Second)
	until := time.tick_add(time.tick_now(), 5 * time.Second)
	head := make([dynamic]byte, context.temp_allocator)
	chunk: [4096]byte
	for !strings.contains(string(head[:]), "\r\n\r\n") {
		n, err := net.recv_tcp(visitor, chunk[:])
		if err != nil || n == 0 || len(head) > 64 * 1024 || left_until(until) <= 0 {
			return
		}
		append(&head, ..chunk[:n])
	}
	line, _, _ := strings.partition(string(head[:]), "\r\n")
	words := strings.fields(line, context.temp_allocator)
	origin := origin_of(f.redirect)
	l, problem := landing(fmt.tprintf("%s%s", origin, words[1] if len(words) > 1 else "/"), f.redirect, f.state)
	status, text := "200 OK", "Nodecode has the answer and goes on. This page can be closed."
	if problem != nil {
		status, text = "400 Bad Request", "This is not the answer Nodecode waits for."
	} else {
		if l.refusal != "" {
			text = "The sign-in was refused. This page can be closed."
		}
		sync.guard(&lock)
		land(f, l)
	}
	page := fmt.tprintf("<!doctype html><meta charset=utf-8><title>Nodecode</title><p>%s</p>", text)
	reply := fmt.tprintf("HTTP/1.1 %s\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s", status, len(page), page)
	net.send_tcp(visitor, transmute([]byte)reply)
}

@(private = "file")
paste :: proc(s: ^Server, address: string) -> string {
	name := s.spec.name
	until := time.tick_add(time.tick_now(), 20 * time.Second)
	{
		sync.guard(&lock)
		f := s.sign_in
		if f == nil {
			return fmt.tprintf("no sign-in to %s waits; /mcp login %s begins one", name, name)
		}
		l, problem := landing(address, f.redirect, f.state)
		if problem != nil {
			return problem.?
		}
		f.holders += 1
		defer release(f)
		land(f, l)
		for !f.over && left_until(until) > 0 {
			pause(left_until(until))
		}
		if !f.over {
			return fmt.tprintf("the sign-in to %s goes on; a notice tells how it ends", name)
		}
		if !f.succeeded {
			return fmt.tprintf("the sign-in to %s failed: %s", name, f.outcome)
		}
	}
	return fmt.tprintf("signed in. %s", settled(name))
}

logout :: proc(name: string) -> string {
	s: ^Server
	{
		sync.guard(&lock)
		problem: Maybe(string)
		if s, problem = find_server(name); problem != nil {
			return problem.?
		}
	}
	if !signs_in(s.spec) {
		return fmt.tprintf("%s has no sign-in of nodecode's", name)
	}
	forsake(s)
	key := key_of(s.spec)
	kept, found, problem := stored(key)
	if problem != nil {
		return problem.?
	}
	if !found {
		return fmt.tprintf("%s is not signed in to", name)
	}
	revoke(s.spec, kept)
	if problem = forget(key); problem != nil {
		return problem.?
	}
	sync.guard(&lock)
	if s.state != .Off {
		fail(s, needs_sign_in(name, nil))
	}
	return fmt.tprintf("signed out of %s", name)
}

// login_program is for a program that signs in by itself, as mcp-remote does,
// and listens for the browser where it runs.
@(private = "file")
login_program :: proc(s: ^Server, address: string) -> string {
	name := s.spec.name
	page, redirect: string
	for again in ([2]bool{false, true}) {
		{
			sync.guard(&lock)
			if s.connection != nil {
				page = strings.clone(s.connection.asked.url, context.temp_allocator)
				redirect = strings.clone(s.connection.asked.redirect, context.temp_allocator)
			}
			if page == "" && address == "" && !again && s.state != .Connecting {
				begin(s)
			}
		}
		if page != "" || address != "" {
			break
		}
		if !again {
			settled(name)
		}
	}
	if page == "" {
		sync.guard(&lock)
		return fmt.tprintf("%s asks for no sign-in. %s", name, line_of(s))
	}
	if address == "" {
		opened := show_page(page)
		return fmt.tprintf(
			"%s to sign in to %s:\n%s\nIts program waits at %s. From a browser on another machine, /mcp login %s ADDRESS takes the address it landed on.",
			"A browser opens this address" if opened else "Open this address",
			name,
			page,
			redirect if redirect != "" else "an address of its own",
			name,
		)
	}
	a, _ := address_of(page)
	if _, problem := landing(address, redirect, parameter(a.query, "state")); problem != nil {
		return problem.?
	}
	text := strings.trim(address, " <>\r\n\t")
	landed, _ := address_of(text if strings.contains(text, "://") else fmt.tprintf("http://%s", text))
	r, is_late := fetch(fmt.tprintf("http://127.0.0.1:%d%s?%s", landed.port, landed.path, landed.query), "GET", nil, "", time.tick_add(time.tick_now(), 20 * time.Second))
	if is_late || r.status == 0 || r.status >= 400 {
		return fmt.tprintf("the program of %s did not take it: %s", name, r.failure if r.status == 0 else fmt.tprintf("HTTP %d", r.status))
	}
	return fmt.tprintf("the program of %s has it. %s", name, settled(name))
}

// show_page hands an address to a browser, where there is one to see.
@(private)
show_page :: proc(url: string) -> bool {
	argv := page_opener(url)
	nowhere := sys.nowhere()
	defer sys.close(nowhere)
	return len(argv) > 0 && programs.detach(argv, ".", nowhere, nowhere, nowhere)
}
