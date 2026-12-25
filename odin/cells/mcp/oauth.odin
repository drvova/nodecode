// Ported from pi (https://github.com/earendil-works/pi, MIT) by way of
// Nodecode's cell nodecode-mcp (MIT): packages/coding-agent/src/extensions/mcp
// and packages/mcp/src/oauth, which pi adapted from the MCP TypeScript SDK's
// src/client/auth.ts.
package mcp

import "core:encoding/base64"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// The client's half of the MCP authorization spec. A server that wants a
// sign-in answers 401 and names a document (RFC 9728) that names who signs in
// for it, whose own metadata (RFC 8414, or OpenID's) has the addresses. The
// client is the one of the config, or this program's public document, or one
// registered there and then (RFC 7591). What follows is the authorization code
// grant with PKCE and a redirect to this machine (login.odin). Tokens go with
// each request, and are renewed before they expire and after a 401.
//
// No connection opens a browser by itself: it says that /mcp login is needed.
// Tokens, codes and secrets are in no message.

// Its address is the client's id with a server that reads such a document.
CLIENT_DOCUMENT :: "https://nodecode.ai/oauth/client.json"
// For each request to who signs in, so that one that says nothing holds a call
// only so long.
OAUTH_WAIT :: 15 * time.Second
// A token this near its end is renewed before it is sent.
RENEWED_AHEAD :: 30

// Kept is what is stored of a server's sign-in.
Kept :: struct {
	client:    Client,
	authority: Authority,
	tokens:    Tokens,
}

Client :: struct {
	id, secret, auth: string,
	// registered, document or config; one of the config has no secret here.
	via:              string,
	redirects:        []string,
}

// Authority is who signs in for a server.
Authority :: struct {
	issuer, authorize, token, register, revoke: string,
	// What a token is asked for, as RFC 8707 has it.
	resource:                                   string,
	scopes, auth_methods:                       []string,
	// It published metadata. Without it the addresses are those of 2025-03-26.
	known:                                      bool,
	takes_documents, names_itself:              bool,
}

Tokens :: struct {
	access, refresh, scope: string,
	// Seconds since 1970; 0 when it did not say.
	issued, expires:        i64,
}

Verdict :: enum {
	// The server asked for no OAuth, so its status stands.
	Not_Ours,
	Try_Again,
	Sign_In,
}

// Challenge is what a server asked for with a refusal.
Challenge :: struct {
	metadata, scope: string,
	// It wants more than the token allows, which no renewal brings.
	more:            bool,
}

signs_in :: proc(s: Spec) -> bool {
	for h in s.headers {
		if strings.equal_fold(h.name, "authorization") {
			return false
		}
	}
	return s.is_http && !s.oauth.off
}

needs_sign_in :: proc(name: string, why: Maybe(string)) -> string {
	return fmt.tprintf("%s needs a sign-in: the operator runs /mcp login %s%s", name, name, fmt.tprintf(" (%s)", why.?) if why != nil else "")
}

// The store: one file of the account's own, with a member for each server.

@(private = "file")
storing: sync.Mutex
// Held through a renewal: a server that changes refresh tokens takes the whole
// sign-in back when an old one is used twice.
@(private = "file")
renewing: sync.Mutex

@(private = "file")
store_file :: proc() -> string {
	return fmt.tprintf("%s/oauth.json", folder)
}

// key_of has the address too: a name can be given to another server.
key_of :: proc(s: Spec) -> string {
	url, _, _ := strings.partition(s.url, "#")
	return fmt.tprintf("%s|%s", s.name, url)
}

@(private = "file")
read_store :: proc() -> (store: map[string]Kept, problem: Maybe(string)) {
	context.allocator = context.temp_allocator
	data, err := os.read_entire_file(store_file(), context.temp_allocator)
	if err == .Not_Exist {
		return
	}
	// It has other sign-ins, so one that cannot be read is never written over.
	if err != nil || json.unmarshal(data, &store) != nil {
		return nil, fmt.tprintf("%s cannot be read; move it aside to sign in again", store_file())
	}
	return
}

@(private = "file")
write_store :: proc(store: map[string]Kept) -> (problem: Maybe(string)) {
	data, err := json.marshal(store, allocator = context.temp_allocator)
	if err == nil && write_private(store_file(), string(data)) == nil {
		return nil
	}
	return fmt.tprintf("%s cannot be written", store_file())
}

stored :: proc(key: string) -> (kept: Kept, found: bool, problem: Maybe(string)) {
	sync.guard(&storing)
	store := read_store() or_return
	kept, found = store[key]
	return
}

store :: proc(key: string, kept: Kept) -> (problem: Maybe(string)) {
	context.allocator = context.temp_allocator
	sync.guard(&storing)
	all := read_store() or_return
	all[key] = kept
	return write_store(all)
}

forget :: proc(key: string) -> (problem: Maybe(string)) {
	sync.guard(&storing)
	all := read_store() or_return
	delete_key(&all, key)
	return write_store(all)
}

// Tokens on a connection.

token_for :: proc(c: ^Connection, until: time.Tick) -> string {
	spec := c.owner.spec
	kept, _, _ := stored(key_of(spec))
	if kept.tokens.refresh != "" && expires_soon(kept.tokens, time.to_unix_seconds(time.now())) {
		// Should that fail, the server's own answer to the old one decides.
		renewed, _ := renew_token(spec, kept.tokens.access)
		if renewed {
			kept, _, _ = stored(key_of(spec))
		}
	}
	return kept.tokens.access
}

// kept_token is the token as it is, for a last word on the way out.
kept_token :: proc(c: ^Connection) -> string {
	kept, _, _ := stored(key_of(c.owner.spec))
	return kept.tokens.access
}

expires_soon :: proc(t: Tokens, now: i64) -> bool {
	if t.expires == 0 {
		return false
	}
	return t.expires - min(RENEWED_AHEAD, (t.expires - t.issued) / 2) <= now
}

// unauthorized says what follows from a 401 or a 403 to a request that was sent
// with a token, or with none.
unauthorized :: proc(c: ^Connection, token, header: string, status: int, until: time.Tick, why: ^string) -> Verdict {
	s := c.owner
	challenge, is_challenge := read_challenge(header)
	if is_challenge {
		sync.guard(&lock)
		note_challenge(s, challenge)
	}
	if challenge.more {
		why^ = needs_sign_in(s.spec.name, "the server asks for a wider permission")
		return .Sign_In
	}
	if status != 401 {
		return .Not_Ours
	}
	if !is_challenge && token == "" {
		if _, found, _ := stored(key_of(s.spec)); !found {
			return .Not_Ours
		}
	}
	renewed, problem := renew_token(s.spec, token)
	if renewed {
		return .Try_Again
	}
	why^ = needs_sign_in(s.spec.name, problem)
	return .Sign_In
}

// renew_token gets another token in the place of one that is old or was
// refused. It is true too when somebody else did meanwhile.
renew_token :: proc(s: Spec, stale: string) -> (renewed: bool, why: Maybe(string)) {
	sync.guard(&renewing)
	key := key_of(s)
	kept, _ := stored(key) or_return
	switch {
	case kept.tokens.access != "" && kept.tokens.access != stale:
		return true, nil
	case kept.tokens.refresh == "":
		return false, "its token cannot be renewed" if kept.tokens.access != "" else nil
	}
	client := kept.client
	if s.oauth.client_id != "" {
		client = configured_client(s) or_return
	}
	answer, code, problem := ask_token(kept.authority, client, {{"grant_type", "refresh_token"}, {"refresh_token", kept.tokens.refresh}})
	if problem != nil {
		switch code {
		case "invalid_grant", "invalid_client", "unauthorized_client":
			// It will never do again.
			kept.tokens = {}
			_ = store(key, kept)
		}
		return false, fmt.tprintf("its token was not renewed: %s", problem.?)
	}
	kept.tokens = tokens_of(answer, kept.tokens, time.to_unix_seconds(time.now()))
	store(key, kept) or_return
	return true, nil
}

// tokens_of reads an answer with tokens. One that names no refresh token, or no
// scope, leaves those that were.
tokens_of :: proc(answer: wire.Value, before: Tokens, now: i64) -> (t: Tokens) {
	t = before
	t.access, t.issued, t.expires = wire.str(answer, "access_token"), 0, 0
	if refresh := wire.str(answer, "refresh_token"); refresh != "" {
		t.refresh = refresh
	}
	if scope := wire.str(answer, "scope"); scope != "" {
		t.scope = scope
	}
	seconds := wire.integer(answer, "expires_in")
	if seconds > 0 {
		t.issued, t.expires = now, now + i64(seconds)
	}
	return
}

// read_challenge takes a WWW-Authenticate header apart. false for another
// scheme than OAuth's.
read_challenge :: proc(header: string) -> (c: Challenge, ok: bool) {
	scheme, _, rest := strings.partition(strings.trim_space(header), " ")
	if !strings.equal_fold(scheme, "bearer") && !strings.equal_fold(scheme, "dpop") {
		return
	}
	for rest != "" {
		name, mark, after := strings.partition(rest, "=")
		if mark == "" {
			break
		}
		name = name[strings.last_index_any(name, ", \t") + 1:]
		value: string
		if strings.has_prefix(after, `"`) {
			value, _, rest = strings.partition(after[1:], `"`)
		} else {
			end := strings.index_any(after, ", \t")
			value = after if end < 0 else after[:end]
			rest = "" if end < 0 else after[end:]
		}
		switch strings.to_lower(name, context.temp_allocator) {
		case "resource_metadata":
			c.metadata = value if is_web(value) else ""
		case "scope":
			c.scope = value
		case "error":
			c.more = value == "insufficient_scope"
		}
	}
	return c, true
}

// Requests to who signs in.

oauth_fetch :: proc(url, method: string, headers: []nc.Header, body: string, most := OAUTH_WAIT) -> (value: wire.Value, status: int, problem: Maybe(string)) {
	started := time.tick_now()
	r, is_late := fetch(url, method, headers, body, time.tick_add(started, most))
	if is_late || r.status == 0 {
		return nil, 0, fmt.tprintf("%s could not be reached: %s", shown(url), r.failure)
	}
	value, _ = wire.parse(r.body, allocator = context.temp_allocator)
	return value, r.status, nil
}

@(private = "file")
document :: proc(url: string) -> (value: wire.Value, status: int, problem: Maybe(string)) {
	value, status = oauth_fetch(url, "GET", {{"accept", "application/json"}, {"mcp-protocol-version", PROTOCOL}}, "") or_return
	if status < 200 || status > 299 || !wire.is_object(value) {
		value = nil
	}
	return
}

// elsewhere says whether a status means that a document is not at this address,
// but may be at the next.
@(private = "file")
elsewhere :: proc(status: int) -> bool {
	return status >= 400 && status < 500 || status == 502
}

// discover finds who signs in for a server.
discover :: proc(s: Spec, named: string) -> (a: Authority, problem: Maybe(string)) {
	origin := origin_of(s.url)
	path := strings.trim_right(path_of(s.url), "/")
	about: wire.Value
	places := []string {
		fmt.tprintf("%s/.well-known/oauth-protected-resource%s", origin, path),
		fmt.tprintf("%s/.well-known/oauth-protected-resource", origin),
	}
	if named != "" {
		places = []string{named}
	} else if path == "" {
		places = places[1:]
	}
	for place in places {
		value, status := document(place) or_return
		if wire.str(value, "resource") != "" {
			about = value
			break
		}
		if !elsewhere(status) {
			break
		}
	}
	if about != nil {
		a.resource = wire.str(about, "resource")
		if !covers(a.resource, s.url) {
			return a, fmt.tprintf("the resource %s it names does not cover %s", shown(a.resource), shown(s.url))
		}
		a.scopes = strings_of(about, "scopes_supported")
	}

	if s.oauth.metadata_url != "" {
		// As configured, so whom it names is not compared.
		metadata, status := document(s.oauth.metadata_url) or_return
		if metadata == nil {
			return a, fmt.tprintf("HTTP %d and no metadata from %s", status, shown(s.oauth.metadata_url))
		}
		return a, take_metadata(&a, metadata, s.oauth.metadata_url)
	}
	a.issuer = origin
	if issuers := strings_of(about, "authorization_servers"); len(issuers) > 0 {
		a.issuer = issuers[0]
	}
	if !is_web(a.issuer) {
		return a, "it names no address to sign in at"
	}
	origin, path = origin_of(a.issuer), strings.trim_right(path_of(a.issuer), "/")
	for place, i in ([]string {
			fmt.tprintf("%s/.well-known/oauth-authorization-server%s", origin, path),
			fmt.tprintf("%s/.well-known/openid-configuration%s", origin, path),
			fmt.tprintf("%s%s/.well-known/openid-configuration", origin, path),
		}) {
		if i == 2 && path == "" {
			break
		}
		metadata, status := document(place) or_return
		if metadata == nil {
			if elsewhere(status) {
				continue
			}
			return a, fmt.tprintf("HTTP %d and no metadata from %s", status, shown(place))
		}
		if issuer := wire.str(metadata, "issuer"); strings.trim_right(issuer, "/") != strings.trim_right(a.issuer, "/") {
			return a, fmt.tprintf("the metadata at %s is of the issuer %s, not of %s", shown(place), issuer, a.issuer)
		}
		return a, take_metadata(&a, metadata, place)
	}
	a.authorize, a.token, a.register = fmt.tprintf("%s/authorize", origin), fmt.tprintf("%s/token", origin), fmt.tprintf("%s/register", origin)
	return
}

@(private = "file")
take_metadata :: proc(a: ^Authority, m: wire.Value, from: string) -> (problem: Maybe(string)) {
	a.known = true
	a.issuer, a.authorize, a.token = wire.str(m, "issuer"), wire.str(m, "authorization_endpoint"), wire.str(m, "token_endpoint")
	a.register, a.revoke = wire.str(m, "registration_endpoint"), wire.str(m, "revocation_endpoint")
	a.auth_methods = strings_of(m, "token_endpoint_auth_methods_supported")
	a.names_itself = wire.at(m, "authorization_response_iss_parameter_supported").(bool) or_else false
	a.takes_documents = (wire.at(m, "client_id_metadata_document_supported").(bool) or_else false) && has(a.auth_methods, "none")
	types, methods := strings_of(m, "response_types_supported"), strings_of(m, "code_challenge_methods_supported")
	switch {
	case a.issuer == "" || a.authorize == "" || a.token == "":
		return fmt.tprintf("the metadata at %s lacks its issuer or an address", shown(from))
	case len(types) > 0 && !has(types, "code"):
		return "it hands out no authorization codes"
	case len(methods) > 0 && !has(methods, "S256"):
		return "it does not take PKCE with S256"
	}
	return nil
}

@(private = "file")
path_of :: proc(url: string) -> string {
	a, _ := address_of(url)
	return a.path
}

// covers says whether a token for a resource is one for a server at an address.
covers :: proc(resource, url: string) -> bool {
	folder_of :: proc(url: string) -> string {
		path := path_of(url)
		return path if strings.has_suffix(path, "/") else fmt.tprintf("%s/", path)
	}
	return is_web(resource) && origin_of(resource) == origin_of(url) && strings.has_prefix(folder_of(url), folder_of(resource))
}

has :: proc(list: []string, word: string) -> bool {
	for each in list {
		if each == word {
			return true
		}
	}
	return false
}

@(private = "file")
strings_of :: proc(value: wire.Value, key: string) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	for each in wire.array(value, key) {
		if text, is_text := each.(string); is_text {
			append(&found, text)
		}
	}
	return found[:]
}

configured_client :: proc(s: Spec) -> (c: Client, problem: Maybe(string)) {
	context.allocator = context.temp_allocator
	c.id, c.via = s.oauth.client_id, "config"
	c.secret, problem = resolved(s.oauth.client_secret, "oauth.client_secret")
	return
}

// choose_client is who this program is to those who sign in. kept is of an
// earlier sign-in; its registration does again while its redirect is the same.
choose_client :: proc(s: Spec, a: Authority, kept: Client, redirect, scope: string) -> (c: Client, problem: Maybe(string)) {
	switch {
	case s.oauth.client_id != "":
		return configured_client(s)
	case kept.via == "registered" && s.oauth.registration != "cimd" && has(kept.redirects, redirect):
		return kept, nil
	case s.oauth.registration != "dcr" && a.takes_documents:
		return {id = CLIENT_DOCUMENT, via = "document"}, nil
	case s.oauth.registration == "cimd":
		return {}, "it takes no client metadata document; take oauth.client_registration out"
	case a.register == "":
		return {}, "it registers no clients; set oauth.client_id"
	case !is_safe(a.register):
		return {}, fmt.tprintf("%s is not https", shown(a.register))
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"client_name":"Nodecode","redirect_uris":[`)
	wire.quote(&b, redirect)
	strings.write_string(&b, `],"grant_types":["authorization_code","refresh_token"],"response_types":["code"],"token_endpoint_auth_method":"none","application_type":"native"`)
	if scope != "" {
		wire.str_member(&b, "scope", scope)
	}
	strings.write_byte(&b, '}')
	value, status := oauth_fetch(a.register, "POST", {{"accept", "application/json"}, {"content-type", "application/json"}}, strings.to_string(b)) or_return
	c = {wire.str(value, "client_id"), wire.str(value, "client_secret"), wire.str(value, "token_endpoint_auth_method"), "registered", strings_of(value, "redirect_uris")}
	if status < 200 || status > 299 || c.id == "" {
		return {}, fmt.tprintf("it did not register this client: HTTP %d %s", status, one_line(wire.str(value, "error")))
	}
	if len(c.redirects) == 0 {
		c.redirects = make([]string, 1, context.temp_allocator)
		c.redirects[0] = redirect
	}
	return
}

// authenticated adds to a request what shows who the client is.
authenticated :: proc(a: Authority, c: Client, pairs: [][2]string) -> (headers: []nc.Header, body: string) {
	all := make([dynamic][2]string, context.temp_allocator)
	append(&all, ..pairs)
	method := "none"
	switch {
	case c.auth != "" && (len(a.auth_methods) == 0 || has(a.auth_methods, c.auth)):
		method = c.auth
	case c.secret == "":
	case len(a.auth_methods) == 0 || has(a.auth_methods, "client_secret_basic"):
		method = "client_secret_basic"
	case has(a.auth_methods, "client_secret_post") || !has(a.auth_methods, "none"):
		method = "client_secret_post"
	}
	sent := make([dynamic]nc.Header, context.temp_allocator)
	append(&sent, nc.Header{"accept", "application/json"}, nc.Header{"content-type", "application/x-www-form-urlencoded"})
	if method == "client_secret_basic" {
		pair := fmt.tprintf("%s:%s", c.id, c.secret)
		encoded, _ := base64.encode(transmute([]byte)pair, allocator = context.temp_allocator)
		append(&sent, nc.Header{"authorization", fmt.tprintf("Basic %s", encoded)})
	} else {
		append(&all, [2]string{"client_id", c.id}, [2]string{"client_secret", c.secret if method == "client_secret_post" else ""})
	}
	return sent[:], form(all[:])
}

// ask_token is a request to the token endpoint. code is the error it named.
ask_token :: proc(a: Authority, c: Client, pairs: [][2]string) -> (answer: wire.Value, code: string, problem: Maybe(string)) {
	if !is_safe(a.token) {
		return nil, "", fmt.tprintf("%s is not https", shown(a.token))
	}
	all := make([dynamic][2]string, context.temp_allocator)
	append(&all, ..pairs)
	append(&all, [2]string{"resource", a.resource})
	headers, body := authenticated(a, c, all[:])
	status: int
	answer, status, problem = oauth_fetch(a.token, "POST", headers, body)
	if problem != nil {
		return
	}
	// Some tell of an error with a 200.
	code = wire.str(answer, "error")
	access := wire.str(answer, "access_token")
	switch {
	case code != "":
		problem = fmt.tprintf("it was refused: %s %s", one_line(code), one_line(wire.str(answer, "error_description")))
	case status < 200 || status > 299:
		problem = fmt.tprintf("HTTP %d from %s", status, shown(a.token))
	case access == "" || strings.contains_any(access, "\r\n\x00"):
		problem = fmt.tprintf("%s answered without a token", shown(a.token))
	}
	return
}

// revoke takes back what is kept of a sign-in, where that can be done.
revoke :: proc(s: Spec, kept: Kept) {
	client := kept.client
	if s.oauth.client_id != "" {
		client, _ = configured_client(s)
	}
	if !is_safe(kept.authority.revoke) {
		return
	}
	for each in ([2][2]string{{"refresh_token", kept.tokens.refresh}, {"access_token", kept.tokens.access}}) {
		if each[1] != "" {
			headers, body := authenticated(kept.authority, client, {{"token", each[1]}, {"token_type_hint", each[0]}})
			oauth_fetch(kept.authority.revoke, "POST", headers, body, 5 * time.Second)
		}
	}
}

one_line :: proc(text: string) -> string {
	flat := strings.join(strings.fields(text, context.temp_allocator), " ", context.temp_allocator)
	return flat if len(flat) <= 200 else strings.to_valid_utf8(flat[:200], "", context.temp_allocator)
}
