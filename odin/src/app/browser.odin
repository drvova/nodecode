package main

import "../engine"
import "../home"
import "../http"
import "../programs"
import "../sys"
import "../wire"
import "core:crypto"
import "core:crypto/hash"
import "core:encoding/base64"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strings"
import "core:time"

// The providers that make a key for whoever signs in on their page, with no
// program registered there first. What they hand out is saved as any key.

@(private)
SIGN_IN_LIMIT :: 10 * time.Minute

@(private)
login_with_provider :: proc(h: home.Home, id: string) -> (problem: string) {
	if a := home.agent_named(id); a != nil {
		return login_with_agent(h, a^)
	}
	if home.browser_page(id) == .None {
		return fmt.aprintf("%s has no sign-in in a browser; /login takes its key. nodecode-odin login without a name is for nodecode.ai", plain(id))
	}
	p: home.Provider
	if p, problem = home.chosen(h, id, "any"); problem != "" {
		return
	}
	at, _ := http.parse_url(p.endpoint)
	origin, _, _ := strings.partition(p.endpoint, at.path)
	key: string
	#partial switch home.browser_page(id) {
	case .Code:
		key, problem = key_by_code(id, origin)
	case .Return:
		key, problem = key_by_return(id, origin)
	}
	if problem != "" {
		return
	}
	account := home.free_name(h, id)
	if problem = home.save_account(h, id, account, key, nil); problem == "" {
		fmt.printfln("Signed in. The key is saved to %s as %q.", home.path(h, home.AUTH, context.temp_allocator), account)
	}
	return
}

// login_with_agent has a vendor's own program sign in, on this terminal, and then
// starts it as a turn does: only that tells whether it took, and which models it has.
@(private)
login_with_agent :: proc(h: home.Home, a: home.Agent) -> (problem: string) {
	if !home.is_there(a) {
		return strings.clone(home.how_to_get(a))
	}
	if a.mind != "" {
		fmt.println(a.mind)
	}
	fmt.printfln("%s signs in by itself: %s%s", a.name, strings.join(a.signs, " ", context.temp_allocator), "\nSign in there, then leave it to come back." if len(a.signs) == 1 else "")
	folder, _ := os.get_working_directory(context.temp_allocator)
	if code, started := programs.attend(a.signs, folder); !started || (code != 0 && len(a.signs) > 1) {
		return fmt.aprintf("%s did not sign in", a.name)
	}
	fmt.printfln("Asking %s for its models. The first time takes longer.", a.name)
	p: home.Provider
	if p, problem = home.chosen(h, a.id, home.AGENT_MODEL); problem != "" {
		return
	}
	models: int
	if models, problem = engine.meet(p, folder); problem == "" {
		fmt.printfln("%s is ready: %s.", a.name, fmt.tprintf("%d models", models) if models > 1 else "it uses the model it is set to")
	}
	return
}

@(private)
show_page :: proc(address: string) {
	// Its own words would be among ours; a page that does not open is above as text.
	if argv := sys.browser(address); argv != nil {
		programs.run({argv = argv, timeout = 10 * time.Second})
	}
}

// key_by_code has the person allow a code, on any machine, and asks until they did.
@(private)
key_by_code :: proc(id, origin: string) -> (key, problem: string) {
	service := fmt.tprintf("%s/api/device-auth/codes", origin)
	status, reply, why := asked("POST", service, "", "{}", 30 * time.Second)
	code, page, life := wire.str(reply, "code"), wire.str(reply, "verificationUrl"), wire.integer(reply, "expiresIn")
	if status < 200 || status > 299 || code == "" || !strings.has_prefix(page, "http") {
		return "", fmt.aprintf("%s starts no sign-in: %s", id, why if why != "" else fmt.tprintf("HTTP %d", status))
	}
	fmt.printfln("Open this page in a browser, on this machine or any other, and allow it:\n  %s\nWaiting (Ctrl+C cancels).", plain(page))
	show_page(page)
	started := time.tick_now()
	limit := min(time.Duration(max(life, 60)) * time.Second, SIGN_IN_LIMIT)
	failures := 0
	for time.tick_since(started) < limit {
		time.sleep(3 * time.Second)
		status, reply, why = asked("GET", fmt.tprintf("%s/%s", service, net.percent_encode(code, context.temp_allocator)), "", "", 30 * time.Second)
		switch {
		case status == 200 && wire.str(reply, "token") != "":
			return wire.str(reply, "token"), ""
		case status == 403 || wire.str(reply, "status") == "denied":
			return "", "the sign-in was refused; nothing was saved"
		case status == 410:
			return "", "the sign-in ran out of time; begin again"
		case status == 200, status == 202:
			failures = 0
		case:
			if failures += 1; failures == 5 {
				return "", fmt.aprintf("%s does not say whether the sign-in was allowed: %s", id, why if why != "" else fmt.tprintf("HTTP %d", status))
			}
		}
	}
	return "", "the sign-in ran out of time; begin again"
}

// key_by_return has the page come back to this machine with a code, which is good
// only with the secret that began the sign-in (PKCE).
@(private)
key_by_return :: proc(id, origin: string) -> (key, problem: string) {
	listener, err := net.listen_tcp({net.IP4_Loopback, 0})
	if err != nil {
		return "", fmt.aprintf("the sign-in has nowhere to come back to: %v", err)
	}
	defer net.close(listener)
	at, _ := net.bound_endpoint(listener)
	net.set_blocking(listener, false)

	random: [48]byte
	crypto.rand_bytes(random[:])
	secret := base64.encode(random[:], base64.ENC_URL_TABLE, context.temp_allocator, {.No_Padding})
	challenge := base64.encode(hash.hash_string(.SHA256, secret, context.temp_allocator), base64.ENC_URL_TABLE, context.temp_allocator, {.No_Padding})
	back := fmt.tprintf("http://localhost:%d/callback", at.port)
	page := fmt.tprintf("%s/auth?callback_url=%s&code_challenge=%s&code_challenge_method=S256", origin, net.percent_encode(back, context.temp_allocator), challenge)
	fmt.printfln("Open this page in a browser on this machine, and allow it:\n  %s\nWaiting (Ctrl+C cancels). From another machine, make a key on the provider's page and use /login.", page)
	show_page(page)

	code := ""
	for started := time.tick_now(); code == ""; {
		if time.tick_since(started) > SIGN_IN_LIMIT {
			return "", "the sign-in ran out of time; begin again"
		}
		client, _, none := net.accept_tcp(listener)
		if none != nil {
			time.sleep(100 * time.Millisecond)
			continue
		}
		code = code_brought(client)
		net.close(client)
	}
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "code", code)
	wire.str_member(&b, "code_verifier", secret)
	wire.str_member(&b, "code_challenge_method", "S256")
	strings.write_byte(&b, '}')
	status, reply, why := asked("POST", fmt.tprintf("%s/api/v1/auth/keys", origin), "", strings.to_string(b), 30 * time.Second)
	if key = wire.str(reply, "key"); status != 200 || key == "" {
		return "", fmt.aprintf("%s gave no key: %s", id, why if why != "" else fmt.tprintf("HTTP %d", status))
	}
	return
}

// code_brought reads one request of the browser's and answers it. It is empty
// for one that brings none, as that for a page's picture.
@(private)
code_brought :: proc(client: net.TCP_Socket) -> (code: string) {
	net.set_blocking(client, true)
	net.set_option(client, .Receive_Timeout, 5 * time.Second)
	head: [8192]byte
	size := 0
	for size < len(head) && !strings.contains(string(head[:size]), "\r\n\r\n") {
		n, err := net.recv_tcp(client, head[size:])
		if err != nil || n <= 0 {
			return
		}
		size += n
	}
	line, _, _ := strings.partition(string(head[:size]), "\r\n")
	path := strings.trim_suffix(strings.trim_prefix(line, "GET "), " HTTP/1.1")
	said := "This page is not part of the sign-in."
	if at, _, query := strings.partition(path, "?"); at == "/callback" {
		for pair in strings.split(query, "&", context.temp_allocator) {
			if name, _, value := strings.partition(pair, "="); name == "code" {
				plain_value, _ := net.percent_decode(value, context.temp_allocator)
				code = strings.clone(plain_value)
			}
		}
		if code != "" {
			said = "Signed in. You can close this page and go back to nodecode."
		}
	}
	answer := fmt.tprintf("HTTP/1.1 %s\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s", "200 OK" if code != "" else "404 Not Found", len(said), said)
	net.send_tcp(client, transmute([]byte)answer)
	return
}
