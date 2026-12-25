package main

import "../home"
import "../http"
import "../sys"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:time"

// Sign-in to nodecode.ai: this machine asks for a claim, a person allows it in
// a browser, and the key comes back on the claim's own secret, once.

ACCOUNT_PROVIDER :: "nodecode"
// The key of the account's free models, a provider of its own beside the other.
FREE_PROVIDER :: "nodecode-free"
// How long polls that never left this machine are put down to its network.
OUTAGE_LIMIT :: 60 * time.Second
MAX_REPLY :: 1024 * 1024

@(private)
Claim :: struct {
	id, poll, code, confirm: string,
	life, every:             time.Duration,
}

// login needs a home that opened: a file that cannot be parsed takes no key, and
// that must be known before a code is spent.
@(private)
login :: proc(h: home.Home) -> (problem: string) {
	service := home.account_url()
	claim: Claim
	if claim, problem = claimed(service); problem != "" {
		return
	}
	fmt.printfln("Open this page in a browser, on this machine or any other:\n  %s\n  Code: %s (the page shows the same code)\nSign in with your nodecode.ai account and allow this machine. Waiting (Ctrl+C cancels).", plain(claim.confirm), plain(claim.code))
	reply: wire.Value
	if reply, problem = granted(service, claim); problem != "" {
		return
	}
	key, base := wire.str(reply, "api_key"), wire.str(reply, "base_url")
	if at, ok := http.parse_url(base); wire.str(reply, "provider") != ACCOUNT_PROVIDER || key == "" || !ok || !at.secure || at.host == "" {
		return "nodecode.ai answered with an invalid account grant; nothing was saved"
	}
	free := wire.str(reply, "free_api_key")
	if problem = keep(h, claim, key, free, base); problem != "" {
		return
	}
	name := wire.str(reply, "name")
	fmt.printfln("Signed in%s. %s saved to %s.", fmt.tprintf(" on %s", plain(name)) if name != "" else "", "Account key and free key" if free != "" else "Account key", home.path(h, home.AUTH, context.temp_allocator))

	// A default the person has is theirs.
	if wire.str(h.config, "general", "default_model", "model") != "" {
		fmt.println("Run nodecode-odin, then /models to choose a nodecode model.")
		return
	}
	provider, model := ACCOUNT_PROVIDER, wire.str(reply, "model")
	if model != "" && free != "" {
		provider = FREE_PROVIDER
	}
	if model == "" {
		model = first_chat_model(base, key)
	}
	if model == "" {
		fmt.println("Run nodecode-odin, then /models to choose a nodecode model.")
		return
	}
	if problem = home.choose_default(h, provider, model); problem == "" {
		fmt.printfln("Default model: %s %s. Run nodecode-odin to start.", provider, plain(model))
	}
	return
}

@(private)
claimed :: proc(service: string) -> (claim: Claim, problem: string) {
	machine := sys.machine()
	b := strings.builder_make()
	strings.write_string(&b, `{"code":null,"login":"api","keys":2`)
	wire.str_member(&b, "host", machine.name)
	wire.str_member(&b, "os", fmt.tprintf("%s %s", machine.system, machine.release))
	wire.str_member(&b, "arch", machine.arch)
	wire.str_member(&b, "release", VERSION)
	strings.write_byte(&b, '}')
	reply: wire.Value
	if reply, _, problem = exchange("POST", fmt.tprintf("%s/api/link", service), "", strings.to_string(b), 30 * time.Second); problem != "" {
		return
	}
	claim = {id = wire.str(reply, "request"), poll = wire.str(reply, "poll"), code = wire.str(reply, "code"), confirm = wire.str(reply, "confirm")}
	life, every := wire.integer(reply, "expires_in"), wire.integer(reply, "every")
	claim.life, claim.every = time.Duration(life) * time.Second, time.Duration(every) * time.Second
	// The id goes into an address, and the page is one the person is told to trust.
	sound := len(claim.id) == 36 && claim.poll != "" && claim.code != "" && strings.has_prefix(claim.confirm, "https://") && life >= 1 && life <= 3600 && every >= 1 && every <= 60
	for c in transmute([]byte)claim.id {
		switch c {
		case '0' ..= '9', 'a' ..= 'f', 'A' ..= 'F', '-':
		case:
			sound = false
		}
	}
	if !sound {
		problem = "nodecode.ai answered with an invalid account claim; nothing was saved"
	}
	return
}

// granted asks after the claim until the person decides. An answer may hold the
// key, which is handed over once, so only a request that never left is repeated.
@(private)
granted :: proc(service: string, claim: Claim) -> (reply: wire.Value, problem: string) {
	EXPIRED :: "the sign-in's code expired; run nodecode-odin login again"
	started := time.tick_now()
	outage: time.Tick
	for {
		left := claim.life - time.tick_since(started)
		if left <= 0 {
			return nil, EXPIRED
		}
		unsent: bool
		reply, unsent, problem = exchange("GET", fmt.tprintf("%s/api/link/%s", service, claim.id), claim.poll, "", min(30 * time.Second, left))
		if problem != "" {
			if outage == {} {
				outage = time.tick_now()
			}
			if !unsent || time.tick_since(outage) > OUTAGE_LIMIT {
				return
			}
		} else {
			outage = {}
			switch wire.str(reply, "state") {
			case "linked":
				return
			case "waiting":
			case "refused":
				return nil, "the sign-in was refused on nodecode.ai; nothing was saved"
			case "expired":
				return nil, EXPIRED
			case "gone":
				return nil, "the sign-in's key was already collected; run nodecode-odin login again"
			case:
				return nil, "nodecode.ai answered with an invalid state of the sign-in; nothing was saved"
			}
		}
		time.sleep(max(0, min(claim.every, claim.life - time.tick_since(started))))
	}
}

@(private)
keep :: proc(h: home.Home, claim: Claim, key, free, base: string) -> (problem: string) {
	link := strings.builder_make()
	strings.write_byte(&link, '{')
	wire.str_member(&link, "request", claim.id)
	wire.str_member(&link, "poll", claim.poll)
	strings.write_byte(&link, '}')
	wiring := strings.builder_make()
	strings.write_byte(&wiring, '{')
	wire.str_member(&wiring, "sdk", "openai-completions")
	wire.str_member(&wiring, "base_url", base)
	strings.write_byte(&wiring, '}')
	// An empty value takes the member out: a sign-in without a free key takes back
	// the one an earlier sign-in left. The provider is written whole, so an inline
	// key in it, which would come before the new one, goes as well.
	if problem = home.save(h, home.AUTH,
		{{"api_keys", ACCOUNT_PROVIDER, "key"}, home.quoted(key)},
		{{"api_keys", FREE_PROVIDER, "key"}, home.quoted(free)} if free != "" else {{"api_keys", FREE_PROVIDER}, ""},
		{{"machine_link"}, strings.to_string(link)},
	); problem != "" {
		return
	}
	if problem = home.save(h, home.CONFIG,
		{{"providers", ACCOUNT_PROVIDER}, strings.to_string(wiring)},
		{{"providers", FREE_PROVIDER}, strings.to_string(wiring) if free != "" else ""},
	); problem != "" {
		return fmt.aprintf("the key is saved, but %s", problem)
	}
	return
}

// first_chat_model is the first model the account may talk to, if it says.
@(private)
first_chat_model :: proc(base, key: string) -> string {
	reply, _, _ := exchange("GET", fmt.tprintf("%s/models", strings.trim_right(base, "/")), key, "", 10 * time.Second)
	for row in wire.array(reply, "data") {
		if wire.str(row, "kind") == "chat" {
			return wire.str(row, "id")
		}
	}
	return ""
}

// exchange is one request to nodecode.ai answered with a JSON object. unsent says
// that it never reached the other end.
@(private)
exchange :: proc(method, url, bearer, body: string, limit: time.Duration) -> (reply: wire.Value, unsent: bool, problem: string) {
	status: int
	why: string
	status, reply, why = asked(method, url, bearer, body, limit, &unsent)
	switch {
	case status == 0:
		return nil, unsent, fmt.aprintf("nodecode.ai sign-in: %s", why)
	case status != 200:
		return nil, false, fmt.aprintf("nodecode.ai sign-in: %s (HTTP %d)", why if why != "" else "it refused the request", status)
	case !wire.is_object(reply):
		return nil, false, "nodecode.ai answered with something that is not a sign-in's reply"
	}
	return
}

// asked is one request with a JSON answer. A status of 0 is that there was none,
// and why says the reason, as it does for a refusal that gives one.
@(private)
asked :: proc(method, url, bearer, body: string, limit: time.Duration, unsent: ^bool = nil) -> (status: int, reply: wire.Value, why: string) {
	headers := make([dynamic]http.Header)
	append(&headers, http.Header{"Accept", "application/json"}, http.Header{"User-Agent", "nodecode-odin"})
	if body != "" {
		append(&headers, http.Header{"Content-Type", "application/json"})
	}
	if bearer != "" {
		append(&headers, http.Header{"Authorization", fmt.aprintf("Bearer %s", bearer)})
	}
	said := strings.builder_make()
	response := http.send({
		method = method, url = url, headers = headers[:], body = body, idle = limit, data = &said,
		on_body = proc(data: rawptr, piece: []byte) -> bool {
			b := (^strings.Builder)(data)
			strings.write_bytes(b, piece)
			return strings.builder_len(b^) <= MAX_REPLY
		},
	})
	if response.failure != .None {
		if unsent != nil {
			unsent^ = response.failure == .Connect
		}
		return 0, nil, response.detail
	}
	good := response.status >= 200 && response.status < 300
	reply, _ = wire.parse(strings.to_string(said) if good else response.body)
	why = wire.str(reply, "error")
	if why == "" {
		why = wire.str(reply, "error", "message")
	}
	return response.status, reply, plain(why)
}
