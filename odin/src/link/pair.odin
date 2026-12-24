package link

import "base:runtime"
import "core:crypto"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "core:unicode"

// Who is let in. A browser asks, its page shows a code, the machine shows the
// same one, and a person there types it. The browser then holds a cookie for
// this machine's origin alone, of which only the digest is kept here.

@(private)
COOKIE :: "__Host-link"
@(private)
ASK_LIMIT :: 120 * time.Second
// How many asks one address may make within ASK_WINDOW.
@(private)
MAX_ASKS :: 3
@(private)
ASK_WINDOW :: 10 * time.Minute

@(private)
Verdict :: enum {
	expired,
	waiting,
	allowed,
	denied,
}

// Ask is the one browser that asks now, or the last that did.
@(private)
Ask :: struct {
	id, code, agent, place: string,
	expires:                time.Tick,
	state:                  Verdict,
	// Once allowed, until it is handed over.
	cookie:                 string,
}

@(private)
Asked :: struct {
	ip: string,
	at: time.Tick,
}

@(private)
is_waiting :: proc(ask: Ask) -> bool {
	return ask.state == .waiting && time.tick_diff(time.tick_now(), ask.expires) > 0
}

@(private)
random_hex :: proc($N: int) -> string {
	raw: [N]byte
	crypto.rand_bytes(raw[:])
	return string(hex.encode(raw[:]))
}

@(private)
digest :: proc(text: string) -> string {
	return string(hex.encode(hash.hash_string(.SHA256, text, context.temp_allocator)))
}

// spoken is a code as it is read aloud.
@(private)
spoken :: proc(code: string) -> string {
	return fmt.tprintf("%s %s", code[:3], code[3:])
}

// allowed_browser is the id of the browser a Cookie header lets in, or empty.
// The caller holds the lock.
@(private)
allowed_browser :: proc(l: ^Link, cookies: string) -> string {
	rest := cookies
	for part in strings.split_iterator(&rest, ";") {
		name, _, value := strings.partition(strings.trim_space(part), "=")
		if name != COOKIE {
			continue
		}
		context.allocator = context.temp_allocator
		hashed := digest(value)
		for browser in l.browsers {
			if browser.hash == hashed {
				return strings.clone(browser.id)
			}
		}
	}
	return ""
}

// begin_ask opens an ask, or says why not.
@(private)
begin_ask :: proc(l: ^Link, ip, agent, place: string) -> (ask: Ask, problem: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&l.lock)
	#reverse for asked, i in l.asked {
		if time.tick_since(asked.at) > ASK_WINDOW {
			delete(asked.ip)
			ordered_remove(&l.asked, i)
		}
	}
	if is_waiting(l.ask) {
		return {}, fmt.tprintf("another browser is asking; try again in %d s", seconds_to(l.ask.expires))
	}
	count := 0
	for asked in l.asked {
		count += int(asked.ip == ip)
	}
	if count >= MAX_ASKS {
		return {}, "too many asks from this address; try again later"
	}
	append(&l.asked, Asked{strings.clone(ip), time.tick_now()})
	// Of 2^64 numbers, so that no code is likelier than another.
	number: u64
	crypto.rand_bytes((cast([^]byte)&number)[:size_of(number)])
	delete_ask(l.ask)
	l.ask = {
		id      = random_hex(16),
		code    = fmt.aprintf("%06d", number % 1_000_000),
		agent   = strings.clone(agent),
		place   = strings.clone(place),
		expires = time.tick_add(time.tick_now(), ASK_LIMIT),
		state   = .waiting,
	}
	ask = l.ask
	ask.id, ask.code = strings.clone(ask.id, context.temp_allocator), strings.clone(ask.code, context.temp_allocator)
	return
}

@(private)
delete_ask :: proc(ask: Ask) {
	delete(ask.id)
	delete(ask.code)
	delete(ask.agent)
	delete(ask.place)
	delete(ask.cookie)
}

// await_ask waits a while for the answer. The cookie is handed over once.
@(private)
await_ask :: proc(flow: ^Flow, id: string, limit: time.Duration) -> (state: Verdict, cookie: string) {
	l := flow.l
	until := time.tick_add(time.tick_now(), limit)
	sync.guard(&l.lock)
	for {
		if id == "" || l.ask.id != id {
			return .expired, ""
		}
		#partial switch l.ask.state {
		case .allowed:
			if l.ask.cookie == "" {
				return .expired, ""
			}
			cookie = strings.clone(l.ask.cookie, context.temp_allocator)
			delete(l.ask.cookie)
			l.ask.cookie = ""
			return .allowed, cookie
		case .denied:
			return .denied, ""
		}
		if !is_waiting(l.ask) {
			return .expired, ""
		}
		left := min(time.tick_diff(time.tick_now(), until), time.tick_diff(time.tick_now(), l.ask.expires))
		if left <= 0 || flow.over {
			return .waiting, ""
		}
		sync.cond_wait_with_timeout(&l.changed, &l.lock, left)
	}
}

@(private)
allow :: proc(l: ^Link, typed: string) -> string {
	context.allocator = runtime.heap_allocator()
	code, _ := strings.remove_all(typed, " ", context.temp_allocator)
	sync.guard(&l.lock)
	switch {
	case code == "":
		return "link: allow takes the code the browser shows, like 482 913"
	case !is_waiting(l.ask):
		return "link: no browser is asking"
	case code != l.ask.code:
		return "link: a browser is asking, but not with that code. Check the one on its screen"
	}
	now, _ := time.time_to_rfc3339(time.now(), 0, false)
	cookie := random_hex(32)
	append(&l.browsers, Browser{random_hex(3), digest(cookie), strings.clone(l.ask.agent), strings.clone(l.ask.place), now})
	if problem := save(l); problem != "" {
		pop(&l.browsers)
		return fmt.tprintf("link: it is not let in: %s", problem)
	}
	l.ask.state, l.ask.cookie = .allowed, cookie
	sync.cond_broadcast(&l.changed)
	return fmt.tprintf("link: allowed %s%s", l.ask.agent, place_of(l.ask.place))
}

@(private)
deny :: proc(l: ^Link) -> string {
	sync.guard(&l.lock)
	if !is_waiting(l.ask) {
		return "link: no browser is asking"
	}
	l.ask.state = .denied
	sync.cond_broadcast(&l.changed)
	return "link: denied"
}

// remove stops letting a browser in, and cuts what it has open.
@(private)
remove :: proc(l: ^Link, id: string) -> string {
	sync.guard(&l.lock)
	for browser, i in l.browsers {
		if id == "" || browser.id != id {
			continue
		}
		ordered_remove(&l.browsers, i)
		for _, flow in l.flows {
			if flow.browser == id {
				end_flow(flow)
			}
		}
		sync.cond_broadcast(&l.changed)
		if problem := save(l); problem != "" {
			return fmt.tprintf("link: %s is out for now, but the next start lets it in again: %s", id, problem)
		}
		return fmt.tprintf("link: %s can no longer open this machine", id)
	}
	return fmt.tprintf("link: there is no allowed browser %s. /link lists them", id)
}

// agent_name reads a browser's own words down to two short lists. They come
// from a stranger, and are shown to the person who decides.
@(private)
agent_name :: proc(said: string) -> string {
	BROWSERS := [][2]string{{"Edg/", "Edge"}, {"OPR/", "Opera"}, {"SamsungBrowser", "Samsung Internet"}, {"Firefox/", "Firefox"}, {"FxiOS", "Firefox"}, {"CriOS", "Chrome"}, {"Chrome/", "Chrome"}, {"Safari/", "Safari"}}
	SYSTEMS := [][2]string{{"iPhone", "iPhone"}, {"iPad", "iPad"}, {"Android", "Android"}, {"CrOS", "ChromeOS"}, {"Mac OS X", "Mac"}, {"Windows", "Windows"}, {"Linux", "Linux"}}
	pick :: proc(said: string, from: [][2]string, otherwise: string) -> string {
		for entry in from {
			if strings.contains(said, entry[0]) {
				return entry[1]
			}
		}
		return otherwise
	}
	return fmt.tprintf("%s on %s", pick(said, BROWSERS, "a browser"), pick(said, SYSTEMS, "an unknown system"))
}

// place_name keeps letters, digits and a little punctuation of the relay's
// words, forty characters at most.
@(private)
place_name :: proc(said: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	count := 0
	for r in said {
		if count < 40 && (unicode.is_letter(r) || unicode.is_digit(r) || strings.contains_rune(" ,.-'", r)) {
			strings.write_rune(&b, r)
			count += 1
		}
	}
	return strings.to_string(b)
}
