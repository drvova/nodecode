package link

import "../home"
import "../http"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:math/bits"
import "core:net"
import "core:strings"
import "core:sync"
import "core:time"

RELAY :: "wss://uplink.nodecode.ai/line"

// How long the relay has to welcome this machine, and may then say nothing. A
// half-open connection would read as open for ever.
@(private)
WELCOME :: 10 * time.Second
@(private)
SILENCE :: 90 * time.Second
@(private)
PING :: 30 * time.Second
@(private)
MAX_WAIT :: 60
// A line that lasted this long is dialled again at once when it drops.
@(private)
LASTED :: 30 * time.Second
@(private)
REPORT_EVERY :: time.Hour
@(private)
REPORT_AGAIN :: 10 * time.Minute

// keep is the thread that dials, reads, and dials again.
@(private)
keep :: proc(l: ^Link) {
	for {
		free_all(context.temp_allocator)
		{
			sync.guard(&l.lock)
			for !l.on {
				sync.cond_wait(&l.changed, &l.lock)
			}
			if left := time.tick_diff(time.tick_now(), l.next_dial); left > 0 {
				sync.cond_wait_with_timeout(&l.changed, &l.lock, left)
				continue
			}
			http.ready(&l.cancel)
		}
		welcomed := time.tick_now()
		why := dial(l)
		if why == "" {
			welcomed = time.tick_now()
			listen(l)
		}
		again := false
		{
			sync.guard(&l.lock)
			hang_up(l)
			switch {
			case !l.on:
			case why == "":
				l.next_dial = time.tick_add(time.tick_now(), 0 if time.tick_since(welcomed) > LASTED else time.Second)
			case why == FORGOTTEN:
				// A name the relay does not hold will not get better by asking again.
				again = l.machine != ""
				l.machine, l.secret, l.origin, l.address = "", "", "", ""
				save(l)
				l.next_dial = time.tick_add(time.tick_now(), time.Second)
			case:
				l.failures += 1
				wait := min(MAX_WAIT, 1 << uint(min(6, l.failures)))
				l.next_dial = time.tick_add(time.tick_now(), time.Duration(wait) * time.Second)
				delete(l.failure)
				l.failure = strings.clone(why)
			}
			sync.cond_broadcast(&l.changed)
		}
		if again {
			l.host.tell(l.host.data, "link: the relay no longer knows this machine, which takes a new address", true)
		}
		// The first failure is often the network coming back.
		if why != "" && why != FORGOTTEN && l.failures == 2 {
			l.host.tell(l.host.data, fmt.tprintf("link: no line to the relay: %s. /link tells how it goes", why), true)
		}
	}
}

@(private)
FORGOTTEN :: "forgotten"

// hang_up ends every flow with the line, and closes it once nobody holds it.
// The caller holds the lock.
@(private)
hang_up :: proc(l: ^Link) {
	l.up = false
	// Whoever is in the middle of a write to it fails now, not at its limit.
	http.cut(&l.cancel)
	for _, flow in l.flows {
		end_flow(flow)
	}
	clear(&l.flows)
	sync.cond_broadcast(&l.changed)
	for l.holders > 0 {
		sync.cond_wait(&l.changed, &l.lock)
	}
	if l.ws != nil {
		http.close_websocket(l.ws, &l.cancel)
		l.ws = nil
	}
}

// dial opens a line and is welcomed on it, or says why not.
@(private)
dial :: proc(l: ^Link) -> (why: string) {
	h, problem := home.open(l.host.root)
	if problem != "" {
		return problem
	}
	relay := wire.str(h.config, "link", "relay")
	if relay == "" {
		relay = RELAY
	}
	url: string
	switch {
	case strings.has_prefix(relay, "wss://"):
		url = fmt.tprintf("https://%s", relay[6:])
	case strings.has_prefix(relay, "ws://"):
		url = fmt.tprintf("http://%s", relay[5:])
	case:
		return "link.relay in the config is not a ws:// or wss:// address"
	}
	machine, secret: string
	{
		sync.guard(&l.lock)
		machine, secret = l.machine, l.secret
	}
	// The relay finds the machine by its address alone. The secret goes only in the hello.
	if machine != "" {
		url = fmt.tprintf("%s?machine=%s", url, net.percent_encode(machine, context.temp_allocator))
	} else {
		url = fmt.tprintf("%s?hint=%s", url, net.percent_encode(strings.to_lower(sys.machine().name, context.temp_allocator), context.temp_allocator))
	}
	ws, response := http.open_websocket({url = url, idle = WELCOME, cancel = &l.cancel})
	if ws == nil {
		return response.detail if response.failure != .None else fmt.tprintf("the relay's address answered with %d, not with a line", response.status)
	}
	{
		sync.guard(&l.lock)
		l.ws = ws
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"t":"hello","v":1`)
	if machine != "" {
		wire.str_member(&b, "machine", machine)
		wire.str_member(&b, "secret", secret)
	}
	strings.write_byte(&b, '}')
	http.send_text(ws, strings.to_string(b))
	said: [dynamic]byte
	defer delete(said)
	for {
		switch http.next_message(ws, &said) {
		case .Binary:
			continue
		case .Closed:
			return "the relay did not welcome this machine"
		case .Text:
		}
		answer, _ := wire.parse(string(said[:]), false, context.temp_allocator)
		switch wire.str(answer, "t") {
		case "refused":
			switch words := wire.str(answer, "why"); words {
			case "unknown machine", "wrong secret":
				return FORGOTTEN
			case:
				return fmt.tprintf("the relay refused this machine: %s", place_name(words))
			}
		case "welcome":
			http.limit_silence(ws, SILENCE)
			return welcome(l, answer)
		}
	}
}

@(private)
welcome :: proc(l: ^Link, answer: wire.Value) -> (why: string) {
	origin, address := wire.str(answer, "origin"), wire.str(answer, "address")
	// The origin is what a browser's request is judged by.
	if at, ok := http.parse_url(origin); !ok || at.path != "/" || strings.has_suffix(origin, "/") {
		return "the relay welcomed this machine without an address"
	}
	if _, ok := http.parse_url(address); !ok {
		address = origin
	}
	sync.guard(&l.lock)
	if secret := wire.str(answer, "secret"); secret != "" {
		l.machine, l.secret = strings.clone(wire.str(answer, "machine")), strings.clone(secret)
	}
	if l.machine == "" {
		return "the relay welcomed this machine without a name"
	}
	l.origin, l.address = strings.clone(origin), strings.clone(address)
	if problem := save(l); problem != "" {
		return problem
	}
	l.up, l.failures = true, 0
	delete(l.failure)
	l.failure = ""
	sync.cond_broadcast(&l.changed)
	return ""
}

// await_line waits for a line, or for a failure to get one.
@(private)
await_line :: proc(l: ^Link, limit: time.Duration) {
	until := time.tick_add(time.tick_now(), limit)
	sync.guard(&l.lock)
	failures := l.failures
	for l.on && !l.up && l.failures == failures {
		left := time.tick_diff(time.tick_now(), until)
		if left <= 0 {
			return
		}
		sync.cond_wait_with_timeout(&l.changed, &l.lock, left)
	}
}

// listen takes what comes down a line until it ends. It never waits for a flow.
@(private)
listen :: proc(l: ^Link) {
	said: [dynamic]byte
	defer delete(said)
	for {
		free_all(context.temp_allocator)
		switch http.next_message(l.ws, &said) {
		case .Closed:
			return
		case .Binary:
			if len(said) >= FRAME_HEAD {
				id := bits.from_be_u32((^u32)(raw_data(said))^)
				on_data(l, id, said[4], said[FRAME_HEAD:])
			}
		case .Text:
			text := string(said[:])
			control, _ := wire.parse(text, false, context.temp_allocator)
			id := u32(wire.integer(control, "s"))
			switch wire.str(control, "t") {
			case "open":
				on_open(l, id, text)
			case "end":
				on_end(l, id)
			case "reset":
				on_reset(l, id)
			}
		}
	}
}

// hold keeps the line from being closed under whoever writes to it. nil is none.
@(private)
hold :: proc(l: ^Link) -> ^http.Websocket {
	sync.guard(&l.lock)
	if !l.up {
		return nil
	}
	l.holders += 1
	return l.ws
}

@(private)
let_go :: proc(l: ^Link) {
	sync.guard(&l.lock)
	l.holders -= 1
	sync.cond_broadcast(&l.changed)
}

// pulse is the thread that shows the relay the line is alive, and tells the
// account the machine's address.
@(private)
pulse :: proc(l: ^Link) {
	pinged := time.tick_now()
	for {
		free_all(context.temp_allocator)
		{
			sync.guard(&l.lock)
			// The line may have come up since the last look, when nobody waited to hear it.
			if !is_owed(l) {
				sync.cond_wait_with_timeout(&l.changed, &l.lock, max(time.Second, PING - time.tick_since(pinged)))
			}
		}
		if time.tick_since(pinged) >= PING {
			pinged = time.tick_now()
			if ws := hold(l); ws != nil {
				http.send_text(ws, `{"t":"ping"}`)
				let_go(l)
			}
		}
		report(l)
	}
}

// is_owed says that a report is due. The caller holds the lock.
@(private)
is_owed :: proc(l: ^Link) -> bool {
	return l.up && (l.reported != l.machine || time.tick_diff(time.tick_now(), l.report_at) <= 0)
}

// report tells nodecode.ai the machine's name at the relay, when a sign-in left
// this home known there.
@(private)
report :: proc(l: ^Link) {
	context.allocator = context.temp_allocator
	machine: string
	{
		sync.guard(&l.lock)
		if !is_owed(l) {
			return
		}
		machine = strings.clone(l.machine)
	}
	why := ""
	next := REPORT_EVERY
	h, problem := home.open(l.host.root)
	id, poll := wire.str(h.auth, "machine_link", "request"), wire.str(h.auth, "machine_link", "poll")
	if problem != "" || id == "" || poll == "" {
		// Somebody may sign in meanwhile.
		next = time.Minute
	} else {
		b := strings.builder_make()
		strings.write_byte(&b, '{')
		wire.str_member(&b, "relay", machine)
		strings.write_byte(&b, '}')
		response := http.send({
			method = "POST", url = fmt.tprintf("%s/api/link/%s", home.account_url(), net.percent_encode(id)), body = strings.to_string(b), idle = 15 * time.Second,
			headers = {{"Accept", "application/json"}, {"Content-Type", "application/json"}, {"User-Agent", "nodecode-odin"}, {"Authorization", fmt.tprintf("Bearer %s", poll)}},
		})
		switch {
		case response.failure != .None:
			why = response.detail
		case response.status != 200:
			why = fmt.tprintf("it answered %d", response.status)
		}
		if why != "" {
			next = REPORT_AGAIN
		}
	}
	context.allocator = runtime.heap_allocator()
	sync.guard(&l.lock)
	delete(l.unreported)
	delete(l.reported)
	l.unreported, l.reported = strings.clone(why), strings.clone(machine)
	l.report_at = time.tick_add(time.tick_now(), next)
}
