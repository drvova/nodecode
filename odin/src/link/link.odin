// link puts the page of this machine within reach of any browser: over one
// connection out to a relay, which gives the machine an address. Nothing dials
// in. Every request that comes down the line is judged here, and a browser that
// nobody at the machine allowed gets the page that asks, and no more.
//
// The relay's protocol, the rules and the pairing page are those of the Lisp
// build's link cell (nodecode-ai/cells, rooms/nodecode-link, MIT License,
// copyright Nodecode AI). The identity is this build's own, since a relay holds
// one line a machine.
package link

import "../home"
import "../http"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:thread"
import "core:time"

Host :: struct {
	data:  rawptr,
	root:  string,
	// Takes a connected socket as a client of the gateway.
	adopt: proc(data: rawptr, fd: posix.FD),
	// Tells whoever is attached now. It is kept from the model: a code it could
	// read is one it could type.
	tell:  proc(data: rawptr, text: string, warning: bool),
	// Has the organism outlive its shells, or says why it will not.
	stay:  proc(data: rawptr) -> (problem: string),
}

Link :: struct {
	host:                             Host,
	keeping:                          bool,

	// Guards the rest, and what the flows share.
	lock:                             sync.Mutex,
	changed:                          sync.Cond,

	// Kept on disk.
	on:                               bool,
	machine, secret, origin, address: string,
	browsers:                         [dynamic]Browser,

	// The line. It lives until nobody holds it.
	ws:                               ^http.Websocket,
	up:                               bool,
	holders:                          int,
	cancel:                           http.Cancel,
	flows:                            map[u32]^Flow,
	// Dials that failed since the last welcome, why the last one did, and when
	// the next is due.
	failures:                         int,
	failure:                          string,
	next_dial:                        time.Tick,

	ask:                              Ask,
	asked:                            [dynamic]Asked,

	// The name that was last told to nodecode.ai, why it would not hear it, and
	// when it is told again.
	reported, unreported:             string,
	report_at:                        time.Tick,
}

Browser :: struct {
	id, hash, agent, place, allowed: string,
}

@(private)
file_of :: proc(l: ^Link) -> string {
	return fmt.tprintf("%s/odin/link.json", l.host.root)
}

// resume reads what is kept, and takes the line up again if it was on.
resume :: proc(l: ^Link) -> (problem: string) {
	context.allocator = runtime.heap_allocator()
	data, err := os.read_entire_file(file_of(l), context.temp_allocator)
	if err != nil {
		return fmt.aprintf("%s cannot be read: %v", file_of(l), err) if os.exists(file_of(l)) else ""
	}
	kept, ok := wire.parse(string(data))
	if !ok || !wire.is_object(kept) {
		return fmt.aprintf("%s is not a JSON object, so remote access is off", file_of(l))
	}
	sync.guard(&l.lock)
	l.machine, l.secret = wire.str(kept, "machine"), wire.str(kept, "secret")
	l.origin, l.address = wire.str(kept, "origin"), wire.str(kept, "address")
	for b in wire.array(kept, "browsers") {
		append(&l.browsers, Browser{wire.str(b, "id"), wire.str(b, "hash"), wire.str(b, "agent"), wire.str(b, "place"), wire.str(b, "allowed")})
	}
	if l.on = wire.at(kept, "on").(bool) or_else false; l.on {
		keep_line(l)
	}
	return ""
}

// save writes what is kept. The caller holds the lock.
@(private)
save :: proc(l: ^Link) -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"on":%t`, l.on)
	wire.str_member(&b, "machine", l.machine)
	wire.str_member(&b, "secret", l.secret)
	wire.str_member(&b, "origin", l.origin)
	wire.str_member(&b, "address", l.address)
	strings.write_string(&b, `,"browsers":[`)
	for browser in l.browsers {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", browser.id)
		// Never the cookie itself, so nothing here lets anybody in.
		wire.str_member(&b, "hash", browser.hash)
		wire.str_member(&b, "agent", browser.agent)
		wire.str_member(&b, "place", browser.place)
		wire.str_member(&b, "allowed", browser.allowed)
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}\n")
	return home.write_private(file_of(l), strings.to_string(b))
}

// keep_line starts the threads that keep the line, once. The caller holds the lock.
@(private)
keep_line :: proc(l: ^Link) {
	if !l.keeping {
		l.keeping = true
		thread.create_and_start_with_poly_data(l, keep, runtime.default_context(), .Normal, true)
		thread.create_and_start_with_poly_data(l, pulse, runtime.default_context(), .Normal, true)
	}
	l.next_dial = time.tick_now()
	sync.cond_broadcast(&l.changed)
}

HELP :: `/link            where it stands, and the browsers you allowed
/link on         put this machine's page within reach, at an address of its own
/link off        take it back: nothing reaches this machine any more
/link retry      dial the relay now
/link allow CODE let the browser in that shows this code
/link deny       turn the one that asks away
/link remove ID  a browser may no longer open this machine`

// command carries out the words after /link and says what came of it.
command :: proc(l: ^Link, words: string) -> string {
	verb, _, rest := strings.partition(strings.trim_space(words), " ")
	rest = strings.trim_space(rest)
	switch verb {
	case "", "status":
		return status(l, true)
	case "help":
		return HELP
	case "on":
		{
			sync.guard(&l.lock)
			was := l.on
			l.on = true
			if problem := save(l); problem != "" {
				l.on = was
				return problem
			}
			keep_line(l)
		}
		stays := l.host.stay(l.host.data)
		await_line(l, 5 * time.Second)
		text := status(l, true)
		if stays != "" {
			text = fmt.tprintf("%s\nit ends with the last nodecode that is open here: %s", text, stays)
		}
		return text
	case "off":
		problem: string
		{
			sync.guard(&l.lock)
			l.on = false
			problem = save(l)
			l.failures, l.failure = 0, ""
			http.stop(&l.cancel)
			sync.cond_broadcast(&l.changed)
		}
		if problem != "" {
			return fmt.tprintf("link: off for now, but the next start turns it on again: %s", problem)
		}
		return "link: off. Nothing reaches this machine through the relay"
	case "retry":
		{
			sync.guard(&l.lock)
			if !l.on {
				return "link: off. /link on turns it on"
			}
			l.next_dial = time.tick_now()
			sync.cond_broadcast(&l.changed)
		}
		await_line(l, 5 * time.Second)
		return status(l, false)
	case "allow":
		return allow(l, rest)
	case "deny":
		return deny(l)
	case "remove":
		return remove(l, rest)
	}
	return fmt.tprintf("link has no %s\n%s", verb, HELP)
}

@(private)
State :: enum {
	off,
	connecting,
	failing,
	on,
}

@(private)
state_of :: proc(l: ^Link) -> State {
	switch {
	case !l.on:
		return .off
	case l.up:
		return .on
	case l.failure != "":
		return .failing
	}
	return .connecting
}

// place_of is " in PLACE", when the relay named one.
@(private)
place_of :: proc(place: string) -> string {
	return fmt.tprintf(" in %s", place) if place != "" else ""
}

@(private)
seconds_to :: proc(at: time.Tick) -> int {
	return max(0, int(time.duration_seconds(time.tick_diff(time.tick_now(), at)) + 0.999))
}

@(private)
status :: proc(l: ^Link, picture: bool) -> string {
	sync.guard(&l.lock)
	b := strings.builder_make(context.temp_allocator)
	switch state_of(l) {
	case .off:
		strings.write_string(&b, "link: off. /link on puts this machine's page within reach of a browser elsewhere")
	case .connecting:
		strings.write_string(&b, "link: on, connecting")
	case .failing:
		fmt.sbprintf(&b, "link: on, but there is no line: %s. The next try is in %d s, /link retry tries now", l.failure, seconds_to(l.next_dial))
	case .on:
		fmt.sbprintf(&b, "link: on. This machine's page, for any browser you allow here:\n%s", l.address)
		if picture {
			fmt.sbprintf(&b, "\n%s", strings.trim_right(qr_text(qr_rows(l.address, allocator = context.temp_allocator)), "\n"))
		}
	}
	if is_waiting(l.ask) {
		fmt.sbprintf(&b, "\nasking: %s%s, with the code %s. /link allow %s lets it in, /link deny does not", l.ask.agent, place_of(l.ask.place), spoken(l.ask.code), l.ask.code)
	}
	for browser in l.browsers {
		fmt.sbprintf(&b, "\nallowed: %s  %s%s, since %s", browser.id, browser.agent, place_of(browser.place), browser.allowed)
	}
	if l.on && l.unreported != "" {
		fmt.sbprintf(&b, "\nnodecode.ai was not told the address: %s", l.unreported)
	}
	return strings.to_string(b)
}

// describe writes the same as members of a JSON object, for the page.
describe :: proc(l: ^Link, b: ^strings.Builder) {
	sync.guard(&l.lock)
	state := state_of(l)
	wire.str_member(b, "state", fmt.tprint(state))
	if state == .on {
		wire.str_member(b, "address", l.address)
		wire.member(b, "qr")
		strings.write_byte(b, '[')
		for row in qr_rows(l.address, allocator = context.temp_allocator) {
			wire.comma(b)
			wire.quote(b, row)
		}
		strings.write_byte(b, ']')
	}
	if state == .failing {
		wire.str_member(b, "failure", l.failure)
		fmt.sbprintf(b, `,"next_try_seconds":%d`, seconds_to(l.next_dial))
	}
	if is_waiting(l.ask) {
		strings.write_string(b, `,"ask":{`)
		wire.str_member(b, "code", spoken(l.ask.code))
		wire.str_member(b, "agent", l.ask.agent)
		wire.str_member(b, "place", l.ask.place)
		fmt.sbprintf(b, `,"seconds_left":%d}}`, seconds_to(l.ask.expires))
	}
	strings.write_string(b, `,"browsers":[`)
	for browser in l.browsers {
		wire.comma(b)
		strings.write_byte(b, '{')
		wire.str_member(b, "id", browser.id)
		wire.str_member(b, "agent", browser.agent)
		wire.str_member(b, "place", browser.place)
		wire.str_member(b, "allowed", browser.allowed)
		strings.write_byte(b, '}')
	}
	strings.write_byte(b, ']')
}
