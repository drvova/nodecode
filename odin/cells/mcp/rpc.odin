package mcp

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:wire"

// MCP is JSON-RPC 2.0. A Connection is one server reached: a program, whose
// lines a thread reads and another writes, or an address (http.odin). Several
// requests may be on their way in one; an answer finds its own by the id.

PROTOCOL :: "2025-06-18"
// The longest line or answer taken.
MOST :: 16 * 1024 * 1024
MOST_PAGES :: 16
MOST_TOOLS :: 256
// How often a request that waits looks at what its program says on the side.
LOOK :: 500 * time.Millisecond
// An address to sign in at counts once it stood this long without an answer.
SETTLED :: 2 * time.Second
SIGN_IN_WAIT :: 10 * time.Minute

// lock guards every Server, Connection and Fetch, and changed is broadcast when
// one of them does. Nothing of nc is called with it held: that may not return.
lock: sync.Mutex
changed: sync.Cond
threads: int

Connection :: struct {
	// Who is told when it ends or its tools change; nil in tests.
	owner:                  ^Server,
	name:                   string,
	timeout:                time.Duration,
	is_http:                bool,
	// It is freed by the last who holds it.
	holders:                int,
	last_id:                int,
	closing, ended:         bool,
	// Why it ended.
	why:                    string,

	// A program's.
	child:                  Child,
	waiting:                [dynamic]^Waiter,
	outbox:                 [dynamic]string,
	log:                    string,
	// How much of the log was there before, and how much was looked at.
	log_start, log_at:      i64,
	looked:                 time.Tick,
	asked:                  Asked,

	// An address's.
	http:                   Http,
}

Waiter :: struct {
	id:     int,
	answer: string,
	done:   bool,
}

// Asked is an address that a program printed for a person to sign in at. Such
// a one, as mcp-remote is, holds every request until a browser came back to it.
Asked :: struct {
	url, redirect: string,
	seen:          time.Tick,
}

Trouble :: enum {
	None,
	// No answer in time. The connection stays, and the late answer is let go.
	Late,
	// The connection cannot be used any more.
	Gone,
	// The server answered with an error.
	Refused,
	// A person must sign in first.
	Sign_In,
	// The server forgot the session, and with it did nothing.
	Expired,
}

Problem :: struct {
	kind: Trouble,
	text: string,
}

// spawn runs a body on a thread of its own, which on_stop waits for.
spawn :: proc(data: rawptr, body: proc(data: rawptr)) {
	context.allocator = runtime.heap_allocator()
	sync.atomic_add(&threads, 1)
	thread.create_and_start_with_poly_data2(data, body, proc(data: rawptr, body: proc(data: rawptr)) {
		body(data)
		sync.atomic_sub(&threads, 1)
	}, self_cleanup = true)
}

left_until :: proc(until: time.Tick) -> time.Duration {
	return time.tick_diff(time.tick_now(), until)
}

// pause waits for something to change, at most so long. The caller holds the lock.
pause :: proc(most: time.Duration) {
	if most > 0 {
		sync.cond_wait_with_timeout(&changed, &lock, max(most, time.Millisecond))
	}
}

// let_go is for who held a connection. The caller holds the lock.
let_go :: proc(c: ^Connection) {
	c.holders -= 1
	if c.holders > 0 {
		return
	}
	context.allocator = runtime.heap_allocator()
	if !c.is_http {
		child_let_go(&c.child)
	}
	for text in c.outbox {
		delete(text)
	}
	delete(c.outbox)
	delete(c.waiting)
	for text in ([]string{c.why, c.log, c.asked.url, c.asked.redirect, c.http.session, c.http.protocol}) {
		delete(text)
	}
	for h in c.http.headers {
		delete(h.value)
	}
	delete(c.http.headers)
	free(c)
}

// frame is a message of ours: a request, or without an id a notification.
frame :: proc(id: int, method, params: string) -> string {
	b := strings.builder_make(runtime.heap_allocator())
	strings.write_string(&b, `{"jsonrpc":"2.0"`)
	if id > 0 {
		wire.raw_member(&b, "id", fmt.tprint(id))
	}
	wire.str_member(&b, "method", method)
	wire.raw_member(&b, "params", params if params != "" else "{}")
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

// put sends a line to a program. The caller holds the lock.
put :: proc(c: ^Connection, text: string) {
	append(&c.outbox, text)
	sync.cond_broadcast(&changed)
}

notify :: proc(c: ^Connection, method: string, until: time.Tick) -> (problem: Problem) {
	if c.is_http {
		_, problem = post(c, frame(0, method, ""), 0, until)
		return
	}
	sync.guard(&lock)
	put(c, frame(0, method, ""))
	return
}

// request asks and waits for the answer. A patient one goes on waiting, and
// says so of its server, while a person signs in to it. Its result is in
// temporary memory.
request :: proc(c: ^Connection, method, params: string, until: time.Tick, patient := false) -> (result: wire.Value, problem: Problem) {
	context.allocator = context.temp_allocator
	if c.is_http {
		id := sync.atomic_add(&c.last_id, 1) + 1
		answer: wire.Value
		answer, problem = post(c, frame(id, method, params), id, until)
		if problem.kind != .None {
			return
		}
		return outcome(answer)
	}
	until := until
	started := time.tick_now()
	w := new(Waiter, runtime.heap_allocator())
	defer free(w, runtime.heap_allocator())
	sync.guard(&lock)
	c.last_id += 1
	w.id = c.last_id
	append(&c.waiting, w)
	put(c, frame(w.id, method, params))
	defer for each, i in c.waiting {
		if each == w {
			unordered_remove(&c.waiting, i)
			break
		}
	}
	signing := false
	for !w.done && !c.ended && !cell.ending() && left_until(until) > 0 {
		pause(min(left_until(until), LOOK))
		if w.done || signing || !sign_in_stands(c) {
			continue
		}
		if !patient {
			return nil, {.Sign_In, sign_in_text(c)}
		}
		signing = true
		until = time.tick_add(time.tick_now(), SIGN_IN_WAIT)
		if c.owner != nil && c.owner.connection == c {
			c.owner.state = .Signing_In
			sync.cond_broadcast(&changed)
		}
	}
	switch {
	case w.done:
		answer, _ := wire.parse(w.answer)
		delete(w.answer, runtime.heap_allocator())
		return outcome(answer)
	case cell.ending():
		return nil, {.Gone, "the cell is being turned off"}
	case c.ended:
		return nil, {.Gone, strings.clone(c.why)}
	}
	if method != "initialize" {
		put(c, frame(0, "notifications/cancelled", fmt.tprintf(`{{"requestId":%d,"reason":"it took too long"}}`, w.id)))
	}
	return nil, late(method, time.tick_since(started))
}

late :: proc(what: string, after: time.Duration) -> Problem {
	return {.Late, fmt.tprintf("no answer to %s within %.0f s", what, time.duration_seconds(after))}
}

// outcome is what an answer says.
outcome :: proc(answer: wire.Value) -> (result: wire.Value, problem: Problem) {
	if said := wire.at(answer, "error"); said != nil && !is_null(said) {
		text := wire.str(said, "message")
		return nil, {.Refused, fmt.tprintf("%s (code %d)", text if text != "" else "it gave no reason", wire.integer(said, "code"))}
	}
	return wire.at(answer, "result"), {}
}

is_null :: proc(value: wire.Value) -> bool {
	encoded := strings.builder_make(context.temp_allocator)
	wire.encode(&encoded, value)
	return strings.to_string(encoded) == "null"
}

// took is a line that came from a program.
took :: proc(c: ^Connection, line: string) {
	context.allocator = context.temp_allocator
	message, ok := wire.parse(line)
	if !ok || !wire.is_object(message) {
		// What starts a server may print a word of its own.
		return
	}
	sync.guard(&lock)
	if heard(c, message) {
		return
	}
	id, _ := wire.integer(message, "id")
	for w in c.waiting {
		if w.id == id && !w.done {
			w.answer, w.done = strings.clone(line, runtime.heap_allocator()), true
		}
	}
	// It answers, so nothing it printed holds it.
	forget_asked(c)
	c.log_at = size_of_file(c.log)
	sync.cond_broadcast(&changed)
}

// heard takes what a server says of itself. false for an answer. The caller
// holds the lock.
heard :: proc(c: ^Connection, message: wire.Value) -> bool {
	method := wire.str(message, "method")
	if method == "" {
		return false
	}
	if id := wire.at(message, "id"); id != nil {
		if !c.is_http {
			b := strings.builder_make(runtime.heap_allocator())
			strings.write_string(&b, `{"jsonrpc":"2.0","id":`)
			wire.encode(&b, id)
			switch method {
			case "ping":
				strings.write_string(&b, `,"result":{}}`)
			case "elicitation/create":
				strings.write_string(&b, `,"result":{"action":"decline"}}`)
			case:
				strings.write_string(&b, `,"error":{"code":-32601,"message":"this client does not offer that"}}`)
			}
			put(c, strings.to_string(b))
		}
	} else if method == "notifications/tools/list_changed" && c.owner != nil {
		c.owner.stale = true
		renew(c.owner)
	}
	return true
}

read_lines :: proc(data: rawptr) {
	c := (^Connection)(data)
	kept: [dynamic]byte
	defer delete(kept)
	chunk: [16384]byte
	why := ""
	for {
		n, open := child_read(&c.child, chunk[:])
		if !open {
			break
		}
		seen := len(kept)
		append(&kept, ..chunk[:n])
		start := 0
		for at in seen ..< len(kept) {
			if kept[at] == '\n' {
				took(c, string(kept[start:at]))
				start = at + 1
			}
		}
		remove_range(&kept, 0, start)
		free_all(context.temp_allocator)
		if len(kept) > MOST {
			why = fmt.tprintf("it sent a line of over %d MB", MOST >> 20)
			break
		}
	}

	sync.guard(&lock)
	c.why = strings.clone(end_of(c, why))
	c.ended = true
	if s := c.owner; s != nil && s.connection == c && s.state == .Ready {
		fail(s, c.why)
	}
	sync.cond_broadcast(&changed)
	let_go(c)
}

// end_of sees a program off that has closed its output, with all it started,
// and says how it ended. The caller holds the lock.
@(private = "file")
end_of :: proc(c: ^Connection, why: string) -> string {
	deadline := time.tick_add(time.tick_now(), time.Second)
	forced := why != ""
	for !child_exited(&c.child) {
		if forced || left_until(deadline) <= 0 {
			child_end(&c.child, true)
			forced = true
		}
		sync.unlock(&lock)
		time.sleep(10 * time.Millisecond)
		sync.lock(&lock)
	}
	how := why
	if how == "" {
		how = "it closed its output" if forced else fmt.tprintf("its program ended with %d", c.child.code)
	}
	return with_log(c, how)
}

// with_log adds the last a program said on the side, and where all of it is.
with_log :: proc(c: ^Connection, text: string) -> string {
	tail, _ := tail_of(c.log, c.log_start, 600)
	said := strings.trim_space(strings.to_valid_utf8(tail, "?", context.temp_allocator))
	return fmt.tprintf("%s; %s%s", text, fmt.tprintf("it said:\n%s\nSee ", said) if said != "" else "see ", c.log)
}

write_lines :: proc(data: rawptr) {
	c := (^Connection)(data)
	sync.guard(&lock)
	for !c.closing && !c.ended {
		if len(c.outbox) == 0 {
			if len(c.waiting) == 0 {
				sync.cond_wait(&changed, &lock)
				continue
			}
			pause(LOOK)
			if time.tick_since(c.looked) >= LOOK {
				look(c)
				// What it left behind may hold its output open.
				child_exited(&c.child)
				free_all(context.temp_allocator)
			}
			continue
		}
		text := c.outbox[0]
		ordered_remove(&c.outbox, 0)
		sync.unlock(&lock)
		sent := child_write(&c.child, text, &c.closing) && child_write(&c.child, "\n", &c.closing)
		delete(text)
		sync.lock(&lock)
		if !sent {
			// It ends, and its reader tells of that.
			break
		}
	}
	child_hush(&c.child)
	let_go(c)
}

// connect_program starts a server's program. The caller becomes a holder.
connect_program :: proc(s: ^Server) -> (c: ^Connection, problem: Maybe(string)) {
	environment := child_environment(s.spec) or_return
	log := fmt.tprintf("%s/%s.stderr.log", folder, s.spec.file)
	start := size_of_file(log)
	if start > 1024 * 1024 {
		os.remove(log)
		start = 0
	}
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, s.spec.command)
	append(&argv, ..s.spec.args)
	child := child_start(argv[:], environment, log, s.spec.project) or_return
	c = new(Connection, runtime.heap_allocator())
	c.outbox = make([dynamic]string, runtime.heap_allocator())
	c.waiting = make([dynamic]^Waiter, runtime.heap_allocator())
	c.owner, c.name, c.timeout, c.child = s, s.spec.name, s.spec.timeout, child
	c.log = strings.clone(log, runtime.heap_allocator())
	c.log_start, c.log_at = start, start
	c.holders = 3
	spawn(c, read_lines)
	spawn(c, write_lines)
	return
}

// shut ends a connection. A program is asked to go by the end of its input,
// then by a signal, and then is ended with all that it started.
shut :: proc(c: ^Connection) {
	sync.guard(&lock)
	if c.closing {
		return
	}
	sync.atomic_store(&c.closing, true)
	sync.cond_broadcast(&changed)
	if c.is_http {
		c.ended = true
		sync.unlock(&lock)
		end_session(c)
		sync.lock(&lock)
		return
	}
	for step in 0 ..< 3 {
		deadline := time.tick_add(time.tick_now(), 300 * time.Millisecond if cell.ending() else time.Second)
		for !c.ended && left_until(deadline) > 0 {
			pause(left_until(deadline))
		}
		if c.ended {
			return
		}
		if step < 2 {
			child_end(&c.child, step == 1)
		}
	}
}

// What a program says on the side.

size_of_file :: proc(path: string) -> i64 {
	info, err := os.stat(path, context.temp_allocator)
	return info.size if err == nil else 0
}

// tail_of reads what a file has past a place, at most its last bytes, and only
// from the beginning of a line. end is how far it read.
tail_of :: proc(path: string, from: i64, most: i64) -> (text: string, end: i64) {
	size := size_of_file(path)
	start := max(from, size - most)
	file, err := os.open(path)
	if err != nil {
		return "", from
	}
	defer os.close(file)
	bytes := make([]byte, int(max(size - start, 0)), context.temp_allocator)
	n, _ := os.read_at(file, bytes, start)
	text, end = string(bytes[:max(n, 0)]), start + i64(max(n, 0))
	if start > from {
		text = text[strings.index_byte(text, '\n') + 1:]
	}
	return
}

forget_asked :: proc(c: ^Connection) {
	delete(c.asked.url, runtime.heap_allocator())
	delete(c.asked.redirect, runtime.heap_allocator())
	c.asked = {}
}

// look finds an address to sign in at that a program printed. Its writer does
// that while requests wait. The caller holds the lock.
@(private = "file")
look :: proc(c: ^Connection) {
	text, end := tail_of(c.log, c.log_at, 64 * 1024)
	// Half a line waits for its other half.
	whole := strings.last_index_byte(text, '\n') + 1
	c.looked, c.log_at = time.tick_now(), end - i64(len(text) - whole)
	lines := text[:whole]
	for line in strings.split_lines_iterator(&lines) {
		if url, redirect := address_to_sign_in(line); url != "" {
			forget_asked(c)
			c.asked = {strings.clone(url, runtime.heap_allocator()), strings.clone(redirect, runtime.heap_allocator()), time.tick_now()}
		}
	}
}

// sign_in_stands says whether an address to sign in at stood long enough to
// mean that nothing is answered before. The caller holds the lock.
sign_in_stands :: proc(c: ^Connection) -> bool {
	age := time.tick_since(c.asked.seen)
	return c.asked.url != "" && age >= SETTLED && age < SIGN_IN_WAIT
}

// address_to_sign_in is an address in a line that asks for an OAuth code, and
// where its answer goes.
address_to_sign_in :: proc(line: string) -> (url, redirect: string) {
	for start := 0; start < len(line); {
		at := strings.index(line[start:], "http")
		if at < 0 {
			return
		}
		start += at
		end := strings.index_any(line[start:], " \t\r\"'<>")
		word := strings.trim_right(line[start:] if end < 0 else line[start:start + end], ".,;)")
		a, ok := address_of(word)
		if ok && parameter(a.query, "response_type") == "code" && parameter(a.query, "client_id") != "" {
			return word, parameter(a.query, "redirect_uri")
		}
		start += len("http")
	}
	return
}

sign_in_text :: proc(c: ^Connection) -> string {
	return fmt.tprintf("%s needs a sign-in. The operator opens %s and approves it; its program waits for the browser at %s. From a browser on another machine, /mcp login %s ADDRESS takes the address it landed on", c.name, c.asked.url, c.asked.redirect if c.asked.redirect != "" else "an address of its own", c.name)
}
