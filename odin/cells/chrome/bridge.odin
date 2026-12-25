package chrome

import "base:runtime"
import "core:crypto"
import "core:encoding/hex"
import "core:fmt"
import "core:net"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:wire"

// The bridge is the HTTP server that the extension asks for work: GET /next is
// held back until there is a command, POST /result brings what came of it. POST
// /command is for another process of the same home, see relay.odin. The wire is
// that of the Lisp cell, so either build may serve the other.
//
// Loopback is open to every account of the machine and to every site a browser
// shows. So a request must name this server as its host; one that moves a command
// must carry the secret, which only this account can read; and one of a browser's
// must come from the extension that was loaded from this home's folder.

MAX_HEAD :: 16 * 1024
// A full page's screenshot is one result, of base64 inside JSON.
MAX_BODY :: 16 * 1024 * 1024
MAX_VISITS :: 64
HEAD_PATIENCE :: 10 * time.Second
BODY_PATIENCE :: 30 * time.Second
DEFAULT_SECONDS :: 30.0

Bridge :: struct {
	port:              int,
	// The extension's, of its manifest. It reloads itself when it hears of a newer version.
	version, name:     string,
	secret:            string,
	// How long a poll is held, less than the 25 s after which Chrome gives a worker up;
	// how long a profile counts as polling after it was last heard; and how often
	// the port is tried while another process has it.
	hold, quiet, retry: time.Duration,

	// Guards the rest, and news is told of each change in it.
	lock:              sync.Mutex,
	news:              sync.Cond,
	// The only extension a request may come from. The first with the secret when empty.
	origin:            string,
	serving, stopping: bool,
	listener:          net.TCP_Socket,
	// Why the port could not be had.
	refused:           net.Network_Error,
	visits:            [dynamic]net.TCP_Socket,
	// Every command without a result yet, the oldest first.
	pending:           [dynamic]^Pending,
	profiles:          [dynamic]Profile,
	last_seen:         time.Time,
	client:            string,
	// Of another extension that has the secret, and of one that has not.
	other_seen:        time.Time,
	other:             string,
	unauthorized_seen: time.Time,
}

// A Chrome profile that runs the extension. All that load this home's folder share
// its name and secret, so a command would go to whichever asks first.
Profile :: struct {
	id:   string,
	seen: time.Time,
}

// Pending is on the heap, strings and all: whoever sends may be stopped, and is
// then never heard of again. What it left goes unsent once its time is up.
Pending :: struct {
	id, action, params:  string,
	until:               time.Tick,
	delivered, settled:  bool,
	// The body of its /result, or why there is none.
	outcome, failure:    string,
}

Kind :: enum {
	// The extension tried, and says why it could not.
	Failed,
	Timeout,
	Offline,
}

Trouble :: struct {
	kind: Kind,
	text: string,
}

// Failure is nil when all went well.
Failure :: union {
	Trouble,
}

make_bridge :: proc(port: int, version, name, secret, origin: string) -> ^Bridge {
	// What the bridge keeps outlives whoever brought it.
	context.allocator = runtime.heap_allocator()
	b := new(Bridge)
	b.visits, b.pending, b.profiles = make([dynamic]net.TCP_Socket), make([dynamic]^Pending), make([dynamic]Profile)
	b.port, b.version, b.name, b.secret, b.origin = port, strings.clone(version), strings.clone(name), strings.clone(secret), strings.clone(origin)
	b.hold, b.quiet, b.retry = 25 * time.Second, 35 * time.Second, 5 * time.Second
	return b
}

random_text :: proc($BYTES: int, allocator := context.allocator) -> string {
	raw: [BYTES]byte
	crypto.rand_bytes(raw[:])
	return string(hex.encode(raw[:], allocator))
}

// claim takes the port, unless this process has it or cannot have it. true means
// that commands go through here, false that another process has the extension.
claim :: proc(b: ^Bridge) -> bool {
	sync.guard(&b.lock)
	if b.stopping || b.serving {
		return b.serving && !b.stopping
	}
	listener, err := net.listen_tcp({net.IP4_Loopback, b.port}, MAX_VISITS)
	b.refused = err
	if err != nil {
		return false
	}
	keep_private(listener)
	b.listener, b.serving = listener, true
	sync.cond_broadcast(&b.news)
	return true
}

// work serves the port, or waits for it to be free, until the bridge is closed.
work :: proc(b: ^Bridge) {
	context.allocator = runtime.heap_allocator()
	for {
		claimed := claim(b)
		{
			sync.guard(&b.lock)
			if b.stopping && !b.serving {
				return
			}
			if !claimed && !b.stopping {
				sync.cond_wait_with_timeout(&b.news, &b.lock, b.retry)
				continue
			}
		}
		serve(b)
	}
}

@(private)
serve :: proc(b: ^Bridge) {
	Visit :: struct {
		b:      ^Bridge,
		socket: net.TCP_Socket,
	}
	for {
		{
			sync.guard(&b.lock)
			if b.stopping {
				net.close(b.listener)
				b.serving = false
				sync.cond_broadcast(&b.news)
				return
			}
		}
		if !readable(b.listener, 200 * time.Millisecond) {
			continue
		}
		socket, _, err := net.accept_tcp(b.listener)
		if err != nil {
			time.sleep(50 * time.Millisecond)
			continue
		}
		keep_private(socket)
		sync.guard(&b.lock)
		if len(b.visits) >= MAX_VISITS {
			net.close(socket)
			continue
		}
		append(&b.visits, socket)
		thread.create_and_start_with_poly_data(Visit{b, socket}, proc(v: Visit) {
			visit(v.b, v.socket)
			sync.guard(&v.b.lock)
			for other, i in v.b.visits {
				if other == v.socket {
					unordered_remove(&v.b.visits, i)
					break
				}
			}
			net.close(v.socket)
			sync.cond_broadcast(&v.b.news)
		}, nil, .Normal, true)
	}
}

// close fails what waits for a result, lets the polls go with nothing, and gives
// the port back.
close :: proc(b: ^Bridge) {
	sync.guard(&b.lock)
	b.stopping = true
	for p in b.pending {
		if !p.settled {
			p.settled, p.failure = true, strings.clone("the Chrome bridge stopped", runtime.heap_allocator())
		}
	}
	sync.cond_broadcast(&b.news)
	started := time.tick_now()
	hung_up: bool
	for b.serving || len(b.visits) > 0 {
		left := 3 * time.Second - time.tick_since(started)
		if left <= 0 {
			return
		}
		if !hung_up && left < 2 * time.Second {
			hung_up = true
			for socket in b.visits {
				net.shutdown(socket, .Both)
			}
		}
		sync.cond_wait_with_timeout(&b.news, &b.lock, min(left, 100 * time.Millisecond))
	}
}

// send gives the extension a command, params as JSON, and waits for its result,
// which is in temporary memory.
send :: proc(b: ^Bridge, action, params: string, seconds: f64 = DEFAULT_SECONDS) -> (result: wire.Value, failure: Failure) {
	context.allocator = runtime.heap_allocator()
	limit := time.Duration(seconds * f64(time.Second))
	p := new(Pending)
	p.id, p.action, p.params = random_text(16), strings.clone(action), strings.clone(params)
	p.until = time.tick_add(time.tick_now(), limit)
	defer {
		delete(p.id)
		delete(p.action)
		delete(p.params)
		delete(p.outcome)
		delete(p.failure)
		free(p)
	}
	sync.guard(&b.lock)
	if b.stopping || !b.serving {
		return nil, Trouble{.Offline, "the Chrome bridge is not running; ask the user to run /chrome doctor"}
	}
	if profiles := live_profiles(b); profiles > 1 {
		return nil, Trouble{.Failed, fmt.tprintf("%d Chrome profiles run '%s' against this bridge, so a command would go to whichever asks first, and a tab id from one is unknown to the other. Turn it off at chrome://extensions in every profile but the one to drive; commands work again within half a minute.", profiles, b.name)}
	}
	append(&b.pending, p)
	sync.cond_broadcast(&b.news)
	for !p.settled {
		left := time.tick_diff(time.tick_now(), p.until)
		if left <= 0 {
			break
		}
		sync.cond_wait_with_timeout(&b.news, &b.lock, left)
	}
	for other, i in b.pending {
		if other == p {
			ordered_remove(&b.pending, i)
			break
		}
	}
	switch {
	case !p.settled:
		return nil, Trouble{.Timeout, fmt.tprintf("Timed out after %v s: %s", seconds, unanswered(b, p.delivered))}
	case p.failure != "":
		return nil, Trouble{.Offline, strings.clone(p.failure, context.temp_allocator)}
	}
	body, _ := wire.parse(p.outcome, allocator = context.temp_allocator)
	if wire.at(body, "ok").(bool) or_else false {
		return wire.at(body, "result"), nil
	}
	why := wire.str(body, "error")
	return nil, Trouble{.Failed, why if why != "" else "the Chrome extension could not do it, and does not say why"}
}

// unanswered is what keeps results from coming, as far as it can be told. The
// caller holds the lock.
@(private)
unanswered :: proc(b: ^Bridge, delivered: bool) -> string {
	RELOAD :: "reload 'Nodecode Chrome Connector' at chrome://extensions"
	age, seen := since(b.last_seen)
	switch {
	case delivered:
		return "the Chrome extension received the command but never returned a result. The action may take long, or the result was lost. Ask the user to run /chrome doctor; if it persists, to " + RELOAD + "."
	case seen && age <= 60:
		return fmt.tprintf("the Chrome extension is polling (last seen %d s ago) but did not pick up this command in time. Retry; if it persists, ask the user to %s.", age, RELOAD)
	case recent(b.other_seen):
		return fmt.tprintf("Chrome has '%s' polling instead of '%s'. Ask the user to remove it at chrome://extensions and to run /chrome install.", b.other, b.name)
	case recent(b.unauthorized_seen):
		return "an extension is polling without this bridge's secret, most likely one from before it. Ask the user to " + RELOAD + ", or to run /chrome install and load the folder it names."
	}
	last := fmt.tprintf("last seen %d s ago", age) if seen else "never seen"
	return fmt.tprintf("the Chrome extension is not polling (%s). Ask the user to run /chrome install, to load the folder it names in their normal Chrome profile, and to keep that Chrome open.", last)
}

@(private)
since :: proc(t: time.Time) -> (seconds: int, ever: bool) {
	return int(time.duration_seconds(time.since(t))), t != {}
}

@(private)
recent :: proc(t: time.Time) -> bool {
	age, ever := since(t)
	return ever && age < 60
}

// live_profiles counts those that ask, and forgets the others. One that asks does
// so again as soon as it is answered, so it is never quiet for longer than a poll
// is held, but for a command that takes longer. The caller holds the lock.
@(private)
live_profiles :: proc(b: ^Bridge) -> int {
	for i := len(b.profiles) - 1; i >= 0; i -= 1 {
		if time.since(b.profiles[i].seen) >= b.quiet {
			delete(b.profiles[i].id, runtime.heap_allocator())
			unordered_remove(&b.profiles, i)
		}
	}
	return len(b.profiles)
}

Header :: struct {
	name, value: string,
}

Request :: struct {
	method, path, query: string,
	// Names in small letters.
	headers:             []Header,
	// What came with the head.
	early:               []byte,
}

Answer :: struct {
	status:       int,
	body:         string,
	// The extension may read it, and what version is expected of it.
	shared, says: bool,
}

header :: proc(r: Request, name: string) -> string {
	for h in r.headers {
		if h.name == name {
			return h.value
		}
	}
	return ""
}

@(private)
visit :: proc(b: ^Bridge, socket: net.TCP_Socket) {
	context.allocator = context.temp_allocator
	_ = net.set_option(socket, .Send_Timeout, 10 * time.Second)
	r, status := read_head(socket)
	if status == 0 {
		return
	}
	a := refusal(status, "malformed request") if status != 200 else answer(b, r, socket)
	out := strings.builder_make()
	fmt.sbprintf(&out, "HTTP/1.1 %d \r\nContent-Type: application/json; charset=utf-8\r\nCache-Control: no-store\r\nConnection: close\r\nContent-Length: %d\r\n", a.status, len(a.body))
	if a.says {
		fmt.sbprintf(&out, "X-Pi-Chrome-Version: %s\r\n", b.version)
	}
	if origin := header(r, "origin"); a.shared && is_extension(origin) {
		fmt.sbprintf(&out, "Access-Control-Allow-Origin: %s\r\nAccess-Control-Allow-Methods: GET,POST,OPTIONS\r\nAccess-Control-Allow-Headers: content-type, authorization\r\nAccess-Control-Expose-Headers: x-pi-chrome-version\r\nVary: Origin\r\n", origin)
	}
	fmt.sbprintf(&out, "\r\n%s", a.body)
	if _, err := net.send_tcp(socket, out.buf[:]); err != nil {
		return
	}
	// To close with a body unread would take the answer from who still sends it.
	net.shutdown(socket, .Send)
	rest: [4096]byte
	for until := after(2 * time.Second); readable(socket, remains(until)); {
		if n, err := net.recv_tcp(socket, rest[:]); n <= 0 || err != nil {
			return
		}
	}
}

@(private)
after :: proc(limit: time.Duration) -> time.Tick {
	return time.tick_add(time.tick_now(), limit)
}

@(private)
remains :: proc(until: time.Tick) -> time.Duration {
	return max(time.tick_diff(time.tick_now(), until), 0)
}

// read_head answers 0 when nobody is there to hear more.
@(private)
read_head :: proc(socket: net.TCP_Socket) -> (r: Request, status: int) {
	got := make([dynamic]byte)
	until := after(HEAD_PATIENCE)
	end := -1
	for end < 0 {
		piece: [4096]byte
		if len(got) > MAX_HEAD {
			return {}, 431
		}
		if !readable(socket, remains(until)) {
			return
		}
		n, err := net.recv_tcp(socket, piece[:])
		if n <= 0 || err != nil {
			return
		}
		append(&got, ..piece[:n])
		end = strings.index(string(got[:]), "\r\n\r\n")
	}
	if end > MAX_HEAD {
		return {}, 431
	}
	r.early = got[end + 4:]
	lines := strings.split(string(got[:end]), "\r\n")
	words := strings.split(lines[0], " ")
	if len(words) != 3 || !strings.has_prefix(words[1], "/") || !strings.has_prefix(words[2], "HTTP/1.") {
		return {}, 400
	}
	r.method = words[0]
	r.path, _, r.query = strings.partition(words[1], "?")
	headers := make([]Header, len(lines) - 1)
	for line, i in lines[1:] {
		for c in transmute([]byte)line {
			if c < ' ' && c != '\t' {
				return {}, 400
			}
		}
		name, colon, value := strings.partition(line, ":")
		if colon == "" {
			return {}, 400
		}
		headers[i] = {strings.to_lower(name), strings.trim_space(value)}
	}
	r.headers = headers
	return r, 200
}

@(private)
read_body :: proc(r: Request, socket: net.TCP_Socket) -> (body: wire.Value, text: string, refused: Answer) {
	length, ok := strconv.parse_uint(header(r, "content-length"), 10)
	switch {
	case !ok, length == 0:
		return nil, "", refusal(400, "request body required")
	case length > MAX_BODY:
		return nil, "", refusal(413, "request body too large")
	}
	whole := make([]byte, length)
	at := copy(whole, r.early)
	for until := after(BODY_PATIENCE); at < len(whole); {
		if !readable(socket, remains(until)) {
			return nil, "", refusal(408, "request body took too long")
		}
		n, err := net.recv_tcp(socket, whole[at:])
		if n <= 0 || err != nil {
			return nil, "", refusal(400, "request body ended early")
		}
		at += n
	}
	text = string(whole)
	if body, ok = wire.parse(text); !ok || !wire.is_object(body) {
		return nil, "", refusal(400, "invalid JSON")
	}
	return
}

@(private)
refusal :: proc(status: int, text: string) -> Answer {
	return {status = status, body = fmt.tprintf(`{{"ok":false,"error":%s}}`, cell.quoted(text))}
}

@(private)
is_extension :: proc(origin: string) -> bool {
	return strings.has_prefix(origin, "chrome-extension://")
}

@(private)
answer :: proc(b: ^Bridge, r: Request, socket: net.TCP_Socket) -> (a: Answer) {
	host, origin, site := header(r, "host"), header(r, "origin"), header(r, "sec-fetch-site")
	if host != fmt.tprintf("127.0.0.1:%d", b.port) && host != fmt.tprintf("localhost:%d", b.port) {
		// A site can give its own name this address.
		return refusal(403, "host not allowed")
	}
	next, result := r.method == "GET" && r.path == "/next", r.method == "POST" && r.path == "/result"
	switch {
	case next, result, r.method == "OPTIONS":
		if origin != "" && !is_extension(origin) || origin == "" && site != "" && site != "none" && site != "same-origin" {
			return refusal(403, "browser origin not allowed")
		}
		if r.method == "OPTIONS" {
			a = {status = 200, body = `{"ok":true}`}
		} else if !authorized(b, r) {
			if next {
				// It takes nothing, but hears the version: an extension from before the
				// secret then reloads itself onto one that sends it.
				sync.guard(&b.lock)
				b.unauthorized_seen = time.now()
				a = {status = 200, body = fmt.tprintf(`{{"type":"none","reason":"unauthorized","expectedExtensionVersion":"%s"}}`, b.version)}
			} else {
				a = refusal(401, "the bridge secret is missing or wrong")
			}
		} else if is_foreign(b, origin) {
			a = refusal(403, "another extension holds this bridge")
		} else {
			a = poll(b, r, socket) if next else settle(b, r, socket)
		}
		a.shared, a.says = true, next && a.status == 200
		return
	case r.method == "GET" && r.path == "/status":
		return {status = 200, body = status_json(b)}
	case r.method == "POST" && r.path == "/command":
		switch {
		case origin != "", site != "":
			return refusal(403, "Chrome commands are accepted only from local processes")
		case !authorized(b, r):
			return refusal(401, "the bridge secret is missing or wrong")
		}
		return command(b, r, socket)
	}
	return refusal(404, "not found")
}

@(private)
authorized :: proc(b: ^Bridge, r: Request) -> bool {
	SCHEME :: "Bearer "
	said := header(r, "authorization")
	if b.secret == "" || len(said) <= len(SCHEME) || !strings.equal_fold(said[:len(SCHEME)], SCHEME) {
		return false
	}
	return crypto.compare_constant_time(transmute([]byte)strings.trim_space(said[len(SCHEME):]), transmute([]byte)b.secret) == 1
}

// is_foreign is asked of a request that has the secret only.
@(private)
is_foreign :: proc(b: ^Bridge, origin: string) -> bool {
	if origin == "" {
		return false
	}
	sync.guard(&b.lock)
	if b.origin == "" {
		b.origin = strings.clone(origin, runtime.heap_allocator())
	}
	return origin != b.origin
}

// note keeps who a request is from. ours is false for another extension's.
@(private)
note :: proc(b: ^Bridge, query: string) -> (ours: bool) {
	name, instance: string
	named: bool
	rest := query
	for pair in strings.split_iterator(&rest, "&") {
		key, _, value := strings.partition(pair, "=")
		switch key {
		case "name":
			name, named = net.percent_decode(value)
			if !named {
				name, named = value, true
			}
		case "instance":
			instance = value
		}
	}
	sync.guard(&b.lock)
	if named && !strings.has_prefix(name, b.name) {
		b.other_seen = time.now()
		replace(&b.other, name)
		return false
	}
	b.last_seen = time.now()
	if named {
		replace(&b.client, name)
	}
	if instance == "" {
		return true
	}
	for &p in b.profiles {
		if p.id == instance {
			p.seen = b.last_seen
			return true
		}
	}
	append(&b.profiles, Profile{strings.clone(instance, runtime.heap_allocator()), b.last_seen})
	return true
}

@(private)
replace :: proc(kept: ^string, text: string) {
	if kept^ != text {
		context.allocator = runtime.heap_allocator()
		delete(kept^)
		kept^ = strings.clone(text)
	}
}

// poll answers with the oldest command nobody has, or after a while with none.
@(private)
poll :: proc(b: ^Bridge, r: Request, socket: net.TCP_Socket) -> Answer {
	ours := note(b, r.query)
	until := after(b.hold)
	sync.guard(&b.lock)
	for !b.stopping && remains(until) > 0 {
		// A poll of a Chrome that has gone must not take a command nobody will run.
		if is_gone(socket) {
			break
		}
		if ours {
			for p in b.pending {
				if !p.delivered && !p.settled && remains(p.until) > 0 {
					p.delivered = true
					return {status = 200, body = fmt.tprintf(`{{"type":"command","command":{{"id":"%s","action":%s,"params":%s}},"expectedExtensionVersion":"%s"}}`, p.id, cell.quoted(p.action), p.params, b.version)}
				}
			}
		}
		// Another extension's waits too: answered at once, it would ask again at once.
		sync.cond_wait_with_timeout(&b.news, &b.lock, remains(until))
	}
	return {status = 200, body = fmt.tprintf(`{{"type":"none","expectedExtensionVersion":"%s"}}`, b.version)}
}

@(private)
is_gone :: proc(socket: net.TCP_Socket) -> bool {
	if !readable(socket, 0) {
		return false
	}
	// Nothing follows a request, so what there is to read is its end.
	one: [1]byte
	n, err := net.recv_tcp(socket, one[:])
	return n <= 0 || err != nil
}

@(private)
settle :: proc(b: ^Bridge, r: Request, socket: net.TCP_Socket) -> Answer {
	body, text, refused := read_body(r, socket)
	if refused.status != 0 {
		return refused
	}
	note(b, r.query)
	id := wire.str(body, "id")
	sync.guard(&b.lock)
	for p in b.pending {
		if p.id == id && !p.settled {
			p.settled, p.outcome = true, strings.clone(text, runtime.heap_allocator())
			sync.cond_broadcast(&b.news)
			return {status = 200, body = `{"ok":true}`}
		}
	}
	return refusal(404, "unknown command id")
}

// command does for another process of this home what send does here.
@(private)
command :: proc(b: ^Bridge, r: Request, socket: net.TCP_Socket) -> Answer {
	body, _, refused := read_body(r, socket)
	if refused.status != 0 {
		return refused
	}
	action := wire.str(body, "action")
	if action == "" {
		return refusal(400, "Missing command action")
	}
	params := wire.at(body, "params")
	seconds := wire.number(body, "timeoutMs") / 1000
	result, failure := send(b, action, json_text(params) if wire.is_object(params) else "{}", clamp(seconds, 0.1, 600) if seconds > 0 else DEFAULT_SECONDS)
	if trouble, is := failure.?; is {
		return {status = 504, body = fmt.tprintf(`{{"ok":false,"error":%s,"kind":"%s","detail":%s}}`, cell.quoted(trouble.text), KINDS[trouble.kind], cell.quoted(trouble.text))}
	}
	return {status = 200, body = fmt.tprintf(`{{"ok":true,"result":%s}}`, json_text(result))}
}

KINDS := [Kind]string {
	.Failed  = "command-failed",
	.Timeout = "timeout",
	.Offline = "offline",
}

// /status counts seconds since 1900, as the Lisp cell does.
EPOCH :: 2208988800

// status_json is open to who can reach the port, and has nothing of the pages'.
@(private)
status_json :: proc(b: ^Bridge) -> string {
	moment :: proc(t: time.Time) -> string {
		return "null" if t == {} else fmt.tprint(time.to_unix_seconds(t) + EPOCH)
	}
	sync.guard(&b.lock)
	age, seen := since(b.last_seen)
	queued := 0
	for p in b.pending {
		queued += 0 if p.delivered else 1
	}
	return fmt.tprintf(
		`{{"url":"http://127.0.0.1:%d","version":"%s","mode":"server","connected":%v,"lastSeenAt":%s,"clientName":%s,"chromeProfiles":%d,"foreignClient":%s,"unauthorizedPollAt":%s,"queuedCommands":%d,"pendingCommands":%d}}`,
		b.port, b.version, seen && age < 300, moment(b.last_seen), cell.quoted(b.client) if b.client != "" else "null", live_profiles(b),
		cell.quoted(b.other) if b.other != "" else "null", moment(b.unauthorized_seen), queued, len(b.pending),
	)
}
