package channel

import "../home"
import "../wire"
import "core:crypto"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// How long a stranger's code holds, and how many strangers may hold one.
CODE_LIMIT :: time.Hour
MAX_CODES :: 20
// How often a chat is told that the bot still works.
WORKING :: 5 * time.Second
// Messages remembered, so that one the chat sends twice is answered once.
@(private)
MAX_SEEN :: 500
// Rooms remembered. One forgotten begins a new session.
@(private)
MAX_ROOMS :: 500
@(private)
MAX_REFUSED :: 5

Person :: struct {
	id, name: string,
}

Room :: struct {
	id, session: string,
}

// Pending is a turn whose answer a room waits for.
Pending :: struct {
	turn, room, reply_to: string,
	shown:                time.Tick,
}

Kind :: enum {
	Message,
	// Nothing to say yet: the chat may show that the bot is at it.
	Working,
}

Outgoing :: struct {
	kind:                     Kind,
	id, room, reply_to, text: string,
}

@(private)
Code :: struct {
	code:  string,
	who:   Person,
	room:  string,
	since: time.Tick,
}

// Channel is what nodecode knows of one, and keeps in its file. An answer leaves
// the file only once the cell said that it is out, so it may come twice, and
// never not at all.
//
// The lock is taken last of all, and nothing is called with it held.
Channel :: struct {
	name, file: string,
	lock:       sync.Mutex,
	changed:    sync.Cond,

	// Kept.
	paired:     [dynamic]Person,
	rooms:      [dynamic]Room,
	pending:    [dynamic]Pending,
	outbox:     [dynamic]Outgoing,
	seen:       [dynamic]string,
	last:       int,

	// Not kept.
	codes:      [dynamic]Code,
	refused:    [dynamic]string,
	standing:   string,
	well:       bool,
}

folder_of :: proc(root: string, allocator := context.allocator) -> string {
	return fmt.aprintf("%s/odin/channels", root, allocator = allocator)
}

// open reads what is kept of a channel. One whose file cannot be read is not
// opened: who was let in is not guessed.
open :: proc(root, name: string) -> (c: ^Channel, problem: string) {
	c = new(Channel)
	c.name, c.file = strings.clone(name), fmt.aprintf("%s/%s.json", folder_of(root, context.temp_allocator), name)
	if !os.exists(c.file) {
		return
	}
	data, err := os.read_entire_file(c.file, context.temp_allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", c.file, err)
	}
	kept, ok := wire.parse(string(data), false, context.temp_allocator)
	if !ok || !wire.is_object(kept) {
		return nil, fmt.aprintf("%s is not a JSON object", c.file)
	}
	word :: proc(value: wire.Value, key: string) -> string {
		return strings.clone(wire.str(value, key))
	}
	c.last = wire.integer(kept, "last")
	for each in wire.array(kept, "paired") {
		append(&c.paired, Person{word(each, "id"), word(each, "name")})
	}
	for each in wire.array(kept, "rooms") {
		append(&c.rooms, Room{word(each, "id"), word(each, "session")})
	}
	for each in wire.array(kept, "pending") {
		append(&c.pending, Pending{turn = word(each, "turn"), room = word(each, "room"), reply_to = word(each, "reply_to")})
	}
	for each in wire.array(kept, "outbox") {
		append(&c.outbox, Outgoing{id = word(each, "id"), room = word(each, "room"), reply_to = word(each, "reply_to"), text = word(each, "text")})
	}
	for each in wire.array(kept, "seen") {
		append(&c.seen, strings.clone(each.(string) or_else ""))
	}
	return
}

// save writes the file. The caller holds the lock.
@(private)
save :: proc(c: ^Channel) -> (problem: string) {
	entry :: proc(b: ^strings.Builder, members: ..[2]string) {
		wire.comma(b)
		strings.write_byte(b, '{')
		for m in members {
			wire.str_member(b, m[0], m[1])
		}
		strings.write_byte(b, '}')
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `{{"last":%d,"paired":[`, c.last)
	for p in c.paired {
		entry(&b, {"id", p.id}, {"name", p.name})
	}
	strings.write_string(&b, `],"rooms":[`)
	for r in c.rooms {
		entry(&b, {"id", r.id}, {"session", r.session})
	}
	strings.write_string(&b, `],"pending":[`)
	for p in c.pending {
		entry(&b, {"turn", p.turn}, {"room", p.room}, {"reply_to", p.reply_to})
	}
	strings.write_string(&b, `],"outbox":[`)
	for m in c.outbox {
		entry(&b, {"id", m.id}, {"room", m.room}, {"reply_to", m.reply_to}, {"text", m.text})
	}
	strings.write_string(&b, `],"seen":[`)
	for id in c.seen {
		wire.comma(&b)
		wire.quote(&b, id)
	}
	strings.write_string(&b, "]}\n")
	return home.write_private(c.file, strings.to_string(b))
}

// admit judges a message. An admitted one is remembered, and refused when it
// comes again. A stranger is given a code, once an hour: it is empty when they
// have one, or when too many have.
admit :: proc(c: ^Channel, a: Access, h: Heard, now: i64) -> (verdict: Verdict, code, problem: string) {
	sync.guard(&c.lock)
	paired: bool
	for p in c.paired {
		paired ||= p.id == h.user
	}
	why: string
	verdict, why = decide(a, h, paired, session_in(c, h.room) != "", now)
	#partial switch verdict {
	case .Admitted:
		key := fmt.aprintf("%s %s", h.room, h.id)
		for other in c.seen {
			if other == key {
				delete(key)
				return .Refused, "", ""
			}
		}
		if len(c.seen) >= MAX_SEEN {
			delete(c.seen[0])
			ordered_remove(&c.seen, 0)
		}
		append(&c.seen, key)
		if problem = save(c); problem != "" {
			unsee(c, key)
		}
		return
	case .Stranger:
		if code = new_code(c, h); code == "" {
			return
		}
	}
	if !h.is_bot {
		if len(c.refused) == MAX_REFUSED {
			delete(c.refused[0])
			ordered_remove(&c.refused, 0)
		}
		append(&c.refused, fmt.aprintf("%s (id %s) in the chat %s%s: %s", plain_name(h.name), h.user, h.room, fmt.tprintf(" of %s", h.parent) if h.parent != "" else "", why))
	}
	return
}

// forget has a message that was admitted be heard anew.
forget :: proc(c: ^Channel, h: Heard) {
	sync.guard(&c.lock)
	unsee(c, fmt.tprintf("%s %s", h.room, h.id))
	if problem := save(c); problem != "" {
		fmt.eprintfln("nodecode: %s: %s", c.name, problem)
	}
}

@(private)
unsee :: proc(c: ^Channel, key: string) {
	for other, i in c.seen {
		if other == key {
			delete(other)
			ordered_remove(&c.seen, i)
			return
		}
	}
}

@(private)
new_code :: proc(c: ^Channel, h: Heard) -> string {
	// Without those that look alike.
	letters := "ABCDEFGHJKLMNPQRSTUVWXYZ23456789"
	for i := len(c.codes) - 1; i >= 0; i -= 1 {
		if time.tick_since(c.codes[i].since) > CODE_LIMIT {
			ordered_remove(&c.codes, i)
		}
	}
	for each in c.codes {
		if each.who.id == h.user {
			return ""
		}
	}
	if len(c.codes) >= MAX_CODES {
		return ""
	}
	bytes: [8]byte
	crypto.rand_bytes(bytes[:])
	for &b in bytes {
		b = letters[int(b) % len(letters)]
	}
	code := strings.clone(string(bytes[:]))
	append(&c.codes, Code{code, {strings.clone(h.user), strings.clone(plain_name(h.name))}, strings.clone(h.room), time.tick_now()})
	return code
}

// pair lets in the one who was given the code, and tells them.
pair :: proc(c: ^Channel, code: string) -> (who: Person, problem: string) {
	sync.guard(&c.lock)
	for each, i in c.codes {
		if strings.equal_fold(each.code, code) && time.tick_since(each.since) <= CODE_LIMIT {
			who = each.who
			room := each.room
			ordered_remove(&c.codes, i)
			append(&c.paired, who)
			post(c, room, "", "You are let in now. Write to me as to anyone; !help says more.")
			return who, ""
		}
	}
	return {}, "nobody was given that code in the last hour. Have them write to the bot again"
}

unpair :: proc(c: ^Channel, id: string) -> (who: Person, problem: string) {
	sync.guard(&c.lock)
	for each, i in c.paired {
		if each.id == id {
			who = each
			ordered_remove(&c.paired, i)
			return who, save(c)
		}
	}
	return {}, fmt.tprintf("nobody with the id %q was let in", id)
}

@(private)
session_in :: proc(c: ^Channel, room: string) -> string {
	for r in c.rooms {
		if r.id == room {
			return r.session
		}
	}
	return ""
}

session_of :: proc(c: ^Channel, room: string, allocator := context.allocator) -> string {
	sync.guard(&c.lock)
	return strings.clone(session_in(c, room), allocator)
}

// room_of is where a session's answers go; empty when no room is it.
room_of :: proc(c: ^Channel, session: string, allocator := context.allocator) -> string {
	sync.guard(&c.lock)
	for r in c.rooms {
		if r.session == session {
			return strings.clone(r.id, allocator)
		}
	}
	return ""
}

// enter has a room go on as a session.
enter :: proc(c: ^Channel, room, session: string) -> (problem: string) {
	sync.guard(&c.lock)
	for r, i in c.rooms {
		if r.id == room {
			ordered_remove(&c.rooms, i)
			break
		}
	}
	if len(c.rooms) >= MAX_ROOMS {
		ordered_remove(&c.rooms, 0)
	}
	append(&c.rooms, Room{strings.clone(room), strings.clone(session)})
	return save(c)
}

// expect notes, before it runs, a turn that a room is to hear the end of.
expect :: proc(c: ^Channel, turn, room, reply_to: string) -> (problem: string) {
	sync.guard(&c.lock)
	append(&c.pending, Pending{turn = strings.clone(turn), room = strings.clone(room), reply_to = strings.clone(reply_to)})
	sync.cond_broadcast(&c.changed)
	return save(c)
}

// expected is the turns that a room, or with none any, waits for.
expected :: proc(c: ^Channel, room := "", allocator := context.temp_allocator) -> []string {
	sync.guard(&c.lock)
	turns := make([dynamic]string, allocator)
	for p in c.pending {
		if room == "" || p.room == room {
			append(&turns, strings.clone(p.turn, allocator))
		}
	}
	return turns[:]
}

// conclude has the room of a turn hear a text, or with none, wait no more. found
// is false when no room waits for it.
conclude :: proc(c: ^Channel, turn, text: string) -> (found: bool) {
	sync.guard(&c.lock)
	for p, i in c.pending {
		if p.turn == turn {
			ordered_remove(&c.pending, i)
			post(c, p.room, p.reply_to, text)
			return true
		}
	}
	return false
}

// say puts a text in the outbox. It is kept before it is sent.
say :: proc(c: ^Channel, room, reply_to, text: string) {
	sync.guard(&c.lock)
	post(c, room, reply_to, text)
}

@(private)
post :: proc(c: ^Channel, room, reply_to, text: string) {
	if strings.trim_space(text) != "" {
		c.last += 1
		append(&c.outbox, Outgoing{.Message, fmt.aprint(c.last), strings.clone(room), strings.clone(reply_to), strings.clone(text)})
		sync.cond_broadcast(&c.changed)
	}
	if problem := save(c); problem != "" {
		fmt.eprintfln("nodecode: %s: %s", c.name, problem)
	}
}

// next waits until there is something for the chat: the oldest message that is
// not out yet, or a room to be shown that the bot works. It stops waiting at
// the limit, and soon after cancel is set.
next :: proc(c: ^Channel, limit: time.Duration, cancel: ^bool, allocator := context.allocator) -> (o: Outgoing, found: bool) {
	began := time.tick_now()
	sync.guard(&c.lock)
	for {
		if len(c.outbox) > 0 {
			o = c.outbox[0]
			found = true
		}
		for &p in c.pending {
			if !found && (p.shown == {} || time.tick_since(p.shown) > WORKING) {
				p.shown = time.tick_now()
				o = {kind = .Working, room = p.room, reply_to = p.reply_to}
				found = true
			}
		}
		if found {
			o.id, o.room = strings.clone(o.id, allocator), strings.clone(o.room, allocator)
			o.reply_to, o.text = strings.clone(o.reply_to, allocator), strings.clone(o.text, allocator)
			return
		}
		left := limit - time.tick_since(began)
		if left <= 0 || sync.atomic_load(cancel) {
			return
		}
		sync.cond_wait_with_timeout(&c.changed, &c.lock, min(left, 200 * time.Millisecond))
	}
}

// delivered takes a message out of the outbox.
delivered :: proc(c: ^Channel, id: string) -> (problem: string) {
	sync.guard(&c.lock)
	for o, i in c.outbox {
		if o.id == id {
			delete(o.id)
			delete(o.room)
			delete(o.reply_to)
			delete(o.text)
			ordered_remove(&c.outbox, i)
			return save(c)
		}
	}
	return ""
}

// stand keeps how the cell says that it fares, and answers whether that is worse
// than before.
stand :: proc(c: ^Channel, text: string, well: bool) -> (worse: bool) {
	sync.guard(&c.lock)
	worse = !well && (c.well || c.standing != text)
	delete(c.standing)
	c.standing, c.well = strings.clone(text), well
	return
}

// standing is what the cell said last.
standing :: proc(c: ^Channel, allocator := context.allocator) -> (text: string, well: bool) {
	sync.guard(&c.lock)
	return strings.clone(c.standing, allocator), c.well
}

// describe tells the operator who may talk, who asks to, and whom it did not
// listen to: that is where they read the ids that the settings want.
describe :: proc(c: ^Channel, b: ^strings.Builder) {
	sync.guard(&c.lock)
	for p in c.paired {
		fmt.sbprintf(b, "\n  let in: %s (id %s)", p.name, p.id)
	}
	for each in c.codes {
		if time.tick_since(each.since) <= CODE_LIMIT {
			fmt.sbprintf(b, "\n  asks to be let in: %s (id %s). They have the code; /channels pair %s CODE", each.who.name, each.who.id, c.name)
		}
	}
	for line in c.refused {
		fmt.sbprintf(b, "\n  not listened to: %s", line)
	}
	if len(c.outbox) > 0 {
		fmt.sbprintf(b, "\n  still to be sent: %d", len(c.outbox))
	}
}

// plain_name is what a chat calls somebody, made fit to stand in a line of
// nodecode's own: it can neither end the line nor look like more of it.
plain_name :: proc(name: string, allocator := context.temp_allocator) -> string {
	LONGEST :: 40
	b := strings.builder_make(allocator)
	count := 0
	for c in name {
		if count == LONGEST {
			break
		}
		switch c {
		case 0 ..= 0x1f, 0x7f ..= 0x9f, '[', ']', '(', ')', 0x200b ..= 0x200f, 0x2028 ..= 0x202e, 0x2066 ..= 0x2069:
			continue
		}
		strings.write_rune(&b, c)
		count += 1
	}
	text := strings.trim_space(strings.to_string(b))
	return text if text != "" else "somebody"
}
