// Answers in Discord, through a bot of your own.
//
// It carries messages between the bot's channels and nodecode. They come over
// Discord's gateway, a WebSocket (https://discord.com/developers/docs/events/gateway),
// and answers go by its HTTP API. One thread listens, one keeps the socket
// alive, and one sends.
package discord

import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:chat"
import "nodecode:nc"
import "nodecode:wire"

// What one message takes.
LIMIT :: 2000
// The events asked for: messages in servers, and private ones.
MESSAGES :: 1 << 9 | 1 << 12
// And what is written in those that do not mention the bot. An application has to
// be given this one.
CONTENT :: 1 << 15

@(channel = "token")
SETUP ::
	"1. On https://discord.com/developers/applications make a New Application.\n" +
	"2. On its Bot page, turn on Message Content Intent, and press Reset Token for the token.\n" +
	"3. On its OAuth2 page, tick the scope bot, then View Channels, Send Messages, Send Messages in Threads and Read Message History. Open the address it makes, and add the bot to a server of yours: Discord lets it write privately only with people it shares one with."

Settings :: struct {
	token: string `secret:"yes" required:"yes" env:"DISCORD_BOT_TOKEN" doc:"the bot's token, from the Bot page of its application"`,
	api:   string `default:"https://discord.com/api/v10" doc:"the API's address"`,
}

id, username: string

// The connection, which the listening thread changes and the pulse uses.
lock: sync.Mutex
socket: nc.Socket
// Milliseconds between two heartbeats; 0 before Discord has said.
interval: int
// The last event's number, or -1.
seen: int
answered: bool

@(on = "run")
run :: proc() {
	chat.carry({meet, listen, show, deliver})
}

meet :: proc() -> chat.Refusal {
	me, refused := call({"GET", "/users/@me", ""})
	if refused.text == "" {
		id, username = chat.kept(wire.str(me, "id")), chat.kept(wire.str(me, "username"))
	}
	// Of all else it may think better.
	refused.final = refused.code == 401
	return refused
}

listen :: proc() {
	pulse := thread.create_and_start(keep_alive, context)
	defer thread.destroy(pulse)
	// After the thread, which outlives a turn of this loop.
	context.allocator = context.temp_allocator
	session: Session
	intents := MESSAGES | CONTENT
	for failures := 0; !cell.ending(); {
		free_all(context.temp_allocator)
		if session.id == "" {
			at, refused := call({"GET", "/gateway", ""})
			if refused.text != "" {
				nc.channel_state(refused.text, false)
				chat.wait(&failures, refused)
				continue
			}
			session.address = chat.kept(wire.str(at, "url"))
		}
		began := time.tick_now()
		why, was_well := hold(&session, intents)
		if cell.ending() {
			return
		}
		if time.tick_since(began) > time.Minute {
			failures = 0
		}
		code, _, words := strings.partition(why, " ")
		switch code {
		case "4004":
			nc.channel_state(UNKNOWN_TOKEN, false)
			return
		case "4014":
			if intents & CONTENT == 0 {
				nc.channel_state("Discord refuses the bot the messages it asks for", false)
				return
			}
			intents, session = MESSAGES, {}
			failures = 0
			continue
		case "4010", "4011", "4012", "4013":
			nc.channel_state(fmt.tprintf("Discord ended the connection for good: %s", why), false)
			return
		case "4003", "4007", "4009":
			session = {}
		}
		if !was_well {
			nc.channel_state(fmt.tprintf("Discord is not reached: %s", words if words != "" else why), false)
		}
		chat.wait(&failures)
	}
}

UNKNOWN_TOKEN :: "Discord does not know the token; set it up again with one from the Bot page of its application"

// Session is one that can be gone on with after its connection broke, so that
// nothing written meanwhile is missed.
Session :: struct {
	id, address: string,
}

// hold listens on one connection. was_well is whether it came to stand, and why is
// what ended it.
hold :: proc(session: ^Session, intents: int) -> (why: string, was_well: bool) {
	s, problem := nc.socket_open(fmt.tprintf("%s/?v=10&encoding=json", strings.trim_right(session.address, "/")))
	if s == 0 {
		session^ = {}
		return problem, false
	}
	{
		sync.guard(&lock)
		socket, interval, answered = s, 0, true
		if session.id == "" {
			seen = -1
		}
	}
	defer {
		{
			sync.guard(&lock)
			socket = 0
		}
		nc.socket_close(s)
	}
	for !cell.ending() {
		free_all(context.temp_allocator)
		message, open := nc.socket_next(s)
		if !open {
			return message, was_well
		}
		event, _ := wire.parse(message)
		if number, found := wire.integer(event, "s"); found && wire.str(event, "t") != "MESSAGE_CREATE" {
			sync.guard(&lock)
			seen = number
		}
		switch wire.integer(event, "op") {
		case 10:
			// Hello: how often it wants to hear from the bot, who is to say who it is.
			token := cell.quoted(cell.settings(Settings).token)
			first: string
			if session.id != "" {
				first = fmt.tprintf(`{{"op":6,"d":{{"token":%s,"session_id":%s,"seq":%d}}}}`, token, cell.quoted(session.id), seen)
			} else {
				first = fmt.tprintf(`{{"op":2,"d":{{"token":%s,"intents":%d,"properties":{{"os":"linux","browser":"nodecode","device":"nodecode"}}}}}}`, token, intents)
			}
			nc.socket_send(s, first)
			sync.guard(&lock)
			interval = wire.integer(event, "d", "heartbeat_interval")
		case 11:
			sync.guard(&lock)
			answered = true
		case 1:
			beat(s)
		case 7:
			return "it asked for a new connection", was_well
		case 9:
			if !(wire.at(event, "d").(bool) or_else false) {
				session^ = {}
			}
			return "it no longer knew the session", was_well
		case 0:
			switch wire.str(event, "t") {
			case "READY":
				session.id, session.address = chat.kept(wire.str(event, "d", "session_id")), chat.kept(wire.str(event, "d", "resume_gateway_url"))
				was_well = true
				nc.channel_state(fmt.tprintf("connected as %s%s", username, "" if intents & CONTENT != 0 else "; in servers it reads only what mentions it, as Message Content Intent is off on the Bot page of its application"), true)
			case "RESUMED":
				was_well = true
				nc.channel_state(fmt.tprintf("connected as %s", username), true)
			case "MESSAGE_CREATE":
				if !hear(wire.at(event, "d")) {
					// Not counted as seen, though nothing goes on with this session.
					return
				}
				sync.guard(&lock)
				seen = wire.integer(event, "s")
			}
		}
	}
	return
}

// keep_alive says at the asked pace that the bot is there, and ends a connection
// on which that was not answered.
keep_alive :: proc() {
	due: time.Tick
	of: nc.Socket
	for !cell.ending() {
		time.sleep(100 * time.Millisecond)
		free_all(context.temp_allocator)
		s: nc.Socket
		wait: int
		was_answered: bool
		{
			sync.guard(&lock)
			s, wait, was_answered = socket, interval, answered
		}
		if s == 0 || wait == 0 {
			continue
		}
		now := time.tick_now()
		if s != of {
			// The first one early, and not all bots' at once.
			of, due = s, time.tick_add(now, time.Duration(wait) * time.Millisecond * time.Duration(now._nsec % 100) / 100)
		}
		if time.tick_diff(due, now) < 0 {
			continue
		}
		if !was_answered {
			nc.socket_close(s)
			continue
		}
		due = time.tick_add(now, time.Duration(wait) * time.Millisecond)
		{
			sync.guard(&lock)
			answered = false
		}
		beat(s)
	}
}

beat :: proc(s: nc.Socket) {
	number: int
	{
		sync.guard(&lock)
		number = seen
	}
	nc.socket_send(s, fmt.tprintf(`{{"op":1,"d":%s}}`, fmt.tprint(number) if number >= 0 else "null"))
}

Request :: struct {
	method, path, body: string,
}

call :: proc(request: Request) -> (result: wire.Value, refused: chat.Refusal) {
	settings := cell.settings(Settings)
	r := nc.http(
		fmt.tprintf("%s%s", strings.trim_right(settings.api, "/"), request.path),
		request.method,
		{
			{"authorization", fmt.tprintf("Bot %s", settings.token)},
			// Discord turns away who does not name itself like this.
			{"user-agent", "DiscordBot (https://nodecode.ai, 1)"},
			{"content-type", "application/json"},
		},
		request.body,
	)
	if r.status == 0 {
		return nil, {text = fmt.tprintf("Discord is not reached: %s", r.failure)}
	}
	result, _ = wire.parse(r.body)
	if r.status < 300 {
		return result, {}
	}
	said := wire.str(result, "message")
	return nil, {
		text = UNKNOWN_TOKEN if r.status == 401 else fmt.tprintf("Discord said %d: %s", r.status, said if said != "" else "nothing more"),
		code = r.status,
		after = wire.number(result, "retry_after"),
		final = r.status >= 400 && r.status < 429,
	}
}

hear :: proc(message: wire.Value) -> bool {
	// An ordinary message or a reply. The rest are Discord's own: joins, pins.
	if kind := wire.integer(message, "type"); kind != 0 && kind != 19 || wire.str(message, "author", "id") == id {
		return true
	}
	before := wire.at(message, "referenced_message")
	h := nc.Heard {
		room      = wire.str(message, "channel_id"),
		user      = wire.str(message, "author", "id"),
		name      = first_of(wire.str(message, "member", "nick"), wire.str(message, "author", "global_name"), wire.str(message, "author", "username")),
		id        = wire.str(message, "id"),
		text      = strings.trim_space(wire.str(message, "content")),
		quoted    = wire.str(before, "content"),
		files     = len(wire.array(message, "attachments")),
		addressed = wire.str(before, "author", "id") == id,
		is_bot    = (wire.at(message, "author", "bot").(bool) or_else false) || wire.str(message, "webhook_id") != "",
		sent      = moment(wire.str(message, "id")),
	}
	guild := wire.str(message, "guild_id")
	if guild != "" {
		roles := make([dynamic]string)
		for role in wire.array(message, "member", "roles") {
			append(&roles, role.(string) or_else "")
		}
		h.roles = roles[:]
		h.place, h.parent = place_of(h.room)
	}
	for user in wire.array(message, "mentions") {
		if wire.str(user, "id") == id {
			h.addressed = true
			h.text = without_first(h.text, fmt.tprintf("<@%s>", id), fmt.tprintf("<@!%s>", id))
		}
	}
	if mentioned := wire.array(message, "mention_roles"); len(mentioned) > 0 {
		// Discord offers a bot's role under the bot's own name, so that people pick
		// it as often as the bot.
		for role in own_roles(guild) {
			for other in mentioned {
				if role == (other.(string) or_else "") {
					h.addressed = true
					h.text = without_first(h.text, fmt.tprintf("<@&%s>", role))
				}
			}
		}
	}
	return nc.hear(h)
}

first_of :: proc(texts: ..string) -> string {
	for text in texts {
		if text != "" {
			return text
		}
	}
	return ""
}

without_first :: proc(text: string, marks: ..string) -> string {
	for mark in marks {
		if strings.has_prefix(text, mark) {
			return strings.trim_space(text[len(mark):])
		}
	}
	return text
}

// moment is when a message was sent, which its id says: its upper bits count the
// milliseconds since the first of January 2015.
moment :: proc(snowflake: string) -> i64 {
	number, ok := strconv.parse_u64(snowflake, 10)
	return i64(number >> 22 + 1_420_070_400_000) / 1000 if ok else 0
}

Where :: struct {
	place:  nc.Place,
	parent: string,
}

// What was learned of channels and servers, for as long as the cell is on.
places: map[string]Where
roles_in: map[string][]string

// place_of says whether a channel of a server is a thread, and whose. One that
// Discord does not tell of passes for a channel of its own, so that a rule for
// its parent lets nobody in there.
place_of :: proc(room: string) -> (place: nc.Place, parent: string) {
	if at, found := places[room]; found {
		return at.place, at.parent
	}
	context.allocator = runtime.heap_allocator()
	channel: wire.Value
	{
		context.allocator = context.temp_allocator
		channel, _, _ = chat.insist(call, Request{"GET", fmt.tprintf("/channels/%s", room), ""})
	}
	at := Where{.Group, ""}
	if kind := wire.integer(channel, "type"); kind >= 10 && kind <= 12 {
		at = {.Thread, chat.kept(wire.str(channel, "parent_id"))}
	}
	places[chat.kept(room)] = at
	return at.place, at.parent
}

own_roles :: proc(guild: string) -> []string {
	if roles, found := roles_in[guild]; found {
		return roles
	}
	member, refused, done := chat.insist(call, Request{"GET", fmt.tprintf("/guilds/%s/members/%s", guild, id), ""})
	context.allocator = runtime.heap_allocator()
	roles := make([dynamic]string)
	for role in wire.array(member, "roles") {
		append(&roles, chat.kept(role.(string) or_else ""))
	}
	if done && refused.text == "" {
		roles_in[chat.kept(guild)] = roles[:]
	}
	return roles[:]
}

show :: proc(o: nc.Outgoing) {
	call({"POST", fmt.tprintf("/channels/%s/typing", o.room), "{}"})
}

deliver :: proc(o: nc.Outgoing) -> (problem: string, done: bool) {
	for piece, i in nc.pieces(o.text, LIMIT) {
		reply := ""
		if i == 0 && o.reply_to != "" {
			reply = fmt.tprintf(`,"message_reference":{{"message_id":%s,"fail_if_not_exists":false}}`, cell.quoted(o.reply_to))
		}
		// Of two with one nonce Discord keeps the first, so a try whose answer was
		// lost does no harm. An answer may call people, never everyone in a server.
		body := fmt.tprintf(`{{"content":%s,"nonce":"%s.%d","enforce_nonce":true,"allowed_mentions":{{"parse":["users"],"replied_user":true}}%s}}`, cell.quoted(piece), o.id, i, reply)
		_, refused := chat.insist(call, Request{"POST", fmt.tprintf("/channels/%s/messages", o.room), body}) or_return
		if refused.text != "" {
			return refused.text, true
		}
	}
	return "", true
}
