// telegram carries messages between a bot's chats and nodecode, by the Bot API
// (https://core.telegram.org/bots/api). One thread asks for updates, which
// Telegram holds back until there are some; another sends.
package telegram

import own "declared:telegram"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "core:unicode/utf8"
import "nodecode:nc"
import "nodecode:wire"

// How long Telegram holds an empty answer back.
POLL :: 50
// What one message takes: of plain text, and of rich text, whose limit is on
// what comes of it.
PLAIN :: 4096
RICH :: 30_000

ended: bool
sender: ^thread.Thread
id, username: string

run :: proc() {
	if !introduce() {
		return
	}
	sender = thread.create_and_start(send_all, context)
	// After the thread, which outlives a turn of this loop.
	context.allocator = context.temp_allocator
	offset, failures := 0, 0
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		updates, problem := call("getUpdates", fmt.tprintf(`{{"offset":%d,"timeout":%d,"allowed_updates":["message"]}}`, offset, POLL))
		if problem.text != "" {
			failures += 1
			nc.channel_state(problem.text, false)
			rest(problem, failures)
			continue
		}
		nc.channel_state(fmt.tprintf("connected as @%s", username), true)
		failures = 0
		for update in wire.array(updates) {
			if message := wire.at(update, "message"); message != nil && !hear(message) {
				// Not confirmed, so Telegram gives it to who asks next.
				return
			}
			offset = wire.integer(update, "update_id") + 1
		}
	}
}

stop :: proc() {
	sync.atomic_store(&ended, true)
	if sender != nil {
		thread.join(sender)
	}
}

// introduce learns who the bot is, for as long as it takes. It is false when the
// token opens nothing.
introduce :: proc() -> bool {
	for failures := 1; !sync.atomic_load(&ended); failures += 1 {
		me, problem := call("getMe", "{}")
		if problem.text == "" {
			id, username = strings.clone(text_of(me, "id")), strings.clone(wire.str(me, "username"))
			return true
		}
		nc.channel_state(problem.text, false)
		if problem.code == 401 || problem.code == 404 {
			return false
		}
		rest(problem, failures)
	}
	return false
}

Problem :: struct {
	text:        string,
	// Telegram's, which are HTTP's; 0 when it was not reached.
	code, after: int,
}

call :: proc(method, body: string) -> (result: wire.Value, problem: Problem) {
	context.allocator = context.temp_allocator
	// Read anew, so that a token replaced in its file is the one that is used.
	settings := own.settings()
	r := nc.http(fmt.tprintf("%s/bot%s/%s", strings.trim_right(settings.api, "/"), settings.token, method), "POST", {{"content-type", "application/json"}}, body, POLL + 20)
	if r.status == 0 {
		return nil, {text = fmt.tprintf("Telegram is not reached: %s", r.failure)}
	}
	answer, _ := wire.parse(r.body)
	if wire.at(answer, "ok").(bool) or_else false {
		return wire.at(answer, "result"), {}
	}
	problem.code, problem.after = r.status, wire.integer(answer, "parameters", "retry_after")
	switch r.status {
	case 401, 404:
		problem.text = "Telegram does not know the token; set it up again with one from @BotFather"
	case 409:
		problem.text = fmt.tprintf("another program answers for this bot, and only one can: %s", wire.str(answer, "description"))
	case:
		said := wire.str(answer, "description")
		problem.text = fmt.tprintf("Telegram said %d: %s", r.status, said if said != "" else "nothing more")
	}
	return
}

// rest waits before the next try, longer each time, or as long as Telegram asks.
rest :: proc(problem: Problem, failures: int) {
	seconds := problem.after if problem.after > 0 else min(1 << uint(min(failures - 1, 5)), 30)
	for _ in 0 ..< seconds * 10 {
		if sync.atomic_load(&ended) {
			return
		}
		time.sleep(100 * time.Millisecond)
	}
}

// text_of is an id as text. Telegram's are numbers.
text_of :: proc(value: wire.Value, path: ..string) -> string {
	number, found := wire.integer(value, ..path)
	return fmt.tprint(number) if found else ""
}

hear :: proc(message: wire.Value) -> bool {
	place: nc.Place
	switch wire.str(message, "chat", "type") {
	case "private":
		place = .Private
	case "group", "supergroup":
		place = .Group
	case:
		return true
	}
	h := nc.Heard {
		place  = place,
		room   = text_of(message, "chat", "id"),
		user   = text_of(message, "from", "id"),
		name   = wire.str(message, "from", "first_name"),
		is_bot = wire.at(message, "from", "is_bot").(bool) or_else false,
		id     = text_of(message, "message_id"),
		text   = wire.str(message, "text"),
		sent   = i64(wire.integer(message, "date")),
	}
	if as := wire.at(message, "sender_chat"); as != nil {
		// Then "from" is nobody: the chat itself speaks, by one of its admins.
		h.user, h.name, h.is_bot = text_of(as, "id"), wire.str(as, "title"), false
	}
	if wire.at(message, "is_topic_message").(bool) or_else false {
		h.parent = h.room
		h.room = fmt.tprintf("%s/%s", h.room, text_of(message, "message_thread_id"))
	}
	marks := wire.array(message, "entities")
	if h.text == "" {
		h.text, marks = wire.str(message, "caption"), wire.array(message, "caption_entities")
	}
	for kind in ([]string{"photo", "document", "voice", "audio", "video", "video_note", "animation", "sticker"}) {
		// An animation comes as a document too.
		if wire.at(message, kind) != nil && h.files == 0 {
			h.files = 1
		}
	}
	if h.text == "" && h.files == 0 {
		// Somebody came, left, or changed something.
		return true
	}
	before := wire.at(message, "reply_to_message")
	h.quoted = wire.str(before, "text")
	if h.quoted == "" {
		h.quoted = wire.str(before, "caption")
	}
	h.addressed = text_of(before, "from", "id") == id
	for mark in marks {
		h.addressed ||= wire.str(mark, "type") == "text_mention" && text_of(mark, "user", "id") == id
	}
	mentioned: bool
	h.text, mentioned = without_mention(h.text, username)
	h.addressed ||= mentioned
	return nc.hear(h)
}

// without_mention says whether a text has @NAME, and takes it out where it
// stands first, or behind a command, as in /new@NAME.
without_mention :: proc(text, name: string) -> (rest: string, mentioned: bool) {
	rest = strings.trim_space(text)
	mark := fmt.tprintf("@%s", strings.to_lower(name, context.temp_allocator))
	for at := 0; at + len(mark) <= len(rest); at += 1 {
		if rest[at] != '@' || !strings.equal_fold(rest[at:at + len(mark)], mark) {
			continue
		}
		after := rest[at + len(mark):]
		if after != "" && (after[0] == '_' || after[0] >= '0' && after[0] <= '9' || (after[0] | 32) >= 'a' && (after[0] | 32) <= 'z') {
			continue
		}
		if at == 0 || rest[0] == '/' && !strings.contains_any(rest[:at], " \n") {
			return strings.trim_space(fmt.tprintf("%s%s", rest[:at], after)), true
		}
		return rest, true
	}
	return rest, false
}

send_all :: proc() {
	// It never ends, and would keep every message.
	context.allocator = context.temp_allocator
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		o, found := nc.outgoing()
		if !found {
			continue
		}
		to := address(o)
		if o.id == "" {
			call("sendChatAction", fmt.tprintf(`{{%s,"action":"typing"}}`, to))
			continue
		}
		if problem, done := deliver(o, to); done {
			nc.delivered(o.id, problem)
		}
	}
}

// address is where a message goes, as the members of a request.
address :: proc(o: nc.Outgoing) -> string {
	chat, _, topic := strings.partition(o.room, "/")
	return fmt.tprintf(`"chat_id":%s%s`, chat, fmt.tprintf(`,"message_thread_id":%s`, topic) if topic != "" else "")
}

// deliver sends a text whole. It is not done when nodecode stops meanwhile: then
// it is sent anew. problem is why it can never be.
deliver :: proc(o: nc.Outgoing, to: string) -> (problem: string, done: bool) {
	reply := ""
	if _, is_number := strconv.parse_int(o.reply_to, 10); is_number {
		reply = fmt.tprintf(`,"reply_parameters":{{"message_id":%s,"allow_sending_without_reply":true}}`, o.reply_to)
	}
	for piece in nc.pieces(o.text, RICH) {
		rich := post("sendRichMessage", fmt.tprintf(`{{%s,"rich_message":{{"markdown":%s}}%s}}`, to, quoted(as_rich(piece)), reply)) or_return
		if rich.text != "" {
			// It is more than this says, or a server from before rich messages: the
			// words themselves always go.
			for plain in nc.pieces(piece, PLAIN) {
				refused := post("sendMessage", fmt.tprintf(`{{%s,"text":%s%s}}`, to, quoted(plain), reply)) or_return
				if refused.text != "" {
					return refused.text, true
				}
				reply = ""
			}
		}
		reply = ""
	}
	return "", true
}

// post tries until Telegram takes a message, or says that it never will.
post :: proc(method, body: string) -> (refused: Problem, done: bool) {
	for failures := 1; !sync.atomic_load(&ended); failures += 1 {
		_, problem := call(method, body)
		switch problem.code {
		case 0:
			if problem.text == "" {
				return {}, true
			}
		case 400 ..< 409, 410 ..< 429:
			return problem, true
		}
		rest(problem, failures)
	}
	return {}, false
}

quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, text)
	return strings.to_string(b)
}

// as_rich has Telegram's rich Markdown say what plain Markdown does. There a tag
// is a button or a map, an image is fetched from its address, a # makes a tag of
// a word, and what stands between two $ is a formula. None is what a model meant,
// and an image's address could carry off what it was told.
as_rich :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	lines := text
	fence := false
	first := true
	for line in strings.split_lines_iterator(&lines) {
		if !first {
			strings.write_byte(&b, '\n')
		}
		first = false
		if strings.has_prefix(strings.trim_space(line), "```") {
			fence = !fence
			strings.write_string(&b, line)
			continue
		}
		if fence {
			strings.write_string(&b, line)
			continue
		}
		heading := strings.trim_left(line, "#")
		is_heading := len(heading) < len(line) && strings.has_prefix(heading, " ")
		for i := 0; i < len(line); {
			c := line[i]
			switch {
			case c == '`':
				// A span of code stands as it is, when it ends on its line.
				run := 1
				for i + run < len(line) && line[i + run] == '`' {
					run += 1
				}
				end := strings.index(line[i + run:], line[i:i + run])
				size := run if end < 0 else 2 * run + end
				strings.write_string(&b, line[i:i + size])
				i += size
				continue
			case c == '\\' && i + 1 < len(line):
				_, size := utf8.decode_rune_in_string(line[i + 1:])
				strings.write_string(&b, line[i:i + 1 + size])
				i += 1 + size
				continue
			case c == '<':
				strings.write_string(&b, "&lt;")
				i += 1
				continue
			case c == '$', c == '!' && strings.has_prefix(line[i:], "!["), c == '#' && !(is_heading && i < len(line) - len(heading)):
				strings.write_byte(&b, '\\')
			}
			strings.write_byte(&b, c)
			i += 1
		}
	}
	return strings.to_string(b)
}
