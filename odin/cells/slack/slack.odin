// slack carries messages between an app's conversations and nodecode. They come
// by Socket Mode (https://docs.slack.dev/apis/events-api/using-socket-mode), and
// answers go by the Web API. One thread listens, one sends.
//
// What is written into a channel opens a thread, and that thread is the room.
package slack

import own "declared:slack"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// What one message of Markdown takes.
LIMIT :: 12_000

ended: bool
sender: ^thread.Thread
// The bot's, as a user and as a bot.
id, bot, username: string

run :: proc() {
	if !introduce() {
		return
	}
	sender = thread.create_and_start(send_all, context)
	// After the threads, which outlive a turn of this loop.
	context.allocator = context.temp_allocator
	for failures := 1; !sync.atomic_load(&ended); failures += 1 {
		free_all(context.temp_allocator)
		at, problem := call(own.settings().app_token, "apps.connections.open", "{}")
		if problem.text == "" {
			s, why := nc.socket_open(wire.str(at, "url"))
			if s == 0 {
				problem.text = fmt.tprintf("Slack is not reached: %s", why)
			} else {
				began := time.tick_now()
				was_well, over := listen(s)
				nc.socket_close(s)
				if over {
					return
				}
				if time.tick_since(began) > time.Minute {
					failures = 1
				}
				if was_well {
					rest({}, failures)
					continue
				}
				problem.text = "Slack ended the connection"
			}
		}
		nc.channel_state(problem.text, false)
		if problem.final {
			return
		}
		rest(problem, failures)
	}
}

stop :: proc() {
	sync.atomic_store(&ended, true)
	if sender != nil {
		thread.join(sender)
	}
}

kept :: proc(text: string) -> string {
	return strings.clone(text, runtime.heap_allocator())
}

introduce :: proc() -> bool {
	context.allocator = context.temp_allocator
	for failures := 1; !sync.atomic_load(&ended); failures += 1 {
		me, problem := call(own.settings().bot_token, "auth.test", "{}")
		if problem.text == "" {
			id, bot, username = kept(wire.str(me, "user_id")), kept(wire.str(me, "bot_id")), kept(wire.str(me, "user"))
			return true
		}
		nc.channel_state(problem.text, false)
		if problem.final {
			return false
		}
		rest(problem, failures)
	}
	return false
}

// listen holds one connection, which Slack ends every few hours. over is when
// there is no use in another.
listen :: proc(s: nc.Socket) -> (was_well, over: bool) {
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		message, open := nc.socket_next(s)
		if !open {
			return was_well, false
		}
		envelope, _ := wire.parse(message)
		switch wire.str(envelope, "type") {
		case "hello":
			was_well = true
			nc.channel_state(fmt.tprintf("connected as %s", username), true)
		case "disconnect":
			if wire.str(envelope, "reason") == "link_disabled" {
				nc.channel_state("Socket Mode is off in the app's settings; turn it on, then this cell off and on", false)
				return was_well, true
			}
			if wire.str(envelope, "reason") != "warning" {
				return was_well, false
			}
		case "events_api":
			if !hear(wire.at(envelope, "payload", "event")) {
				// Not acknowledged, so Slack sends it again.
				return was_well, true
			}
			nc.socket_send(s, fmt.tprintf(`{{"envelope_id":%s}}`, quoted(wire.str(envelope, "envelope_id"))))
		}
	}
	return was_well, true
}

Problem :: struct {
	text:  string,
	after: int,
	// Whether another try would hear the same.
	final: bool,
}

// call asks a method of the Web API. Slack takes these arguments as JSON, but
// for those of the methods that only read: they go in the query.
call :: proc(token, method, body: string, query := "") -> (result: wire.Value, problem: Problem) {
	r := nc.http(
		fmt.tprintf("%s/%s%s", strings.trim_right(own.settings().api, "/"), method, query),
		"POST" if query == "" else "GET",
		{{"authorization", fmt.tprintf("Bearer %s", token)}, {"content-type", "application/json; charset=utf-8"}},
		body,
	)
	if r.status == 0 {
		return nil, {text = fmt.tprintf("Slack is not reached: %s", r.failure)}
	}
	result, _ = wire.parse(r.body)
	if wire.at(result, "ok").(bool) or_else false {
		return
	}
	said := wire.str(result, "error")
	problem.after, _ = strconv.parse_int(nc.header(r, "retry-after"), 10)
	switch said {
	case "invalid_auth", "not_authed", "account_inactive", "token_revoked", "token_expired", "not_allowed_token_type":
		problem.text = fmt.tprintf("Slack does not take the token for %s (%s); set it up again with the tokens of the app's pages", method, said)
		problem.final = true
	case "", "ratelimited", "rate_limited", "internal_error", "fatal_error", "service_unavailable", "request_timeout", "team_added_to_org":
		problem.text = fmt.tprintf("Slack said %d to %s: %s", r.status, method, said if said != "" else "nothing more")
	case:
		needed := wire.str(result, "needed")
		problem.text = fmt.tprintf("Slack refused %s: %s%s", method, said, fmt.tprintf(", needs %s", needed) if needed != "" else "")
		problem.final = true
	}
	return nil, problem
}

// rest waits before the next try, longer each time, or as long as Slack asks.
rest :: proc(problem: Problem, failures: int) {
	seconds := problem.after if problem.after > 0 else min(1 << uint(clamp(failures - 1, 0, 5)), 30)
	for _ in 0 ..< seconds * 10 {
		if sync.atomic_load(&ended) {
			return
		}
		time.sleep(100 * time.Millisecond)
	}
}

hear :: proc(event: wire.Value) -> bool {
	if wire.str(event, "type") != "message" || wire.str(event, "user") == id || wire.str(event, "bot_id") != "" && wire.str(event, "bot_id") == bot {
		return true
	}
	switch wire.str(event, "subtype") {
	case "", "file_share", "thread_broadcast", "me_message", "bot_message":
	case:
		// Somebody joined, or changed what was there.
		return true
	}
	channel, ts, root := wire.str(event, "channel"), wire.str(event, "ts"), wire.str(event, "thread_ts")
	seconds, _, _ := strings.partition(ts, ".")
	h := nc.Heard {
		room   = channel,
		user   = wire.str(event, "user"),
		id     = ts,
		files  = len(wire.array(event, "files")),
		is_bot = wire.str(event, "bot_id") != "",
		sent   = i64(strconv.parse_int(seconds, 10) or_else 0),
	}
	if wire.str(event, "channel_type") == "im" {
		if root != "" {
			h.room = fmt.tprintf("%s:%s", channel, root)
		}
	} else {
		h.place, h.parent = .Thread, channel
		h.room = fmt.tprintf("%s:%s", channel, root if root != "" else ts)
	}
	h.name = name_of(h.user)
	h.text, h.addressed = as_text(wire.str(event, "text"), id)
	return nc.hear(h)
}

names: map[string]string

// name_of asks who a user is, once. An event has only the id.
name_of :: proc(user: string) -> string {
	if user == "" {
		return ""
	}
	if name, found := names[user]; found {
		return name
	}
	// One that is not told is tried again with their next message.
	about, _ := call(own.settings().bot_token, "users.info", "", fmt.tprintf("?user=%s", user))
	for name in ([]string{wire.str(about, "user", "profile", "display_name"), wire.str(about, "user", "real_name"), wire.str(about, "user", "name")}) {
		if name != "" {
			context.allocator = runtime.heap_allocator()
			names[kept(user)] = kept(name)
			return name
		}
	}
	return user
}

// as_text undoes Slack's marks: <@USER>, <#CHANNEL|name>, <address|label>, and
// the three characters it escapes. addressed is whether user is mentioned, who is
// left out where the text begins with that.
as_text :: proc(marked, user: string) -> (text: string, addressed: bool) {
	b := strings.builder_make(context.temp_allocator)
	left := marked
	for left != "" {
		open := strings.index_byte(left, '<')
		close := strings.index_byte(left[max(open, 0):], '>')
		if open < 0 || close < 0 {
			strings.write_string(&b, left)
			break
		}
		strings.write_string(&b, left[:open])
		inside := left[open + 1:open + close]
		left = left[open + close + 1:]
		target, _, label := strings.partition(inside, "|")
		switch {
		case strings.has_prefix(target, "@"):
			if target[1:] == user {
				addressed = true
				if strings.trim_space(strings.to_string(b)) == "" {
					continue
				}
			}
			fmt.sbprintf(&b, "@%s", label if label != "" else target[1:])
		case strings.has_prefix(target, "#"):
			fmt.sbprintf(&b, "#%s", label if label != "" else target[1:])
		case strings.has_prefix(target, "!"):
			fmt.sbprintf(&b, "%s", label if label != "" else fmt.tprintf("@%s", target[1:]))
		case label == "" || strings.has_suffix(target, label):
			strings.write_string(&b, target)
		case:
			fmt.sbprintf(&b, "%s (%s)", label, target)
		}
	}
	text = strings.trim_space(strings.to_string(b))
	for pair in ([][2]string{{"&lt;", "<"}, {"&gt;", ">"}, {"&amp;", "&"}}) {
		text, _ = strings.replace_all(text, pair[0], pair[1], context.temp_allocator)
	}
	return
}

send_all :: proc() {
	context.allocator = context.temp_allocator
	// The message last shown to be worked on.
	shown := ""
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		o, found := nc.outgoing()
		if !found {
			continue
		}
		if o.id == "" {
			if o.reply_to != "" && o.reply_to != shown {
				channel, _, _ := strings.partition(o.room, ":")
				call(own.settings().bot_token, "reactions.add", fmt.tprintf(`{{"channel":%s,"timestamp":%s,"name":"eyes"}}`, quoted(channel), quoted(o.reply_to)))
				delete(shown, runtime.heap_allocator())
				shown = kept(o.reply_to)
			}
			continue
		}
		if problem, done := deliver(o); done {
			nc.delivered(o.id, problem)
		}
	}
}

// deliver sends a text whole. It is not done when nodecode stops meanwhile: then
// it is sent anew. problem is why it can never be.
deliver :: proc(o: nc.Outgoing) -> (problem: string, done: bool) {
	channel, _, root := strings.partition(o.room, ":")
	under := fmt.tprintf(`,"thread_ts":%s`, quoted(root)) if root != "" else ""
	for piece in nc.pieces(o.text, LIMIT) {
		body := fmt.tprintf(`{{"channel":%s%s,"markdown_text":%s}}`, quoted(channel), under, quoted(piece))
		if problem, done = post(body); problem != "" || !done {
			return
		}
	}
	return "", true
}

post :: proc(body: string) -> (problem: string, done: bool) {
	for failures := 1; !sync.atomic_load(&ended); failures += 1 {
		_, refused := call(own.settings().bot_token, "chat.postMessage", body)
		if refused.text == "" || refused.final {
			return refused.text, true
		}
		rest(refused, failures)
	}
	return "", false
}

quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, text)
	return strings.to_string(b)
}
