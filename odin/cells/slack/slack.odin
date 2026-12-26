// Answers in Slack, through an app of your own.
//
// It carries messages between the app's conversations and nodecode. They come
// by Socket Mode (https://docs.slack.dev/apis/events-api/using-socket-mode), and
// answers go by the Web API. One thread listens, one sends.
//
// What is written into a channel opens a thread, and that thread is the room.
package slack

import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:time"
import "nodecode:cell"
import "nodecode:chat"
import "nodecode:nc"
import "nodecode:wire"

// What one message of Markdown takes.
LIMIT :: 12_000

@(channel = "app_token bot_token")
SETUP ::
	"1. On https://api.slack.com/apps choose Create New App, From a manifest, and paste {folder}/manifest.json.\n" +
	"2. On its Basic Information page, under App-Level Tokens, generate one with the scope connections:write.\n" +
	"3. On its Install App page, install it to your workspace, which shows the Bot User OAuth Token.\n" +
	"4. Invite it to the channels it is to be in, with /invite."

Settings :: struct {
	app_token: string `secret:"yes" required:"yes" env:"SLACK_APP_TOKEN" doc:"the app-level token, which begins with xapp-"`,
	bot_token: string `secret:"yes" required:"yes" env:"SLACK_BOT_TOKEN" doc:"the bot's token, which begins with xoxb-"`,
	api:       string `default:"https://slack.com/api" doc:"the Web API's address"`,
}

// The bot's, as a user and as a bot.
id, bot, username: string

@(on = "run")
run :: proc() {
	chat.carry({meet, listen, show, deliver})
}

meet :: proc() -> chat.Refusal {
	me, refused := call({method = "auth.test", body = "{}"})
	if refused.text == "" {
		id, bot, username = chat.kept(wire.str(me, "user_id")), chat.kept(wire.str(me, "bot_id")), chat.kept(wire.str(me, "user"))
	}
	return refused
}

listen :: proc() {
	context.allocator = context.temp_allocator
	for failures := 0; !cell.ending(); {
		free_all(context.temp_allocator)
		at, refused := call({method = "apps.connections.open", body = "{}", of_app = true})
		if refused.text == "" {
			s, why := nc.socket_open(wire.str(at, "url"))
			if s == 0 {
				refused.text = fmt.tprintf("Slack is not reached: %s", why)
			} else {
				began := time.tick_now()
				was_well, over := hold(s)
				nc.socket_close(s)
				if over {
					return
				}
				if time.tick_since(began) > time.Minute {
					failures = 0
				}
				if was_well {
					chat.wait(&failures)
					continue
				}
				refused.text = "Slack ended the connection"
			}
		}
		nc.channel_state(refused.text, false)
		if refused.final {
			return
		}
		chat.wait(&failures, refused)
	}
}

// hold listens to one connection, which Slack ends every few hours. over is when
// there is no use in another.
hold :: proc(s: nc.Socket) -> (was_well, over: bool) {
	for !cell.ending() {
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
			nc.socket_send(s, fmt.tprintf(`{{"envelope_id":%s}}`, cell.quoted(wire.str(envelope, "envelope_id"))))
		}
	}
	return was_well, true
}

Request :: struct {
	method, body: string,
	// Slack takes arguments as JSON, but for those of the methods that only read:
	// they go in the query.
	query:        string,
	// It is asked with the app's token, and not the bot's.
	of_app:       bool,
}

// call asks a method of the Web API.
call :: proc(request: Request) -> (result: wire.Value, refused: chat.Refusal) {
	settings := cell.settings(Settings)
	method := request.method
	r := nc.http(
		fmt.tprintf("%s/%s%s", strings.trim_right(settings.api, "/"), method, request.query),
		"POST" if request.query == "" else "GET",
		{{"authorization", fmt.tprintf("Bearer %s", settings.app_token if request.of_app else settings.bot_token)}, {"content-type", "application/json; charset=utf-8"}},
		request.body,
	)
	if r.status == 0 {
		return nil, {text = fmt.tprintf("Slack is not reached: %s", r.failure)}
	}
	result, _ = wire.parse(r.body)
	if wire.at(result, "ok").(bool) or_else false {
		return
	}
	said := wire.str(result, "error")
	refused.code = r.status
	refused.after, _ = strconv.parse_f64(nc.header(r, "retry-after"))
	switch said {
	case "invalid_auth", "not_authed", "account_inactive", "token_revoked", "token_expired", "not_allowed_token_type":
		refused.text = fmt.tprintf("Slack does not take the token for %s (%s); set it up again with the tokens of the app's pages", method, said)
		refused.final = true
	case "", "ratelimited", "rate_limited", "internal_error", "fatal_error", "service_unavailable", "request_timeout", "team_added_to_org":
		refused.text = fmt.tprintf("Slack said %d to %s: %s", r.status, method, said if said != "" else "nothing more")
	case:
		needed := wire.str(result, "needed")
		refused.text = fmt.tprintf("Slack refused %s: %s%s", method, said, fmt.tprintf(", needs %s", needed) if needed != "" else "")
		refused.final = true
	}
	return nil, refused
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
	about, _ := call({method = "users.info", query = fmt.tprintf("?user=%s", user)})
	for name in ([]string{wire.str(about, "user", "profile", "display_name"), wire.str(about, "user", "real_name"), wire.str(about, "user", "name")}) {
		if name != "" {
			context.allocator = runtime.heap_allocator()
			names[chat.kept(user)] = chat.kept(name)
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

// The message last shown to be worked on.
@(private = "file")
shown: string

show :: proc(o: nc.Outgoing) {
	if o.reply_to == "" || o.reply_to == shown {
		return
	}
	channel, _, _ := strings.partition(o.room, ":")
	call({method = "reactions.add", body = fmt.tprintf(`{{"channel":%s,"timestamp":%s,"name":"eyes"}}`, cell.quoted(channel), cell.quoted(o.reply_to))})
	delete(shown, runtime.heap_allocator())
	shown = chat.kept(o.reply_to)
}

deliver :: proc(o: nc.Outgoing) -> (problem: string, done: bool) {
	channel, _, root := strings.partition(o.room, ":")
	under := fmt.tprintf(`,"thread_ts":%s`, cell.quoted(root)) if root != "" else ""
	for piece in nc.pieces(o.text, LIMIT) {
		body := fmt.tprintf(`{{"channel":%s%s,"markdown_text":%s}}`, cell.quoted(channel), under, cell.quoted(piece))
		_, refused := chat.insist(call, Request{method = "chat.postMessage", body = body}) or_return
		if refused.text != "" {
			return refused.text, true
		}
	}
	return "", true
}
