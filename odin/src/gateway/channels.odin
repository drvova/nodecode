package gateway

import "../../sdk/nc"
import "../channel"
import "../history"
import "../home"
import "../http"
import "../organism"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// Chats is the channels a cell or a person asked for. A cell carries a chat's
// messages; what is done with them is all here.
@(private)
Chats :: struct {
	lock: sync.Mutex,
	all:  [dynamic]^channel.Channel,
}

// What an owner may type in a private chat, beside new, stop and help. It is
// neither what leads into this machine from elsewhere, nor what could turn off
// the cell that waits for the answer.
@(private)
OWNER_COMMANDS := []string{"models", "effort", "think", "context", "evict", "usage", "undo", "redo", "tree", "fork", "errand"}

// How long a setup waits for its channel to say how it stands.
@(private)
SETUP_LIMIT :: 20 * time.Second

// chat_of opens a channel the first time it is asked for.
@(private)
chat_of :: proc(g: ^Gateway, name: string) -> (c: ^channel.Channel, problem: string) {
	context.allocator = runtime.heap_allocator()
	sync.guard(&g.chats.lock)
	for each in g.chats.all {
		if each.name == name {
			return each, ""
		}
	}
	if c, problem = channel.open(g.root, name); problem != "" {
		return nil, problem
	}
	// What ended while nobody could be told, or never came to run. What is still
	// to run, the gateway takes up by itself.
	for turn in channel.expected(c) {
		if o, why := history.outcome(g.log, turn); why == "" && o.stage != .Waiting && o.stage != .Running {
			channel.conclude(c, turn, said_of(o))
		}
	}
	append(&g.chats.all, c)
	return
}

@(private)
said_of :: proc(o: history.Outcome) -> string {
	switch o.stage {
	case .Completed:
		return o.answer if strings.trim_space(o.answer) != "" else "Done."
	case .Failed:
		return fmt.tprintf("That did not work: %s", o.reason)
	case .Cancelled, .Withdrawn:
		return "Stopped."
	case .Unknown:
		return "I was stopped before I began with this. Send it again."
	case .Waiting, .Running:
	}
	return ""
}

@(private)
opened :: proc(g: ^Gateway) -> []^channel.Channel {
	sync.guard(&g.chats.lock)
	return slice.clone(g.chats.all[:], context.temp_allocator)
}

// turn_ended has the room a turn is of hear what came of it. failure is why,
// when the log could not take its end.
@(private)
turn_ended :: proc(g: ^Gateway, session, turn: string, failure := "") {
	for c in opened(g) {
		// A room may have gone on as another session since it asked.
		room := channel.room_of(c, session, context.temp_allocator)
		if room == "" && !slice.contains(channel.expected(c), turn) {
			continue
		}
		o, why := history.outcome(g.log, turn)
		if failure != "" {
			why = failure
		}
		if why != "" {
			o = {stage = .Failed, reason = why}
		}
		if !channel.conclude(c, turn, said_of(o)) && o.wake && room != "" {
			channel.say(c, room, "", said_of(o))
		}
	}
}

// words_of is a session's first prompt without the line nodecode put before it.
@(private)
words_of :: proc(g: ^Gateway, session, prompt: string) -> string {
	if !in_room(g, session) {
		return prompt
	}
	_, _, words := strings.partition(prompt, "\n")
	return words
}

// in_room says that a session answers in a chat room.
@(private)
in_room :: proc(g: ^Gateway, session: string) -> bool {
	for c in opened(g) {
		if channel.room_of(c, session, context.temp_allocator) != "" {
			return true
		}
	}
	return false
}

// of_channel is what a channel's cell asks. The organism let nobody else.
// The caller owns the text.
@(private)
of_channel :: proc(g: ^Gateway, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	c: ^channel.Channel
	if c, problem = chat_of(g, cell); problem != "" {
		return
	}
	#partial switch verb {
	case .Hear:
		return strings.clone("yes" if hear(g, c, arguments) else ""), ""
	case .Outgoing:
		seconds, _ := strconv.parse_int(arguments[0], 10)
		o, found := channel.next(c, time.Duration(clamp(seconds, 0, 60)) * time.Second, cancel, context.temp_allocator)
		if !found {
			return "", ""
		}
		return strings.concatenate({o.id, "\n", o.room, "\n", o.reply_to, "\n", o.text}), ""
	case .Delivered:
		if arguments[1] != "" {
			notice(g, nil, {cell = cell, level = .Warning, text = fmt.tprintf("%s: an answer could not be sent, and is given up: %s", cell, arguments[1])})
		}
		if why := channel.delivered(c, arguments[0]); why != "" {
			fmt.eprintfln("nodecode: %s: %s", cell, why)
		}
	case .Channel_State:
		well := arguments[1] != ""
		if channel.stand(c, arguments[0], well) {
			notice(g, nil, {cell = cell, level = .Warning, text = fmt.tprintf("%s: %s", cell, arguments[0])})
		}
	}
	return
}

// hear does with a message what the rules say. It is false when the message must
// be offered again.
@(private)
hear :: proc(g: ^Gateway, c: ^channel.Channel, arguments: []string) -> bool {
	number :: proc(text: string) -> int {
		return strconv.parse_int(text, 10) or_else 0
	}
	section, _ := wire.parse(arguments[0], false, context.temp_allocator)
	rules: channel.Access
	problem: string
	{
		context.allocator = context.temp_allocator
		if rules, problem = channel.access(section); problem != "" {
			return true
		}
	}
	a := arguments[1:]
	h := channel.Heard {
		place     = channel.Place(clamp(number(a[0]), 0, int(max(channel.Place)))),
		room      = a[1],
		parent    = a[2],
		user      = a[3],
		name      = a[4],
		id        = a[5],
		text      = strings.trim_space(a[6]),
		quoted    = a[7],
		files     = number(a[8]),
		addressed = a[9] != "",
		is_bot    = a[10] != "",
		sent      = i64(number(a[11])),
		roles     = a[12:],
	}
	if sync.atomic_load(&g.stopping) {
		return false
	}
	verdict, code, trouble := channel.admit(c, rules, h, time.to_unix_seconds(time.now()))
	if trouble != "" {
		fmt.eprintfln("nodecode: %s: a message is not taken: %s", c.name, trouble)
		return false
	}
	switch verdict {
	case .Refused:
	case .Stranger:
		if code != "" {
			channel.say(c, h.room, h.id, fmt.tprintf("I do not know you yet. If you are to talk to me, give this code to whoever runs me: %s\nIt holds for an hour.", code))
			notice(g, nil, {cell = c.name, text = fmt.tprintf("%s: %s (id %s) asks to be let in. If that is who you think, have them tell you their code, then: /channels pair %s CODE", c.name, channel.plain_name(h.name), h.user, c.name)})
		}
	case .Admitted:
		if name, args, is_command := chat_command(h.text); is_command {
			obey_chat(g, c, rules, h, name, args)
		} else if h.text == "" {
			if h.files > 0 {
				channel.say(c, h.room, h.id, "I can only read text here.")
			}
		} else if !take_prompt(g, c, rules, h) {
			channel.forget(c, h)
			return false
		}
	}
	return true
}

// chat_command reads a line as one: a word behind a slash, or behind a ! where
// the chat keeps slashes for itself.
@(private)
chat_command :: proc(text: string) -> (name, args: string, ok: bool) {
	if len(text) < 2 || text[0] != '/' && text[0] != '!' {
		return
	}
	name, _, args = strings.partition(text[1:], " ")
	for c in name {
		if c < 'a' || c > 'z' {
			return "", "", false
		}
	}
	return name, strings.trim_space(args), name != ""
}

@(private)
obey_chat :: proc(g: ^Gateway, c: ^channel.Channel, rules: channel.Access, h: channel.Heard, name, args: string) {
	owner := h.place == .Private && rules.owner != "" && h.user == rules.owner
	said := ""
	switch {
	case name == "help" || name == "start":
		said = "Write to me as to anyone. !new begins afresh, !stop stops what I am doing, !help says this."
		if owner {
			said = fmt.tprintf("%s\nYou run me, so these work here too: !%s.", said, strings.join(OWNER_COMMANDS, ", !", context.temp_allocator))
		}
	case name == "new":
		if live, problem := begin_in(g, c, rules, h); problem != "" {
			said = fmt.tprintf("That did not work: %s", problem)
		} else {
			let_go(live)
			said = "We begin afresh. What was said before is left behind."
		}
	case name == "stop":
		if !stop_room(g, c, h.room) {
			said = "I am not doing anything."
		}
	case owner && slice.contains(OWNER_COMMANDS, name):
		live, problem := live_of(g, c, rules, h)
		if problem != "" {
			said = fmt.tprintf("That did not work: %s", problem)
			break
		}
		defer let_go(live)
		answer := slash(live, fmt.tprintf("/%s %s", name, args))
		response, _ := wire.parse(fmt.tprintf("{{%s}}", answer.response), false, context.temp_allocator)
		said = wire.str(response, "text") if answer.status == .accepted else answer.message
		if next := wire.str(response, "session_id"); next != "" {
			channel.enter(c, h.room, next)
		}
	case:
		said = fmt.tprintf("There is no !%s here. !help says what there is.", name)
	}
	channel.say(c, h.room, h.id, said)
}

// stop_room ends what a room waits for: what is queued, and then what runs.
@(private)
stop_room :: proc(g: ^Gateway, c: ^channel.Channel, room: string) -> (stopped: bool) {
	turns := channel.expected(c, room)
	live, problem := find(g, channel.session_of(c, room, context.temp_allocator))
	if problem != "" {
		return false
	}
	defer let_go(live)
	for turn in turns {
		stopped |= withdraw(live, turn).status == .accepted
	}
	sync.guard(&live.lock)
	if live.running != "" {
		http.stop(&live.cancel)
		stopped = true
	}
	return
}

// live_of is the session a room goes on in, begun if need be. The caller lets it go.
@(private)
live_of :: proc(g: ^Gateway, c: ^channel.Channel, rules: channel.Access, h: channel.Heard) -> (live: ^Live, problem: string) {
	if session := channel.session_of(c, h.room, context.temp_allocator); session != "" {
		// One that is not there any more, or whose folder is not, has nothing to go on with.
		if live, problem = find(g, session); problem == "" || sync.atomic_load(&g.stopping) {
			return
		}
	}
	return begin_in(g, c, rules, h)
}

@(private)
begin_in :: proc(g: ^Gateway, c: ^channel.Channel, rules: channel.Access, h: channel.Heard) -> (live: ^Live, problem: string) {
	folder := sys.slashes(sys.from_home(rules.folder))
	if folder == "" {
		folder = fmt.tprintf("%s/%s", channel.folder_of(g.root, context.temp_allocator), c.name)
		sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User})
	}
	if !os.is_directory(folder) {
		return nil, fmt.aprintf("the folder this chat works in, %s, is not there", folder)
	}
	if live, problem = hold(g, history.begin(g.log, folder)); problem != "" {
		return
	}
	if problem = channel.enter(c, h.room, live.past.id); problem != "" {
		let_go(live)
		return nil, problem
	}
	return
}

// take_prompt gives a message to the room's session. It is false when nodecode
// is stopping.
@(private)
take_prompt :: proc(g: ^Gateway, c: ^channel.Channel, rules: channel.Access, h: channel.Heard) -> bool {
	live, problem := live_of(g, c, rules, h)
	if problem != "" {
		if sync.atomic_load(&g.stopping) {
			return false
		}
		channel.say(c, h.room, h.id, fmt.tprintf("That did not work: %s", problem))
		return true
	}
	defer let_go(live)
	// Expected before it is asked: its end may come at once.
	turn := history.new_turn()
	if problem = channel.expect(c, turn, h.room, h.id); problem != "" {
		channel.conclude(c, turn, "")
		fmt.eprintfln("nodecode: %s: a message is not taken: %s", c.name, problem)
		return false
	}
	if answer := enqueue(live, prompt_in(c.name, rules, h), turn = turn); answer.status == .rejected {
		if sync.atomic_load(&g.stopping) {
			channel.conclude(c, turn, "")
			return false
		}
		channel.conclude(c, turn, fmt.tprintf("That did not work: %s", answer.message))
	}
	return true
}

// prompt_in is what the model reads: a first line of nodecode's own, that says
// who speaks and where, then the message as it was written.
@(private)
prompt_in :: proc(name: string, rules: channel.Access, h: channel.Heard) -> string {
	QUOTE :: 1000
	b := strings.builder_make(context.temp_allocator)
	where_ := "a private chat"
	switch h.place {
	case .Private:
	case .Group:
		where_ = fmt.tprintf("the group %s", h.room)
	case .Thread:
		where_ = fmt.tprintf("the thread %s", h.room)
	}
	fmt.sbprintf(&b, "[%s, %s: %s (id %s)%s writes, and your answer is sent there]\n", name, where_, channel.plain_name(h.name), h.user, ", who runs you," if rules.owner != "" && h.user == rules.owner else "")
	if quoted := strings.trim_space(h.quoted); quoted != "" {
		cut := len(quoted)
		count := 0
		for _, i in quoted {
			if count == QUOTE {
				cut = i
				break
			}
			count += 1
		}
		strings.write_string(&b, "In reply to:\n")
		lines := quoted[:cut]
		for line in strings.split_lines_iterator(&lines) {
			fmt.sbprintf(&b, "> %s\n", line)
		}
		strings.write_byte(&b, '\n')
	}
	strings.write_string(&b, h.text)
	if h.files > 0 {
		fmt.sbprintf(&b, "\n[with %d file%s, which cannot be read from here]", h.files, "s" if h.files > 1 else "")
	}
	return strings.to_string(b)
}

// channels is /channels: how each stands, and who is let in.
@(private)
channels :: proc(g: ^Gateway, line: string) -> Answer {
	words := strings.fields(line, context.temp_allocator)
	names := organism.channels(g.body)
	switch {
	case g.listener == sys.NONE:
		return rejected("not_done", "an --ephemeral organism answers no chat")
	case len(words) == 0:
	case len(words) == 1:
		if !slice.contains(names, words[0]) {
			return rejected("not_done", fmt.tprintf("there is no channel %s; there is %s", words[0], strings.join(names, ", ", context.temp_allocator)))
		}
		names = words
	case len(words) == 3 && (words[0] == "pair" || words[0] == "unpair"):
		if !slice.contains(names, words[1]) {
			return rejected("not_done", fmt.tprintf("there is no channel %s", words[1]))
		}
		c, problem := chat_of(g, words[1])
		who: channel.Person
		switch {
		case problem != "":
		case words[0] == "pair":
			who, problem = channel.pair(c, words[2])
		case:
			who, problem = channel.unpair(c, words[2])
		}
		if problem != "" {
			return rejected("not_done", problem)
		}
		if words[0] == "pair" {
			return answered(fmt.tprintf("%s (id %s) may talk to %s now", who.name, who.id, words[1]))
		}
		return answered(fmt.tprintf("%s (id %s) may not talk to %s any more, unless the settings say so", who.name, who.id, words[1]))
	case:
		return rejected("not_done", "channels takes nothing, NAME, pair NAME CODE, or unpair NAME ID")
	}
	b := strings.builder_make(context.temp_allocator)
	rows, _ := organism.cells(g.body)
	for name, i in names {
		fmt.sbprintf(&b, "%s%s: ", "\n" if i > 0 else "", name)
		state, trouble := "", ""
		for row in rows {
			if row.name == name {
				state, trouble = row.state, row.problem
			}
		}
		switch {
		case state == "":
			fmt.sbprintf(&b, "not set up; nodecode-odin gateway setup %s", name)
			continue
		case trouble != "":
			first, _, _ := strings.partition(trouble, "\n")
			fmt.sbprintf(&b, "%s: %s", state, first)
		case state != "on":
			strings.write_string(&b, state)
		}
		c, problem := chat_of(g, name)
		if problem != "" {
			strings.write_string(&b, problem)
			continue
		}
		if said, _ := channel.standing(c, context.temp_allocator); state == "on" && trouble == "" {
			strings.write_string(&b, said if said != "" else "starting")
		}
		channel.describe(c, &b)
	}
	return answered(strings.to_string(b))
}

@(private)
channel_form :: proc(g: ^Gateway, name: string) -> Answer {
	if g.listener == sys.NONE {
		return rejected("not_done", "an --ephemeral organism answers no chat")
	}
	if names := organism.channels(g.body); !slice.contains(names, name) {
		return rejected("not_done", fmt.tprintf("there is no channel %q; there is %s", name, strings.join(names, ", ", context.temp_allocator)))
	}
	form, problem := organism.channel_form(g.body, name)
	if problem != "" {
		return rejected("not_done", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "text", form.steps)
	strings.write_string(&b, `,"secrets":[`)
	for s in form.secrets {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "key", s.key)
		wire.str_member(&b, "about", s.about)
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("form", strings.to_string(b))
}

// keep_secret puts a cell's secret into a file for its owner's eyes alone, and
// only that file's path into the config.
@(private)
keep_secret :: proc(h: home.Home, folder, cell, key, secret: string) -> (problem: string) {
	file := fmt.tprintf("%s/%s.%s", folder, cell, key)
	if problem = home.write_private(file, fmt.tprintf("%s\n", secret)); problem != "" {
		return
	}
	return home.save(h, home.CONFIG, {{"cells", cell, fmt.tprintf("%s_file", key)}, home.quoted(file)}, {path = {"cells", cell, fmt.tprintf("%s_env", key)}})
}

// channel_setup keeps what a person gave, turns the channel on, and says how
// that went. The secrets go into files of their owner's alone, and only their
// paths into the config. They are this home's: a bot answers for one.
@(private)
channel_setup :: proc(g: ^Gateway, name: string, secrets: wire.Value) -> Answer {
	if answer := channel_form(g, name); answer.status == .rejected {
		return answer
	}
	form, problem := organism.channel_form(g.body, name)
	if problem != "" {
		return rejected("not_done", problem)
	}
	h := home.Home{root = g.root}
	for s in form.secrets {
		secret := strings.trim_space(wire.str(secrets, s.key))
		if secret == "" || strings.contains_any(secret, " \t\r\n") {
			return rejected("not_done", fmt.tprintf("%s is needed, as one word", s.key))
		}
		if problem = keep_secret(h, channel.folder_of(g.root, context.temp_allocator), name, s.key, secret); problem != "" {
			return rejected("not_done", problem)
		}
	}
	c: ^channel.Channel
	if c, problem = chat_of(g, name); problem != "" {
		return rejected("not_done", problem)
	}
	channel.stand(c, "", false)
	if _, problem = organism.cell_on(g.body, name); problem != "" {
		return rejected("not_done", problem)
	}
	began := time.tick_now()
	said, well := "", false
	for said == "" && time.tick_since(began) < SETUP_LIMIT && !sync.atomic_load(&g.stopping) {
		time.sleep(50 * time.Millisecond)
		said, well = channel.standing(c, context.temp_allocator)
	}
	if !well {
		return rejected("not_done", fmt.tprintf("%s is on, and does not stand yet: %s", name, said if said != "" else "it said nothing so far; /channels tells more"))
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s: %s\nWrite to it, and it answers with a code. `nodecode-odin channels pair %s CODE` lets you in, as it does anyone you give that right to.\nWhoever is let in can have it do whatever you can on this machine.", name, said, name)
	if why := stay(g); why != "" {
		fmt.sbprintf(&b, "\nIt answers only while a nodecode is open: %s", why)
	}
	return answered(strings.to_string(b))
}
