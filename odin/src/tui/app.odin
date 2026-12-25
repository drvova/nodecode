// tui is the full-screen shell: a client of the gateway, as the line shell is.
// One thread, the caller's, owns all of it. The link's thread only leaves what
// it hears in a queue, and wakes the loop.
package tui

import "../client"
import "../gateway"
import "../home"
import "../profiles"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:terminal"
import "core:time"

Options :: struct {
	link:                     ^client.Link,
	home:                     home.Home,
	version, folder: string,
	// The one to begin in; none is a new one, in folder.
	session:                  string,
	ephemeral:                bool,
}

// Asked is a command the gateway has not answered yet.
@(private)
Asked :: enum {
	Prompt,
	Withdraw,
	State,
	Line,
	Rename,
	Commands,
	// What a command takes; the text says for which opening of them.
	Words,
	Prompts,
	Sessions,
	// For the first screen.
	Recent,
	Preview,
	Mentions,
	Turns,
	Models,
	Cells,
	Cell,
	Facts,
	Held,
	// The providers, or one. A change of an account, and what a form for another needs.
	Logins,
	Login,
	Add_Login,
	Answer,
	Generations,
	Way_Back,
	Go_Back,
	Execs,
	Stop_Exec,
	Settings,
	// Of one setting, and of all.
	Setting,
	Reset,
	// A question beside the conversation.
	Beside,
}

@(private)
Question :: struct {
	id, session, title, detail: string,
	choices:                    []string,
	expires:                    time.Tick,
}

@(private)
Waiting :: struct {
	kind:    Asked,
	// Where it was asked.
	session: string,
	// Prompt: the draft, should it be refused. Line: the line. Setting: which.
	// Reset: what to say once it is done.
	text:    string,
	// Prompt: what asks for it as a turn of its own. Beside: the dialog's id.
	request: string,
}

@(private)
Queued :: struct {
	id, text: string,
	steer:    bool,
}

@(private)
Recent :: struct {
	id, title, at: string,
	state:         State,
}

@(private)
Usage :: struct {
	input, output, cache_read, cache_write: int,
	// At API prices, with the forks that worked for the session, and how many
	// calls that counts, and leaves out for they have no price.
	dollars:                                f64,
	calls, unpriced:                        int,
}

App :: struct {
	using options:   Options,
	screen:          Screen,
	keys:            Keys,
	// The terminal's background, where it said it.
	ground:          Color,
	theme:           string,
	using transcript: Transcript,

	// The session.
	title:           string,
	where_:          string,
	provider, model, effort: string,
	efforts:         []string,
	tokens, window:  int,
	// Of the tokens, about: the tools' and the history's.
	tool_tokens, tool_count, past_tokens: int,
	// What /evict results would take out.
	old_result_tokens: int,
	usage:           Usage,
	// How many other sessions run, and what this home has.
	elsewhere, cells, generations: int,
	// What a fork is one of: the title, empty for any other, and the session.
	fork_of, parent: string,
	// The work beside this session's that a row of the dock leads to.
	leads:           [dynamic]Lead,
	stored:          bool,
	// Its rows came; before that nothing is said of it.
	entered:         bool,
	lost:            bool,

	// The turn.
	running:         string,
	busy:            bool,
	// Ours: the last turn a prompt of this shell began.
	own:             string,
	began, heard:    time.Tick,
	// How long it has waited for the person, and since when it does again.
	waited:          time.Duration,
	waits_since:     time.Tick,
	activity:        string,
	// A try to come, until something of an answer does: when, and which it is.
	retry:           struct {
		why:       string,
		at:        time.Tick,
		count, of: int,
	},
	// Until when the turn waits for a limit to end.
	resting:         time.Time,
	// What the session had spent when the turn began.
	before:          Usage,
	stopping:        bool,
	// The turn this shell stopped last, and its prompt, for when it is taken back.
	stopped, stopped_prompt: string,
	queue:           [dynamic]Queued,
	// What the organism's code keeps on the screen, and asks.
	status:          string,
	questions:       [dynamic]Question,

	waiting:         map[string]Waiting,
	commands:        [dynamic]Suggestion,
	// Files with the name of another command.
	unused:          [dynamic]Suggestion,
	draft_file:      Draft_File,
	words:           Words,
	// The person went to one of the suggestions.
	picked:          bool,
	models:          [dynamic]Item,
	// Newest first; at is which one is in the composer, 0 being the draft itself.
	prompts:         [dynamic]string,
	// Whether those are all there were, or only not here yet.
	prompts_known:   bool,
	at_prompt:       int,
	draft:           string,

	editor:          Editor,
	// What was being written in the sessions that were left, by their ids.
	drafts:          map[string]Editor,
	// The command that begins a session, until it is answered, and what was
	// submitted meanwhile: it is meant for that one.
	begins:          string,
	held:            [dynamic]Editor,
	files:           Files,
	chosen:          int,
	// The suggestions were closed for the draft as it is.
	quiet:           bool,
	dialog:          Dialog,

	// The first screen: since when it shows, and which tip.
	home_since:      time.Tick,
	tip:             int,
	// The folder's last sessions, and the branch it is on.
	recent:          [dynamic]Recent,
	branch:          string,

	// The transcript's view.
	follow:          bool,
	top:             int,
	view:            View,
	// What can be opened by its name now, how much of one is typed, and whether
	// the end was followed before.
	tags:            [dynamic]Tag,
	tag_typed:       string,
	followed:        bool,
	// Diffs are blue and orange, whatever the theme.
	blue_orange:     bool,

	toast:           string,
	toast_bad:       bool,
	toast_until:     time.Tick,
	// A failure, or more than a line: it stays until Escape or the next prompt.
	toast_held:      bool,
	// What the terminal's own title was last said to be.
	said_title:      string,
	escaped:         time.Tick,
	quit:            bool,
	next:            string,
	fatal:           string,

	// What the link's thread heard.
	lock:            sync.Mutex,
	news:            [dynamic]client.Event,
}

@(private)
FRAME :: 33 * time.Millisecond
@(private)
SPIN :: 160 * time.Millisecond
// A lone escape is the key when nothing follows it for this long.
@(private)
ESCAPE_WAIT :: 30 * time.Millisecond

// run shows the shell until the person leaves. problem says why it could not go
// on. stood is the session it was in, when there is something to go back to, and
// next the profile to go on in.
run :: proc(options: Options) -> (stood, next, problem: string) {
	app := new(App)
	app.options = options
	app.link.answering = true
	// It outlives a frame, whatever allocator what is drawn first goes by.
	app.view.regions = make([dynamic]Region)
	app.view.bars = make([dynamic]Bar)
	app.view.at = {-1, -1}
	client.listen(app.link, app, on_event)
	state: wire.Value
	if state, problem = client.choose(app.link, options.session, app.folder); problem != "" {
		return
	}
	app.session = ""
	app.follow = true
	app.screen.profile = detect_profile()
	app.keys = read_keys(app.home)
	app.theme = strings.clone(chosen_theme(app.home, app.ground))
	app.blue_orange = wire.str(app.home.config, "general", "diff_colors") == BLUE_ORANGE
	use_layout(app, wire.str(app.home.config, "general", DIFF_LAYOUT))
	repaint(app)
	if problem = take_terminal(); problem != "" {
		return
	}
	defer sys.give_terminal_back()
	if !app.ephemeral {
		sweep_drafts(app.home)
	}
	enter(app, state)
	send(app, .Prompts, "list_prompts")
	loop(app)
	save_draft(app)
	sys.give_terminal_back()
	if app.next == "" {
		write(parting(&app.transcript, app.screen.width, app.screen.height))
	}
	return app.session if app.stored && !app.ephemeral else "", app.next, app.fatal
}

@(private)
repaint :: proc(app: ^App) {
	palette, known := palette_named(app.home, app.theme, app.ground, app.blue_orange)
	if !known {
		palette, _ = palette_named(app.home, DEFAULT_THEME, app.ground, app.blue_orange)
	}
	app.palette = palette
	app.look += 1
}

@(private)
loop :: proc(app: ^App) {
	typed := make([dynamic]u8)
	drawn, typed_at: time.Tick
	dirty := true
	columns, rows: int
	for !app.quit {
		free_all(context.temp_allocator)
		if width, height, ok := terminal.get_terminal_size(); ok && (width != columns || height != rows) {
			columns, rows = width, height
			resize(&app.screen, columns, rows)
			dirty = true
		}
		now := time.tick_now()
		if app.toast != "" && !app.toast_held && time.tick_diff(now, app.toast_until) <= 0 {
			keep(&app.toast, "")
			dirty = true
		}
		since := time.tick_diff(drawn, now)
		dirty |= glinting(app)
		works := app.busy || app.dialog.kind == .Beside && app.dialog.loading
		if (dirty && since >= FRAME) || (works && since >= SPIN) {
			draw(app)
			write(flush(&app.screen))
			say_title(app)
			strings.builder_reset(&app.screen.out)
			drawn, dirty = now, app.view.again
			since = 0
		}
		wait := time.Duration(-1)
		sooner :: proc(wait: ^time.Duration, d: time.Duration) {
			wait^ = max(d, time.Millisecond) if wait^ < 0 || d < wait^ else wait^
		}
		if dirty {
			sooner(&wait, FRAME - since)
		}
		if works {
			sooner(&wait, SPIN - since)
		}
		if app.dialog.kind == .Question {
			// It counts down.
			dirty |= since >= time.Second
			sooner(&wait, time.Second - since)
		}
		if !works && timed(app) {
			dirty |= since >= time.Second
			sooner(&wait, time.Second - since)
		}
		if left := pulse_execs(app, now); left >= 0 {
			sooner(&wait, left)
		}
		if left := pulse_sessions(app, now); left >= 0 {
			sooner(&wait, left)
		}
		if left := seek_mentions(app, now); left >= 0 {
			sooner(&wait, left)
		}
		if left := pulse_draft(app, now); left >= 0 {
			sooner(&wait, left)
		}
		if app.toast != "" && !app.toast_held {
			sooner(&wait, time.tick_diff(now, app.toast_until))
		}
		if len(typed) > 0 {
			sooner(&wait, ESCAPE_WAIT - time.tick_diff(typed_at, now))
		}
		ready := sys.wait({sys.STDIN, wake.from}, wait)
		if 1 in ready {
			sys.hush(wake)
			hear(app)
			dirty = true
		}
		if 0 in ready {
			chunk: [4096]u8
			n, ok := sys.read_keys(chunk[:])
			if !ok {
				// The terminal went.
				return
			}
			if n > 0 {
				append(&typed, ..chunk[:n])
				typed_at = time.tick_now()
			}
		}
		for len(typed) > 0 && !app.quit {
			input, used := read_input(string(typed[:]), time.tick_since(typed_at) >= ESCAPE_WAIT)
			if used == 0 {
				break
			}
			if m, is_mouse := input.(Mouse); is_mouse && m.kind == .Move {
				dirty |= point_at(app, m)
			} else {
				dirty |= input != nil
			}
			switch said in input {
			case Key:
				on_key(app, normal(said))
			case Paste:
				on_paste(app, string(said))
			case Mouse:
				on_mouse(app, said)
			case Ground:
				app.ground = Color(said)
				keep(&app.theme, chosen_theme(app.home, app.ground))
				repaint(app)
			}
			remove_range(&typed, 0, used)
		}
	}
}

// The link's thread.
@(private)
on_event :: proc(data: rawptr, event: client.Event) {
	app := (^App)(data)
	context.allocator = runtime.heap_allocator()
	kept := event
	for text in ([]^string{&kept.session, &kept.turn, &kept.command, &kept.text, &kept.thinking, &kept.sent, &kept.facts, &kept.call, &kept.name, &kept.at, &kept.steps, &kept.retry.why}) {
		text^ = strings.clone(text^)
	}
	{
		sync.guard(&app.lock)
		append(&app.news, kept)
	}
	nudge()
}

@(private)
hear :: proc(app: ^App) {
	news: [dynamic]client.Event
	{
		sync.guard(&app.lock)
		news, app.news = app.news, nil
	}
	for event in news {
		// One of the session before a switch comes late.
		if event.session == "" || event.session == app.session {
			on_news(app, event)
		}
		for text in ([]string{event.session, event.turn, event.command, event.text, event.thinking, event.sent, event.facts, event.call, event.name, event.at, event.steps, event.retry.why}) {
			delete(text)
		}
	}
	delete(news)
}

@(private)
on_news :: proc(app: ^App, event: client.Event) {
	app.heard = time.tick_now()
	if event.kind in (bit_set[client.Kind]{.Started, .Text, .Thinking, .Answer, .Call, .Completed, .Failed, .Cancelled, .Lost, .Replay}) {
		app.retry.of, app.resting = 0, {}
	}
	switch event.kind {
	case .Reply:
		on_reply(app, event.command, event.text)
		return
	case .Replay:
		if event.past {
			begin_replay(&app.transcript)
			app.stored = false
			app.view.selected = false
		}
		if event.text != "" {
			keep(&app.title, event.text)
		}
		return
	case .Title:
		keep(&app.title, event.text)
		return
	case .Ready, .Busy:
		app.entered = true
		if event.past {
			// What is told again is not new.
			app.view.seen = len(app.rows)
			return_prompt(app)
		}
		app.busy = event.kind == .Busy
		if !app.busy {
			keep(&app.running, "")
			if event.again {
				give_drafts_back(app, event)
			}
		} else if app.began == {} {
			app.began = app.heard
		}
		send(app, .State, "get_state")
		return
	case .Lost:
		save_draft(app)
		app.lost = true
		// Its answer may never come.
		release(app, begun = false)
		beside_answered(app, app.dialog.id, "the organism went before it answered", bad = true)
		clear_board(app)
		notice(app, "the organism went; looking for it", bad = true)
		return
	case .Back:
		app.lost = false
		notice(app, "the organism is back")
		return
	case .Gone:
		app.fatal, app.quit = strings.clone(event.text), true
		return
	case .Started:
		app.stored = true
		keep(&app.running, event.turn)
		app.busy, app.stopping = true, false
		app.began, app.before = app.heard, app.usage
		app.waited, app.waits_since = 0, {}
		keep(&app.activity, "")
		if waited, ours := app.waiting[event.command]; ours && event.command != "" {
			keep(&app.own, event.turn)
			id, _ := delete_key(&app.waiting, event.command)
			discard_waiting(waited)
			delete(id)
		}
		for queued, i in app.queue {
			if queued.id == event.turn {
				keep(&app.own, event.turn)
				unqueue(app, i)
				break
			}
		}
	case .Completed, .Failed, .Cancelled:
		if event.turn == app.running {
			if event.kind == .Cancelled && app.stopping && app.own == event.turn {
				keep(&app.stopped, event.turn)
				for row in app.rows {
					if row.kind == .User && row.turn == event.turn {
						keep(&app.stopped_prompt, strings.to_string(row.text))
					}
				}
			}
			keep(&app.running, "")
		}
		app.busy, app.stopping = false, false
	case .Asked:
		if app.title == "" && !event.wake {
			line, _, _ := strings.partition(strings.trim_space(event.text), "\n")
			keep(&app.title, line)
		}
	case .Thinking:
		keep(&app.activity, "thinking")
	case .Text:
		keep(&app.activity, "answering")
	case .Answer, .Result, .Voided:
		keep(&app.activity, "")
	case .Plan, .Changed, .Errand:
	case .Rows:
		keep(&app.status, event.text)
		take_leads(app, event.steps)
		return
	case .Questions:
		on_questions(app, event.text)
		return
	case .Commands:
		send(app, .Commands, "list_commands")
		if app.dialog.kind == .Cells {
			send(app, .Cells, "list_cells")
		}
		return
	case .Note:
		if event.retry.of > 0 {
			keep(&app.retry.why, one_line(event.retry.why))
			app.retry.at = time.tick_add(app.heard, event.retry.wait)
			app.retry.count, app.retry.of = event.retry.count, event.retry.of
			break
		}
		app.resting = event.until
		keep(&app.activity, event.text)
		if !app.busy {
			// Nothing runs whose line would show it.
			notice(app, event.text)
		}
	case .Call:
		keep(&app.activity, RUNS_CODE)
	}
	take(&app.transcript, event)
	if !event.past && (event.kind == .Answer || event.kind == .Completed || event.kind == .Failed || event.kind == .Cancelled) {
		send(app, .State, "get_state")
	}
}

@(private)
keep :: proc(at: ^string, text: string) {
	if at^ != text {
		delete(at^)
		at^ = strings.clone(text)
	}
}

// return_prompt puts the prompt of a stopped turn back in the composer when the
// gateway took the turn out of the session, as it does when it came to nothing.
@(private)
return_prompt :: proc(app: ^App) {
	if app.stopped == "" {
		return
	}
	gone := true
	for row in app.rows {
		gone &= row.turn != app.stopped
	}
	if gone && len(app.editor.text) == 0 {
		set_text(&app.editor, draft_of(app.stopped_prompt))
	}
	keep(&app.stopped, "")
}

@(private)
unqueue :: proc(app: ^App, i: int) {
	delete(app.queue[i].id)
	delete(app.queue[i].text)
	ordered_remove(&app.queue, i)
}

// give_drafts_back is for when the organism came anew: a prompt whose answer
// never came, and that began no turn, was not taken.
@(private)
give_drafts_back :: proc(app: ^App, event: client.Event) {
	gone := make([dynamic]string, context.temp_allocator)
	for id, waited in app.waiting {
		if !client.untaken(app.link, event, id) {
			continue
		}
		if waited.kind == .Prompt && give_back(app, waited.session, waited.text) {
			notice(app, "the organism stopped before it took this prompt", bad = true)
		}
		if waited.kind == .Preview {
			forget_preview(&app.dialog.preview)
		}
		discard_waiting(waited)
		append(&gone, id)
	}
	for id in gone {
		delete_key(&app.waiting, id)
		delete(id)
	}
}

@(private)
discard_waiting :: proc(waited: Waiting) {
	delete(waited.session)
	delete(waited.text)
	delete(waited.request)
}

// give_back puts a prompt that was not taken in the draft of its session, unless
// something else is written there.
@(private)
give_back :: proc(app: ^App, session, text: string) -> bool {
	e := &app.editor
	if session != app.session {
		if session not_in app.drafts {
			app.drafts[strings.clone(session)] = {}
		}
		e = &app.drafts[session]
	}
	if len(e.text) > 0 {
		return false
	}
	set_text(e, text)
	return true
}

// change_draft puts the draft away under its session and takes out another's.
@(private)
change_draft :: proc(app: ^App, to: string) {
	if app.at_prompt > 0 {
		// A past prompt was only looked at.
		set_text(&app.editor, app.draft)
	}
	if app.session != "" {
		app.drafts[strings.clone(app.session)] = app.editor
	}
	key, kept := delete_key(&app.drafts, to)
	delete(key)
	app.editor = kept
	changed(app)
}

// enter puts the shell in the session the link was moved to. The draft stays with
// the one that is left, unless it is to go along.
@(private)
enter :: proc(app: ^App, state: wire.Value, with_draft := false) {
	if with_draft {
		drop_draft(app)
	} else {
		save_draft(app)
		change_draft(app, app.link.session)
	}
	keep(&app.session, app.link.session)
	find_draft(app)
	keep(&app.title, "")
	keep(&app.running, "")
	keep(&app.own, "")
	keep(&app.stopped, "")
	for row in app.rows {
		discard(row)
	}
	clear(&app.rows)
	app.busy, app.stopping, app.entered, app.stored = false, false, false, false
	forget_plan(&app.transcript)
	app.follow, app.began = true, {}
	app.waited, app.waits_since = 0, {}
	app.home_since = time.tick_now()
	app.tip += 1
	app.view.selected = false
	forget_files(&app.files)
	clear_board(app)
	on_state(app, state)
	send(app, .Recent, "list_sessions", {"cwd", app.where_})
	send(app, .Commands, "list_commands")
	client.follow(app.link, 0)
}

@(private)
switch_to :: proc(app: ^App, id: string, with_draft := false) {
	if id == app.session {
		return
	}
	state, problem := client.choose(app.link, id, "")
	if problem != "" {
		notice(app, problem, bad = true)
		return
	}
	enter(app, state, with_draft)
}

// send asks the gateway for something, whose answer is news like any other.
@(private)
send :: proc(app: ^App, kind: Asked, command: string, members: ..[2]string, raw := "", text := "", request := "", session := "") {
	id := client.new_command()
	session := session if session != "" else app.session
	if !client.send(app.link, client.command(command, session, ..members, id = id, raw = raw), id) {
		delete(id)
		if kind == .Prompt {
			give_back(app, session, text)
		}
		if kind == .Beside {
			beside_answered(app, request, "the organism is not there; try again in a moment", bad = true)
		} else if kind != .State && kind != .Words && kind != .Commands {
			notice(app, "the organism is not there; try again in a moment", bad = true)
		}
		return
	}
	app.waiting[id] = {kind, strings.clone(session), strings.clone(text), strings.clone(request)}
	if kind == .Line {
		name, _, _ := strings.partition(strings.trim_prefix(text, "/"), " ")
		if name == "new" || name == "clear" || name == "fork" || name == "worktree" {
			keep(&app.begins, id)
		}
	}
}

@(private)
on_reply :: proc(app: ^App, id, text: string) {
	key, waited := delete_key(&app.waiting, id)
	if key == "" {
		return
	}
	defer {
		delete(key)
		discard_waiting(waited)
	}
	result, _ := wire.parse(text, false, context.temp_allocator)
	response := wire.at(result, "response")
	defer if key == app.begins {
		release(app, begun = wire.str(response, "session_id") == app.session)
	}
	if wire.str(result, "status") == "rejected" {
		if waited.kind == .State || waited.kind == .Words || waited.kind == .Commands {
			return
		}
		if waited.kind == .Prompt && wire.str(result, "code") == "turn_mismatch" {
			// The turn it was to steer ended first.
			send(app, .Prompt, "start_turn", raw = waited.request, text = waited.text, session = wire.str(result, "session_id"))
			return
		}
		message := wire.str(result, "message")
		#partial switch waited.kind {
		case .Preview:
			refuse_preview(app, message)
			return
		case .Mentions:
			// The names still answer; what was said does not until the words change.
			settle_mentions(&app.dialog.mentions)
		case .Setting, .Reset:
			setting_changed(app, waited.kind, waited.text, nil, message)
			return
		case .Way_Back, .Go_Back:
			went_back(app, message, false)
			return
		case .Login:
			ask_key_again(app, waited.text)
		case .Beside:
			beside_answered(app, waited.request, message, bad = true)
			return
		}
		notice(app, message, bad = true)
		if waited.kind == .Prompt {
			give_back(app, waited.session, waited.text)
		}
		return
	}
	switch waited.kind {
	case .Prompt:
		turn := wire.str(response, "turn_id")
		if turn == app.running {
			keep(&app.own, turn)
		} else {
			add_queued(app, turn, waited.text, wire.str(result, "command") == "steer_turn")
		}
	case .Withdraw:
		for queued, i in app.queue {
			if queued.id == wire.str(response, "prompt_id") {
				unqueue(app, i)
				break
			}
		}
		give_back(app, waited.session, draft_of(wire.str(response, "content")))
	case .State:
		if wire.str(result, "session_id") == app.session {
			on_state(app, response)
		}
	case .Line:
		on_line(app, waited, response)
	case .Rename:
		notice(app, wire.str(response, "text"))
		send(app, .Sessions, "list_sessions")
	case .Commands:
		take_commands(app, wire.array(response, "commands"))
	case .Words:
		take_words(&app.words, waited.text, response)
	case .Prompts:
		app.prompts_known = true
		for prompt in wire.array(response, "prompts") {
			append(&app.prompts, strings.clone(draft_of(prompt.(string) or_else "")))
		}
	case .Sessions, .Turns, .Models, .Cells, .Facts:
		fill_dialog(app, waited.kind, response)
	case .Logins:
		fill_logins(app, response)
	case .Login:
		login_changed(app, waited.text, response)
	case .Add_Login:
		for login in wire.array(response, "logins") {
			open_key_form(app, login, len(wire.array(login, "accounts")) == 0)
		}
	case .Held:
		fill_dialog(app, .Held, response, waited.text)
	case .Preview:
		take_preview(app, response)
	case .Mentions:
		take_mentions(app, response)
	case .Recent:
		take_recent(app, response)
	case .Cell:
		notice(app, wire.str(response, "text"))
		if app.dialog.kind == .Cells {
			send(app, .Cells, "list_cells")
		}
	case .Generations:
		if app.dialog.kind == .Generations {
			fill_selves(app, response)
		}
	case .Way_Back:
		if app.dialog.kind == .Generations {
			fill_way_back(app, response)
		}
	case .Go_Back:
		went_back(app, wire.str(response, "text"), true)
		send(app, .State, "get_state")
		send(app, .Commands, "list_commands")
	case .Execs:
		fill_execs(app, waited.text != "", response)
	case .Stop_Exec:
		if app.dialog.kind == .Execs || app.dialog.kind == .Exec {
			ask_execs(app)
		}
	case .Settings:
		if app.dialog.kind == .Settings {
			fill_settings(app, response)
		}
	case .Setting, .Reset:
		setting_changed(app, waited.kind, waited.text, response, "")
		// The model a new session starts on may be another.
		send(app, .State, "get_state")
	case .Beside:
		beside_answered(app, waited.request, wire.str(response, "text"))
		// It was paid for.
		send(app, .State, "get_state")
	case .Answer:
	}
}

// clear_board forgets what the organism put up. A subscription is told anew
// what there is.
@(private)
clear_board :: proc(app: ^App) {
	keep(&app.status, "")
	take_leads(app, "")
	on_questions(app, "{}")
}

// on_questions takes the questions as they are now. The first comes up by
// itself, unless a dialog is open: then the line above the composer says so.
@(private)
on_questions :: proc(app: ^App, text: string) {
	had := make([dynamic]string, context.temp_allocator)
	for q in app.questions {
		append(&had, strings.clone(q.id, context.temp_allocator))
		delete(q.id)
		delete(q.session)
		delete(q.title)
		delete(q.detail)
		for choice in q.choices {
			delete(choice)
		}
		delete(q.choices)
	}
	clear(&app.questions)
	open, new := false, false
	for q in client.questions_of(text) {
		choices := make([]string, len(q.choices))
		for choice, i in q.choices {
			choices[i] = strings.clone(choice)
		}
		append(&app.questions, Question{strings.clone(q.id), strings.clone(q.session), strings.clone(q.title), strings.clone(q.detail), choices, time.tick_add(time.tick_now(), q.left)})
		open |= app.dialog.kind == .Question && app.dialog.id == q.id
		new |= !slice.contains(had[:], q.id)
	}
	mind_the_wait(app)
	if app.dialog.kind == .Question && !open {
		close_dialog(app)
		new = len(app.questions) > 0
	}
	if new && app.dialog.kind == .None {
		open_dialog(app, .Question)
	}
}

@(private)
mind_the_wait :: proc(app: ^App) {
	waits := false
	for q in app.questions {
		waits ||= q.session == app.session
	}
	now := time.tick_now()
	if waits && app.waits_since == {} {
		app.waits_since = now
	} else if !waits && app.waits_since != {} {
		app.waited += time.tick_diff(app.waits_since, now)
		app.waits_since = {}
	}
}

// worked is how long the turn that runs has been at it, but for its waits.
@(private)
worked :: proc(app: ^App, now: time.Tick) -> time.Duration {
	until := app.waits_since if app.waits_since != {} else now
	return max(time.tick_diff(app.began, until) - app.waited, 0)
}

@(private)
MOST_RECENT :: 3

@(private)
take_recent :: proc(app: ^App, response: wire.Value) {
	for past in app.recent {
		delete(past.id)
		delete(past.title)
		delete(past.at)
	}
	clear(&app.recent)
	for entry in wire.array(response, "sessions") {
		id, title := wire.str(entry, "id"), wire.str(entry, "title")
		if len(app.recent) == MOST_RECENT || id == app.session || title == "" || wire.at(entry, "apart") != nil {
			continue
		}
		append(&app.recent, Recent{strings.clone(id), strings.clone(title), strings.clone(wire.str(entry, "updated_at")), state_of(wire.str(entry, "state"))})
	}
}

// git_folder is where the repository that a folder is in has its own files, or
// nothing.
@(private)
git_folder :: proc(folder: string) -> string {
	for at := folder; at != ""; at = at[:max(strings.last_index_byte(at, '/'), 0)] {
		inside := fmt.tprintf("%s/.git", at)
		if !os.exists(inside) {
			continue
		}
		if !os.is_directory(inside) {
			// Of a worktree it is a file that names the place.
			data, _ := os.read_entire_file(inside, context.temp_allocator)
			place := strings.trim_space(strings.trim_prefix(string(data), "gitdir:"))
			inside = place if sys.is_absolute(place) else fmt.tprintf("%s/%s", at, place)
		}
		return inside
	}
	return ""
}

// branch_of is the branch checked out in a folder or the one it is in, or
// nothing: read from git's own files, as it is asked for often.
@(private)
branch_of :: proc(folder: string) -> string {
	data, _ := os.read_entire_file(fmt.tprintf("%s/HEAD", git_folder(folder)), context.temp_allocator)
	head := strings.trim_space(string(data))
	if !strings.has_prefix(head, "ref: refs/heads/") {
		return ""
	}
	return head[len("ref: refs/heads/"):]
}

// branches_of is the local branches of a repository, from the same files. They
// are the temp allocator's.
@(private)
branches_of :: proc(folder: string) -> []string {
	HEADS :: "refs/heads/"
	context.allocator = context.temp_allocator
	inside := git_folder(folder)
	if inside == "" {
		return nil
	}
	// A worktree has its branches with the repository it is of.
	if data, err := os.read_entire_file(fmt.tprintf("%s/commondir", inside), context.allocator); err == nil {
		place := strings.trim_space(string(data))
		inside = place if sys.is_absolute(place) else fmt.tprintf("%s/%s", inside, place)
	}
	found := make([dynamic]string)
	packed, _ := os.read_entire_file(fmt.tprintf("%s/packed-refs", inside), context.allocator)
	text := string(packed)
	for row in strings.split_lines_iterator(&text) {
		if _, _, name := strings.partition(row, " "); strings.has_prefix(name, HEADS) {
			append(&found, name[len(HEADS):])
		}
	}
	walk_heads :: proc(found: ^[dynamic]string, heads, under: string, depth: int) {
		entries, _ := os.read_all_directory_by_path(fmt.tprintf("%s%s", heads, under), context.allocator)
		for entry in entries {
			name := fmt.tprintf("%s%s", under, entry.name)
			if entry.type == .Directory && depth < 8 {
				walk_heads(found, heads, fmt.tprintf("%s/", name), depth + 1)
			} else if entry.type == .Regular && !strings.has_suffix(name, ".lock") && !slice.contains(found[:], name) {
				append(found, name)
			}
		}
	}
	walk_heads(&found, fmt.tprintf("%s/%s", inside, HEADS), "", 0)
	slice.sort(found[:])
	return found[:]
}

@(private)
add_queued :: proc(app: ^App, id, text: string, steer: bool) {
	for queued in app.queue {
		if queued.id == id {
			return
		}
	}
	for row in app.rows {
		// It began before this was heard.
		if row.turn == id {
			return
		}
	}
	append(&app.queue, Queued{strings.clone(id), strings.clone(text), steer})
}

@(private)
on_state :: proc(app: ^App, state: wire.Value) {
	keep(&app.where_, wire.str(state, "session", "cwd"))
	app.resting = client.moment_of(state, "resting_until_ms")
	keep(&app.branch, branch_of(app.where_))
	keep(&app.fork_of, wire.str(state, "session", "fork_of"))
	keep(&app.parent, wire.str(state, "session", "parent"))
	keep(&app.provider, wire.str(state, "target", "provider"))
	keep(&app.model, wire.str(state, "target", "model"))
	if !effort_asked(app) {
		keep(&app.effort, wire.str(state, "target", "effort"))
	}
	for rung in app.efforts {
		delete(rung)
	}
	delete(app.efforts)
	rungs := wire.array(state, "target", "efforts")
	app.efforts = make([]string, len(rungs))
	for rung, i in rungs {
		app.efforts[i] = strings.clone(rung.(string) or_else "")
	}
	// Not its title: a new one may be told between the making of this and its
	// sending, and the replay and session_titled tell them all in order.
	app.elsewhere = wire.integer(state, "elsewhere")
	// Told only before a session has begun; the masthead goes on saying it.
	if wire.at(state, "cells") != nil {
		app.cells, app.generations = wire.integer(state, "cells"), wire.integer(state, "generations")
	}
	app.tokens, app.window = wire.integer(state, "context", "tokens"), wire.integer(state, "context", "window")
	app.tool_tokens, app.tool_count, app.past_tokens = wire.integer(state, "context", "tools"), wire.integer(state, "context", "tool_count"), wire.integer(state, "context", "history")
	app.old_result_tokens = wire.integer(state, "context", "old_results")
	app.usage = {wire.integer(state, "usage", "input"), wire.integer(state, "usage", "output"), wire.integer(state, "usage", "cache_read"), wire.integer(state, "usage", "cache_write"), wire.number(state, "usage", "dollars"), wire.integer(state, "usage", "calls"), wire.integer(state, "usage", "unpriced")}
	for len(app.queue) > 0 {
		unqueue(app, len(app.queue) - 1)
	}
	for prompt in wire.array(state, "pending_prompts") {
		add_queued(app, wire.str(prompt, "prompt_id"), wire.str(prompt, "content"), wire.str(prompt, "disposition") == "steer")
	}
}

// notice shows a line for a few seconds.
@(private)
notice :: proc(app: ^App, text: string, bad := false) {
	keep(&app.toast, strings.trim_space(text))
	app.toast_bad = bad
	app.toast_held = bad || strings.contains(app.toast, "\n")
	app.toast_until = time.tick_add(time.tick_now(), 5 * time.Second)
}

// Commands this shell answers itself.
@(private)
LOCAL_COMMANDS := []Suggestion{
	{text = "/help", about = "Show commands and key bindings"},
	{text = "/history", about = "Pick a past prompt into the composer"},
	{text = "/settings", about = "Every setting, a page for each part"},
	{text = "/themes", about = "List themes or switch the active theme"},
	{text = "/profile", about = "Pick a profile and go on in it; help tells more"},
	{text = "/gateway", about = "Whether the organism runs in the background: on, off, restart, logs"},
	{text = "/login", about = "Sign in to a provider, or switch between your accounts"},
	{text = "/import", about = "Bring over what other agents keep here; it asks for --yes first"},
	{text = "/update", about = "Move to the newest release; --check only says what there is"},
	{text = "/review", about = "Read what this session changed, or git has: /review [. | BRANCH | COMMIT]"},
	{text = "/plan", about = "Read the plan, and comment on its steps"},
	{text = "/annotate", about = "Comment on the lines of an answer, or of a file: /annotate [PATH]"},
	{text = "/execs", about = "Watch an exec's live output or how it ended, or interrupt it"},
	{text = "/find", about = "Find text in the conversation: /find [TEXT]"},
	{text = "/copy", about = "Copy the last answer, or its last code block: /copy [code]"},
	{text = "/editor", about = "Write a message in $VISUAL or $EDITOR"},
	{text = "/questions", about = "Answer what the organism asks"},
	{text = "/details", about = "Switch between the Standard and Developer viewport"},
	{text = "/export", about = "Save this session as Markdown: /export [PATH]"},
	{text = "/exit", about = "Leave; what runs goes on"},
}

// A command's other name stands beside it, not in the list.
@(private)
ALIASES := [][2]string{{"/clear", "/new"}, {"/sessions", "/resume"}, {"/think", "/effort"}, {"/exit", "/quit"}}

// Guide_Row is something to type or to press: a command, with the action that
// does the same if there is one, an action alone, or a key that is always so.
@(private)
Guide_Row :: struct {
	command:    string,
	action:     Maybe(Action),
	key, about: string,
}

@(private)
Guide_Part :: struct {
	name: string,
	rows: []Guide_Row,
}

// GUIDE is /help, by what somebody wants to do. Its commands stand in the same
// order after a slash and in the menu, and it says which key does what a
// command does. Every action is in it once.
@(private)
GUIDE := []Guide_Part{
	{"Start here", {
		{command = "/help", action = .Help},
		{action = .Open_Command_Palette},
		{key = "Esc", about = "Interrupt the turn; twice when none runs, the session tree"},
		{key = "Ctrl+C", about = "Clear the composer, then interrupt the turn, then quit"},
		{action = .Toggle_Dialog_Fullscreen},
	}},
	{"Sessions", {
		{command = "/clear"},
		{command = "/sessions", action = .Sessions_Dialog},
		{key = "Left", about = "With an empty composer, pick a session"},
		{command = "/rename"},
		{action = .Rename},
		{command = "/pin"},
		{action = .Pin},
		{command = "/fork"},
		{command = "/worktree"},
		{command = "/tree"},
		{command = "/export"},
		{command = "/exit", action = .Quit},
	}},
	{"Talk", {
		{action = .Submit},
		{action = .Submit_Turn_Queue},
		{action = .Insert_Newline},
		{key = "@", about = "Complete a file's path"},
		{key = "!command", about = "Run a command here, beside the session"},
		{action = .Paste_Image},
		{key = "Ctrl+Z", about = "Take back the last change of the draft"},
		{key = "Ctrl+Y", about = "Put back what Ctrl+W, Ctrl+U, Ctrl+K or Alt+D cut last"},
		{action = .Accept_Suggestion},
		{action = .History_Previous},
		{action = .History_Next},
		{command = "/history", action = .History_Dialog},
		{command = "/editor", action = .Open_Editor},
		{command = "/questions"},
		{command = "/btw"},
		{command = "/errand"},
		{command = "/retry", action = .Retry},
	}},
	{"Changes and plan", {
		{command = "/review", action = .Review},
		{command = "/commit"},
		{command = "/plan"},
		{command = "/annotate"},
		{command = "/undo"},
		{command = "/redo"},
	}},
	{"Look and find", {
		{command = "/find", action = .Find},
		{action = .Tags},
		{action = .Previous_Prompt},
		{action = .Next_Prompt},
		{action = .Page_Up},
		{action = .Page_Down},
		{action = .Scroll_Home},
		{action = .Scroll_End},
		{command = "/copy"},
		{action = .Copy_Selection},
		{command = "/details", action = .Toggle_Viewport},
	}},
	{"Models and settings", {
		{command = "/models"},
		{action = .Previous_Model},
		{command = "/think", action = .Next_Effort},
		{command = "/context"},
		{command = "/evict"},
		{command = "/usage"},
		{command = "/themes"},
		{command = "/settings"},
		{command = "/profile"},
		{command = "/login"},
		{command = "/import"},
	}},
	{"Machine", {
		{command = "/status"},
		{command = "/execs"},
		{command = "/gateway"},
		{command = "/web"},
		{command = "/link"},
		{command = "/channels"},
		{command = "/cell"},
		{command = "/cells"},
		{command = "/generations"},
		{command = "/rollback"},
		{command = "/update"},
	}},
}

// place_of is where the guide has a command. One it does not know, a cell's, is
// behind them all.
@(private)
place_of :: proc(command: string) -> (place: int, known: bool) {
	for part in GUIDE {
		for row in part.rows {
			if row.command == command {
				return place, true
			}
			place += 1
		}
	}
	return
}

// key_of is the chord that does what a command does.
@(private)
key_of :: proc(app: ^App, command: string) -> string {
	for part in GUIDE {
		for row in part.rows {
			action := row.action.? or_continue
			if keys := app.keys.actions[action]; row.command == command && len(keys) > 0 {
				return titled(chord_of(keys[0]))
			}
		}
	}
	return ""
}

// line runs a slash line.
@(private)
line :: proc(app: ^App, text: string) {
	name, _, args := strings.partition(text[1:], " ")
	args = strings.trim_space(args)
	switch name {
	case "quit", "exit":
		app.quit = true
		return
	case "help":
		open_dialog(app, .Help)
		return
	case "history":
		open_dialog(app, .History)
		return
	case "profile", "profiles", "gateway", "import", "update":
		words := strings.fields(args, context.temp_allocator)
		if len(words) == 0 && (strings.has_prefix(name, "profile") || name == "gateway") {
			open_dialog(app, .Gateway if name == "gateway" else .Profiles)
			return
		}
		if strings.has_prefix(name, "profile") && len(words) == 2 && words[0] == "switch" {
			next, why := profiles.switched(app.home.root, words[1])
			if why != "" {
				notice(app, why, bad = true)
				return
			}
			app.next, app.quit = next, true
			return
		}
		// The launcher does it, beside the session as any command would run.
		argv := make([dynamic]string, context.temp_allocator)
		append(&argv, ..own_command(app, name))
		append(&argv, ..words)
		close_dialog(app)
		app.dialog.kind = .Local
		app.dialog.local = run_local(argv[:], app.folder, text[1:])
		return
	case "login":
		open_dialog(app, .Login)
		return
	case "plan":
		open_plan(app)
		return
	case "annotate":
		if args == "" {
			open_annotate(app)
		} else {
			open_file(app, args)
		}
		return
	case "review":
		open_review(app, name = args)
		return
	case "btw":
		ask_beside(app, args)
		return
	case "questions":
		open_dialog(app, .Question)
		return
	case "execs":
		ask_execs(app, opening = true)
		return
	case "editor":
		write_outside(app)
		return
	case "find":
		open_dialog(app, .Find)
		dialog_type(app, args)
		return
	case "copy":
		switch args {
		case "", "code":
			copy_answer(app, args == "code")
		case:
			notice(app, "/copy takes code, or nothing for the answer", bad = true)
		}
		return
	case "details":
		switch args {
		case "":
			open_dialog(app, .Viewport)
		case "standard", "developer":
			app.developer = args == "standard"
			toggle_viewport(app)
		case:
			notice(app, "/details takes standard or developer", bad = true)
		}
		return
	case "usage":
		if range, ok := gateway.range_named(args if args != "" else "session"); ok {
			open_usage(app, range)
		} else {
			notice(app, gateway.NO_RANGE, bad = true)
		}
		return
	case "settings":
		open_settings(app, args)
		return
	case "generations":
		if number, ok := strconv.parse_int(strings.trim_prefix(args, "#"), 10); ok && number > 0 || args == "" {
			open_selves(app, number)
		} else {
			notice(app, "generations: no generation by that number; /generations alone lists them", bad = true)
		}
		return
	case "export":
		said, ok := client.export(app.link, args, app.folder)
		notice(app, said, bad = !ok)
		return
	case "resume":
		if args != "" {
			switch_to(app, args)
			return
		}
	case "themes":
		if args == "" {
			open_dialog(app, .Themes)
		} else if slice.contains(theme_names(app.home), args) {
			choose_theme(app, args)
		} else {
			notice(app, fmt.tprintf("there is no theme %s", args), bad = true)
		}
		return
	}
	if args == "" {
		switch name {
		case "sessions", "resume":
			open_dialog(app, .Sessions)
			return
		case "tree":
			open_dialog(app, .Tree)
			return
		case "models":
			open_dialog(app, .Models)
			return
		case "cells":
			open_dialog(app, .Cells)
			return
		case "status":
			open_dialog(app, .Status)
			return
		case "effort", "think":
			open_dialog(app, .Effort)
			return
		case "context":
			open_dialog(app, .Context)
			return
		case "evict":
			open_dialog(app, .Evict)
			return
		case "rename":
			open_dialog(app, .Rename)
			return
		}
	}
	send(app, .Line, "slash", {"line", text[1:]}, text = text)
}

@(private)
on_line :: proc(app: ^App, asked: Waiting, response: wire.Value) {
	text := strings.trim_space(wire.str(response, "text"))
	if next := wire.str(response, "session_id"); next != "" {
		// A session begun from this one: a thought is moved so.
		switch_to(app, next, with_draft = asked.session == app.session)
		notice(app, text)
		return
	}
	if prompt := wire.str(response, "prompt"); prompt != "" {
		give_back(app, asked.session, prompt)
	}
	if wire.str(response, "turn_id") != "" {
		remember(app, asked.text)
	}
	if len(wrap(one(tabs(text), {}), max(app.view.draft_width, 1))) <= composer_most(&app.screen) {
		notice(app, text)
	} else {
		open_answer(app, asked.text, text)
	}
	send(app, .State, "get_state")
	// A command may have been kept, or forgotten.
	send(app, .Commands, "list_commands")
}

// take_commands puts what the gateway offers beside what the shell does itself.
@(private)
take_commands :: proc(app: ^App, offered: []wire.Value) {
	for list in ([]^[dynamic]Suggestion{&app.commands, &app.unused}) {
		for command in list {
			delete(command.text)
			delete(command.about)
			delete(command.hint)
			for word in command.words {
				delete(word.text)
				delete(word.about)
			}
			delete(command.words)
		}
		clear(list)
	}
	for command in LOCAL_COMMANDS {
		append(&app.commands, Suggestion{text = strings.clone(command.text), about = strings.clone(command.about)})
	}
	add: for entry in offered {
		name, about := fmt.tprintf("/%s", wire.str(entry, "name")), wire.str(entry, "description")
		is_written := wire.at(entry, "written").(bool) or_else false
		is_unused := wire.at(entry, "hidden").(bool) or_else false
		if is_written {
			// The shell takes these before the gateway hears of them.
			taken := name == "/profiles"
			for command in LOCAL_COMMANDS {
				taken ||= name == command.text
			}
			for known in ALIASES {
				taken ||= name == known[1]
			}
			if taken && !is_unused {
				is_unused, about = true, fmt.tprintf("not used: the name is taken%s", about[max(strings.last_index(about, " · "), 0):])
			}
		} else {
			for known in ALIASES {
				if name == known[1] {
					continue add
				}
			}
		}
		words := make([]Suggestion, len(wire.array(entry, "words")))
		for word, i in wire.array(entry, "words") {
			words[i] = {text = strings.clone(wire.str(word, "word")), about = strings.clone(wire.str(word, "description"))}
		}
		append(&app.unused if is_unused else &app.commands, Suggestion{text = strings.clone(name), about = strings.clone(about), hint = strings.clone(wire.str(entry, "hint")), written = is_written, words = words})
	}
	for &command in app.commands {
		for known in ALIASES {
			if command.text == known[0] {
				command.alias = known[1]
			}
		}
	}
	slice.sort_by(app.commands[:], proc(a, b: Suggestion) -> bool {
		first, _ := place_of(a.text)
		second, _ := place_of(b.text)
		return first < second || first == second && a.text < b.text
	})
	if d := &app.dialog; d.kind == .Help && len(d.look.text) == 0 {
		clear_items(d)
		offer_guide(app)
	}
}

@(private)
toggle_viewport :: proc(app: ^App) {
	app.developer = !app.developer
	notice(app, fmt.tprintf("Switched to %s viewport", "Developer" if app.developer else "Standard"))
}

@(private)
choose_theme :: proc(app: ^App, name: string) {
	keep(&app.theme, name)
	repaint(app)
	if problem := save_theme(app.home, name); problem != "" {
		notice(app, problem, bad = true)
	}
}

// submit sends the draft, or runs it when it is a command.
@(private)
submit :: proc(app: ^App, queue := false) {
	text, pictures := whole(&app.editor)
	if text == "" && len(pictures) == 0 {
		return
	}
	if app.begins != "" {
		append(&app.held, app.editor)
		app.editor = {}
		changed(app)
		forget_files(&app.files)
		notice(app, "goes to the new session as soon as it is there")
		return
	}
	text = strings.clone(text, context.temp_allocator)
	request := client.prompt_member(text, pictures)
	// A blank ahead of the mark makes it a prompt.
	here := said(&app.editor)[0] == '!' && len(text) > 1
	empty(&app.editor)
	drop_draft(app)
	keep(&app.toast, "")
	app.quiet, app.chosen = false, 0
	forget_files(&app.files)
	is_line := is_slash_line(text)
	draft := text if here else draft_of(text)
	if !is_line {
		remember(app, draft)
	}
	app.at_prompt = 0
	switch {
	case is_line && len(pictures) > 0 && strings.has_prefix(text, ERRAND):
		send(app, .Line, "slash", {"line", text[1:]}, raw = request, text = text)
		return
	case is_line:
		line(app, text)
		return
	case here:
		close_dialog(app)
		app.dialog.kind = .Local
		app.dialog.local = run_local({"sh", "-c", strings.trim_space(text[1:])}, app.folder, strings.trim_space(text[1:]))
		return
	}
	app.follow = true
	if app.running != "" && !queue && text != "" {
		b := strings.builder_make(context.temp_allocator)
		OPEN :: `"request":{`
		strings.write_string(&b, OPEN)
		wire.str_member(&b, "expected_turn_id", app.running)
		strings.write_byte(&b, ',')
		strings.write_string(&b, request[len(OPEN):])
		send(app, .Prompt, "steer_turn", raw = strings.to_string(b), text = draft, request = request)
		return
	}
	send(app, .Prompt, "start_turn", raw = request, text = draft)
}

// release submits what was held for a session that has begun, one of which may
// begin the next. Where none has, nothing goes to the one that is still there.
@(private)
release :: proc(app: ^App, begun: bool) {
	keep(&app.begins, "")
	for len(app.held) > 0 && app.begins == "" {
		first := app.held[0]
		ordered_remove(&app.held, 0)
		if begun {
			draft := app.editor
			app.editor = first
			submit(app)
			// What could not be sent is there again.
			first, app.editor = app.editor, draft
		}
		if len(app.editor.text) == 0 {
			close_editor(&app.editor)
			app.editor = first
			continue
		}
		text, _ := whole(&first)
		remember(app, draft_of(text))
		close_editor(&first)
	}
}

// remember puts a draft first among those that Up goes back to.
@(private)
remember :: proc(app: ^App, draft: string) {
	if strings.trim_space(draft) != "" && (len(app.prompts) == 0 || app.prompts[0] != draft) {
		inject_at(&app.prompts, 0, strings.clone(draft))
	}
}

// effort_asked says whether a change of it is still to be answered: a state that
// comes before then may be from before it. The one asked for after it settles it.
@(private)
effort_asked :: proc(app: ^App) -> bool {
	for _, waited in app.waiting {
		if waited.kind == .Line && waited.session == app.session && strings.has_prefix(waited.text, EFFORT) {
			return true
		}
	}
	return false
}

@(private)
EFFORT :: "/effort "

// next_effort goes a level up, and from the last one to the default.
@(private)
next_effort :: proc(app: ^App) {
	if len(app.efforts) == 0 {
		notice(app, fmt.tprintf("%s/%s has no effort to pick", app.provider, app.model))
		return
	}
	at := 0
	for rung, i in app.efforts {
		if rung == app.effort {
			at = i + 1
		}
	}
	next := app.efforts[at] if at < len(app.efforts) else ""
	line(app, fmt.tprintf("%s%s", EFFORT, next if next != "" else "default"))
	// The next press may come before the host has said so.
	keep(&app.effort, next)
}

// draft_of is a prompt as it is typed: with the mark of a command here at its
// front, a blank goes ahead.
@(private)
draft_of :: proc(prompt: string) -> string {
	return fmt.tprintf(" %s", prompt) if strings.has_prefix(prompt, "!") else prompt
}

// is_slash_line: a path that begins a prompt is no command, nor is more than a
// line, but for a question and an errand.
@(private)
is_slash_line :: proc(text: string) -> bool {
	if len(text) < 2 || text[0] != '/' || strings.contains(text, "\n") && !strings.has_prefix(text, BTW) && !strings.has_prefix(text, ERRAND) {
		return false
	}
	name, _, _ := strings.partition(text[1:], " ")
	return !strings.contains(name, "/")
}

@(private)
interrupt :: proc(app: ^App) {
	if app.running == "" {
		return
	}
	app.stopping = true
	// With a prompt waiting it only makes way: what was asked stays asked.
	raw := `"retract":true` if app.own == app.running && len(app.queue) == 0 else ""
	client.send(app.link, client.command("cancel_turn", app.session, {"turn_id", app.running}, raw = raw))
}

@(private)
on_paste :: proc(app: ^App, text: string) {
	if app.dialog.kind != .None {
		line, _, _ := strings.partition(text, "\n")
		dialog_type(app, line)
		return
	}
	draft := said(&app.editor)
	// A command wants the path itself, but for one that takes a prompt.
	if !strings.has_prefix(draft, "!") && (!is_slash_line(draft) || strings.has_prefix(draft, ERRAND)) {
		picture, name, problem := pasted_picture(text)
		if picture.media != "" {
			paste_picture(&app.editor, picture)
			notice(app, fmt.tprintf("attached %s", name))
			changed(app)
			return
		} else if problem != "" {
			notice(app, fmt.tprintf("%s is not attached: %s", name, problem), bad = true)
		}
	}
	paste(&app.editor, text)
	changed(app)
}

// changed is told that the draft is another.
@(private)
changed :: proc(app: ^App) {
	app.quiet, app.chosen, app.at_prompt, app.picked = false, 0, 0, false
	open_words(app)
}

@(private)
on_key :: proc(app: ^App, key: Key) {
	k := &app.keys
	e := &app.editor
	if len(app.tags) > 0 {
		tag_key(app, key)
		return
	}
	if key == (Key{.Rune, 'c', {.Ctrl}}) {
		switch {
		case app.dialog.kind != .None:
			close_dialog(app)
		case len(e.text) > 0:
			// Up has it back, but for its images.
			text, _ := whole(e)
			remember(app, draft_of(text))
			empty(e)
			changed(app)
		case app.running != "" && !app.stopping:
			interrupt(app)
		case:
			app.quit = true
		}
		return
	}
	if is(k, key, .Copy_Selection) {
		copy_selection(app)
		return
	}
	app.view.selected = false
	if app.dialog.kind != .None {
		dialog_key(app, key)
		return
	}
	for bound in k.lines {
		if bound.key == key {
			line(app, bound.line)
			return
		}
	}

	bare := len(e.text) == 0
	if ways := ways_to_model(app); bare && key.code == .Rune && key.mods == {} && key.r >= '1' && int(key.r - '1') < len(ways) {
		line(app, ways[key.r - '1'].command)
		return
	}
	suggested := suggestions(app)
	if len(suggested.list) > 0 {
		app.chosen = clamp(app.chosen, 0, len(suggested.list) - 1)
		switch {
		case key.code == .Escape:
			app.quiet = true
			return
		case key.code == .Up || key == {.Rune, 'p', {.Ctrl}}:
			app.chosen = (app.chosen + len(suggested.list) - 1) % len(suggested.list)
			app.picked = true
			return
		case key.code == .Down || key == {.Rune, 'n', {.Ctrl}}:
			if app.picked || !suggested.argument {
				app.chosen = (app.chosen + 1) % len(suggested.list)
			}
			app.picked = true
			return
		case is(k, key, .Accept_Suggestion):
			accept(app, suggested, false)
			return
		case is(k, key, .Submit) && (app.picked || !suggested.argument):
			accept(app, suggested, suggested.command && !suggested.guessed)
			return
		}
	}

	switch {
	case key.code == .Escape:
		on_escape(app)
	case is(k, key, .Submit):
		submit(app)
	case is(k, key, .Insert_Newline):
		insert(e, "\n")
		changed(app)
	case is(k, key, .Submit_Turn_Queue) && app.busy:
		submit(app, queue = true)
	case is(k, key, .Toggle_Viewport):
		toggle_viewport(app)
	case is(k, key, .Sessions_Dialog), bare && key == {code = .Left}:
		open_dialog(app, .Sessions)
	case is(k, key, .History_Dialog):
		open_dialog(app, .History)
	case is(k, key, .Paste_Image):
		if picture, problem := clipboard_picture(); problem != "" {
			notice(app, problem, bad = true)
		} else {
			paste_picture(e, picture)
			changed(app)
		}
	case is(k, key, .Open_Editor):
		write_outside(app)
	case is(k, key, .Find):
		open_dialog(app, .Find)
	case is(k, key, .Review):
		open_review(app)
	case is(k, key, .Tags):
		open_tags(app)
	case is(k, key, .Next_Effort):
		next_effort(app)
	case is(k, key, .Previous_Model):
		send(app, .Line, "previous_model")
	case is(k, key, .Retry):
		line(app, "/retry")
	case is(k, key, .Previous_Prompt):
		to_prompt(app, -1)
	case is(k, key, .Next_Prompt):
		to_prompt(app, 1)
	case is(k, key, .Page_Up):
		scroll(app, -max(app.view.height - 2, 1))
	case is(k, key, .Page_Down):
		scroll(app, max(app.view.height - 2, 1))
	case bare && is(k, key, .Scroll_Home):
		app.follow, app.top = false, 0
	case bare && is(k, key, .Scroll_End):
		app.follow = true
	case bare && is(k, key, .Help):
		open_dialog(app, .Help)
	case bare && is(k, key, .Open_Command_Palette):
		open_dialog(app, .Menu)
	case is(k, key, .Quit) && (bare || key != {.Rune, 'd', {.Ctrl}}):
		app.quit = true
	case is(k, key, .History_Previous):
		if bare && len(app.queue) > 0 {
			send(app, .Withdraw, "withdraw_prompt", {"prompt_id", app.queue[len(app.queue) - 1].id})
		} else if !up_or_down(e, app.view.draft_width, -1) {
			recall(app, 1)
		}
	case is(k, key, .History_Next):
		if !up_or_down(e, app.view.draft_width, 1) {
			recall(app, -1)
		}
	case:
		length, at := len(e.text), e.at
		if edit(e, key) && (len(e.text) != length || e.at != at) {
			if len(e.text) != length {
				changed(app)
			}
			if said(e) == "/" {
				// A file may have come, or changed.
				send(app, .Commands, "list_commands")
			}
		}
	}
}

@(private)
on_escape :: proc(app: ^App) {
	now := time.tick_now()
	twice := app.escaped != {} && time.tick_diff(app.escaped, now) < 500 * time.Millisecond
	app.escaped = now
	switch {
	case app.running != "":
		interrupt(app)
		app.escaped = {}
	case twice:
		app.escaped = {}
		open_dialog(app, .Tree)
	case app.toast != "":
		keep(&app.toast, "")
	}
}

// recall puts another past prompt in the composer: 1 is one older.
@(private)
recall :: proc(app: ^App, by: int) {
	to := app.at_prompt + by
	if to < 0 || to > len(app.prompts) {
		return
	}
	if app.at_prompt == 0 {
		keep(&app.draft, said(&app.editor))
	}
	set_text(&app.editor, app.draft if to == 0 else app.prompts[to - 1])
	app.at_prompt = to
	// Up is to go on to the one before, not into the suggestions.
	app.quiet = true
}

@(private)
suggestions :: proc(app: ^App) -> Suggestions {
	if app.quiet || app.dialog.kind != .None {
		return {}
	}
	return suggest(&app.editor, app.commands[:], &app.files, &app.words, app.where_)
}

@(private)
accept :: proc(app: ^App, s: Suggestions, run: bool) {
	taken := s.list[app.chosen]
	e := &app.editor
	over := e.at - s.from
	switch {
	case run:
		insert(e, taken.text, over)
		submit(app)
		return
	case taken.opens:
		insert(e, taken.text, over)
	case s.command:
		insert(e, fmt.tprintf("%s ", taken.text), over)
	case s.argument:
		insert(e, fmt.tprintf("%s%s", taken.text, s.behind), over)
	case:
		add_file(e, taken.text, over)
	}
	changed(app)
}

@(private)
scroll :: proc(app: ^App, by: int) {
	last := max(app.view.total - app.view.height, 0)
	from := last if app.follow else min(app.top, last)
	app.top = clamp(from + by, 0, last)
	app.follow = app.top == last
}
