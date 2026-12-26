// nc is the only package an evaluated module shares with the running
// nodecode. Everything crossing it is C ABI (see Host_Api), so a module may be
// built by a different compiler release than the host was.
package nc

import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"

// Raised whenever Host_Api changes shape. The host refuses a module that was
// built against another number instead of calling through a wrong table.
ABI_VERSION :: 5

// Strings a host procedure returns live until the evaluation ends; the host
// copies every string it is given before returning.
Host_Api :: struct {
	version:     u32,
	call:        rawptr,
	print:       proc "c" (call: rawptr, text: string),
	result:      proc "c" (call: rawptr, text: string),
	// Records why the evaluation failed and never returns: the host parks the thread.
	fail:        proc "c" (call: rawptr, text: string) -> !,
	text:        proc "c" (call: rawptr, name: string) -> string,
	sh:          proc "c" (call: rawptr, command, directory: string, seconds: i32, exit_code: ^i32) -> string,
	read_file:   proc "c" (call: rawptr, path: string) -> string,
	write_file:  proc "c" (call: rawptr, path, text: string),
	edit:        proc "c" (call: rawptr, path, old, new: string),
	state_get:   proc "c" (call: rawptr, key: string, found: ^bool) -> string,
	state_set:   proc "c" (call: rawptr, key, value: string),
	eval_status: proc "c" (call: rawptr, id: i32) -> string,
	eval_await:  proc "c" (call: rawptr, id: i32, milliseconds: i32) -> string,
	eval_stop:   proc "c" (call: rawptr, id: i32) -> string,
	recall:      proc "c" (call: rawptr, kind: Recall, text: string, seq: i64, limit: i32) -> string,
	look:        proc "c" (call: rawptr, path: string) -> string,
	window:      proc "c" (call: rawptr) -> string,
	drop:        proc "c" (call: rawptr, first, last: i64, keep: [^]int, kept: i64, note: string) -> string,
	// Everything that is text in and text out. A verb more changes no shape.
	request:     proc "c" (call: rawptr, verb: Verb, arguments: [^]string, count: i64) -> string,
}

// The arguments each takes are what the procedure of its name below sends.
Verb :: enum i32 {
	Ask,
	Fork,
	Submit,
	Session,
	Notice,
	Row,
	Setting,
	Data,
	Remember,
	Skill,
	Forget,
	Index,
	Help,
	Cells,
	Cell_Make,
	Cell_On,
	Cell_Off,
	Generations,
	Rollback,
	Settings,
	Http,
	Socket_Open,
	Socket_Next,
	Socket_Send,
	Socket_Close,
	Release,
	Cell_Port,
	Hear,
	Outgoing,
	Delivered,
	Channel_State,
	Session_Begin,
	Session_Prompt,
	Session_Stop,
	Session_About,
	Sessions,
	Turn_About,
	Plan,
	Cell_Agree,
	Session_Files,
}

// What a recall reads. Its text, seq and limit mean what recall,
// recall_entry and recall_search below take.
Recall :: enum i32 {
	Session,
	Entry,
	Everywhere,
}

// A cell's module is called from several threads at once, each for a call of
// its own. A thread the code starts itself speaks for the first one, which in
// a cell is its run.
@(private, thread_local)
own_api: ^Host_Api
@(private)
first_api: ^Host_Api

@(private)
host_api :: proc "contextless" () -> ^Host_Api {
	return own_api if own_api != nil else first_api
}

// enter is what a generated entry point calls first. Not for evaluated code.
enter :: proc "contextless" (host: ^Host_Api) -> runtime.Context {
	own_api = host
	if first_api == nil {
		first_api = host
	}
	ctx := runtime.default_context()
	ctx.assertion_failure_proc = failed
	return ctx
}

// leave is what it defers: the thread ends with the call, and what the module
// allocated for the moment would stay for good, what core:os did among it.
leave :: proc() {
	runtime.default_temp_allocator_destroy(auto_cast context.temp_allocator.data)
	runtime.run_thread_local_cleaners()
}

@(private)
failed :: proc(prefix, message: string, loc: runtime.Source_Code_Location) -> ! {
	file := loc.file_path
	#reverse for c, i in transmute([]byte)file {
		if c == '/' || c == '\\' {
			// The folder is the build's, and gone by now.
			file = file[i + 1:]
			break
		}
	}
	host_api().fail(host_api().call, fmt.tprintf("%s(%d:%d) %s: %s", file, loc.line, loc.column, prefix, message))
}

// print writes its arguments, separated by spaces, as a line of the eval's result.
print :: proc(args: ..any) {
	host_api().print(host_api().call, fmt.tprintln(..args))
}

printf :: proc(format: string, args: ..any) {
	host_api().print(host_api().call, fmt.tprintf(format, ..args))
}

// text reads one entry of the call's `strings` argument, exactly as sent.
// A name the call did not carry fails the evaluation.
text :: proc(name: string) -> string {
	return host_api().text(host_api().call, name)
}

// sh runs a command through `sh -c` and returns stdout and stderr merged,
// with a final "[exit N]" line when the status is not 0. It has no input. After
// `seconds`, where that is not 0, it is killed, which is exit 124.
sh :: proc(command: string, directory := "", seconds := 0) -> string {
	code: i32
	out := host_api().sh(host_api().call, command, directory, i32(seconds), &code)
	if code != 0 {
		return fmt.tprintf("%s%s[exit %d]", out, len(out) > 0 && out[len(out) - 1] != '\n' ? "\n" : "", code)
	}
	return out
}

// sh_status is sh with the exit status as a value instead of in the text.
@(require_results)
sh_status :: proc(command: string, directory := "", seconds := 0) -> (output: string, exit_code: int) {
	code: i32
	output = host_api().sh(host_api().call, command, directory, i32(seconds), &code)
	return output, int(code)
}

// Relative paths below resolve against the session's folder. A file that
// cannot be read or written fails the evaluation.
@(require_results)
read_file :: proc(path: string) -> string {
	return host_api().read_file(host_api().call, path)
}

write_file :: proc(path, contents: string) {
	host_api().write_file(host_api().call, path, contents)
}

// edit replaces the one occurrence of old in the file; none or several fails.
edit :: proc(path, old, new: string) {
	host_api().edit(host_api().call, path, old, new)
}

// State outlives a module, and is kept with the session: undo takes back what
// the turn set. A package variable does not last: every evaluation loads the
// layer afresh, and its variables start over.
@(require_results)
state_get :: proc(key: string) -> (value: string, found: bool) #optional_ok {
	value = host_api().state_get(host_api().call, key, &found)
	return
}

state_set :: proc(key, value: string) {
	host_api().state_set(host_api().call, key, value)
}

// eval_status reports a background evaluation and its output since the last look.
eval_status :: proc(id: int) -> string {
	return host_api().eval_status(host_api().call, i32(id))
}

// eval_await waits, at most milliseconds, for a background evaluation to end.
eval_await :: proc(id: int, milliseconds := 30000) -> string {
	return host_api().eval_await(host_api().call, i32(id), i32(milliseconds))
}

eval_stop :: proc(id: int) -> string {
	return host_api().eval_stop(host_api().call, i32(id))
}

// recall lists this session's log, oldest first, each row clipped: the newest
// `limit` rows before seq `before` whose text has `match`, where % and _ are
// wildcards. It also has what left the context and what an undo hid.
@(require_results)
recall :: proc(match := "", before := 0, limit := 20) -> string {
	return host_api().recall(host_api().call, .Session, match, i64(before), i32(limit))
}

// recall_entry reads one entry of the log whole.
@(require_results)
recall_entry :: proc(seq: int) -> string {
	return host_api().recall(host_api().call, .Entry, "", i64(seq), 0)
}

// recall_search lists the newest rows of every session that have every word.
@(require_results)
recall_search :: proc(words: string, limit := 20) -> string {
	return host_api().recall(host_api().call, .Everywhere, words, 0, i32(limit))
}

// look shows you an image file, from your next round until this turn ends.
look :: proc(path: string) {
	print(host_api().look(host_api().call, path))
}

// window lists what is in your context: for each message its seq, what it is,
// its rough size in tokens and how it begins.
window :: proc() -> string {
	return host_api().window(host_api().call)
}

// window_drop takes the messages with a seq from first to last out of your
// context at the next request, but for those in keep. A call and its results
// go together. note stands in their place; recall_entry still reads them.
window_drop :: proc(first, last: int, keep: []int = nil, note := "") -> string {
	return host_api().drop(host_api().call, i64(first), i64(last), raw_data(keep), i64(len(keep)), note)
}

// result carries a command's or hook's return value. Generated code calls it.
result :: proc(value: string) {
	host_api().result(host_api().call, value)
}

@(private)
request :: proc(verb: Verb, arguments: ..string) -> string {
	return host_api().request(host_api().call, verb, raw_data(arguments), i64(len(arguments)))
}

// ask puts a question to the person and waits for one of the choices. Without
// choices they are Allow and Deny. answer is empty when nobody answered in time,
// or no screen that takes answers is open.
@(require_results)
ask :: proc(title: string, choices: ..string, detail := "", seconds := 120) -> (answer: string, answered: bool) #optional_ok {
	arguments := make([dynamic]string, context.temp_allocator)
	append(&arguments, title, detail, fmt.tprint(seconds))
	append(&arguments, ..choices)
	answer = request(.Ask, ..arguments[:])
	return answer, answer != ""
}

// plan shows the person what is to be done, and how many of the steps are. The
// one after those is under way. Given again it takes the last one's place;
// without steps it only says how far that has come.
plan :: proc(steps: ..string, done := 0) {
	arguments := make([dynamic]string, context.temp_allocator)
	append(&arguments, fmt.tprint(done))
	append(&arguments, ..steps)
	request(.Plan, ..arguments[:])
}

// fork gives each task to a copy of this session, all at once, and waits for
// their answers. seconds is how long each may work, and back how many turns
// earlier than this one they begin. fresh ones begin without the conversation.
// role names a skill that each goes by; one that names another model than the
// session's makes them fresh. With apart each works in a git worktree of its
// own, and what it changed there is brought back when all have ended.
fork :: proc(tasks: ..string, seconds := 0, back := 0, apart := false, fresh := false, role := "") -> string {
	arguments := make([dynamic]string, context.temp_allocator)
	append(&arguments, fmt.tprint(seconds), fmt.tprint(back))
	append(&arguments, ..tasks)
	if apart || fresh || role != "" {
		append(&arguments, fmt.tprintf(`%s{{"apart":%v,"fresh":%v,"role":%q}}`, FORK_OPTIONS, apart, fresh, role))
	}
	return request(.Fork, ..arguments[:])
}

// What begins the options of a fork, a JSON object behind its tasks. No task
// begins so, whatever it says.
FORK_OPTIONS :: "\x00options"

// session is the id of the session this runs for; empty in a cell's run.
@(require_results)
session :: proc() -> string {
	return request(.Session)
}

// submit gives a session a prompt, as if a person had, and answers its turn's id.
submit :: proc(prompt: string, session := "") -> string {
	return request(.Submit, session, prompt)
}

// The rest on sessions is for cells. What it answers as JSON, nodecode:wire reads.
// The host keeps none of it, so a run may ask for ever if it frees its own.

// session_begin makes a session, or with `from` a fork of one, as it stands or
// at `turn`, and answers its id. An empty folder is that one's, or the cell's
// own. An empty provider and model are what the operator has set. One that is
// apart is for a task alone: like a fork's, what it defines stays its own.
@(require_results)
session_begin :: proc(title: string, folder := "", from := "", turn := "", provider := "", model := "", apart := false) -> (session, problem: string) {
	return halves(request(.Session_Begin, title, folder, from, turn, provider, model, "yes" if apart else ""))
}

// session_prompt gives a session a prompt and answers its turn's id. It waits
// for the turn that runs, or cuts in with steer. After `seconds` the turn's
// calls are refused, so that the model answers with what it has.
@(require_results)
session_prompt :: proc(session, prompt: string, steer := false, seconds := 0) -> (turn, problem: string) {
	return halves(request(.Session_Prompt, session, prompt, "yes" if steer else "", fmt.tprint(seconds)))
}

// session_stop ends the turn that runs, and answers its id; empty when none did.
session_stop :: proc(session: string) -> string {
	return taken(request(.Session_Stop, session))
}

// session_about is {"id","folder","title","parent","cell","apart","room",
// "turn","working","waiting","provider","model"}: cell began it, room says that it
// answers in a chat room, turn is where it stands, waiting counts the prompts behind the one that runs. It is empty when
// the session cannot be opened.
@(require_results)
session_about :: proc(session: string) -> string {
	return taken(request(.Session_About, session))
}

// sessions is a list of {"id","folder","title","at","turns","cell","open"}, the
// last used first.
@(require_results)
sessions :: proc(limit := 20) -> string {
	return taken(request(.Sessions, fmt.tprint(limit)))
}

// turn_about is {"id","session","stage","cell","wake","prompt","answer",
// "reason","began","ended","rounds","calls"}. stage is waiting, withdrawn,
// running, completed, failed or cancelled; cell asked for it; rounds have
// provider, model, milliseconds, input, output, cache_read and cache_write;
// calls have tool, milliseconds and failed. It is empty for a turn unknown.
@(require_results)
turn_about :: proc(turn: string) -> string {
	return taken(request(.Turn_About, turn))
}

// session_files is what the turns of a session did to each file, by its path
// within root, which is a real path: {"PATH":[{"was","left"}]}, one for each turn that
// wrote it, the oldest first, as git names their contents; "" is no file.
@(require_results)
session_files :: proc(session, root: string) -> (files, problem: string) {
	return halves(request(.Session_Files, session, root))
}

// halves is an answer of the host that is one thing, or why there is none.
@(private)
halves :: proc(said: string) -> (first, problem: string) {
	first, _, problem = strings.partition(taken(said), "\n")
	return
}

Level :: enum {
	Info,
	Warning,
	Error,
}

// notice tells the person something. One with a key stands until it is said
// again under that key, with nothing to take it down, and you read those that
// stand ahead of each prompt.
notice :: proc(text: string, level := Level.Info, key := "") {
	request(.Notice, text, fmt.tprint(int(level)), key)
}

// row keeps one line on every screen, or on those of one session. An empty
// text takes it down.
row :: proc(key, text: string, session := "") {
	request(.Row, key, text, session)
}

// setting is what the config says of a cell's setting, or its default: KEY in
// the cell itself, CELL.KEY elsewhere.
@(require_results)
setting :: proc(key: string) -> string {
	return request(.Setting, key)
}

// settings is every setting of the calling cell as one JSON object. The cell's
// own declared package reads it: own.settings().
settings :: proc() -> string {
	return taken(request(.Settings))
}

// taken copies what the host returned to the caller's allocator and has the host
// let go of its own. Without it a run that never ends would hold every answer.
@(private)
taken :: proc(text: string) -> string {
	if text == "" {
		return ""
	}
	copied := strings.clone(text)
	request(.Release, text)
	return copied
}

Header :: struct {
	name, value: string,
}

Response :: struct {
	// 0 when there was no answer; failure then says why.
	status:  int,
	failure: string,
	// Names are in small letters.
	headers: []Header,
	// Of an answer that is not 2xx, the first 64 KB.
	body:    string,
}

// http asks an address, http or https, and waits for the whole answer. seconds is
// how long the peer may say nothing. A GET or HEAD follows redirects, and takes no
// header but accept and user-agent to another host.
@(require_results)
http :: proc(url: string, method := "GET", headers: []Header = nil, body := "", seconds := 60) -> (r: Response) {
	arguments := make([dynamic]string, context.temp_allocator)
	append(&arguments, url, method, body, fmt.tprint(seconds))
	for h in headers {
		append(&arguments, h.name, h.value)
	}
	// A line of the status and the failure, one for each header, an empty one, the body.
	head: string
	head, _, r.body = strings.partition(taken(request(.Http, ..arguments[:])), "\n\n")
	found := make([dynamic]Header)
	first := true
	for line in strings.split_lines_iterator(&head) {
		if first {
			status, _, failure := strings.partition(line, " ")
			r.status, _ = strconv.parse_int(status, 10)
			r.failure = failure
			first = false
			continue
		}
		name, _, value := strings.partition(line, ": ")
		append(&found, Header{name, value})
	}
	r.headers = found[:]
	return
}

@(require_results)
header :: proc(r: Response, name: string) -> string {
	for h in r.headers {
		if h.name == name {
			return h.value
		}
	}
	return ""
}

// A WebSocket. Only a cell can hold one, and it ends when the cell does. One
// thread may wait in socket_next while others send.
Socket :: distinct int

// socket_open answers 0 and why when there is none. silence is how many seconds
// the peer may say nothing before the socket counts as ended.
@(require_results)
socket_open :: proc(url: string, headers: []Header = nil, silence := 120) -> (s: Socket, problem: string) {
	arguments := make([dynamic]string, context.temp_allocator)
	append(&arguments, url, fmt.tprint(silence))
	for h in headers {
		append(&arguments, h.name, h.value)
	}
	id, _, why := strings.partition(request(.Socket_Open, ..arguments[:]), " ")
	number, _ := strconv.parse_int(id, 10)
	return Socket(number), why
}

// socket_next waits for a message. When open is false the socket has ended, and
// message is the peer's reason: its code, a space and its words, or "0 ".
@(require_results)
socket_next :: proc(s: Socket) -> (message: string, open: bool) {
	said := taken(request(.Socket_Next, fmt.tprint(int(s))))
	return said[1:], said[0] == '+'
}

// socket_send is false when the socket has ended.
socket_send :: proc(s: Socket, text: string) -> bool {
	return request(.Socket_Send, fmt.tprint(int(s)), text) != ""
}

socket_close :: proc(s: Socket) {
	request(.Socket_Close, fmt.tprint(int(s)))
}

// A cell with @(channel = "its secrets") joins nodecode to a chat. It
// carries messages: who may talk, which session a room is and what is answered
// are nodecode's, by the access settings that every channel has.

Place :: enum i32 {
	Private,
	Group,
	// A side conversation of a group's.
	Thread,
}

Heard :: struct {
	place:             Place,
	// A thread's parent is the group it hangs under.
	room, parent:      string,
	// Who wrote it, as the chat itself vouches: the id is what is let in.
	user, name:        string,
	// The message's own, unique in its room.
	id, text:          string,
	// The message this one replies to.
	quoted:            string,
	roles:             []string,
	// How many files came with it.
	files:             int,
	// It mentions the bot, or replies to it.
	addressed, is_bot: bool,
	// Unix time; 0 when the chat does not say.
	sent:              i64,
}

// hear hands over a message, any that comes. It is false when nodecode is
// stopping and did not take it: do not tell the chat that it was read.
@(require_results)
hear :: proc(h: Heard) -> bool {
	arguments := make([dynamic]string, context.temp_allocator)
	yes :: proc(b: bool) -> string {
		return "yes" if b else ""
	}
	append(&arguments, fmt.tprint(int(h.place)), h.room, h.parent, h.user, h.name, h.id, h.text, h.quoted, fmt.tprint(h.files), yes(h.addressed), yes(h.is_bot), fmt.tprint(h.sent))
	append(&arguments, ..h.roles)
	return taken(request(.Hear, ..arguments[:])) != ""
}

Outgoing :: struct {
	// Empty when there is nothing to say yet and the room may be shown that the
	// bot is at work. It comes again every few seconds.
	id:       string,
	room:     string,
	// The message this answers, or empty.
	reply_to: string,
	// Markdown.
	text:     string,
}

// outgoing waits for what there is to send. The same message comes until it is
// said to be delivered.
@(require_results)
outgoing :: proc(seconds := 1) -> (o: Outgoing, found: bool) {
	said := taken(request(.Outgoing, fmt.tprint(seconds)))
	if said == "" {
		return
	}
	o.id, _, said = strings.partition(said, "\n")
	o.room, _, said = strings.partition(said, "\n")
	o.reply_to, _, o.text = strings.partition(said, "\n")
	return o, true
}

// delivered says that a message is out, or with a problem, that it never can be:
// the operator is told, and it is given up.
delivered :: proc(id: string, problem := "") {
	request(.Delivered, id, problem)
}

// channel_state says how the connection stands, in a line the operator reads.
channel_state :: proc(text: string, well: bool) {
	request(.Channel_State, text, "yes" if well else "")
}

// pieces cuts a text for a chat that takes at most limit characters in one
// message, where a paragraph, a line or a word ends. A block of code that is
// cut is closed, and goes on as one.
@(require_results)
pieces :: proc(text: string, limit: int) -> []string {
	FENCE :: "```"
	// As UTF-16 counts, which no chat counts longer than.
	length :: proc(text: string) -> (units: int) {
		for c in text {
			units += 2 if c > 0xffff else 1
		}
		return
	}
	found := make([dynamic]string)
	rest, open := text, ""
	for {
		head := fmt.tprintf("%s\n", open) if open != "" else ""
		if length(head) + length(rest) <= limit {
			if strings.trim_space(rest) != "" {
				append(&found, fmt.aprintf("%s%s", head, rest))
			}
			return found[:]
		}
		most := max(limit - length(head) - len(FENCE) - 1, 2)
		used, cut, paragraph, line, word := 0, 0, 0, 0, 0
		for c, i in rest {
			used += 2 if c > 0xffff else 1
			if used > most {
				cut = i
				break
			}
			switch c {
			case '\n':
				if line == i {
					paragraph = i + 1
				}
				line = i + 1
			case ' ':
				word = i + 1
			}
		}
		for at in ([]int{paragraph, line, word}) {
			if at > cut / 2 {
				cut = at
				break
			}
		}
		piece := rest[:cut]
		rest = rest[cut:]
		lines := piece
		for each in strings.split_lines_iterator(&lines) {
			if mark := strings.trim_space(each); strings.has_prefix(mark, FENCE) {
				open = "" if open != "" else mark if len(mark) < 40 else FENCE
			}
		}
		append(&found, fmt.aprintf("%s%s%s", head, strings.trim_right(piece, "\n"), "\n" + FENCE if open != "" else ""))
		if open == "" {
			rest = strings.trim_left(rest, "\n")
		}
	}
}

// data is a folder of the calling cell's own, for what it stores.
@(require_results)
data :: proc() -> string {
	return request(.Data)
}

// remember keeps a fact: name, one sentence that says it, and more in body.
// kind is feedback, user, project, reference or lesson. With project it shows
// in this project alone. Said again under its name, it is replaced.
remember :: proc(name, sentence: string, body := "", kind := "reference", topic := "memory", project := false) -> string {
	return request(.Remember, name, sentence, body, topic, kind, "yes" if project else "")
}

// skill keeps how something is done: name, when to use it, and the steps.
skill :: proc(name, sentence, body: string, topic := "memory", project := false) -> string {
	return request(.Skill, name, sentence, body, topic, "", "yes" if project else "")
}

// forget takes a definition, a memory or a skill out.
forget :: proc(name: string) -> string {
	return request(.Forget, name)
}

// index lists what is kept, or what of it has the text.
@(require_results)
index :: proc(text := "") -> string {
	return request(.Index, text)
}

// help reads one memory, skill or definition whole, or a topic of the manual.
@(require_results)
help :: proc(name: string) -> string {
	return request(.Help, name)
}

// cells lists the cells and how each stands.
@(require_results)
cells :: proc() -> string {
	return request(.Cells)
}

// cell_make begins a cell: a folder with its first file.
cell_make :: proc(name, sentence: string) -> string {
	return request(.Cell_Make, name, sentence)
}

// cell_port begins one from the folder of a cell of the Lisp build: cell.json,
// its constants and what nodecode calls are written, and PORT.md has the
// functions left to translate. Until they are, it does not build.
cell_port :: proc(folder: string, name := "") -> string {
	return request(.Cell_Port, folder, name)
}

// cell_agree shows the operator what a cell is to do, in plain words that come
// from its declarations, and waits for their yes. After it cell_on holds the cell to
// what they read.
@(require_results)
cell_agree :: proc(name: string) -> string {
	return request(.Cell_Agree, name)
}

// cell_on builds a cell as its files are now and turns it on, in place of the
// one that ran.
cell_on :: proc(name: string) -> string {
	return request(.Cell_On, name)
}

cell_off :: proc(name: string) -> string {
	return request(.Cell_Off, name)
}

// generations lists the states of the layer and the cells there were.
generations :: proc() -> string {
	return request(.Generations)
}

// rollback puts the layer and the cells back to how they were in one.
rollback :: proc(number: int) -> string {
	return request(.Rollback, fmt.tprint(number))
}
