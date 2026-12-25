A cell is a folder that adds to you while it is on: an Odin package, and a cell.json that says what it is. Use one when something should run by itself, be a tool of its own, have settings, or be given to others. For one procedure or command, define it instead.

nc.cell_make(name, "what it does")   begins one, off
nc.cell_on(name)    builds it as its files are now and turns it on; also after each edit. While the new one does not build, the old one goes on
nc.cell_off(name)   nc.cells()
nc.cell_port(folder, name)   begins one from the folder of a cell of the Lisp build, off. Its declarations are written; its PORT.md lists what is left to translate, in order

The files are in ~/.nodecode/odin/cells/NAME, under git, and committed as you turn it on. Edit them with nc.write_file and nc.edit. The package may have any name and any number of files and folders. Import what it uses: "nodecode:cell" for what its parts are given and answer with, "nodecode:nc", "nodecode:wire" for JSON, "nodecode:files" to put a file you wrote in place of another at once, "core:...", and another cell as "cells:OTHER", which depends_on must then name.

A cell the operator asks for, with /cell or otherwise, is agreed on before it is written:
1. If a cell of yours does nearly that, change it; else nc.cell_make one. Find out what you need to know first: what an address answers, which program is there. Ask with nc.ask only what you cannot find out and what changes what the cell does.
2. Write the whole cell.json, and no code: the parts, the settings, and examples in the operator's own terms, one that goes wrong among them.
3. nc.print(nc.cell_agree(name)) puts that to them in plain words, taken from cell.json, and waits. It says what comes next.
4. nc.cell_on(name) writes the form of each missing part. Fill them in, and turn it on again until every example is met. Then mend the code, not the example. When cell.json has to say something else after all, nc.cell_agree again: nc.cell_on refuses one that does not say what they agreed to.
5. Tell them how to use it, and what nothing checked.

cell.json lists the parts, and the code has one procedure for each. Write cell.json first, with its examples, and turn the cell on: nodecode writes the types, and into your file every procedure that is missing, by its name and form, with unimplemented() for a body. Say there what it does. The cell is not turned on while one is left, nor with one of these names that cell.json does not list. What comes is checked, and the procedure called, for you.

{
  "name": "weather",
  "description": "One sentence.",
  "depends_on": [],
  "settings": {
    "units": {"type": "string", "enum": ["c", "f"], "default": "c", "doc": "how it is told"},
    "key": {"type": "secret", "env": "WEATHER_KEY", "required": true, "doc": "from weather.example"}
  },
  "commands": {"weather": "what the operator reads beside /weather"},
  "tools": {"weather": {
    "description": "when to call it, and what each action does",
    "actions": {
      "now": {"city": {"type": "string", "required": true}},
      "watch": {"city": {"type": "string", "required": true}, "days": {"type": "integer", "default": 3}},
      "list": {}
    }
  }},
  "on": ["start", "turn"],
  "every": {"look": "10m"},
  "examples": [
    {"tool": "weather", "call": {"action": "watch", "city": "Oslo"}, "answer": "Oslo for 3 days"},
    {"tool": "weather", "call": {"action": "list"}, "answer": "Oslo"},
    {"tool": "weather", "call": {"action": "watch", "city": "?"}, "wrong": "no city"},
    {"command": "weather", "args": "", "answer": "1 city"}
  ]
}

examples say what the parts are to answer. Take them from what the operator asked for, before you write the code, not from what the code answers. Give each action, tool and command one, and one that is to go wrong. answer is a text the answer has in it, "" for an empty one; wrong is a text of the problem. {"on": "call", "call": {"tool": "eval", "arguments": {"run": "..."}}, "answer": "why not"} is one for on_call, "" when it lets the call run.
Each time the cell is turned on they are tried in their order, with a copy of it that starts afresh: on_start runs, on_run and every do not, nc.data() is an empty folder, and there is no session. One that is not met stops the cell from being turned on, the one that ran goes on, and you are told what was answered. Then mend the code; mend the example only if that was wrong, and say so to the operator. All else in them is real, a request over the network and a file elsewhere too: leave out what does harm, or what answers otherwise each time. You are told which parts have no example.
The compiler refuses a variable that is never used or hides another, and an answer thrown away that may say that something failed: take it, or write _ = .

import own "declared:weather"    the cell's own name
import "nodecode:cell"

weather_now :: proc(call: own.Weather_Now) -> cell.Answer      an action of a tool: TOOL_ACTION, with its own fields. The model names it in the field action
weather_list :: proc() -> cell.Answer                          one without fields is given nothing
tool_NAME :: proc(call: own.Name_Call) -> cell.Answer          a tool that is one thing has "parameters", a JSON schema, instead of actions
command_weather :: proc(args: string) -> cell.Answer           the operator's /weather
every_look :: proc()    at once and then every "500ms", "30s", "10m", "1h", or an integer setting of that name, in seconds

"on" may have, each with its procedure:
on_start :: proc()    first of all, once: every call waits for it, 30 seconds at most
on_stop :: proc()     before it is turned off: end the threads and processes you started. It has 5 seconds, and nc.setting, nc.data, nc.row and nc.notice, but nothing of what is kept
on_call :: proc(call: cell.Call) -> string        before every tool call, eval too: call.tool, call.arguments. "" lets it run; anything else is why not
on_prompt :: proc(prompt: string) -> string       rewrites the system prompt
on_news :: proc(at: cell.Moment) -> string        what the model is told now, or "": .Start as a turn begins, .Round with the results of its calls. nc.session() says whose it is
on_turn :: proc(turn: cell.Turn)                  a turn of any session ended. One that ends as nodecode stops is not told
on_run :: proc()      a loop of your own after on_start, instead of every: until cell.ending()

Answer with a text, or cell.wrong("no city %s", name). cell.answer(said, problem) is whichever there is.
The rounds of every take turns on one thread, so they need no lock between them. own.again(.look) brings one forward; in its own round own.again(.look, 5 * time.Second) says when the next is. cell.sleep(length) waits, and is false when the cell is turned off meanwhile; cell.ending() says so too.

own.settings()          a struct of the settings as they are now. s.units is a string
A member with a default, or a required one, always has a value, and so has a list. Any other is a Maybe: call.days.? or_else 3. A name that Odin keeps for itself gets a _ after it, and - and . become _. nc.cells("weather") says where the file is.
A field that several actions share can be written once, in "fields" beside "actions": then the action has "city": {} or "city": {"required": true}.

Settings and parameters have: type (string, integer, number, boolean, array, object), default, enum, minimum, maximum, minLength, items, properties, required, additionalProperties: false. Any other word of JSON Schema is shown to you but not checked. A setting has doc and "required": true as well, and a field of an action "required": true. The operator writes them under cells.weather in config.jsonc; a wrong one stops the cell from starting, and says why. A call that does not fit is answered for you, and your code does not run.
A setting of the type secret is never written into the config: there key_file names a file, or key_env a variable, else the variable of "env" is read. Only the cell itself can read it. Never put it in an answer, a notice or a row.

Inside it, beside the rest of nc:

nc.http(url, "POST", {{"content-type", "application/json"}}, body, seconds = 30)   one request. r.status is 0 when there was no answer, and r.failure says why; r.body, nc.header(r, "name"). It follows redirects
nc.socket_open(url, headers)    a WebSocket: socket, problem. nc.socket_next(socket) waits for a message, and its false says it has ended, with why. nc.socket_send, nc.socket_close. They end when the cell is turned off
wire.parse(text)                JSON: value, ok. Then wire.str(v, "a", "b"), wire.integer, wire.number, wire.array, wire.object, wire.at
nc.setting("units")     one setting. Text as it is, anything else as JSON
nc.data()               a folder of its own for what it stores; relative paths in what runs by itself start there
nc.notice(text, .Warning, key = "weather")   tells the operator; with a key it stands, and you read it ahead of each prompt, until nc.notice("", key = "weather")
nc.row("weather", "Oslo 4 C")   keeps one line on the screen; "" takes it down
nc.submit(prompt, session)      gives a session a prompt. What runs by itself has no session
nc.ask("Send it?")              asks the operator, and waits

Sessions of its own, for work beside the operator's:

id, problem := nc.session_begin("a title", folder = "", from = nc.session(), turn = "", provider = "", model = "", apart = true)   from makes it a fork of that session, as it stands or at a turn. apart is for one task: what it defines stays its own
turn, problem := nc.session_prompt(id, "do this", steer = false, seconds = 600)   waits its turn, or cuts in with steer; past the seconds its calls are refused, so that it answers
nc.session_stop(id)
s, there := cell.session(id)   or the one the call is for: s.folder, s.title, s.parent, s.turn, s.apart, s.room, s.written, the files its turn wrote; cell.busy(s)
t, there := cell.turn(id)      t.stage (.Running, .Completed, .Failed, .Cancelled ...), t.session, t.cell, t.prompt, t.answer, t.reason, t.rounds, t.calls
Hear the end in on_turn, and look with cell.turn in every for what ended meanwhile. A prompt of a cell's makes on_turn run again when it ends: go by turn.cell and turn.session, so that nothing answers itself for ever.
cell.clip(text, most)   cell.one_line(text)   cell.quoted(text), as JSON   cell.shell_word(text), for nc.sh
What a cell put up comes down when it stops.

A cell with "channel": true in cell.json joins nodecode to a chat. It carries messages and decides nothing: nodecode knows who may talk, which session a room is, and what is a command. Its access settings (owner, allowed_users and the like) are nodecode's, so the cell cannot declare settings of those names.
nc.hear({place = .Private, room = id, user = id, name = name, id = message_id, text = text})   any message that comes, addressed = true when it mentions the bot. The user must be the id the chat itself vouches for. When it is false nodecode is stopping: do not confirm the message
o, found := nc.outgoing()   waits a second for what to send. o.id == "" says only that nodecode is at work in o.room. The same message comes until nc.delivered(o.id), or nc.delivered(o.id, "why it never can be"). Try again by yourself when the chat is down or asks you to wait
nc.pieces(o.text, limit)    cuts Markdown to what one message takes
nc.channel_state("connected as X", true)   how it stands; false when it does not
"setup": {"steps": "what a person does to get the tokens", "asks": ["token"]} is what `nodecode-odin gateway setup NAME` says and asks for.
The cells that come with nodecode are examples to read once they are turned on: guard is a small one, cron and goal work in sessions of their own, telegram is a channel. An edited one is yours, and updates leave it alone.

Several of its procedures may run at once, on different threads: guard what they share with a sync.Mutex. Start a thread nobody joins with sys.apart(data, proc(data: T) { … }) of "nodecode:sys", never with core:thread's self_cleanup. What a part is given, own.settings and what cell answers with are in the temporary allocator, which is emptied when the call or the round ends: strings.clone what is to stay. Package variables start over when it is turned on. A folder in it with a SKILL.md is a skill while the cell is on. A crash in one call ends that call; one in on_start, on_run or a round of every ends what the cell does by itself, and shows in nc.cells().
