A cell is a folder that adds to you while it is on: an Odin package, and a cell.json that says what it is. Use one when something should run by itself, be a tool of its own, have settings, or be given to others. For one procedure or command, define it instead.

nc.cell_make(name, "what it does")   begins one, off
nc.cell_on(name)    builds it as its files are now and turns it on; also after each edit. While the new one does not build, the old one goes on
nc.cell_off(name)   nc.cells()
nc.cell_port(folder, name)   begins one from the folder of a cell of the Lisp build, off. Its declarations are written; its PORT.md lists what is left to translate, in order

The files are in ~/.nodecode/odin/cells/NAME, under git, and committed as you turn it on. Edit them with nc.write_file and nc.edit. The package may have any name and any number of files and folders. Import what it uses: "nodecode:nc", "nodecode:wire" for JSON, "core:...", and another cell as "cells:OTHER", which depends_on must then name.

What it declares under these names is called by nodecode:

command_NAME :: proc(args: string) -> string     the operator's /NAME
tool_NAME :: proc(call: own.Name_Call) -> string   a tool you call beside eval, with what cell.json declares; or (arguments: string), as JSON
hook_tool :: proc(call: string) -> string        before every tool call, eval too. call is {"tool","arguments"}. Answer "" to let it run, or why not
hook_prompt :: proc(prompt: string) -> string    rewrites the system prompt
run :: proc()                                    on a thread of its own from when the cell is turned on. Return when set up, or loop
stop :: proc()                                   before it is turned off: end the threads and processes you started. run's own thread is ended for you. It has 5 seconds, and nc.setting, nc.data, nc.row and nc.notice, but nothing of what is kept

cell.json:
{
  "name": "weather",
  "description": "One sentence.",
  "depends_on": [],
  "settings": {
    "units": {"type": "string", "enum": ["c", "f"], "default": "c", "doc": "how it is told"},
    "key": {"type": "secret", "env": "WEATHER_KEY", "required": true, "doc": "from weather.example"}
  },
  "commands": {"weather": "what the operator reads beside /weather"},
  "tools": {"weather": {"description": "when to call it", "parameters": {"type": "object", "properties": {"city": {"type": "string"}}, "required": ["city"]}}}
}

Say everything there that can be said there: it is checked before your code runs, and typed Odin is written from it.

import own "declared:weather"    the cell's own name

own.settings()          a struct of the settings as they are now. s.units is a string
own.Weather_Call        what tool_weather is given. call.city is a string
A member with a default, or a required one, always has a value, and so has a list. Any other is a Maybe: call.days.? or_else 3. A name that Odin keeps for itself gets a _ after it, and - becomes _. nc.cells("weather") says where the file is.

Settings and parameters have: type (string, integer, number, boolean, array, object), default, enum, minimum, maximum, minLength, items, properties, required, additionalProperties: false. Any other word of JSON Schema is shown to you but not checked. A setting has doc and "required": true as well. The operator writes them under cells.weather in config.jsonc; a wrong one stops the cell from starting, and says why. A call that does not fit is answered for you, and your code does not run.
A setting of the type secret is never written into the config: there key_file names a file, or key_env a variable, else the variable of "env" is read. Only the cell itself can read it. Never put it in an answer, a notice or a row.

Inside it, beside the rest of nc:

nc.http(url, "POST", {{"content-type", "application/json"}}, body, seconds = 30)   one request. r.status is 0 when there was no answer, and r.failure says why; r.body, nc.header(r, "name"). It follows redirects
nc.socket_open(url, headers)    a WebSocket: socket, problem. nc.socket_next(socket) waits for a message, and its false says it has ended, with why. nc.socket_send, nc.socket_close. They end when the cell is turned off
wire.parse(text)                JSON: value, ok. Then wire.str(v, "a", "b"), wire.integer, wire.number, wire.array, wire.object, wire.at
nc.setting("units")     one setting. Text as it is, anything else as JSON
nc.data()               a folder of its own for what it stores; relative paths in run start there
nc.notice(text, .Warning, key = "weather")   tells the operator; with a key it stands, and you read it ahead of each prompt, until nc.notice("", key = "weather")
nc.row("weather", "Oslo 4 C")   keeps one line on the screen; "" takes it down
nc.submit(prompt, session)      gives a session a prompt. In run there is no session of its own
nc.ask("Send it?")              asks the operator, and waits
What a cell put up comes down when it stops.

A cell with "channel": true in cell.json joins nodecode to a chat. It carries messages and decides nothing: nodecode knows who may talk, which session a room is, and what is a command. Its access settings (owner, allowed_users and the like) are nodecode's, so the cell cannot declare settings of those names.
nc.hear({place = .Private, room = id, user = id, name = name, id = message_id, text = text})   any message that comes, addressed = true when it mentions the bot. The user must be the id the chat itself vouches for. When it is false nodecode is stopping: do not confirm the message
o, found := nc.outgoing()   waits a second for what to send. o.id == "" says only that nodecode is at work in o.room. The same message comes until nc.delivered(o.id), or nc.delivered(o.id, "why it never can be"). Try again by yourself when the chat is down or asks you to wait
nc.pieces(o.text, limit)    cuts Markdown to what one message takes
nc.channel_state("connected as X", true)   how it stands; false when it does not
"setup": {"steps": "what a person does to get the tokens", "asks": ["token"]} is what `nodecode-odin gateway setup NAME` says and asks for.
The channels that come with nodecode, discord, slack and telegram, are examples to read once they are set up. An edited one is yours, and updates leave it alone.

Several of its procedures may run at once, on different threads: guard what they share with a sync.Mutex. Package variables start over when it is turned on. A folder in it with a SKILL.md is a skill while the cell is on. A crash in one call ends that call; one in run shows in nc.cells().
