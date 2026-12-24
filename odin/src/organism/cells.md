A cell is a folder that adds to you while it is on: an Odin package, and a cell.json that says what it is. Use one when something should run by itself, be a tool of its own, have settings, or be given to others. For one procedure or command, define it instead.

nc.cell_make(name, "what it does")   begins one, off
nc.cell_on(name)    builds it as its files are now and turns it on; also after each edit. While the new one does not build, the old one goes on
nc.cell_off(name)   nc.cells()

The files are in ~/.nodecode/odin/cells/NAME, under git, and committed as you turn it on. Edit them with nc.write_file and nc.edit. The package may have any name and any number of files and folders. Import what it uses: "nodecode:nc", "core:...", and another cell as "cells:OTHER", which depends_on must then name.

What it declares under these names is called by nodecode:

command_NAME :: proc(args: string) -> string     the operator's /NAME
tool_NAME :: proc(arguments: string) -> string   a tool you call beside eval; arguments is JSON
hook_tool :: proc(call: string) -> string        before every tool call, eval too. call is {"tool","arguments"}. Answer "" to let it run, or why not
hook_prompt :: proc(prompt: string) -> string    rewrites the system prompt
run :: proc()                                    on a thread of its own from when the cell is turned on. Return when set up, or loop
stop :: proc()                                   before it is turned off: end the threads and processes you started. run's own thread is ended for you. It has 5 seconds, and nc.setting, nc.data, nc.row and nc.notice, but nothing of what is kept

cell.json:
{
  "name": "weather",
  "description": "One sentence.",
  "depends_on": [],
  "settings": {"units": {"default": "c", "doc": "c or f"}},
  "commands": {"weather": "what the operator reads beside /weather"},
  "tools": {"weather": {"description": "when to call it", "parameters": {"type": "object", "properties": {"city": {"type": "string"}}, "required": ["city"]}}}
}

Inside it, beside the rest of nc:

nc.setting("units")     the operator's cells.weather.units in config.jsonc, else the default. Text as it is, anything else as JSON
nc.data()               a folder of its own for what it stores; relative paths in run start there
nc.notice(text, .Warning, key = "weather")   tells the operator; with a key it stands, and you read it ahead of each prompt, until nc.notice("", key = "weather")
nc.row("weather", "Oslo 4 C")   keeps one line on the screen; "" takes it down
nc.submit(prompt, session)      gives a session a prompt. In run there is no session of its own
nc.ask("Send it?")              asks the operator, and waits
What a cell put up comes down when it stops.

Several of its procedures may run at once, on different threads: guard what they share with a sync.Mutex. Package variables start over when it is turned on. A folder in it with a SKILL.md is a skill while the cell is on. A crash in one call ends that call; one in run shows in nc.cells().
