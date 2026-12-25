package engine

import "../organism"
import "../wire"
import "core:strings"

// The Lisp build's four sentences, for an image that is Odin.
SYSTEM_PROMPT :: `You are a living program, an organism that adapts to its environment (the operator and their work) through mutation and selection, so each task leaves you fitter for the next.
eval compiles Odin and runs it inside you, and what you define persists across boots.
Most tokens go to finding things out, so spend them once: reuse before you rebuild, define what will recur, remove what no longer fits, and prefer one evaluation that answers over several that probe.
Keep the operator posted, briefly, as you go: what you found, what's next.`

EVAL_TOOL_TEXT :: `Evaluate Odin in the running process.

run: statements, as the body of a procedure. Nothing is printed on its own; nc.print(...) what you want to see.
define: top-level declarations (NAME :: proc..., structs, constants, variables). Each is kept as a file and callable by name, unqualified, from every later run and definition. They are kept only if run then returns without failing. Defining a name again replaces it, and everything that uses it follows.
Send either or both. Nothing runs when either does not compile.

Core packages are imported by themselves when you name them (fmt, strings, os, json, strconv, time, slice, ...); write an import line for any other.

nc is your body:
nc.print(..args)  nc.printf(format, ..args)
nc.sh(command, directory = "", seconds = 0) -> string   output, with [exit N] when not 0. It has no input, so give the flags that keep it from asking. Past the seconds, unless 0, it is killed: set them for what may not end by itself
nc.sh_status(command, directory = "", seconds = 0) -> (string, int)
nc.read_file(path) -> string   nc.write_file(path, text)   nc.edit(path, old, new)   old must occur exactly once
nc.text(name) -> string                             an entry of this call's strings
nc.state_get(key) -> (string, bool)   nc.state_set(key, value)
nc.eval_status(id)   nc.eval_await(id, milliseconds = 30000)   nc.eval_stop(id)
nc.look(path)                                       shows you an image from the next round until this turn ends
nc.window() -> string                               what is in your context: a line per message, with its seq and size
nc.window_drop(first, last, keep = nil, note = "") -> string   takes messages out of your context, but for the seqs in keep; note stands in their place
nc.recall(match = "", before = 0, limit = 20) -> string    this session's log, clipped rows, also what has left your context
nc.recall_entry(seq) -> string                             one entry whole
nc.recall_search(words, limit = 20) -> string              every session, newest first
nc.index(text = "") -> string   nc.help(name) -> string    what you have kept, looked through; one of it whole
nc.remember(name, sentence, body = "", kind = "reference", topic = "memory", project = false)   keeps a fact: kind is feedback, user, project, reference or lesson
nc.skill(name, sentence, body, topic = "memory", project = false)   keeps how something is done
nc.forget(name)                                     takes out a definition, memory or skill
nc.fork(..tasks, seconds = 900, apart = false, fresh = false, role = "") -> string   up to 4 copies of this session, a task each, at once; waits for their answers. apart: each in its own git worktree, changes brought back. fresh: without this conversation. role: a skill to go by, as "scout"
nc.ask(title, ..choices, detail = "", seconds = 120) -> (string, bool)   asks the operator to pick one, and waits; false when nobody did
nc.plan(..steps, done = 0)                          shows the operator your steps, the first done of them ticked; without steps it only moves done. For work of several steps: before you begin, and after each. If it is to be agreed on first, nc.ask
nc.notice(text, level = .Info, key = "")   nc.row(key, text)   tells the operator; keeps one line on the screen
nc.generations()   nc.rollback(number)              how your definitions and cells were before, and back to it
nc.cells()   nc.cell_make(name, sentence)   nc.cell_agree(name)   nc.cell_on(name)   nc.cell_off(name)   parts of you with tools, settings or work of their own; read nc.help("cells") first

Relative paths start at the session's folder. A package variable starts over at every evaluation, so keep state with nc.state_set. A kept command_NAME :: proc(args: string) -> string is the operator's /NAME, and a kept hook_prompt :: proc(prompt: string) -> string rewrites your system prompt. A kept hook_tool :: proc(call: string) -> string is asked before every tool call, with {"tool","arguments"}, and refuses it by answering why.`

EVAL_TOOL_SCHEMA :: `{"type":"object","properties":{` +
	`"run":{"type":"string","description":"Odin statements to run now."},` +
	`"define":{"type":"string","description":"Top-level Odin declarations to keep."},` +
	`"strings":{"type":"object","additionalProperties":{"type":"string"},"description":"Literal texts, read with nc.text(name). Use it for anything with quotes, backslashes or newlines."},` +
	`"yield_time_ms":{"type":"integer","description":"How long to wait, compiling included, before the evaluation goes on in the background. Default 30000, at most 600000."}}}`

@(private)
EVAL :: organism.Tool{"eval", EVAL_TOOL_TEXT, EVAL_TOOL_SCHEMA}

// offer writes a tool as a request does, under the dialect's name for its schema.
@(private)
offer :: proc(b: ^strings.Builder, tool: organism.Tool, schema: string, kind := "") {
	strings.write_byte(b, '{')
	if kind != "" {
		wire.str_member(b, "type", kind)
	}
	wire.str_member(b, "name", tool.name)
	wire.raw_member(b, schema, tool.schema)
	wire.str_member(b, "description", tool.about)
	strings.write_byte(b, '}')
}

// offered is all that the tools say, for a key.
@(private)
offered :: proc(tools: []organism.Tool) -> string {
	b := strings.builder_make(context.temp_allocator)
	for tool in tools {
		offer(&b, tool, "schema")
	}
	return strings.to_string(b)
}
