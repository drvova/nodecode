// nc is the only package an evaluated module shares with the running
// nodecode. Everything crossing it is C ABI (see Host_Api), so a module may be
// built by a different compiler release than the host was.
package nc

import "base:runtime"
import "core:fmt"

// Raised whenever Host_Api changes shape. The host refuses a module that was
// built against another number instead of calling through a wrong table.
ABI_VERSION :: 3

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
	sh:          proc "c" (call: rawptr, command, directory: string, exit_code: ^i32) -> string,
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
}

// What a recall reads. Its text, seq and limit mean what recall,
// recall_entry and recall_search below take.
Recall :: enum i32 {
	Session,
	Entry,
	Everywhere,
}

@(private)
api: ^Host_Api

// enter is what a generated entry point calls first. Not for evaluated code.
enter :: proc "contextless" (host: ^Host_Api) -> runtime.Context {
	api = host
	ctx := runtime.default_context()
	ctx.assertion_failure_proc = failed
	return ctx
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
	api.fail(api.call, fmt.tprintf("%s(%d:%d) %s: %s", file, loc.line, loc.column, prefix, message))
}

// print writes its arguments, separated by spaces, as a line of the eval's result.
print :: proc(args: ..any) {
	api.print(api.call, fmt.tprintln(..args))
}

printf :: proc(format: string, args: ..any) {
	api.print(api.call, fmt.tprintf(format, ..args))
}

// text reads one entry of the call's `strings` argument, exactly as sent.
// A name the call did not carry fails the evaluation.
text :: proc(name: string) -> string {
	return api.text(api.call, name)
}

// sh runs a command through `sh -c` and returns stdout and stderr merged,
// with a final "[exit N]" line when the status is not 0.
sh :: proc(command: string, directory := "") -> string {
	code: i32
	out := api.sh(api.call, command, directory, &code)
	if code != 0 {
		return fmt.tprintf("%s%s[exit %d]", out, len(out) > 0 && out[len(out) - 1] != '\n' ? "\n" : "", code)
	}
	return out
}

// sh_status is sh with the exit status as a value instead of in the text.
sh_status :: proc(command: string, directory := "") -> (output: string, exit_code: int) {
	code: i32
	output = api.sh(api.call, command, directory, &code)
	return output, int(code)
}

// Relative paths below resolve against the session's folder. A file that
// cannot be read or written fails the evaluation.
read_file :: proc(path: string) -> string {
	return api.read_file(api.call, path)
}

write_file :: proc(path, contents: string) {
	api.write_file(api.call, path, contents)
}

// edit replaces the one occurrence of old in the file; none or several fails.
edit :: proc(path, old, new: string) {
	api.edit(api.call, path, old, new)
}

// State outlives a module, and is kept with the session: undo takes back what
// the turn set. A package variable does not last: every evaluation loads the
// layer afresh, and its variables start over.
state_get :: proc(key: string) -> (value: string, found: bool) #optional_ok {
	value = api.state_get(api.call, key, &found)
	return
}

state_set :: proc(key, value: string) {
	api.state_set(api.call, key, value)
}

// eval_status reports a background evaluation and its output since the last look.
eval_status :: proc(id: int) -> string {
	return api.eval_status(api.call, i32(id))
}

// eval_await waits, at most milliseconds, for a background evaluation to end.
eval_await :: proc(id: int, milliseconds := 30000) -> string {
	return api.eval_await(api.call, i32(id), i32(milliseconds))
}

eval_stop :: proc(id: int) -> string {
	return api.eval_stop(api.call, i32(id))
}

// recall lists this session's log, oldest first, each row clipped: the newest
// `limit` rows before seq `before` whose text has `match`, where % and _ are
// wildcards. It also has what left the context and what an undo hid.
recall :: proc(match := "", before := 0, limit := 20) -> string {
	return api.recall(api.call, .Session, match, i64(before), i32(limit))
}

// recall_entry reads one entry of the log whole.
recall_entry :: proc(seq: int) -> string {
	return api.recall(api.call, .Entry, "", i64(seq), 0)
}

// recall_search lists the newest rows of every session that have every word.
recall_search :: proc(words: string, limit := 20) -> string {
	return api.recall(api.call, .Everywhere, words, 0, i32(limit))
}

// look shows you an image file, from your next round until this turn ends.
look :: proc(path: string) {
	print(api.look(api.call, path))
}

// window lists what is in your context: for each message its seq, what it is,
// its rough size in tokens and how it begins.
window :: proc() -> string {
	return api.window(api.call)
}

// window_drop takes the messages with a seq from first to last out of your
// context at the next request, but for those in keep. A call and its results
// go together. note stands in their place; recall_entry still reads them.
window_drop :: proc(first, last: int, keep: []int = nil, note := "") -> string {
	return api.drop(api.call, i64(first), i64(last), raw_data(keep), i64(len(keep)), note)
}

// result carries a command's or hook's return value. Generated code calls it.
result :: proc(value: string) {
	api.result(api.call, value)
}
