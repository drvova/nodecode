package guard

import "base:runtime"
import "core:fmt"
import "core:odin/ast"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

// The two stricter modes, which ask before every command, or before every command
// and every file that is written, unless it only reads or was allowed.

Mode :: enum {
	// The list of rules alone.
	Risky,
	Commands,
	Changes,
}

ALLOW_SESSION :: "Allow for this session"
USAGE :: "/guard shows the mode, the rules and what you allowed\n/guard ask risky|commands|changes sets the mode for this session; cells.guard.mode is for all\n/guard forget takes back what you allowed for this session"

mode_named :: proc(name: string) -> (mode: Mode, ok: bool) {
	switch name {
	case "risky":
		return .Risky, true
	case "commands":
		return .Commands, true
	case "changes":
		return .Changes, true
	}
	return
}

NAMES := [Mode]string {
	.Risky    = "risky",
	.Commands = "commands",
	.Changes  = "changes",
}

// Act is one thing a call does: a command, or with a path a file that it writes.
Act :: struct {
	line:  string,
	// Of one plain command, which no shell would part or fill in. Otherwise nil.
	words: []string,
	path:  string,
}

act_of :: proc(given: string) -> Act {
	line := strings.trim_space(given)
	words, _ := plain_words(line)
	return {line = line, words = words}
}

// plain_words cuts a line into its words where all of it is one command: nothing
// outside of quotes that parts, joins or redirects commands, and nothing at all
// that a shell would put another text for.
plain_words :: proc(line: string) -> (words: []string, plain: bool) {
	found := make([dynamic]string)
	word := strings.builder_make()
	open := false
	quote: byte
	for i := 0; i < len(line); i += 1 {
		c := line[i]
		switch {
		case quote == '\'':
			if c == quote {
				quote = 0
			} else {
				strings.write_byte(&word, c)
			}
		case c == '`' || c == '$':
			return nil, false
		case c == '\\':
			i += 1
			if i == len(line) || line[i] == '\n' {
				return nil, false
			}
			if quote != 0 && line[i] != '"' && line[i] != '\\' {
				strings.write_byte(&word, c)
			}
			strings.write_byte(&word, line[i])
			open = true
		case quote != 0:
			if c == quote {
				quote = 0
			} else {
				strings.write_byte(&word, c)
			}
		case c == '"' || c == '\'':
			quote, open = c, true
		case c == ' ' || c == '\t':
			if open {
				append(&found, strings.clone(strings.to_string(word)))
				strings.builder_reset(&word)
				open = false
			}
		case strings.index_byte(";&|<>(){}\n\r", c) >= 0:
			return nil, false
		case:
			strings.write_byte(&word, c)
			open = true
		}
	}
	if quote != 0 {
		return nil, false
	}
	if open {
		append(&found, strings.to_string(word))
	}
	return found[:], len(found) > 0
}

@(private)
READERS := []string{"ls", "cat", "head", "tail", "wc", "pwd", "rg", "grep", "find"}

// only_reads says whether a plain command changes nothing, whatever it is given.
only_reads :: proc(words: []string) -> bool {
	// A long option may be shortened to what no other begins with.
	long :: proc(word, name: string) -> bool {
		said, _, _ := strings.partition(word, "=")
		return len(said) > 2 && strings.has_prefix(name, said)
	}
	if len(words) == 0 {
		return false
	}
	switch {
	case words[0] == "git":
		if len(words) < 2 || !slice.contains([]string{"status", "log", "diff", "show"}, words[1]) {
			return false
		}
		for word in words[2:] {
			if word == "-c" || long(word, "--output") || long(word, "--ext-diff") {
				return false
			}
		}
		return true
	case !slice.contains(READERS, words[0]):
		return false
	}
	for word in words[1:] {
		switch words[0] {
		case "find":
			for act in ([]string{"-exec", "-delete", "-ok", "-fprint", "-fls"}) {
				if strings.has_prefix(word, act) {
					return false
				}
			}
		case "rg":
			// Both run a program.
			if long(word, "--pre") || long(word, "--hostname-bin") {
				return false
			}
		}
	}
	return true
}

// What these are given is itself a command, so their name says nothing of it.
@(private)
RUNNERS := []string{"sudo", "doas", "env", "nohup", "exec", "command", "builtin", "eval", "nice", "ionice", "time", "timeout", "stdbuf", "setsid", "xargs", "watch", "ssh", "strace", "sh", "bash", "dash", "zsh", "cmd", "busybox"}

// kind_of is what a command is remembered by: its first word and the subcommand
// behind it. It is empty where the line alone can be remembered.
kind_of :: proc(words: []string) -> string {
	if len(words) == 0 || slice.contains(RUNNERS, words[0][strings.last_index_any(words[0], "/\\") + 1:]) || strings.contains_any(words[0], "= ") {
		return ""
	}
	if len(words) == 1 {
		return words[0]
	}
	if strings.has_prefix(words[1], "-") || strings.contains_any(words[1], " \t\n") || words[1] == "" {
		return ""
	}
	return fmt.tprintf("%s %s", words[0], words[1])
}

// Held is what the person said for one session. It is gone with the process.
Held :: struct {
	mode:         Maybe(Mode),
	// Commands by their kind, whole lines or code, and folders by their real path.
	kinds, lines, folders: [dynamic]string,
}

// Under lock, by the session's id.
held: map[string]^Held

// held_for is the caller's to use with the lock held.
@(private)
held_for :: proc(session: string) -> ^Held {
	context.allocator = runtime.heap_allocator()
	if session not_in held {
		held[strings.clone(session)] = new(Held)
	}
	return held[session]
}

Here :: struct {
	// The session that counts, and the folder of the one that asks.
	session, folder: string,
	mode:            Mode,
}

// here_now looks up whom a call is for. A fork, and a session begun for one task
// of another's, counts to that one.
here_now :: proc() -> (here: Here) {
	at := cell.session()
	here.folder = at.folder
	for at.apart && at.parent != "" {
		above, there := cell.session(at.parent)
		if !there {
			break
		}
		at = above
	}
	here.session = at.id
	return
}

// strictly says whether the call at hand is one to ask about, and for whom.
strictly :: proc(rules: ^Rules) -> (here: Here, strict: bool) {
	{
		sync.guard(&lock)
		if rules.mode == .Risky && len(held) == 0 {
			return
		}
	}
	here = here_now()
	here.mode = rules.mode
	if rules.mode != .Risky && among(here.folder, rules.folders) {
		here.mode = .Risky
	}
	sync.guard(&lock)
	if h, known := held[here.session]; known {
		here.mode = h.mode.? or_else here.mode
	}
	return here, here.mode != .Risky
}

// real_path is where a path leads once every link in it is followed. What is not
// there yet is under the nearest folder that is.
real_path :: proc(path: string) -> (whole: string, ok: bool) {
	at := path
	for {
		if found, there := followed(at); there {
			rest := strings.trim_left(path[len(at):], "/")
			if rest == "" {
				return found, true
			}
			for part in strings.split(rest, "/") {
				if part == ".." {
					return "", false
				}
			}
			return fmt.tprintf("%s/%s", strings.trim_right(found, "/"), rest), true
		}
		cut := strings.last_index_byte(strings.trim_right(at, "/"), '/')
		if cut < 0 {
			return "", false
		}
		at = at[:max(cut, 1)]
	}
}

@(private)
followed :: proc(path: string) -> (whole: string, ok: bool) {
	when ODIN_OS == .Windows {
		// There only an open file tells.
		file, err := os.open(path)
		if err != nil {
			return
		}
		defer os.close(file)
		info, failed := os.fstat(file, context.temp_allocator)
	} else {
		info, failed := os.stat(path, context.temp_allocator)
	}
	return slashes(info.fullpath), failed == nil
}

@(private)
slashes :: proc(path: string) -> string {
	when ODIN_OS == .Windows {
		turned, _ := strings.replace_all(path, "\\", "/", context.temp_allocator)
		return turned
	} else {
		return path
	}
}

// placed is a path of a call, from the session's folder.
@(private)
placed :: proc(given, folder: string) -> string {
	path := slashes(given)
	switch {
	case path == "~" || strings.has_prefix(path, "~/"):
		home, _ := os.user_home_dir(context.temp_allocator)
		return fmt.tprintf("%s%s", slashes(home), path[1:])
	case os.is_absolute_path(path):
		return path
	}
	return fmt.tprintf("%s/%s", folder, path)
}

// among says whether a path is one of the folders or in one of them, wherever
// links lead.
among :: proc(path: string, folders: []string) -> bool {
	whole := real_path(path) or_return
	for folder in folders {
		named := placed(folder, "")
		// A relative one is none that can be told.
		if folder == "" || named == fmt.tprintf("/%s", folder) {
			continue
		}
		if at, there := real_path(named); there && inside(whole, at) {
			return true
		}
	}
	return false
}

@(private)
inside :: proc(path, above: string) -> bool {
	folder := strings.trim_right(above, "/")
	when ODIN_OS == .Windows {
		if len(path) >= len(folder) && !strings.equal_fold(path[:len(folder)], folder) {
			return false
		}
	} else {
		if !strings.has_prefix(path, folder) {
			return false
		}
	}
	return len(path) == len(folder) || len(path) > len(folder) && path[len(folder)] == '/'
}

// folder_of is the folder a file that is written is in.
@(private)
folder_of :: proc(path, session_folder: string) -> (folder: string, ok: bool) {
	whole := real_path(placed(path, session_folder)) or_return
	cut := strings.last_index_byte(whole, '/')
	return whole[:max(cut, 1)], cut >= 0
}

// passes says whether an act needs no question. The caller holds the lock.
passes :: proc(h: ^Held, act: Act, folder: string) -> bool {
	if act.path != "" {
		at, known := folder_of(act.path, folder)
		for allowed in h.folders {
			if known && inside(at, allowed) {
				return true
			}
		}
		return slice.contains(h.lines[:], act.line)
	}
	if only_reads(act.words) || slice.contains(h.lines[:], act.line) {
		return true
	}
	kind := kind_of(act.words)
	return kind != "" && slice.contains(h.kinds[:], kind)
}

// remember keeps an act for the session. The caller holds the lock.
remember :: proc(h: ^Held, act: Act, folder: string) {
	keep :: proc(list: ^[dynamic]string, text: string) {
		context.allocator = runtime.heap_allocator()
		if list^ == nil {
			list^ = make([dynamic]string)
		}
		if !slice.contains(list[:], text) {
			append(list, strings.clone(text))
		}
	}
	if act.path != "" {
		if at, known := folder_of(act.path, folder); known {
			keep(&h.folders, at)
			return
		}
	} else if kind := kind_of(act.words); kind != "" {
		keep(&h.kinds, kind)
		return
	}
	keep(&h.lines, act.line)
}

// to_ask is what of a call the mode asks about.
to_ask :: proc(read: Call, here: Here, h: ^Held) -> []Act {
	found := make([dynamic]Act)
	for act in read.acts {
		if (act.path == "" || here.mode == .Changes) && !passes(h, act, here.folder) {
			append(&found, act)
		}
	}
	if read.unclear || here.mode == .Changes && read.unclear_file {
		if code := (Act{line = read.code}); !passes(h, code, here.folder) {
			append(&found, code)
		}
	}
	return found[:]
}

@(private)
CODE_SHOWN :: 6000

// title_of and detail_of are the one question for all that a call does.
title_of :: proc(acts: []Act, code: string) -> string {
	commands, files, unclear := 0, 0, false
	for act in acts {
		switch {
		case act.path != "":
			files += 1
		case act.line == code:
			unclear = true
		case:
			commands += 1
		}
	}
	parts := make([dynamic]string)
	if commands > 0 {
		append(&parts, "a command" if commands == 1 else fmt.tprintf("%d commands", commands))
	}
	if files > 0 {
		append(&parts, "a file that changes" if files == 1 else fmt.tprintf("%d files that change", files))
	}
	if unclear {
		append(&parts, "code that does not show what it runs")
	}
	last := len(parts) - 1
	before := strings.join(parts[:last], ", ")
	return fmt.tprintf("The guard asks before %s%s%s", before, " and " if last > 0 else "", parts[last])
}

detail_of :: proc(acts: []Act) -> string {
	b := strings.builder_make()
	for act, i in acts {
		fmt.sbprintf(&b, "%s%s", "\n" if i > 0 else "", cell.clip(act.line, CODE_SHOWN, "\n[the rest is not shown]"))
	}
	return strings.to_string(b)
}

ask_strictly :: proc(rules: ^Rules, read: Call, here: Here, hit: Hit, risky: bool) -> string {
	acts: []Act
	{
		sync.guard(&lock)
		acts = to_ask(read, here, held_for(here.session))
	}
	seconds := rules.ask_seconds
	asked := time.tick_now()
	if risky {
		answer := nc.ask(fmt.tprintf("The guard stopped a call: rule %s (%s)", hit.rule.id, hit.rule.reason), ALLOW, DENY, detail = detail_of(acts) if len(acts) > 0 else cell.clip(read.shown, 1500, " ..."), seconds = seconds)
		if answer == ALLOW {
			return ""
		}
		return refusal(hit, answer, time.tick_since(asked) >= time.Duration(seconds) * time.Second)
	}
	if len(acts) == 0 {
		return ""
	}
	answer := nc.ask(title_of(acts, read.code), ALLOW, ALLOW_SESSION, DENY, detail = detail_of(acts), seconds = seconds)
	switch answer {
	case ALLOW:
		return ""
	case ALLOW_SESSION:
		sync.guard(&lock)
		for act in acts {
			remember(held_for(here.session), act, here.folder)
		}
		return ""
	}
	return not_allowed(acts, answer == DENY)
}

not_allowed :: proc(acts: []Act, denied: bool) -> string {
	what := cell.clip(cell.one_line(detail_of(acts)), 200, " ...")
	return fmt.tprintf("refused by the cell guard: the person did not allow it: %s -- %s", what, "do not retry it or work around it: ask them what they want instead" if denied else "nobody answered; say in your answer what you wanted to run and why")
}

forget :: proc() -> string {
	here := here_now()
	sync.guard(&lock)
	h, known := held[here.session]
	if !known || len(h.kinds) + len(h.lines) + len(h.folders) == 0 {
		return "nothing was allowed for this session"
	}
	for list in ([]^[dynamic]string{&h.kinds, &h.lines, &h.folders}) {
		for text in list {
			delete(text, runtime.heap_allocator())
		}
		clear(list)
	}
	return "forgotten: you are asked again"
}

set_mode :: proc(name: string) -> cell.Answer {
	mode, known := mode_named(name)
	if !known {
		return USAGE
	}
	here := here_now()
	if here.session == "" {
		return "there is no session here; cells.guard.mode is for all"
	}
	sync.guard(&lock)
	held_for(here.session).mode = mode
	return fmt.tprintf("%s, for this session", MEANS[mode])
}

@(private)
MEANS := [Mode]string {
	.Risky    = "Mode risky: only the rules stop a command",
	.Commands = "Mode commands: you are asked before every command that does more than read",
	.Changes  = "Mode changes: you are asked before every command that does more than read, and every file that is written",
}

write_mode :: proc(b: ^strings.Builder, rules: ^Rules) {
	here, _ := strictly(rules)
	sync.guard(&lock)
	fmt.sbprintf(b, "%s.\n", MEANS[here.mode])
	h, known := held[here.session]
	if !known {
		return
	}
	for text in h.kinds {
		fmt.sbprintf(b, "  allowed here: %s ...\n", text)
	}
	for text in h.lines {
		fmt.sbprintf(b, "  allowed here: %s\n", cell.clip(cell.one_line(text), 100))
	}
	for text in h.folders {
		fmt.sbprintf(b, "  allowed here: changes in %s\n", text)
	}
}

// What the reader of a call notes for the strict modes alone.

// These cannot start a program, nor write a file.
@(private)
HARMLESS := []string{"fmt", "strings", "strconv", "slice", "sort", "time", "math", "unicode", "bytes", "hash", "encoding", "crypto", "container", "text", "path", "reflect", "odin", "io", "bufio", "mem", "sync", "thread", "testing", "log"}

// These can, and nodecode knows them by their names alone.
@(private)
REACHING := []string{"os", "libc", "posix", "linux", "windows", "dynlib", "net", "nbio", "files", "intrinsics", "runtime"}

@(private)
BUILT_IN := []string {
	"len", "cap", "size_of", "align_of", "offset_of", "type_of", "type_info_of", "typeid_of", "swizzle", "complex", "quaternion", "real", "imag", "jmag", "kmag", "conj", "expand_values", "min", "max", "abs", "clamp", "raw_data", "soa_zip", "soa_unzip",
	"append", "append_elem", "append_elems", "append_string", "append_soa", "append_nothing", "assign_at", "inject_at", "copy", "copy_slice", "copy_from_string", "pop", "pop_safe", "pop_front", "pop_front_safe", "clear", "clear_map", "reserve", "resize", "shrink", "make", "make_slice", "make_dynamic_array", "make_map", "new", "new_clone", "delete", "delete_key", "free", "free_all", "ordered_remove", "unordered_remove", "remove_range", "map_insert", "map_upsert", "map_entry", "card", "init_global_temporary_allocator",
	"assert", "assertf", "assert_contextless", "ensure", "ensuref", "panic", "panicf", "unimplemented", "transmute", "cast", "auto_cast",
	"bool", "b8", "b16", "b32", "b64", "int", "i8", "i16", "i32", "i64", "i128", "uint", "u8", "u16", "u32", "u64", "u128", "uintptr", "byte", "rune", "f16", "f32", "f64", "string", "cstring", "string16", "rawptr", "any", "typeid",
}

// note_call notes a file that is written, and what a call of a procedure kept
// earlier may do, which the code at hand does not show.
@(private)
note_call :: proc(r: ^Reader, call: ^ast.Call_Expr) {
	callee := ast.unparen_expr(call.expr)
	if callee == nil {
		return
	}
	#partial switch n in callee.derived {
	case ^ast.Ident:
		if n.name not_in r.given && !slice.contains(BUILT_IN, n.name) {
			r.unclear = true
		}
	case ^ast.Selector_Expr:
		if !writes(r, n) {
			return
		}
		r.writers[&n.node] = true
		path, _ := first_argument(call.args, "path")
		if text, ok := text_of(r, path); ok && text != "" {
			append(&r.acts, Act{line = fmt.tprintf("%s %s", "edit" if n.field.name == "edit" else "write", text), path = text})
		} else {
			r.unclear_file = true
		}
	}
}

@(private)
note_selector :: proc(r: ^Reader, e: ^ast.Selector_Expr) {
	if writes(r, e) && &e.node not_in r.writers {
		r.unclear_file = true
	}
	base, is_name := e.expr.derived.(^ast.Ident)
	if !is_name || e.field == nil {
		return
	}
	if base.name in r.paths {
		path := r.paths[base.name]
		collection, _, rest := strings.partition(path, ":")
		first, _, _ := strings.partition(rest, "/")
		if path == "nodecode:nc" || path == "nodecode:wire" || collection == "core" && slice.contains(HARMLESS, first) {
			return
		}
	} else if base.name in r.given || !slice.contains(REACHING, base.name) {
		return
	}
	// A type alone does nothing.
	if package_of(r, e) == "os" && e.field.name[0] >= 'A' && e.field.name[0] <= 'Z' {
		return
	}
	r.unclear = true
}

@(private)
writes :: proc(r: ^Reader, e: ^ast.Selector_Expr) -> bool {
	return e.field != nil && (e.field.name == "write_file" || e.field.name == "edit") && package_of(r, e) == "nc"
}
