package main

import "../../sdk/nc"
import "../engine"
import "../history"
import "../home"
import "../http"
import "../organism"
import "../store"
import "../wire"
import "core:bufio"
import "core:fmt"
import "core:io"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"

// enter puts the shell in a session, and leaves the one it was in.
@(private)
enter :: proc(shell: ^Shell, past: ^history.Session) -> (problem: string) {
	s := &shell.session
	s.folder = past.folder
	s.instructions = home.instructions(shell.home, past.folder)
	if home.captures(shell.home) {
		history.use_copies(past, shell.home.root, http.abort_flag())
	} else {
		past.why_not = "workspace.captures is off in config.jsonc"
	}
	if problem = remember(shell, past); problem != "" {
		return
	}
	if shell.past != nil {
		history.leave(shell.past)
	}
	shell.past = past
	return ""
}

// remember reads the session's conversation and state from the log.
@(private)
remember :: proc(shell: ^Shell, past: ^history.Session) -> (problem: string) {
	state: map[string]string
	if state, problem = history.load(past, &shell.session); problem != "" {
		return
	}
	organism.inhabit(shell.session.body, past.folder, {data = past, set_state = keep_state, recall = recall}, state)
	return ""
}

@(private)
keep_state :: proc(data: rawptr, key, value: string) -> (problem: string) {
	return history.set_state((^history.Session)(data), key, value)
}

@(private)
recall :: proc(data: rawptr, kind: nc.Recall, text: string, seq, limit: int) -> (found, problem: string) {
	past := (^history.Session)(data)
	switch kind {
	case .Session:
		return history.recall(past, text, seq, limit)
	case .Entry:
		return history.entry(past, seq)
	case .Everywhere:
		return history.search(past, text, limit)
	}
	return "", "there is no such recall"
}

// What the shell says as it leaves, ready for a signal handler to write.
@(private)
farewell: [128]byte
@(private)
farewell_length: int

@(private)
set_farewell :: proc(shell: ^Shell) {
	sync.atomic_store(&farewell_length, 0)
	if shell.past.created == 0 || shell.log.locks == -1 {
		return
	}
	text := fmt.bprintf(farewell[:], "\nTo resume: nodecode-odin resume %s\n", shell.past.id)
	sync.atomic_store(&farewell_length, len(text))
}

@(private)
run_shell :: proc(shell: ^Shell) {
	p := shell.session.provider
	fmt.printfln("nodecode-odin %s · %s/%s · /help", VERSION, p.id, p.model)
	show_last(shell)
	if shell.past.turn != "" {
		note(shell, "this turn was cut off, and goes on; Ctrl-C stops it")
		turn(shell, "")
	}
	defer fmt.print(string(farewell[:farewell_length]))
	reader: bufio.Reader
	bufio.reader_init(&reader, os.to_stream(os.stdin))
	for {
		free_all(context.temp_allocator)
		if ended := organism.finished(shell.session.body); ended != "" {
			note(shell, ended)
			strings.write_string(&shell.ended, ended)
		}
		set_farewell(shell)
		fmt.print("\n› ")
		line, err := bufio.reader_read_string(&reader, '\n')
		text := strings.trim_space(line)
		if text == "" && err != nil {
			fmt.println()
			return
		}
		if text == "" {
			continue
		}
		if text[0] == '/' {
			if !slash(shell, text[1:]) {
				return
			}
			continue
		}
		turn(shell, text)
		if err == io.Error.EOF {
			return
		}
	}
}

// slash runs a command. false leaves the shell.
@(private)
slash :: proc(shell: ^Shell, text: string) -> bool {
	name, _, args := strings.partition(text, " ")
	args = strings.trim_space(args)
	body := shell.session.body
	switch name {
	case "quit", "exit":
		return false
	case "help":
		fmt.print(USAGE)
	case "layer":
		print_layer(body)
	case "forget":
		said, _ := organism.forget(body, args)
		fmt.println(said)
	case "undo":
		move, prompt, problem := history.undo(shell.past)
		moved(shell, move, problem, fmt.tprintf("back to before: %s", history.line_of(prompt, 60)))
	case "redo":
		move, problem := history.redo(shell.past)
		moved(shell, move, problem, "returned")
	case "tree":
		tree(shell, args)
	case "fork":
		if past, problem := history.fork(shell.past); problem != "" {
			fmt.println(problem)
		} else {
			switched(shell, past, fmt.tprintf("%s goes on from %s", past.id, shell.past.id))
		}
	case "new", "clear":
		past := history.begin(shell.log, shell.past.folder)
		switched(shell, past, "a new session")
	case "sessions":
		print_sessions(shell.log, "")
	case "resume":
		if args == shell.past.id {
			fmt.println("this is that session")
		} else if past, problem := history.open(shell.log, args); problem != "" {
			fmt.println(problem)
		} else if !os.is_directory(past.folder) {
			history.leave(past)
			fmt.printfln("its folder, %s, is not there", past.folder)
		} else if switched(shell, past, fmt.tprintf("%s, in %s", past.id, past.folder)) {
			show_last(shell)
			if past.turn != "" {
				note(shell, "this turn was cut off, and goes on; Ctrl-C stops it")
				turn(shell, "")
			}
		}
	case "rename":
		if problem := history.rename(shell.past, args); problem != "" {
			fmt.println(problem)
		}
	case "context":
		occupied := engine.occupancy(&shell.session, "")
		if window := shell.session.provider.window; window > 0 {
			fmt.printfln("~%d of %d tokens, %d%%; the oldest history leaves past %d%%", occupied, window, occupied * 100 / window, int(engine.EVICT_AT * 100))
		} else {
			fmt.printfln("~%d tokens. The model's window is not known: set context_window for it in config.jsonc", occupied)
		}
	case "evict":
		percent := 50
		if args != "" {
			ok: bool
			if percent, ok = strconv.parse_int(args); !ok || percent < 1 || percent > 100 {
				fmt.println("/evict takes a percentage from 1 to 100")
				break
			}
		}
		turns, problem := engine.evict_share(&shell.session, percent)
		if problem != "" {
			fmt.println(problem)
		} else if turns == 0 {
			fmt.println("there is no finished turn to take out; the newest always stays")
		} else {
			fmt.printfln("%d turns left the context. They stay in the log, and the model can read them back", turns)
		}
	case "usage":
		u := shell.session.usage
		fmt.printfln("this session: %d tokens in, %d read from cache, %d written to it, %d out", u.input, u.cache_read, u.cache_write, u.output)
	case:
		kept := fmt.tprintf("%s%s", organism.COMMAND_PREFIX, name)
		if !organism.defines(body, kept) {
			fmt.printfln("there is no /%s", name)
			break
		}
		said, _ := organism.call(body, kept, args)
		fmt.println(plain(said))
	}
	return true
}

@(private)
switched :: proc(shell: ^Shell, past: ^history.Session, said: string) -> bool {
	if problem := enter(shell, past); problem != "" {
		history.leave(past)
		fmt.println(problem)
		return false
	}
	fmt.println(said)
	return true
}

// moved reads the conversation again after the head moved, and says what came of the files.
@(private)
moved :: proc(shell: ^Shell, move: history.Move, problem, said: string) {
	if problem != "" {
		fmt.println(problem)
		return
	}
	if load_problem := remember(shell, shell.past); load_problem != "" {
		// Going on would record turns behind a conversation the model does not have.
		quit(1, "the session cannot be read back: %s", load_problem)
	}
	fmt.println(plain(said))
	list :: proc(paths: []string) -> string {
		text := strings.join(paths[:min(len(paths), 10)], ", ", context.temp_allocator)
		return text if len(paths) <= 10 else fmt.tprintf("%s and %d more", text, len(paths) - 10)
	}
	if len(move.restored) > 0 {
		fmt.printfln("  files put back: %s", plain(list(move.restored)))
	}
	if len(move.left_alone) > 0 {
		fmt.printfln("  left alone, changed since by something else: %s", plain(list(move.left_alone)))
	}
	if move.note != "" {
		fmt.printfln("  %s", plain(move.note))
	}
}

@(private)
tree :: proc(shell: ^Shell, args: string) {
	turns, problem := history.turns(shell.past)
	if problem != "" {
		fmt.println(problem)
		return
	}
	if args != "" {
		number, ok := strconv.parse_int(args)
		if !ok || number < 0 || number > len(turns) {
			fmt.printfln("/tree takes a turn's number, from 0 to %d", len(turns))
			return
		}
		move, move_problem := history.go_to(shell.past, turns[number - 1].id if number > 0 else "")
		moved(shell, move, move_problem, fmt.tprintf("at turn %d", number))
		return
	}
	if len(turns) == 0 {
		fmt.println("no turns yet")
	}
	for t in turns {
		branch := fmt.tprintf("  (from %d)", t.parent) if t.parent != t.number - 1 else ""
		fmt.printfln("%s %3d  %s%s", ">" if t.head else "*" if t.shown else " ", t.number, plain(history.line_of(t.prompt, 60)), branch)
	}
}

@(private)
print_sessions :: proc(log: ^store.Store, folder: string) -> bool {
	LIMIT :: 50
	entries, problem := history.list(log, folder, LIMIT)
	if problem != "" {
		fmt.println(problem)
		return false
	}
	if len(entries) == 0 {
		fmt.println("no sessions yet" if folder == "" else "no session was begun in this folder")
	}
	for e in entries {
		fmt.printfln("%s  %s  %s turns%s  %s%s", e.id, e.at[:min(len(e.at), 16)], e.turns, ", unfinished" if e.open else "", plain(e.title), fmt.tprintf("  %s", plain(e.folder)) if folder == "" else "")
	}
	if len(entries) == LIMIT {
		fmt.printfln("the %d last used are listed", LIMIT)
	}
	return true
}

// show_last prints a resumed session's last prompt and answer, to say where it stands.
@(private)
show_last :: proc(shell: ^Shell) {
	messages := shell.session.messages
	#reverse for m, i in messages {
		if m.role != .User {
			continue
		}
		fmt.printfln("\n› %s", plain(m.text))
		if last := messages[len(messages) - 1]; i < len(messages) - 1 && last.role == .Assistant {
			fmt.println(plain(last.text))
		}
		return
	}
}

@(private)
print_layer :: proc(body: ^organism.Organism) {
	kept := organism.definitions(body)
	if len(kept) == 0 {
		fmt.println("nothing is kept yet")
	}
	for d in kept {
		fmt.println(engine.signature(d.text))
	}
}

// turn runs a prompt, or goes on with the turn a crash left open.
@(private)
turn :: proc(shell: ^Shell, prompt: string) -> bool {
	http.ready()
	sync.atomic_store(&turn_running, true)
	defer sync.atomic_store(&turn_running, false)
	observer := engine.Observer{data = shell, part = on_part, result = on_result, notice = on_notice}
	ending: engine.Ending
	problem: string
	if shell.past.turn != "" {
		ending, problem = history.resume(shell.past, observer)
	} else {
		aside := ""
		if strings.builder_len(shell.ended) > 0 {
			aside = fmt.tprintf("<harness kind=\"background\">\n%s</harness>", strings.to_string(shell.ended))
		}
		ending, problem = history.run(shell.past, prompt, aside, observer)
		strings.builder_reset(&shell.ended)
	}
	close_line(shell)
	switch ending {
	case .Completed:
	case .Cancelled:
		note(shell, "stopped")
	case .Failed:
		note(shell, problem)
	}
	return ending == .Completed
}

@(private)
on_part :: proc(data: rawptr, kind: engine.Part_Kind, text: string) {
	shell := (^Shell)(data)
	if kind != .Text {
		return
	}
	shell.open = text[len(text) - 1] != '\n'
	fmt.print(plain(text))
}

@(private)
on_result :: proc(data: rawptr, call: engine.Tool_Call, text: string) {
	shell := (^Shell)(data)
	arguments, _ := wire.parse(call.arguments, false, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	for key in ([]string{"define", "run"}) {
		if source := strings.trim_space(wire.str(arguments, key)); source != "" {
			fmt.sbprintfln(&b, "%s %s", key, preview(source, 1))
		}
	}
	strings.write_string(&b, preview(text, 6))
	note(shell, strings.to_string(b))
}

@(private)
on_notice :: proc(data: rawptr, text: string) {
	note((^Shell)(data), text)
}

@(private)
close_line :: proc(shell: ^Shell) {
	if shell.open {
		fmt.println()
		shell.open = false
	}
}

// note prints what is not the answer, indented and dim.
@(private)
note :: proc(shell: ^Shell, text: string) {
	close_line(shell)
	rest := strings.trim_space(plain(text))
	for line in strings.split_lines_iterator(&rest) {
		fmt.fprintfln(shell.aside, "\x1b[2m  %s\x1b[0m" if shell.color else "  %s", line)
	}
}

@(private)
preview :: proc(text: string, lines: int) -> string {
	b := strings.builder_make(context.temp_allocator)
	rest := strings.trim_space(text)
	total := strings.count(rest, "\n") + 1
	shown := 0
	for line in strings.split_lines_iterator(&rest) {
		if shown == lines {
			fmt.sbprintf(&b, "\n… %d more lines", total - lines)
			break
		}
		if shown > 0 {
			strings.write_byte(&b, '\n')
		}
		cut, was_cut := strings.substring_to(line, 160)
		strings.write_string(&b, cut if was_cut else line)
		shown += 1
	}
	return strings.to_string(b)
}

// plain drops control characters, so neither a model nor a command's output
// can steer the terminal.
@(private)
plain :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for r in text {
		if (r < 0x20 && r != '\n' && r != '\t') || (r >= 0x7f && r < 0xa0) {
			continue
		}
		strings.write_rune(&b, r)
	}
	return strings.to_string(b)
}
