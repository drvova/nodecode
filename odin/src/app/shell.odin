package main

import "../adopt"
import "../client"
import "../commands"
import "../profiles"
import "../release"
import "../service"
import "../sys"
import "../wire"
import "base:runtime"
import "core:bufio"
import "core:fmt"
import "core:io"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// Shell is the line shell, or a piped prompt's one turn. The link's thread
// prints what happens in the session, whoever caused it; the main thread reads
// the person's lines and waits while a turn runs.
Shell :: struct {
	link:      ^client.Link,
	// One prompt from a pipe: only its own answer goes out.
	piped:     bool,
	ephemeral: bool,
	// Whether stdout is a person's terminal.
	color:     bool,
	// Where all but the answer goes: stderr when the answer is piped on.
	aside:     ^os.File,

	// Guards the rest, and the screen.
	lock:      sync.Mutex,
	changed:   sync.Cond,
	// The turn that runs. busy is also true before the first one of a queue starts.
	running:   string,
	busy:      bool,
	// The command and turn of the prompt that is waited for, and how it ended.
	command:   string,
	turn:      string,
	failed:    bool,
	// The session was shown as far as it goes. Before that, what is said of it as
	// it is entered, and whether its last prompt is shown.
	entered:   bool,
	greeting:  string,
	show_last: bool,
	// Something is stored in it, so there is something to go back to.
	stored:    bool,
	// The last prompt and answer of a replay.
	asked:     string,
	answer:    string,
	// The person is being asked for a line.
	at_prompt: bool,
	// What of the answer under way is on the screen.
	shown:     client.Shown,
	// The answer's last line has no end yet.
	open:      bool,
	// The profile to go on in, once this shell is left.
	next:      string,

	// The person's lines; the main thread's own.
	reader:    bufio.Reader,
	ended:     bool,
	// What the organism asks and nobody answered yet, the first of it numbered.
	question:  string,
	session:   string,
	choices:   []string,
}

@(private)
PROMPT :: "\n› "

// enter puts the shell in a session once its state is known, and returns when
// it was shown.
@(private)
enter :: proc(shell: ^Shell, greeting: string, show_last: bool) {
	{
		sync.guard(&shell.lock)
		shell.greeting, shell.show_last = greeting, show_last
		shell.running, shell.busy, shell.entered, shell.stored = "", false, false, false
		shell.asked, shell.answer = "", ""
		client.reset(&shell.shown)
	}
	client.follow(shell.link, 0)
	sync.guard(&shell.lock)
	for !shell.entered {
		sync.cond_wait(&shell.changed, &shell.lock)
	}
}

// arrive greets, before anything the session does next. The caller holds the lock.
@(private)
arrive :: proc(shell: ^Shell) {
	if shell.entered {
		return
	}
	shell.entered = true
	fmt.print(shell.greeting)
	if shell.show_last && shell.asked != "" {
		fmt.printfln("\n› %s", plain(shell.asked))
		if shell.answer != "" {
			fmt.println(plain(shell.answer))
		}
	}
	if shell.show_last && shell.busy {
		note(shell, "this turn was not over, and goes on; Ctrl-C stops it")
	}
}

@(private)
run_shell :: proc(shell: ^Shell) {
	bufio.reader_init(&shell.reader, os.to_stream(os.stdin))
	for {
		free_all(context.temp_allocator)
		{
			sync.guard(&shell.lock)
			for shell.busy {
				attend(shell)
			}
			shell.at_prompt = true
			fmt.print(PROMPT)
		}
		line, err := bufio.reader_read_string(&shell.reader, '\n')
		{
			sync.guard(&shell.lock)
			shell.at_prompt = false
		}
		text := strings.trim_space(line)
		if text == "" && err != nil {
			fmt.println()
			break
		}
		if text == "" || answer(shell, text) {
			continue
		}
		if text[0] == '/' {
			if !slash(shell, text[1:]) {
				break
			}
			continue
		}
		turn(shell, text)
		if err == io.Error.EOF {
			break
		}
	}
	sync.guard(&shell.lock)
	farewell(shell)
}

// farewell says how to come back. The caller holds the lock.
@(private)
farewell :: proc(shell: ^Shell) {
	if shell.stored && !shell.ephemeral && !shell.piped {
		fmt.println()
		resume_with(shell.link.session)
	}
}

@(private)
resume_with :: proc(session: string) {
	fmt.println("To resume: nodecode-odin resume", session)
}

// SHELL is what this shell does itself with a slash command; the gateway has the others.
// false leaves the shell.
@(private)
SHELL := #partial [commands.Name]proc(shell: ^Shell, args: string) -> bool {
	.exit    = proc(_: ^Shell, _: string) -> bool {return false},
	.help    = proc(_: ^Shell, _: string) -> bool {
		fmt.print(usage())
		return true
	},
	.profile = proc(shell: ^Shell, args: string) -> bool {
		words := strings.fields(args, context.temp_allocator)
		if len(words) == 2 && words[0] == "switch" {
			next, problem := profiles.switched(shell.link.options.home.root, words[1])
			if problem == "" {
				shell.next = next
				return false
			}
			fmt.println(problem)
			return true
		}
		// It says no to what would ask, so that a flag has to say yes.
		return told_here(profiles.command(shell.link.options.home.root, words, nil))
	},
	.gateway = proc(shell: ^Shell, args: string) -> bool {
		return told_here(service.command(shell.link.options.home, strings.fields(args, context.temp_allocator)))
	},
	.import_ = proc(shell: ^Shell, args: string) -> bool {
		return told_here(adopt.command(shell.link.options.home, strings.fields(args, context.temp_allocator)))
	},
	.update  = proc(shell: ^Shell, args: string) -> bool {
		return told_here(release.command(shell.link.options.home, strings.fields(args, context.temp_allocator)))
	},
	.export  = proc(shell: ^Shell, args: string) -> bool {
		folder, _ := sys.working_folder()
		said, _ := client.export(shell.link, args, folder)
		fmt.println(plain(said))
		return true
	},
	.resume  = proc(shell: ^Shell, args: string) -> bool {
		switch {
		case args == "":
			fmt.println("/resume takes a session's ID; /sessions lists them")
		case args == shell.link.session:
			fmt.println("this is that session")
		case:
			state, problem := client.choose(shell.link, args, "")
			if problem != "" {
				fmt.println(plain(problem))
				break
			}
			enter(shell, fmt.tprintf("%s, in %s\n", args, plain(wire.str(state, "session", "cwd"))), true)
		}
		return true
	},
}

@(private)
told_here :: proc(said: string, _: int) -> bool {
	fmt.println(plain(strings.trim_right(said, "\n")))
	return true
}

// slash runs a command. false leaves the shell.
@(private)
slash :: proc(shell: ^Shell, text: string) -> bool {
	word, _, args := strings.partition(text, " ")
	if name, known := commands.named(word); known {
		here := SHELL[name] if SHELL[name] != nil else SHELL[commands.first_of(name)]
		if here != nil {
			return here(shell, strings.trim_space(args))
		}
	}
	response, problem := client.ask(shell.link, "slash", shell.link.session, {"line", text})
	if problem != "" {
		fmt.println(plain(problem))
		return true
	}
	if wire.str(response, "turn_id") != "" {
		return true
	}
	said := plain(wire.str(response, "text"))
	next := wire.str(response, "session_id")
	if next == "" {
		fmt.println(said)
		return true
	}
	if _, problem = client.choose(shell.link, next, ""); problem != "" {
		fmt.println(plain(problem))
		return true
	}
	enter(shell, fmt.tprintfln("%s", said), false)
	return true
}

// turn asks a prompt and waits for its turn to end.
@(private)
turn :: proc(shell: ^Shell, prompt: string) -> bool {
	command := client.new_command()
	{
		sync.guard(&shell.lock)
		shell.command, shell.turn, shell.failed = command, "", false
	}
	_, problem := client.ask(shell.link, "start_turn", shell.link.session, id = command, raw = client.prompt_member(prompt))
	sync.guard(&shell.lock)
	if problem != "" && problem != client.WENT {
		note(shell, problem)
		shell.command = ""
		return false
	}
	for shell.command != "" {
		attend(shell)
	}
	return !shell.failed
}

// ask_beside has a piped question answered beside the conversation it goes to.
@(private)
ask_beside :: proc(shell: ^Shell, line: string) -> bool {
	response, problem := client.ask(shell.link, "slash", shell.link.session, {"line", line})
	if problem != "" {
		sync.guard(&shell.lock)
		note(shell, problem)
		return false
	}
	fmt.println(plain(wire.str(response, "text")))
	return true
}

// attend waits for something to change. While something is asked it looks for
// the person's answer too. The caller holds the lock.
@(private)
attend :: proc(shell: ^Shell) {
	if shell.question == "" || shell.piped || shell.ended {
		sync.cond_wait(&shell.changed, &shell.lock)
		return
	}
	sync.unlock(&shell.lock)
	defer sync.lock(&shell.lock)
	if bufio.reader_buffered(&shell.reader) == 0 && sys.wait({sys.STDIN}, 100 * time.Millisecond) == {} {
		return
	}
	text, err := bufio.reader_read_string(&shell.reader, '\n', context.temp_allocator)
	shell.ended = err != nil
	if text = strings.trim_space(text); text != "" && !answer(shell, text) {
		sync.guard(&shell.lock)
		note(shell, "answer with the number of a choice; a prompt waits until the turn is over")
	}
}

// answer takes a line that is a choice's number while a question waits.
@(private)
answer :: proc(shell: ^Shell, text: string) -> bool {
	question, session, choice: string
	{
		sync.guard(&shell.lock)
		number, ok := strconv.parse_int(text, 10)
		if shell.question == "" || !ok || number < 1 || number > len(shell.choices) {
			return false
		}
		question, session, choice = shell.question, shell.session, shell.choices[number - 1]
	}
	if _, problem := client.ask(shell.link, "answer_question", session, {"question_id", question}, {"answer", choice}); problem != "" {
		sync.guard(&shell.lock)
		note(shell, problem)
	}
	return true
}

@(private)
on_questions :: proc(shell: ^Shell, text: string) {
	was := shell.question
	shell.question, shell.choices = "", nil
	for q in client.questions_of(text) {
		shell.question, shell.session = strings.clone(q.id), strings.clone(q.session)
		shell.choices = make([]string, len(q.choices))
		for choice, i in q.choices {
			shell.choices[i] = strings.clone(choice)
		}
		if q.id == was {
			return
		}
		close_line(shell)
		fmt.printf("? %s", plain(q.title))
		if q.session != "" && q.session != shell.link.session {
			fmt.printf(" (session %s)", q.session)
		}
		fmt.println()
		if q.detail != "" {
			fmt.println(plain(q.detail))
		}
		for choice, i in q.choices {
			fmt.printfln("  %d  %s", i + 1, plain(choice))
		}
		fmt.printfln("  a number answers, within %d seconds", int(time.duration_seconds(q.left)))
		return
	}
	if was != "" {
		note(shell, "that question is closed")
	}
}

@(private)
on_event :: proc(data: rawptr, event: client.Event) {
	shell := (^Shell)(data)
	context.allocator = runtime.heap_allocator()
	sync.guard(&shell.lock)
	defer sync.cond_broadcast(&shell.changed)
	if event.kind == .Started {
		shell.stored = true
		shell.running, shell.busy = strings.clone(event.turn), true
		if event.command != "" && event.command == shell.command {
			shell.turn = shell.running
		}
	}
	mine := event.turn != "" && event.turn == shell.turn
	// What was there before is not told again, but for an answer that is waited for.
	told := mine || !event.past && !shell.piped

	#partial switch event.kind {
	case .Asked:
		shell.asked, shell.answer = strings.clone(event.text), ""
		if told && !mine {
			fmt.println()
			if event.wake {
				note(shell, event.text)
			} else {
				fmt.printfln("› %s", plain(event.text))
			}
		}
	case .Text:
		if told {
			say(shell, client.unsent(&shell.shown, event.text))
		}
	case .Voided:
		client.voided(&shell.shown)
	case .Answer:
		shell.answer = strings.clone(event.text)
		if told {
			say(shell, client.unsent_of(&shell.shown, event.text))
			// The next answer of this turn begins a line of its own.
			close_line(shell)
		}
	case .Call:
		if told {
			on_call(shell, event.text)
		}
	case .Result:
		if told {
			note(shell, preview(event.text, 6))
		}
	case .Questions:
		if !shell.piped {
			on_questions(shell, event.text)
		}
	case .Note:
		if !shell.piped || shell.turn != "" {
			note(shell, event.text)
		}
	case .Errand:
		if !event.past && (!shell.piped || shell.turn != "") {
			note(shell, event.name)
		}
	case .Completed, .Failed, .Cancelled:
		shell.running, shell.busy = "", false
		client.reset(&shell.shown)
		if told {
			close_line(shell)
			if event.kind == .Cancelled {
				note(shell, "stopped")
			} else if event.kind == .Failed {
				note(shell, event.text)
			}
		}
		if mine {
			shell.command, shell.turn = "", ""
			shell.failed = event.kind != .Completed
		} else if shell.at_prompt && told {
			fmt.print(PROMPT)
		}
	case .Busy:
		shell.busy = true
		arrive(shell)
	case .Ready:
		shell.running, shell.busy = "", false
		arrive(shell)
		if client.untaken(shell.link, event, shell.command) {
			note(shell, "the organism stopped before it took this prompt")
			shell.command, shell.turn, shell.failed = "", "", true
		}
	case .Lost:
		if !shell.piped {
			note(shell, "the organism went; looking for it")
		}
	case .Gone:
		close_line(shell)
		quit(1, "%s", event.text)
	}
}

// say prints a piece of an answer. The caller holds the lock.
@(private)
say :: proc(shell: ^Shell, text: string) {
	if text != "" {
		shell.open = text[len(text) - 1] != '\n'
		fmt.print(plain(text))
	}
}

@(private)
on_call :: proc(shell: ^Shell, call: string) {
	note(shell, call_told(call))
}

// call_told is a call's code, by its first lines.
@(private)
call_told :: proc(call: string) -> string {
	arguments, _ := wire.parse(call, false, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	for key in ([]string{"define", "run"}) {
		if source := strings.trim_space(wire.str(arguments, key)); source != "" {
			fmt.sbprintfln(&b, "%s %s", key, preview(source, 1))
		}
	}
	return strings.to_string(b)
}

@(private)
interrupts: sys.Bell

// on_interrupt has Ctrl-C end the turn that runs, or the shell when none does.
@(private)
on_interrupt :: proc(shell: ^Shell) {
	rings: bool
	if interrupts, rings = sys.make_bell(); !rings {
		quit(1, "the system has no pipe to give")
	}
	sys.on_signal({.Interrupt}, proc "c" () {
		sys.ring(interrupts)
	})
	sys.apart(shell, proc(shell: ^Shell) {
		asked := ""
		for {
			free_all(context.temp_allocator)
			sys.wait({interrupts.from}, -1)
			sys.hush(interrupts)
			sync.lock(&shell.lock)
			turn := shell.turn if shell.piped else shell.running
			// Asked twice, or of nobody, it leaves.
			if turn != "" && turn != asked && client.send(shell.link, client.command("cancel_turn", shell.link.session, {"turn_id", turn})) {
				asked = strings.clone(turn)
				sync.unlock(&shell.lock)
				continue
			}
			close_line(shell)
			farewell(shell)
			os.exit(130)
		}
	})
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
