// The launcher and the line shell. The full-screen TUI and the gateway are
// not ported yet: this process is the whole organism, and a session ends with it.
package main

import "../engine"
import "../home"
import "../http"
import "../organism"
import "../proc_run"
import "../wire"
import "core:bufio"
import "core:fmt"
import "core:io"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:time"

VERSION :: #config(VERSION, "checkout")

USAGE :: `usage: nodecode-odin [-p NAME] [COMMAND]

With no command, opens the line shell. With a prompt on standard input, runs
that one turn, prints the answer and exits.

  doctor          check the home, the compiler, git and the model's settings
  layer           list the definitions this home keeps
  forget NAME     take one out of the layer
  help            print this
  --version       print the version

  -p, --profile NAME   use ~/.nodecode/profiles/NAME

In the shell: /help, /layer, /forget NAME, /usage, /quit, and every kept
command_NAME as /NAME. Ctrl-C stops a turn; at the prompt it leaves.
`

Shell :: struct {
	session: engine.Session,
	// Whether stdout is a person's terminal.
	color:   bool,
	// The answer's last line has no end yet.
	open:    bool,
	// Where all but the answer goes: stderr when the answer is piped on.
	aside:   ^os.File,
}

@(private)
turn_running: bool

main :: proc() {
	posix.signal(.SIGPIPE, auto_cast posix.SIG_IGN)
	profile, command, rest := arguments(os.args[1:])

	switch command {
	case "help", "-h", "--help":
		fmt.print(USAGE)
		return
	case "--version":
		fmt.println("nodecode-odin", VERSION)
		return
	case "", "doctor", "layer", "forget":
	case:
		quit(2, "%q is not a command of the Odin port. nodecode-odin help lists them.", command)
	}
	if len(rest) != (1 if command == "forget" else 0) {
		quit(2, "forget takes one NAME" if command == "forget" else "too many arguments; nodecode-odin help shows the usage")
	}

	h, problem := home.open(profile)
	if command == "doctor" {
		os.exit(0 if doctor(h, problem) else 1)
	}
	if problem != "" {
		quit(1, "%s", problem)
	}
	folder, folder_err := os.get_working_directory(context.allocator)
	if folder_err != nil {
		quit(1, "the current folder cannot be read: %v", folder_err)
	}
	body, warning, body_problem := organism.create(h.root, folder)
	if body_problem != "" {
		quit(1, "%s", body_problem)
	}
	if warning != "" {
		fmt.eprintfln("nodecode: %s", warning)
	}
	switch command {
	case "layer":
		print_layer(body)
		return
	case "forget":
		said, ok := organism.forget(body, rest[0])
		fmt.println(said)
		os.exit(0 if ok else 1)
	}

	provider, provider_problem := home.provider(h)
	if provider_problem != "" {
		quit(1, "%s", provider_problem)
	}
	organism.stop_requested = http.is_aborted
	on_interrupt()

	shell := Shell {
		session = {provider = provider, body = body, folder = folder, instructions = home.instructions(h, folder), evaluate = organism.eval},
		color   = os.is_tty(os.stdout) && os.get_env("NO_COLOR", context.temp_allocator) == "",
		aside   = os.stdout,
	}
	if !os.is_tty(os.stdin) {
		text, err := os.read_entire_file(os.stdin, context.allocator)
		if err != nil || strings.trim_space(string(text)) == "" {
			quit(2, "there is no terminal and no prompt on standard input")
		}
		shell.aside = os.stderr
		os.exit(0 if turn(&shell, string(text)) else 1)
	}
	run_shell(&shell)
}

@(private)
quit :: proc(code: int, format: string, args: ..any) -> ! {
	fmt.eprintf("nodecode: ")
	fmt.eprintfln(format, ..args)
	os.exit(code)
}

@(private)
arguments :: proc(args: []string) -> (profile, command: string, rest: []string) {
	words := make([dynamic]string)
	for i := 0; i < len(args); i += 1 {
		if args[i] != "-p" && args[i] != "--profile" {
			append(&words, args[i])
			continue
		}
		if i + 1 == len(args) {
			quit(2, "%s needs a profile's name", args[i])
		}
		i += 1
		if profile != "" {
			quit(2, "-p names a second profile, %s; a launch runs one", args[i])
		}
		profile = args[i]
	}
	if len(words) == 0 {
		return profile, "", nil
	}
	return profile, words[0], words[1:]
}

// Ctrl-C ends the turn that is running, or the shell when none is.
@(private)
on_interrupt :: proc() {
	action: posix.sigaction_t
	action.sa_handler = proc "c" (signal: posix.Signal) {
		if !sync.atomic_load(&turn_running) {
			posix._exit(130)
		}
		http.abort()
	}
	action.sa_flags = {.RESTART}
	posix.sigaction(.SIGINT, &action, nil)
}

@(private)
run_shell :: proc(shell: ^Shell) {
	p := shell.session.provider
	fmt.printfln("nodecode-odin %s · %s/%s · /help", VERSION, p.id, p.model)
	reader: bufio.Reader
	bufio.reader_init(&reader, os.to_stream(os.stdin))
	for {
		free_all(context.temp_allocator)
		if ended := organism.finished(shell.session.body); ended != "" {
			note(shell, ended)
		}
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
print_layer :: proc(body: ^organism.Organism) {
	kept := organism.definitions(body)
	if len(kept) == 0 {
		fmt.println("nothing is kept yet")
	}
	for d in kept {
		fmt.println(engine.signature(d.text))
	}
}

@(private)
turn :: proc(shell: ^Shell, prompt: string) -> bool {
	http.ready()
	sync.atomic_store(&turn_running, true)
	defer sync.atomic_store(&turn_running, false)
	ending, problem := engine.run_turn(&shell.session, prompt, {data = shell, part = on_part, result = on_result, notice = on_notice})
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

@(private)
doctor :: proc(h: home.Home, problem: string) -> bool {
	healthy := true
	say :: proc(healthy: ^bool, ok: bool, what, detail: string) {
		healthy^ &= ok
		fmt.printfln("%s %-9s %s", "ok  " if ok else "FAIL", what, detail)
	}
	say(&healthy, problem == "", "home", problem if problem != "" else h.root)
	git := proc_run.run({argv = {"git", "--version"}, timeout = 10 * time.Second})
	say(&healthy, git.exit_code == 0, "git", strings.trim_space(git.output) if git.exit_code == 0 else "not found: the layer would have no history")
	if problem != "" {
		return false
	}
	body, warning, body_problem := organism.create(h.root, "/")
	say(&healthy, body_problem == "", "compiler", body_problem if body_problem != "" else body.compiler_version)
	if body_problem == "" {
		said := organism.eval(body, {run = `nc.print("evaluated")`})
		say(&healthy, said == "evaluated\n", "eval", strings.trim_space(said))
		say(&healthy, warning == "", "layer", warning if warning != "" else fmt.tprintf("%d kept", len(organism.definitions(body))))
	}
	p, provider_problem := home.provider(h)
	say(&healthy, provider_problem == "", "model", provider_problem if provider_problem != "" else fmt.tprintf("%s/%s at %s", p.id, p.model, p.endpoint))
	if provider_problem == "" {
		say(&healthy, p.key != "public", "key", "set" if p.key != "public" else fmt.tprintf("none found for %s", p.id))
	}
	return healthy
}
