// The launcher and the line shell. The full-screen TUI and the gateway are
// not ported yet: this process is the whole organism, and a session is open in
// one process at a time.
package main

import "../engine"
import "../history"
import "../home"
import "../http"
import "../organism"
import "../proc_run"
import "../store"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"
import "core:time"

VERSION :: #config(VERSION, "checkout")

USAGE :: `usage: nodecode-odin [-p NAME] [-c | --ephemeral] [COMMAND]

With no command, opens the line shell. With a prompt on standard input, runs
that one turn, prints the answer and exits.

  resume [ID]     go on with a session; without ID, list the ones of this folder
  sessions        list every session, the last used first
  doctor          check the home, the compiler, git and the model's settings
  layer           list the definitions this home keeps
  forget NAME     take one out of the layer
  help            print this
  --version       print the version

  -p, --profile NAME   use ~/.nodecode/profiles/NAME
  -c, --continue       go on with the session last used in this folder
  --ephemeral          keep the session in memory only

In the shell:
  /undo  /redo         step back before the last turn, or return; files follow
  /tree [N]            list the session's turns, or go to turn N (0 is the start)
  /fork  /new          a session that goes on from here, or an empty one
  /sessions            list the sessions
  /resume ID           switch to one
  /rename [NAME]       name this one; with nothing, its first prompt names it
  /context             how full the model's window is
  /evict [PERCENT]     take the oldest finished turns out of it; 50 if not said
  /layer  /forget NAME  /usage  /help  /quit
and every kept command_NAME as /NAME. Ctrl-C stops a turn; at the prompt it leaves.
`

Options :: struct {
	profile, command: string,
	rest:             []string,
	last, ephemeral:  bool,
}

Shell :: struct {
	home:    home.Home,
	log:     ^store.Store,
	past:    ^history.Session,
	session: engine.Session,
	// What ended in the background since the last turn, for the model to hear of.
	ended:   strings.Builder,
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
	options := arguments(os.args[1:])
	command, rest := options.command, options.rest

	switch command {
	case "help", "-h", "--help":
		fmt.print(USAGE)
		return
	case "--version":
		fmt.println("nodecode-odin", VERSION)
		return
	case "", "doctor", "layer", "forget", "resume", "sessions":
	case:
		quit(2, "%q is not a command of the Odin port. nodecode-odin help lists them.", command)
	}
	switch {
	case command == "forget" && len(rest) != 1:
		quit(2, "forget takes one NAME")
	case len(rest) > (1 if command == "forget" || command == "resume" else 0):
		quit(2, "too many arguments; nodecode-odin help shows the usage")
	case (options.last || options.ephemeral) && command != "" || options.last && options.ephemeral:
		quit(2, "-c and --ephemeral each open the shell, so they take no command and not each other")
	}

	h, problem := home.open(options.profile)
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
	log: ^store.Store
	past: ^history.Session
	if command != "layer" && command != "forget" {
		log = open_log(h, options.ephemeral)
	}
	switch {
	case command == "sessions", command == "resume" && len(rest) == 0:
		if !print_sessions(log, "" if command == "sessions" else folder) {
			os.exit(1)
		}
		return
	case command == "resume":
		past = open_session(log, rest[0])
	case options.last:
		last, list_problem := history.list(log, folder, 1)
		if list_problem != "" {
			quit(1, "%s", list_problem)
		}
		if len(last) == 0 {
			quit(1, "no session was begun in %s", folder)
		}
		past = open_session(log, last[0].id)
	case log != nil:
		past = history.begin(log, folder)
	}
	if past != nil {
		folder = past.folder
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
		home    = h,
		log     = log,
		session = {provider = provider, body = body, evaluate = organism.eval},
		color   = os.is_tty(os.stdout) && os.get_env("NO_COLOR", context.temp_allocator) == "",
		aside   = os.stdout,
	}
	if problem = enter(&shell, past); problem != "" {
		quit(1, "%s", problem)
	}
	if !os.is_tty(os.stdin) {
		text, err := os.read_entire_file(os.stdin, context.allocator)
		if err != nil || strings.trim_space(string(text)) == "" {
			quit(2, "there is no terminal and no prompt on standard input")
		}
		shell.aside = os.stderr
		if past.turn != "" {
			// Its answer is not the one this prompt is for.
			if problem = history.abandon(past); problem != "" {
				quit(1, "%s", problem)
			}
		}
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
open_log :: proc(h: home.Home, ephemeral: bool) -> ^store.Store {
	path := ""
	if !ephemeral {
		path = home.path(h, "odin/history.db")
		folder := home.path(h, "odin", context.temp_allocator)
		if err := os.make_directory_all(folder, {.Read_User, .Write_User, .Execute_User}); err != nil && !os.is_directory(folder) {
			quit(1, "%s cannot be made: %v", folder, err)
		}
	}
	log, problem := store.open(path)
	if problem != "" {
		quit(1, "%s. --ephemeral runs without it", problem)
	}
	return log
}

@(private)
open_session :: proc(log: ^store.Store, id: string) -> ^history.Session {
	past, problem := history.open(log, id)
	if problem != "" {
		quit(1, "%s", problem)
	}
	if !os.is_directory(past.folder) {
		quit(1, "the folder of %s, %s, is not there", id, past.folder)
	}
	return past
}

@(private)
arguments :: proc(args: []string) -> (options: Options) {
	words := make([dynamic]string)
	for i := 0; i < len(args); i += 1 {
		switch args[i] {
		case "-c", "--continue":
			options.last = true
			continue
		case "--ephemeral":
			options.ephemeral = true
			continue
		case "-p", "--profile":
		case:
			append(&words, args[i])
			continue
		}
		if i + 1 == len(args) {
			quit(2, "%s needs a profile's name", args[i])
		}
		i += 1
		if options.profile != "" {
			quit(2, "-p names a second profile, %s; a launch runs one", args[i])
		}
		options.profile = args[i]
	}
	if len(words) > 0 {
		options.command, options.rest = words[0], words[1:]
	}
	return
}

// Ctrl-C ends the turn that is running, or the shell when none is.
@(private)
on_interrupt :: proc() {
	action: posix.sigaction_t
	action.sa_handler = proc "c" (signal: posix.Signal) {
		if !sync.atomic_load(&turn_running) {
			posix.write(posix.STDOUT_FILENO, &farewell[0], uint(sync.atomic_load(&farewell_length)))
			posix._exit(130)
		}
		http.abort()
	}
	action.sa_flags = {.RESTART}
	posix.sigaction(.SIGINT, &action, nil)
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
