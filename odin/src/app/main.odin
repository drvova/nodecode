// The launcher, and the line shell; the full-screen one is src/tui. One process, `serve`, is the organism and
// owns the sessions; everything else that opens one is a client of it, and
// starts it when it is not there.
package main

import "../adopt"
import "../client"
import "../gateway"
import "../history"
import "../home"
import "../organism"
import "../proc_run"
import "../profiles"
import "../release"
import "../service"
import "../store"
import "../sys"
import "../tui"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:time"

VERSION :: #config(VERSION, "checkout")

USAGE :: `usage: nodecode-odin [-p NAME] [-c | --ephemeral] [--line] [COMMAND]

With no command, opens the shell, on the full screen; ? shows its keys. With a prompt on standard input, runs
that one turn, prints the answer and exits. The first of either starts the
organism all the others share, and it ends with the last of them.

  run WORDS       one prompt: its answer goes to standard output and all else to
                  standard error. What is piped in follows the words; -- ends the flags
                    -m, --model PROVIDER/MODEL   -e, --effort LEVEL   for its session alone
                    --session ID   go on with one      --seconds N   stop it after that
                    --json         one object at the end, in place of the answer
                  It exits with 0 done, 1 failed, 2 misused, 3 at a spend or usage limit,
                  124 out of time, 130 stopped with Ctrl-C
  resume [ID]     go on with a session; without ID, list the ones of this folder
  sessions        list every session, the last used first
  serve           keep the organism running, until Ctrl-C or SIGTERM
  rpc [ID] [--cursor N]   JSON lines, for programs; see ../docs/rpc.mdx
  mcp             a Model Context Protocol server on stdio
  acp             an Agent Client Protocol agent on stdio, for editors
  login [NAME]    sign in to nodecode.ai in a browser, or to openrouter or kilo;
                  it saves the key
  doctor          check the home, the compiler, git and the model's settings
  layer           list the definitions this home keeps
  forget NAME     take out a definition, a memory or a skill
  cells [NAME [on|off|remove]]   list the cells, tell of one, or change it
  cells port FOLDER [NAME]   begin one from a cell of the Lisp build
  add nc://NAME [--yes]   install a cell from the hub, once you have seen it
  generations     list how the layer and the cells were before
  rollback N      put them back to generation N
  profile [VERB]  list, make, move and delete profiles; profile help tells more
  web [off] [--print]   the page of this organism in a browser on this machine; it
                  prints the link and opens it, or with --print prints it and ends
  channels [NAME]   the chats it answers in, and who may talk to it there; pair NAME
                  CODE lets somebody in, unpair NAME ID takes it back
  link [VERB]     that page from any browser: on, off, allow CODE, remove ID; link help
  gateway [VERB]  keep the organism running in the background; gateway help.
                  gateway setup NAME joins a chat: telegram, discord or slack
  import [WORLD]  bring over what other agents keep here; it says what it would do,
                  and --yes does it; import help
  update [LABEL | --check]   move this install to the newest release, or to LABEL
  completions SHELL   the script that has Tab complete all this, in bash, zsh, fish
                  or powershell; its first lines say where it goes
  help            print this
  --version       print the version

  -p, --profile NAME   use ~/.nodecode/profiles/NAME; default is ~/.nodecode.
                       Without it, NODECODE_HOME or the active profile
  -c, --continue       go on with the session last used in this folder
  --ephemeral          keep the session in memory only
  --line               the shell line by line, as on a terminal that is TERM=dumb

In the shell:
  /undo  /redo         step back before the last turn, or return; files follow
  /tree [N]            list the session's turns, or go to turn N (0 is the start)
  /fork  /new          a session that goes on from here, or an empty one
  /sessions            list the sessions
  /resume ID           switch to one
  /rename [NAME]       name this one; with nothing, its first prompt names it
  /models [TEXT]       list the models there is a key for, or look among them;
                       PROVIDER/MODEL chooses one, here and for new sessions;
                       with here behind it, for this session alone
  /effort [RUNG]       how hard the model is to think; also /think
  /btw QUESTION        ask beside the conversation, which keeps nothing of it
  /export [PATH]       write the session to a Markdown file
  /context             how full the model's window is
  /evict [PERCENT]     take the oldest finished turns out of it; 50 if not said
  /layer  /index [TEXT]  /forget NAME   what is kept: definitions, memories, skills
  /cells [NAME [on|off|remove]]  /generations  /rollback N
  /profile [VERB]      as the command; /profile switch NAME goes on in another
  /gateway [VERB]      as the command
  /web [off]           the link to this organism's page
  /link [VERB]         as the command
  /channels [...]      as the command
  /import [WORLD]      as the command
  /update              as the command
  /usage  /help  /quit
and every kept command_NAME as /NAME. Ctrl-C stops a turn; at the prompt it leaves.
The full screen also has /history, /themes and /details, !COMMAND to run one here,
and @ for files.
`

Options :: struct {
	profile, command: string,
	rest:             []string,
	last, ephemeral:  bool,
	// The line shell, though the terminal could show the full screen.
	line:             bool,
	// serve: end with the last client.
	while_used:       bool,
	cursor:           int,
	has_cursor:       bool,
	// add: the person read what it is, elsewhere.
	yes:              bool,
	// web: the link alone, for a program.
	print:            bool,
}

main :: proc() {
	sys.begin()
	if len(os.args) > 1 && os.args[1] == "__complete" {
		// Ahead of all that could start another process.
		complete_words(os.args[2:])
	}
	if problem := release.launch(); problem != "" {
		quit(1, "%s", problem)
	}
	words := os.args[1:]
	options: Options
	// These read the words after them themselves.
	for word, i in words {
		if word == "run" {
			if options = arguments(words[:i]); options.command == "" {
				run_prompt(options, words[i + 1:])
			}
			break
		}
		if word == "completions" {
			if options = arguments(words[:i]); options.command == "" {
				print_completions(words[i + 1:])
			}
			break
		}
		if word == "profile" || word == "profiles" || word == "gateway" || word == "import" || word == "update" {
			if options = arguments(words[:i]); options.command == "" {
				manage(options, word, words[i + 1:])
			}
			break
		}
	}
	options = arguments(words)
	command, rest := options.command, options.rest

	most := 0
	switch command {
	case "help", "-h", "--help":
		fmt.print(USAGE)
		return
	case "--version":
		fmt.println("nodecode-odin", VERSION)
		return
	case "forget", "resume", "rpc", "add", "rollback", "web", "login":
		most = 1
	case "cells":
		most = 3 if len(rest) > 0 && rest[0] == "port" else 2
	case "link", "channels":
		// A code of the link is read aloud as two words.
		most = 3
	case "", "doctor", "layer", "generations", "sessions", "serve", "mcp", "acp":
	case:
		quit(2, "%q is not a command of the Odin port. nodecode-odin help lists them.", command)
	}
	switch {
	case (command == "forget" || command == "add" || command == "rollback") && len(rest) != 1:
		quit(2, "%s takes one %s", command, "generation's number" if command == "rollback" else "NAME")
	case options.yes && command != "add":
		quit(2, "--yes goes with add")
	case options.print && command != "web":
		quit(2, "--print goes with web")
	case len(rest) > most:
		quit(2, "too many arguments; nodecode-odin help shows the usage")
	case options.last && (command != "" || options.ephemeral):
		quit(2, "-c opens the shell, so it takes no command and no --ephemeral")
	case options.ephemeral && command != "" && command != "rpc" && !options.while_used:
		quit(2, "--ephemeral goes with the shell, a piped prompt or rpc")
	case options.ephemeral && len(rest) > 0:
		quit(2, "an --ephemeral organism has no session to go on with")
	case options.line && command != "" && command != "resume":
		quit(2, "--line goes with the shell")
	case options.while_used && command != "serve":
		quit(2, "--while-used goes with serve")
	case options.has_cursor && (command != "rpc" || len(rest) == 0):
		quit(2, "--cursor resumes a session past a log position: nodecode-odin rpc SESSION-ID --cursor N")
	}

	h: home.Home
	root, problem := home.locate(options.profile)
	if problem != "" {
		quit(2, "%s", problem)
	}
	if options.profile == "" && os.get_env("NODECODE_HOME", context.temp_allocator) != "" {
		// Whole, for the processes this one starts in other folders.
		os.set_env("NODECODE_HOME", root)
	}
	h, problem = home.open(root)
	if command == "doctor" {
		os.exit(0 if doctor(h, problem) else 1)
	}
	if problem != "" {
		quit(1, "%s", problem)
	}
	if command == "login" {
		if problem = login(h) if len(rest) == 0 else login_with_provider(h, rest[0]); problem != "" {
			quit(1, "%s", problem)
		}
		return
	}
	if command == "serve" {
		serve(h, options)
		return
	}
	folder, there := sys.working_folder(context.allocator)
	if !there {
		quit(1, "the current folder cannot be read")
	}
	session := ""
	switch {
	case command == "sessions", command == "resume" && len(rest) == 0:
		text, ok := gateway.sessions_text(open_log(h), "" if command == "sessions" else folder)
		fmt.println(plain(text))
		os.exit(0 if ok else 1)
	case command == "resume", command == "rpc" && len(rest) == 1:
		session = rest[0]
	case options.last:
		last, list_problem := history.list(open_log(h), folder, 1, own = true)
		if list_problem != "" {
			quit(1, "%s", list_problem)
		}
		if len(last) == 0 {
			quit(1, "no session was begun in %s", folder)
		}
		session = last[0].id
	}

	about := client.Options{home = h, version = VERSION, ephemeral = options.ephemeral}
	switch command {
	case "rpc":
		os.exit(client.rpc(about, session, folder, options.cursor))
	case "mcp":
		os.exit(client.mcp(about, folder))
	case "acp":
		os.exit(client.acp(about))
	}

	prompt: string
	piped := (command == "" || command == "resume") && !os.is_tty(os.stdin)
	if piped {
		text, err := os.read_entire_file(os.stdin, context.allocator)
		if err != nil || strings.trim_space(string(text)) == "" {
			quit(2, "there is no terminal and no prompt on standard input")
		}
		prompt = string(text)
	}
	link: ^client.Link
	if link, problem = client.open(about); problem != "" {
		quit(1, "%s", problem)
	}
	shell := Shell {
		link      = link,
		piped     = piped,
		ephemeral = options.ephemeral,
		color     = os.is_tty(os.stdout) && os.get_env("NO_COLOR", context.temp_allocator) == "",
		aside     = os.stderr if piped else os.stdout,
	}
	term := os.get_env("TERM", context.allocator)
	full := (command == "" || command == "resume") && !piped && !options.line && os.is_tty(os.stdout) && term != "" && term != "dumb"
	if !full {
		link.answering = !piped
		client.listen(link, &shell, on_event)
	}
	switch command {
	case "layer", "forget", "cells", "generations", "rollback":
		line := strings.trim_space(fmt.tprintf("%s %s", command, strings.join(rest, " ", context.temp_allocator)))
		said, line_problem := client.ask(link, "organism", "", {"line", line}, {"cwd", folder})
		fmt.println(plain(wire.str(said, "text")) if line_problem == "" else plain(line_problem))
		leave(link, line_problem == "")
	case "link", "channels":
		said, line_problem := client.ask(link, command, "", {"line", strings.join(rest, " ", context.temp_allocator)})
		fmt.println(plain(wire.str(said, "text")) if line_problem == "" else plain(line_problem))
		leave(link, line_problem == "")
	case "web":
		web_page(link, folder, rest[0] if len(rest) > 0 else "", options.print)
	case "add":
		leave(link, add_cell(link, strings.trim_prefix(rest[0], "nc://"), options.yes))
	}
	// Without a model the full screen shows the ways to one.
	if link.started && (!full || home.names_model(h)) {
		// It read what this process would. Later, the settings may have become right.
		if _, provider_problem := home.chosen(h); provider_problem != "" {
			quit(1, "%s", provider_problem)
		}
	}
	if full {
		stood, next: string
		stood, next, problem = tui.run({link = link, home = h, version = VERSION, session = session, folder = folder, ephemeral = options.ephemeral})
		if stood != "" {
			resume_with(stood)
		}
		if next != "" {
			become(next, options.line)
		}
		if problem != "" {
			quit(1, "%s", problem)
		}
		return
	}
	state: wire.Value
	if state, problem = client.choose(link, session, folder); problem != "" {
		quit(1, "%s", problem)
	}
	greeting := ""
	if !piped {
		greeting = fmt.aprintfln("nodecode-odin %s · %s/%s · /help", VERSION, wire.str(state, "target", "provider"), wire.str(state, "target", "model"))
	}
	enter(&shell, greeting, !piped)
	on_interrupt(&shell)
	if piped {
		if strings.has_prefix(prompt, "/btw ") {
			os.exit(0 if ask_beside(&shell, strings.trim_space(prompt)) else 1)
		}
		os.exit(0 if turn(&shell, prompt) else 1)
	}
	run_shell(&shell)
	if shell.next != "" {
		client.close(link)
		become(shell.next, options.line)
	}
}

// web_page prints the page's link, opens it where there is a screen, and stays
// while the organism would end with it. A program that asks for the link keeps
// the organism itself.
@(private)
web_page :: proc(link: ^client.Link, folder, verb: string, print: bool) -> ! {
	said, problem := client.ask(link, "web", "", {"cwd", folder}, {"line", verb})
	address := wire.str(said, "address")
	if problem != "" || address == "" {
		fmt.println(plain(wire.str(said, "text")) if problem == "" else plain(problem))
		leave(link, problem == "")
	}
	fmt.println(address if print else plain(wire.str(said, "text")))
	if opener := sys.browser(address); !print && opener != nil {
		nowhere := sys.nowhere()
		proc_run.detach(opener, folder, nowhere, nowhere, nowhere)
		sys.close(nowhere)
	}
	if print || !(wire.at(said, "while_used").(bool) or_else false) {
		leave(link, true)
	}
	fmt.println("The page is there while this or a shell runs; gateway on keeps it. Ctrl-C ends this.")
	// The link's own thread finds the next organism when one dies.
	for {
		time.sleep(time.Hour)
	}
}

// add_cell shows what a cell of the hub is, and installs it on a yes. Without
// a terminal there is nobody to say one, so --yes has to.
@(private)
add_cell :: proc(link: ^client.Link, name: string, yes: bool) -> bool {
	entry, problem := client.ask(link, "add_cell", "", {"name", name})
	if problem != "" {
		fmt.println(plain(problem))
		return false
	}
	fmt.println(plain(wire.str(entry, "text")))
	if !yes {
		if !os.is_tty(os.stdin) {
			fmt.println("nothing is installed. --yes installs it without asking")
			return false
		}
		if !confirmed("Install it? [y/N] ") {
			fmt.println("nothing is installed")
			return false
		}
	}
	said: wire.Value
	if said, problem = client.ask(link, "add_cell", "", {"name", name}, {"commit", wire.str(entry, "commit")}); problem != "" {
		fmt.println(plain(problem))
		return false
	}
	fmt.println(plain(wire.str(said, "text")))
	return true
}

// manage is what needs no organism: the profiles, the service that runs one, and
// what comes from other agents.
@(private)
manage :: proc(options: Options, command: string, words: []string) -> ! {
	if options.last || options.ephemeral || options.line || options.yes || options.while_used {
		quit(2, "only -p goes before %s", command)
	}
	root, problem := home.locate(options.profile)
	if problem != "" {
		quit(2, "%s", problem)
	}
	said: string
	code: int
	switch command {
	case "import", "update":
		h: home.Home
		if h, problem = home.open(root); problem != "" {
			quit(1, "%s", problem)
		}
		if command == "update" {
			said, code = release.command(h, words)
		} else {
			said, code = adopt.command(h, words)
		}
	case "gateway":
		if len(words) == 2 && words[0] == "setup" {
			join_chat(root, words[1])
		}
		if len(words) == 2 && words[0] == "logs" && (words[1] == "--follow" || words[1] == "-f") {
			if argv := service.follow_argv(root); argv != nil {
				problem = sys.replace(argv)
				quit(1, "%s", problem)
			}
		}
		h: home.Home
		if h, problem = home.open(root); problem != "" {
			quit(1, "%s", problem)
		}
		said, code = service.command(h, words)
	case:
		said, code = profiles.command(root, words, confirmed if os.is_tty(os.stdin) else nil)
	}
	if code == 0 {
		fmt.println(plain(strings.trim_right(said, "\n")))
	} else {
		fmt.eprintfln("nodecode: %s", plain(said))
	}
	os.exit(code)
}

@(private)
confirmed :: proc(question: string) -> bool {
	fmt.print(question)
	reply: [16]byte
	n, _ := os.read(os.stdin, reply[:])
	said := strings.to_lower(strings.trim_space(string(reply[:n])), context.temp_allocator)
	return said == "y" || said == "yes"
}

// become goes on as another profile, in this process's place.
@(private)
become :: proc(profile: string, line: bool) -> ! {
	self, known := sys.own_program()
	if !known {
		self = os.args[0]
	}
	quit(1, "%s", sys.replace({self, "-p", profile, "--line"} if line else {self, "-p", profile}))
}


@(private)
leave :: proc(link: ^client.Link, well: bool) -> ! {
	client.close(link)
	os.exit(0 if well else 1)
}

@(private)
quit :: proc(code: int, format: string, args: ..any) -> ! {
	fmt.eprintf("nodecode: ")
	fmt.eprintfln(format, ..args)
	os.exit(code)
}

@(private)
open_log :: proc(h: home.Home) -> ^store.Store {
	log, problem := gateway.open_log(h, false)
	if problem != "" {
		quit(1, "%s. --ephemeral runs without it", problem)
	}
	return log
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
		case "--line":
			options.line = true
			continue
		case "--yes":
			options.yes = true
			continue
		case "--print":
			options.print = true
			continue
		case "--while-used":
			options.while_used = true
			continue
		case "--cursor":
			said := args[i + 1] if i + 1 < len(args) else ""
			at, ok := strconv.parse_int(said, 10)
			if !ok || at < 0 {
				quit(2, "--cursor takes a log position, not %q", said)
			}
			options.cursor, options.has_cursor = at, true
			i += 1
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

@(private)
doctor :: proc(h: home.Home, problem: string) -> bool {
	healthy := true
	say :: proc(healthy: ^bool, ok: bool, what, detail: string) {
		healthy^ &= ok
		fmt.printfln("%s %-9s %s", "ok  " if ok else "FAIL", what, detail)
	}
	say(&healthy, problem == "", "home", problem if problem != "" else h.root)
	at, settled := release.state(h)
	say(&healthy, settled, "release", at)
	git := proc_run.run({argv = {"git", "--version"}, timeout = 10 * time.Second})
	say(&healthy, git.exit_code == 0, "git", strings.trim_space(git.output) if git.exit_code == 0 else "not found: the layer would have no history")
	if problem != "" {
		return false
	}
	body, warning, body_problem := organism.create(h.root)
	say(&healthy, body_problem == "", "compiler", body_problem if body_problem != "" else body.compiler_version)
	if body_problem == "" {
		said := organism.eval(organism.sit(body, "/"), {run = `nc.print("evaluated")`})
		say(&healthy, said == "evaluated\n", "eval", strings.trim_space(said))
		say(&healthy, warning == "", "layer", warning if warning != "" else fmt.tprintf("%d kept", len(organism.definitions(body))))
	}
	p, provider_problem := home.chosen(h)
	say(&healthy, provider_problem == "", "model", provider_problem if provider_problem != "" else fmt.tprintf("%s/%s at %s", p.id, p.model, p.endpoint))
	if provider_problem == "" {
		say(&healthy, p.key != "public", "key", "set" if p.key != "public" else fmt.tprintf("none found for %s", p.id))
	}
	return healthy
}
