// The launcher, and the line shell; the full-screen one is src/tui. One process, `serve`, is the organism and
// owns the sessions; everything else that opens one is a client of it, and
// starts it when it is not there.
package main

import "../adopt"
import "../client"
import "../commands"
import "../gateway"
import "../history"
import "../home"
import "../organism"
import "../programs"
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

// Launch is what the command line asks for. Without a command it opens the shell.
@(private)
Launch :: struct {
	command: Maybe(commands.Name),
	given:   commands.Given,
	// What stands behind the command: all of it, where that reads its flags itself.
	rest:    []string,
}

// WORDS are the commands of the command line, whose texts, arguments and flags are in
// commands.COMMANDS.
@(private)
WORDS := #partial [commands.Name]proc(l: ^Launch) {
	.run         = run_prompt,
	.resume      = proc(l: ^Launch) {
		if len(l.rest) == 0 {
			list_sessions(l, folder_here())
		}
		open_shell(l)
	},
	.sessions    = proc(l: ^Launch) {list_sessions(l, "")},
	.serve       = proc(l: ^Launch) {serve(home_of(l), .while_used in l.given.flags, .ephemeral in l.given.flags)},
	.rpc         = rpc,
	.mcp         = proc(l: ^Launch) {os.exit(client.mcp(about_link(l), folder_here()))},
	.acp         = proc(l: ^Launch) {os.exit(client.acp(about_link(l)))},
	.login       = proc(l: ^Launch) {
		h := home_of(l)
		if problem := login(h) if len(l.rest) == 0 else login_with_provider(h, l.rest[0]); problem != "" {
			quit(1, "%s", problem)
		}
	},
	.doctor      = proc(l: ^Launch) {
		h, problem := home.open(root_of(l))
		os.exit(0 if doctor(h, problem) else 1)
	},
	.layer       = ask_organism,
	.forget      = ask_organism,
	.cells       = ask_organism,
	.generations = ask_organism,
	.rollback    = ask_organism,
	.add         = add_cell,
	.profile     = manage_profiles,
	.profiles    = manage_profiles,
	.channels    = proc(l: ^Launch) {ask_line(l, "channels")},
	.web         = web_page,
	.link        = proc(l: ^Launch) {ask_line(l, "link")},
	.gateway     = manage_gateway,
	.import_     = proc(l: ^Launch) {managed(adopt.command(home_of(l), l.rest))},
	.update      = proc(l: ^Launch) {managed(release.command(home_of(l), l.rest))},
	.completions = print_completions,
	.help        = proc(_: ^Launch) {fmt.print(usage())},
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
	l, problem := launch_of(os.args[1:])
	switch {
	case problem != "":
		quit(2, "%s", problem)
	case .help in l.given.flags:
		fmt.print(usage())
	case .version in l.given.flags:
		fmt.println("nodecode-odin", VERSION)
	case l.command == nil:
		open_shell(&l)
	case:
		WORDS[l.command.?](&l)
	}
}

// launch_of reads the command line. problem is what is wrong with it.
@(private)
launch_of :: proc(args: []string) -> (l: Launch, problem: string) {
	rest := make([dynamic]string)
	for i := 0; i < len(args); i += 1 {
		if wrong, known := commands.flag_at(&l.given, args, &i); wrong != "" {
			return l, wrong
		} else if known {
			continue
		}
		if l.command != nil {
			append(&rest, args[i])
			continue
		}
		name, known := commands.named(args[i])
		if !known || WORDS[name] == nil {
			return l, fmt.tprintf("%q is not a command of the Odin port. nodecode-odin help lists them.", args[i])
		}
		l.command = name
		if commands.COMMANDS[name].word.own {
			append(&rest, ..args[i + 1:])
			break
		}
	}
	l.rest = rest[:]
	if l.given.flags & {.help, .version} != {} {
		return l, ""
	}
	return l, trouble_with(l)
}

@(private)
trouble_with :: proc(l: Launch) -> string {
	flags := l.given.flags
	name, there := l.command.?
	word := commands.COMMANDS[name].word if there else {}
	most := word.most
	if name == .cells && there && len(l.rest) > 0 && l.rest[0] != "port" {
		most = 2
	}
	if word.own {
		ahead := commands.flags_in(word.flags) & commands.flags_in(commands.LAUNCH) + {.profile}
		if flags - ahead != {} {
			return fmt.tprintf("only -p%s before %s", " and --ephemeral go" if .ephemeral in ahead else " goes", commands.name_of(name))
		}
		return ""
	}
	if problem := commands.misplaced(l.command, flags); problem != "" {
		return problem
	}
	switch {
	case len(l.rest) < word.least:
		return fmt.tprintf("%s takes %s: %s", commands.name_of(name), word.takes, word.about)
	case len(l.rest) > most:
		return "too many arguments; nodecode-odin help shows the usage"
	case .ephemeral in flags && (len(l.rest) > 0 || .last in flags):
		return "an --ephemeral organism has no session to go on with"
	case .cursor in flags && len(l.rest) == 0:
		return "--cursor resumes a session past a log position: nodecode-odin rpc SESSION-ID --cursor N"
	case there && name == .serve && .ephemeral in flags && .while_used not_in flags:
		return commands.misplaced(.sessions, {.ephemeral})
	}
	return ""
}

// root_of is where the home of this launch is.
@(private)
root_of :: proc(l: ^Launch) -> string {
	root, problem := home.locate(l.given.value[.profile])
	if problem != "" {
		quit(2, "%s", problem)
	}
	if l.given.value[.profile] == "" && os.get_env("NODECODE_HOME", context.temp_allocator) != "" {
		// Whole, for the processes this one starts in other folders.
		os.set_env("NODECODE_HOME", root)
	}
	return root
}

@(private)
home_of :: proc(l: ^Launch) -> home.Home {
	h, problem := home.open(root_of(l))
	if problem != "" {
		quit(1, "%s", problem)
	}
	return h
}

@(private)
folder_here :: proc() -> string {
	folder, there := sys.working_folder(context.allocator)
	if !there {
		quit(1, "the current folder cannot be read")
	}
	return folder
}

@(private)
about_link :: proc(l: ^Launch) -> client.Options {
	return {home = home_of(l), version = VERSION, ephemeral = .ephemeral in l.given.flags}
}

// line_shell is a shell that prints line by line what the organism tells. Its link is
// not listened to yet.
@(private)
line_shell :: proc(about: client.Options, piped := false) -> ^Shell {
	link, problem := client.open(about)
	if problem != "" {
		quit(1, "%s", problem)
	}
	shell := new(Shell)
	shell^ = {
		link      = link,
		piped     = piped,
		ephemeral = about.ephemeral,
		color     = os.is_tty(os.stdout) && os.get_env("NO_COLOR", context.temp_allocator) == "",
		aside     = os.stderr if piped else os.stdout,
	}
	return shell
}

@(private)
hear :: proc(shell: ^Shell) {
	shell.link.answering = !shell.piped
	client.listen(shell.link, shell, on_event)
}

// line_link is the organism for a command that asks it one thing.
@(private)
line_link :: proc(l: ^Launch) -> ^client.Link {
	shell := line_shell(about_link(l))
	hear(shell)
	return shell.link
}

// tell prints what came of a command, and leaves.
@(private)
tell :: proc(link: ^client.Link, said: wire.Value, problem: string) -> ! {
	fmt.println(plain(wire.str(said, "text")) if problem == "" else plain(problem))
	leave(link, problem == "")
}

// ask_organism has a slash command that only changes what is kept done without a session.
@(private)
ask_organism :: proc(l: ^Launch) {
	line := strings.trim_space(fmt.tprintf("%s %s", commands.name_of(l.command.?), strings.join(l.rest, " ", context.temp_allocator)))
	folder := folder_here()
	link := line_link(l)
	said, problem := client.ask(link, "organism", "", {"line", line}, {"cwd", folder})
	tell(link, said, problem)
}

@(private)
ask_line :: proc(l: ^Launch, kind: string) {
	link := line_link(l)
	said, problem := client.ask(link, kind, "", {"line", strings.join(l.rest, " ", context.temp_allocator)})
	tell(link, said, problem)
}

// list_sessions lists those of a folder, or all, and leaves.
@(private)
list_sessions :: proc(l: ^Launch, folder: string) {
	text, ok := gateway.sessions_text(open_log(home_of(l)), folder)
	fmt.println(plain(text))
	os.exit(0 if ok else 1)
}

@(private)
rpc :: proc(l: ^Launch) {
	cursor := 0
	if said := l.given.value[.cursor]; said != "" {
		ok: bool
		if cursor, ok = strconv.parse_int(said, 10); !ok || cursor < 0 {
			quit(2, "--cursor takes a log position, not %q", said)
		}
	}
	os.exit(client.rpc(about_link(l), l.rest[0] if len(l.rest) > 0 else "", folder_here(), cursor))
}

// open_shell is the full screen, the line shell, or the one turn of a piped prompt.
@(private)
open_shell :: proc(l: ^Launch) {
	about := about_link(l)
	h, ephemeral := about.home, about.ephemeral
	folder := folder_here()
	session := l.rest[0] if len(l.rest) > 0 else ""
	if .last in l.given.flags {
		last, list_problem := history.list(open_log(h), folder, 1, own = true)
		if list_problem != "" {
			quit(1, "%s", list_problem)
		}
		if len(last) == 0 {
			quit(1, "no session was begun in %s", folder)
		}
		session = last[0].id
	}
	problem, prompt: string
	piped := !os.is_tty(os.stdin)
	if piped {
		text, err := os.read_entire_file(os.stdin, context.allocator)
		if err != nil || strings.trim_space(string(text)) == "" {
			quit(2, "there is no terminal and no prompt on standard input")
		}
		prompt = string(text)
	}
	shell := line_shell(about, piped)
	link := shell.link
	term := os.get_env("TERM", context.allocator)
	full := !piped && .line not_in l.given.flags && os.is_tty(os.stdout) && term != "" && term != "dumb"
	if !full {
		hear(shell)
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
		stood, next, problem = tui.run({link = link, home = h, version = VERSION, session = session, folder = folder, ephemeral = ephemeral})
		if stood != "" {
			resume_with(stood)
		}
		if next != "" {
			become(next, .line in l.given.flags)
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
	enter(shell, greeting, !piped)
	on_interrupt(shell)
	if piped {
		if strings.has_prefix(prompt, "/btw ") {
			os.exit(0 if ask_beside(shell, strings.trim_space(prompt)) else 1)
		}
		os.exit(0 if turn(shell, prompt) else 1)
	}
	run_shell(shell)
	if shell.next != "" {
		client.close(link)
		become(shell.next, .line in l.given.flags)
	}
}

// web_page prints the page's link, opens it where there is a screen, and stays
// while the organism would end with it. A program that asks for the link keeps
// the organism itself.
@(private)
web_page :: proc(l: ^Launch) {
	verb := l.rest[0] if len(l.rest) > 0 else ""
	print := .print in l.given.flags
	folder := folder_here()
	link := line_link(l)
	said, problem := client.ask(link, "web", "", {"cwd", folder}, {"line", verb})
	address := wire.str(said, "address")
	if problem != "" || address == "" {
		fmt.println(plain(wire.str(said, "text")) if problem == "" else plain(problem))
		leave(link, problem == "")
	}
	fmt.println(address if print else plain(wire.str(said, "text")))
	if opener := sys.browser(address); !print && opener != nil {
		nowhere := sys.nowhere()
		programs.detach(opener, folder, nowhere, nowhere, nowhere)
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
add_cell :: proc(l: ^Launch) {
	name := strings.trim_prefix(l.rest[0], "nc://")
	link := line_link(l)
	entry, problem := client.ask(link, "add_cell", "", {"name", name})
	if problem != "" {
		fmt.println(plain(problem))
		leave(link, false)
	}
	fmt.println(plain(wire.str(entry, "text")))
	if .yes not_in l.given.flags {
		if !os.is_tty(os.stdin) {
			fmt.println("nothing is installed. --yes installs it without asking")
			leave(link, false)
		}
		if !confirmed("Install it? [y/N] ") {
			fmt.println("nothing is installed")
			leave(link, false)
		}
	}
	said: wire.Value
	if said, problem = client.ask(link, "add_cell", "", {"name", name}, {"commit", wire.str(entry, "commit")}); problem != "" {
		fmt.println(plain(problem))
		leave(link, false)
	}
	fmt.println(plain(wire.str(said, "text")))
	leave(link, true)
}

// managed says what came of a command that needs no organism, and leaves.
@(private)
managed :: proc(said: string, code: int) {
	if code == 0 {
		fmt.println(plain(strings.trim_right(said, "\n")))
	} else {
		fmt.eprintfln("nodecode: %s", plain(said))
	}
	os.exit(code)
}

@(private)
manage_profiles :: proc(l: ^Launch) {
	managed(profiles.command(root_of(l), l.rest, confirmed if os.is_tty(os.stdin) else nil))
}

// manage_gateway is the service that runs an organism.
@(private)
manage_gateway :: proc(l: ^Launch) {
	root := root_of(l)
	if len(l.rest) == 2 && l.rest[0] == "setup" {
		join_chat(root, l.rest[1])
	}
	if len(l.rest) == 2 && l.rest[0] == "logs" && (l.rest[1] == "--follow" || l.rest[1] == "-f") {
		if argv := service.follow_argv(root); argv != nil {
			quit(1, "%s", sys.replace(argv))
		}
	}
	managed(service.command(home_of(l), l.rest))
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
doctor :: proc(h: home.Home, problem: string) -> bool {
	healthy := true
	say :: proc(healthy: ^bool, ok: bool, what, detail: string) {
		healthy^ &= ok
		fmt.printfln("%s %-9s %s", "ok  " if ok else "FAIL", what, detail)
	}
	say(&healthy, problem == "", "home", problem if problem != "" else h.root)
	at, settled := release.state(h)
	say(&healthy, settled, "release", at)
	git := programs.run({argv = {"git", "--version"}, timeout = 10 * time.Second})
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
