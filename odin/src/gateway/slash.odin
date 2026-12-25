package gateway

import "../engine"
import "../history"
import "../link"
import "../organism"
import "../store"
import "../sys"
import "../web"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"

@(private)
Slash :: struct {
	name, about: string,
	// It moves the conversation under a client's transcript, or to another session.
	moves:       bool,
}

@(private)
SLASHES := []Slash{
	{"undo", "Rewind the last turn; its files follow", true},
	{"redo", "Return to the branch the last rewind left", true},
	{"tree", "Browse the session tree: continue from a turn, or rewind", true},
	{"fork", "Fork a new session at the current head", true},
	{"worktree", "Go on in a git worktree of its own: /worktree BRANCH; list, remove NAME", true},
	{"new", "Start a fresh session", true},
	{"clear", "Start a fresh session", true},
	{"sessions", "Pick a session and switch to it", false},
	{"rename", "Name this session, or give the made name back", false},
	{"pin", "Have this session stand first in the list, or no longer", false},
	{"retry", "Ask again what the last turn failed at, or was stopped in; what it did stays", false},
	{"btw", "Ask something beside the conversation: /btw QUESTION", false},
	{"errand", "Have a task done beside this: /errand TASK; alone it lists them, stop N ends one", false},
	{"models", "Pick the model: PROVIDER/MODEL, for new sessions too; with here behind it, for this one alone", false},
	{"effort", "Set how hard the model reasons", false},
	{"think", "Set how hard the model reasons", false},
	{"context", "Show what fills the model's window", false},
	{"evict", "Drop the oldest turns from what the model is sent; results drops old results alone", false},
	{"status", "Overview what needs attention and what runs now", false},
	{"usage", "Show the tokens and the cost of every session: this session, today, 7d, 30d, all", false},
	{"layer", "list the definitions this home keeps", false},
	{"index", "list what is kept, or what of it mentions a text", false},
	{"forget", "take out a definition, a memory or a skill", false},
	{"cell", "Have a cell made: /cell WHAT IT IS TO DO. You agree to what it does before it is written", false},
	{"cells", "list the cells; NAME tells of one, NAME on|off|remove changes it; port FOLDER begins one from a Lisp cell", false},
	{"generations", "Browse the earlier selves this home can go back to", false},
	{"rollback", "Restore generation N of the layer and the cells", false},
	{"channels", "the chats this organism answers in; pair NAME CODE lets somebody in, unpair NAME ID takes it back", false},
	{"web", "the link to this machine's page, for a browser here; off closes it", false},
	{"link", "the page from any browser: where it stands; on, off, allow CODE, remove ID", false},
}

// list_commands is what a client may offer its person in a session of `folder`.
// One that is hidden is a file's whose name another command has.
@(private)
list_commands :: proc(g: ^Gateway, folder: string) -> Answer {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"commands":[`)
	add :: proc(b: ^strings.Builder, c: organism.Command, moves: bool) {
		wire.comma(b)
		strings.write_byte(b, '{')
		wire.str_member(b, "name", c.name)
		wire.str_member(b, "description", c.about)
		wire.raw_member(b, "moves", "true" if moves else "false")
		if c.hint != "" {
			wire.str_member(b, "hint", c.hint)
		}
		if len(c.words) > 0 {
			wire.member(b, "words")
			strings.write_byte(b, '[')
			for word in c.words {
				wire.comma(b)
				strings.write_byte(b, '{')
				wire.str_member(b, "word", word[0])
				wire.str_member(b, "description", word[1])
				strings.write_byte(b, '}')
			}
			strings.write_byte(b, ']')
		}
		strings.write_byte(b, '}')
	}
	for s in SLASHES {
		add(&b, {name = s.name, about = s.about}, s.moves)
	}
	for c in organism.commands(g.body) {
		add(&b, c, false)
	}
	for w in written(g.root, folder) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", w.name)
		from := "from your home" if w.from_home else "from this project"
		if is_taken(g, w.name) {
			wire.str_member(&b, "description", fmt.tprintf("not used: the name is taken · %s", from))
			wire.raw_member(&b, "hidden", "true")
		} else {
			wire.str_member(&b, "description", fmt.tprintf("%s · %s", w.about if w.problem == "" else w.problem, from))
			wire.str_member(&b, "hint", w.hint)
		}
		wire.raw_member(&b, "written", "true")
		wire.raw_member(&b, "moves", "false")
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("commands", strings.to_string(b))
}

// is_taken says that a name is built in, kept or a cell's.
@(private)
is_taken :: proc(g: ^Gateway, name: string) -> bool {
	for s in SLASHES {
		if s.name == name {
			return true
		}
	}
	return organism.defines(g.body, fmt.tprintf("%s%s", organism.COMMAND_PREFIX, name))
}

@(private)
answered :: proc(text: string, session := "") -> Answer {
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "text", text)
	if session != "" {
		wire.str_member(&b, "session_id", session)
	}
	return accepted("done", strings.to_string(b))
}

// slash runs a line without its slash and answers what a person reads. Where
// it leads to another session, the response names it, and the turn that it
// begins; id is the command that turn is of.
@(private)
slash :: proc(live: ^Live, line: string, images: []engine.Image = nil, id := "") -> Answer {
	name, _, args := strings.partition(strings.trim_prefix(strings.trim_space(line), "/"), " ")
	args = strings.trim_space(args)

	if said, _, known := kept(live.seat, name, args); known {
		return answered(said)
	}
	switch name {
	case "web":
		return web_page(live.g, live.past.folder, args)
	case "link":
		return link_page(live.g, args)
	case "channels":
		return channels(live.g, args)
	case "sessions":
		text, _ := sessions_text(live.g.log, "")
		return answered(text)
	case "rename":
		if problem := history.rename(live.past, args); problem != "" {
			return answered(problem)
		}
		return answered(fmt.tprintf("named %s", args) if args != "" else "its first prompt names it")
	case "pin":
		pinned, problem := history.pin(live.past)
		if problem != "" {
			return answered(problem)
		}
		return answered("pinned" if pinned else "no longer pinned")
	case "retry":
		if !at_rest(live) {
			return answered(BUSY)
		}
		text, typed, shown, problem := history.missed(live.past)
		sync.unlock(&live.work)
		if problem != "" {
			return answered(problem)
		}
		if strings.has_prefix(text, "/") {
			asked, _, words := strings.partition(text[1:], " ")
			if organism.defines(live.g.body, fmt.tprintf("%s%s", organism.COMMAND_PREFIX, asked)) {
				// A cell began that turn. What it gathered for it is no longer so.
				return came_to(live, organism.command(live.seat, asked, words), asked, id)
			}
		}
		return enqueue(live, text, shown, command = id, typed = typed)
	case "cell":
		if args == "" {
			return answered("/cell takes what the cell is to do, as you would say it: /cell remind me to stand up every hour")
		}
		return enqueue(live, organism.want_cell(live.seat, args), command = id)
	case "models":
		return answered(models_text(live, args))
	case "effort", "think":
		return answered(effort_text(live, args))
	case "new", "clear":
		next, problem := hold(live.g, history.begin(live.g.log, live.past.folder))
		if problem != "" {
			return answered(problem)
		}
		defer let_go(next)
		return answered("a new session", next.past.id)
	case "status":
		return answered(overview_text(overview(live.g, live.past.id)))
	case "usage":
		range, ok := range_named(args)
		if !ok {
			return answered(NO_RANGE)
		}
		u, problem := history.spent(live.past)
		t: Tally
		if problem == "" {
			t, problem = tally(live.g, range, live.past.id)
		}
		if problem != "" {
			return answered(problem)
		}
		return answered(fmt.tprintf("This session: %d tokens in, %d read from cache, %d written to it, %d out\n\n%s", u.input, u.cache_read, u.cache_write, u.output, usage_text(t)))
	case "worktree":
		return worktree(live, args)
	case "errand":
		return errand(live, args, images)
	case "undo", "redo", "tree", "fork", "context", "evict":
	case:
		command := fmt.tprintf("%s%s", organism.COMMAND_PREFIX, name)
		if !organism.defines(live.g.body, command) {
			for w in written(live.g.root, live.past.folder) {
				if w.name != name {
					continue
				}
				if w.problem != "" {
					return answered(fmt.tprintf("/%s: %s", name, w.problem))
				}
				typed := fmt.tprintf("/%s %s", name, args) if args != "" else fmt.tprintf("/%s", name)
				return enqueue(live, filled(w.text, args), command = id, typed = typed)
			}
			return rejected("unknown_command", fmt.tprintf("there is no /%s", name))
		}
		return came_to(live, organism.command(live.seat, name, args), name, id)
	}

	if !at_rest(live) {
		return answered(BUSY)
	}
	defer sync.unlock(&live.work)
	c := &live.conversation
	switch name {
	case "undo":
		move, prompt, problem := history.undo(live.past)
		answer := answered(moved(live, move, problem, fmt.tprintf("back to before: %s", history.line_of(prompt, 60))))
		if problem == "" {
			b := strings.builder_make(context.temp_allocator)
			strings.write_string(&b, answer.response)
			wire.str_member(&b, "prompt", prompt)
			answer.response = strings.to_string(b)
		}
		return answer
	case "redo":
		move, problem := history.redo(live.past)
		return answered(moved(live, move, problem, "returned"))
	case "tree":
		return answered(tree(live, args))
	case "fork":
		past, problem := history.fork(live.past)
		if problem != "" {
			return answered(problem)
		}
		next: ^Live
		if next, problem = hold(live.g, past); problem != "" {
			return answered(problem)
		}
		defer let_go(next)
		return answered(fmt.tprintf("%s goes on from %s", past.id, live.past.id), past.id)
	case "context":
		// Ahead of a first turn nothing is known of the model yet.
		if problem := resolve(live, wanted(live, live.past.asked)); problem != "" {
			return answered(problem)
		}
		occupied := engine.occupancy(c, c.system)
		b := strings.builder_make(context.temp_allocator)
		if window := c.provider.window; window > 0 {
			fmt.sbprintf(&b, "~%d of %d tokens, %d%%; the oldest history leaves past %d%%", occupied, window, occupied * 100 / window, int(engine.EVICT_AT * 100))
		} else {
			fmt.sbprintf(&b, "~%d tokens. The model's window is not known: set context_window for it in config.jsonc", occupied)
		}
		for h in engine.held(c, .Prompt) {
			if strings.has_prefix(h.id, engine.RULES) {
				fmt.sbprintf(&b, "\n  ~%d  %s", h.tokens, h.about)
			}
		}
		return answered(strings.to_string(b))
	case "evict":
		if args == "results" {
			count, tokens, problem := engine.evict_results(c)
			switch {
			case problem != "":
				return answered(problem)
			case count == 0:
				return answered("no old result is large enough to be worth it")
			}
			return answered(fmt.tprintf("%d result%s left the context, about %s tokens; the model can read %s back", count, "" if count == 1 else "s", short_count(tokens), "it" if count == 1 else "them"))
		}
		percent := 50
		if args != "" {
			ok: bool
			if percent, ok = strconv.parse_int(args); !ok || percent < 1 || percent > 100 {
				return answered("/evict takes a percentage from 1 to 100, or results")
			}
		}
		turns, problem := engine.evict_share(c, percent)
		switch {
		case problem != "":
			return answered(problem)
		case turns == 0:
			return answered("there is no finished turn to take out; the newest always stays")
		}
		return answered(fmt.tprintf("%d turns left the context. They stay in the log, and the model can read them back", turns))
	case:
		unreachable()
	}
}

// came_to does what the answer of the command `name`, which is a cell's, says.
@(private)
came_to :: proc(live: ^Live, said: organism.Outcome, name, id: string) -> Answer {
	if said.prompt == "" {
		return answered(said.text, said.session)
	}
	return enqueue(live, said.prompt, command = id, facts = framed(name, said.facts))
}

@(private)
FACTS_OPEN, FACTS_END :: "<harness kind=\"sent with /", "</harness>"

// framed is what a command gathered for its prompt, as the model is told of it. What
// is quoted in it can neither end it nor begin another.
@(private)
framed :: proc(name, gathered: string) -> string {
	if gathered == "" {
		return ""
	}
	context.allocator = context.temp_allocator
	text, _ := strings.replace_all(organism.hidden(gathered), "<harness", "< harness")
	text, _ = strings.replace_all(text, "</harness", "< /harness")
	return fmt.tprintf("%s%s\">\n%s\n%s", FACTS_OPEN, name, strings.trim_space(text), FACTS_END)
}

// facts_in is what was gathered for a prompt, out of all that was told ahead of it:
// it is the last of that.
@(private)
facts_in :: proc(aside: string) -> string {
	at := strings.last_index(aside, FACTS_OPEN)
	if at < 0 || !strings.has_suffix(aside, FACTS_END) {
		return ""
	}
	_, _, text := strings.partition(aside[at:len(aside) - len(FACTS_END)], "\n")
	return strings.trim_space(text)
}

// moved reads the conversation again after the head moved, and says what came of the files.
@(private)
moved :: proc(live: ^Live, move: history.Move, problem, said: string) -> string {
	if problem != "" {
		return problem
	}
	b := strings.builder_make(context.temp_allocator)
	if load_problem := remember(live); load_problem != "" {
		// The log has the move. What is in memory is not what it says, so nothing may
		// be recorded behind it.
		history.freeze(live.past)
		return fmt.tprintf("the session cannot be read back, and is closed: %s", load_problem)
	}
	strings.write_string(&b, said)
	list :: proc(paths: []string) -> string {
		text := strings.join(paths[:min(len(paths), 10)], ", ", context.temp_allocator)
		return text if len(paths) <= 10 else fmt.tprintf("%s and %d more", text, len(paths) - 10)
	}
	if len(move.restored) > 0 {
		fmt.sbprintf(&b, "\n  files put back: %s", list(move.restored))
	}
	if len(move.left_alone) > 0 {
		fmt.sbprintf(&b, "\n  left alone, changed since by something else: %s", list(move.left_alone))
	}
	if move.note != "" {
		fmt.sbprintf(&b, "\n  %s", move.note)
	}
	return strings.to_string(b)
}

@(private)
tree :: proc(live: ^Live, args: string) -> string {
	turns, problem := history.turns(live.past)
	if problem != "" {
		return problem
	}
	if args != "" {
		turn, _, scope := strings.partition(args, " ")
		scope = strings.trim_space(scope)
		number, ok := strconv.parse_int(turn)
		if !ok || number < 0 || number > len(turns) || scope != "" && scope != "talk" {
			return fmt.tprintf("/tree takes a turn's number, from 0 to %d, and talk after it to leave the files as they are", len(turns))
		}
		move, move_problem := history.go_to(live.past, turns[number - 1].id if number > 0 else "", scope == "")
		return moved(live, move, move_problem, fmt.tprintf("at turn %d%s", number, "; the files stay as they are" if scope != "" else ""))
	}
	if len(turns) == 0 {
		return "no turns yet"
	}
	b := strings.builder_make(context.temp_allocator)
	for t in turns {
		branch := fmt.tprintf("  (from %d)", t.parent) if t.parent != t.number - 1 else ""
		fmt.sbprintfln(&b, "%s %3d  %s%s", ">" if t.head else "*" if t.shown else " ", t.number, history.line_of(t.prompt, 60), branch)
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// sessions_text lists the stored sessions; an empty folder takes all.
sessions_text :: proc(log: ^store.Store, folder: string) -> (text: string, ok: bool) {
	LIMIT :: 50
	context.allocator = context.temp_allocator
	entries, problem := history.list(log, folder, LIMIT)
	if problem != "" {
		return problem, false
	}
	if len(entries) == 0 {
		return "no sessions yet" if folder == "" else "no session was begun in this folder", true
	}
	b := strings.builder_make(context.temp_allocator)
	for e in entries {
		fmt.sbprintfln(&b, "%s  %s  %s turns%s  %s%s", e.id, e.at[:min(len(e.at), 16)], e.turns, ", unfinished" if e.open else "", e.title, fmt.tprintf("  %s", e.folder) if folder == "" else "")
	}
	if len(entries) == LIMIT {
		fmt.sbprintfln(&b, "the %d last used are listed", LIMIT)
	}
	return strings.trim_right(strings.to_string(b), "\n"), true
}

// kept is what a line does to what the organism keeps, for a slash and for the
// launcher alike. known is false when the line is about something else.
@(private)
kept :: proc(seat: ^organism.Seat, name, args: string) -> (said: string, done, known: bool) {
	o := seat.organism
	problem: string
	switch name {
	case "layer":
		return layer_text(o), true, true
	case "forget":
		said, done = organism.forget(seat, args)
		return said, done, true
	case "index":
		return organism.index_text(seat, args), true, true
	case "generations":
		return organism.generations_text(o), true, true
	case "rollback":
		number, ok := strconv.parse_int(args, 10)
		if !ok {
			return "rollback takes a generation's number; generations lists them", false, true
		}
		said, problem = organism.rollback(o, number)
	case "cells":
		cell, _, act := strings.partition(args, " ")
		if cell == "port" && act != "" {
			from, called := strings.trim_space(act), ""
			// A folder's name may have spaces; a cell's has none.
			if space := strings.last_index_byte(from, ' '); space > 0 && !os.is_directory(organism.resolved(seat, from)) {
				from, called = strings.trim_space(from[:space]), from[space + 1:]
			}
			said, problem = organism.cell_port(o, organism.resolved(seat, from), called)
			break
		}
		switch strings.trim_space(act) {
		case "":
			return organism.cells_text(o) if cell == "" else organism.cell_text(o, cell), true, true
		case "on":
			said, problem = organism.cell_on(o, cell)
		case "off":
			said, problem = organism.cell_off(o, cell)
		case "remove":
			said, problem = organism.cell_remove(o, cell)
		case:
			problem = "a cell can be turned on, off, or removed"
		}
	case:
		return
	}
	return said if problem == "" else problem, problem == "", true
}

@(private)
NO_PAGE :: "an --ephemeral organism has no page"

// web_page turns the page of this machine on, or off, and answers its link.
@(private)
web_page :: proc(g: ^Gateway, folder, args: string) -> Answer {
	b := strings.builder_make(context.temp_allocator)
	switch {
	case g.listener == sys.NONE:
		return rejected("not_done", NO_PAGE)
	case args == "off":
		was, problem := web.close(&g.web)
		if problem != "" {
			return rejected("not_done", problem)
		}
		wire.str_member(&b, "text", "the page is closed, and its links are void" if was else "the page is not open")
	case args != "":
		return rejected("not_done", "web takes nothing, or off")
	case:
		if problem := web.open(&g.web); problem != "" {
			return rejected("not_done", problem)
		}
		address := web.address(&g.web, folder, context.temp_allocator)
		wire.str_member(&b, "text", fmt.tprintf("%s\nThis link opens the page in a browser on this machine. Whoever has it can do what you can, so keep it to yourself; /web off voids it", address))
		wire.str_member(&b, "address", address)
		wire.raw_member(&b, "while_used", "true" if g.while_used else "false")
	}
	return accepted("done", strings.to_string(b))
}

// link_page is /link: what it said, and how the link stands for the page.
@(private)
link_page :: proc(g: ^Gateway, args: string) -> Answer {
	if g.listener == sys.NONE {
		return rejected("not_done", NO_PAGE)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "text", link.command(&g.link, args))
	link.describe(&g.link, &b)
	return accepted("done", strings.to_string(b))
}

@(private)
list_cells :: proc(g: ^Gateway) -> Answer {
	rows, problem := organism.cells(g.body)
	if problem != "" {
		return rejected("not_done", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"cells":[`)
	for c in rows {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", c.name)
		wire.str_member(&b, "description", c.about)
		wire.str_member(&b, "state", c.state)
		wire.str_member(&b, "origin", c.origin)
		if c.problem != "" {
			wire.str_member(&b, "problem", c.problem)
		}
		if c.changed {
			wire.raw_member(&b, "changed", "true")
		}
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("cells", strings.to_string(b))
}

// list_kept is the definitions, memories and skills by name, which /forget takes.
@(private)
list_kept :: proc(seat: ^organism.Seat) -> Answer {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"kept":[`)
	for entry in organism.kept(seat) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", entry.name)
		wire.str_member(&b, "description", entry.about)
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("kept", strings.to_string(b))
}

// add_cell tells of a cell of the hub, or with the commit that a person then
// saw, installs it.
@(private)
add_cell :: proc(g: ^Gateway, name, commit: string) -> Answer {
	if commit != "" {
		said, problem := organism.add(g.body, name, commit)
		return answered(said) if problem == "" else rejected("not_done", problem)
	}
	entry, said, problem := organism.look_up(g.body, name)
	if problem != "" {
		return rejected("unknown_cell", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "text", said)
	wire.str_member(&b, "commit", entry.commit)
	return accepted("cell", strings.to_string(b))
}

@(private)
layer_text :: proc(body: ^organism.Organism) -> string {
	kept := organism.definitions(body)
	if len(kept) == 0 {
		return "nothing is kept yet"
	}
	b := strings.builder_make(context.temp_allocator)
	for d in kept {
		fmt.sbprintln(&b, organism.signature(d.text))
	}
	return strings.trim_right(strings.to_string(b), "\n")
}
