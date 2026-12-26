// What a person can type to have something done: the slash commands of a session and
// the words of the command line, each once. Lists, help, usage and completion are made
// from it. Who carries one out has a table over the same names with a procedure in it:
// the gateway (SLASHES), the full screen (SCREEN), the line shell (SHELL) and the
// launcher (WORDS). What cells and files add is known only at run time.
package commands

import "core:reflect"
import "core:strings"

// Every name there is. They are listed in this order.
Name :: enum {
	undo,
	redo,
	tree,
	fork,
	worktree,
	new,
	clear,
	run,
	resume,
	sessions,
	rename,
	pin,
	retry,
	btw,
	errand,
	models,
	effort,
	think,
	context_,
	evict,
	status,
	usage,
	serve,
	rpc,
	mcp,
	acp,
	login,
	doctor,
	layer,
	index,
	forget,
	cell,
	cells,
	add,
	generations,
	rollback,
	profile,
	profiles,
	channels,
	web,
	link,
	gateway,
	import_,
	update,
	completions,
	history,
	settings,
	themes,
	review,
	plan,
	annotate,
	execs,
	find,
	copy,
	editor,
	questions,
	details,
	export,
	help,
	exit,
	quit,
}

Command :: struct {
	// As a slash command: what it does, and what it takes where that does not say it.
	// about is empty for a word of the command line alone.
	about, takes: string,
	// It is another name of that one, whose about it has if it says none.
	of:           Maybe(Name),
	// It is taken, and said nowhere.
	unsaid:       bool,
	// What can be offered for its words.
	offers:       Offers,
	word:         Word,
}

// Source is where the first word that a slash command takes can come from.
Source :: enum {
	Unknown,
	Fixed,
	Models,
	Efforts,
	Cells,
	Profiles,
	Kept,
	Generations,
	Branches,
	Paths,
	Themes,
}

Offers :: struct {
	from:  Source,
	// What it takes, or takes behind the first word, and what each is for.
	words: [][2]string,
}

// Word is a command as a word of the command line. about is empty for one that is none.
Word :: struct {
	takes, about: string,
	least, most:  int,
	flags:        []Offered,
	// It reads all that is behind it itself.
	own:          bool,
}

// Offered is a flag, and what it does there. One without an about is for programs, and
// is not told of.
Offered :: struct {
	flag:  Flag,
	about: string,
}

COMMANDS := [Name]Command {
	.undo = {about = "Rewind the last turn; its files follow"},
	.redo = {about = "Return to the branch the last rewind left"},
	.tree = {about = "Browse the session tree: continue from a turn, or rewind", takes = "[N]"},
	.fork = {about = "Fork a new session at the current head"},
	.worktree = {
		about = "Go on in a git worktree of its own: /worktree BRANCH; list, remove NAME",
		offers = {.Fixed, {{"list", "those made for this repository"}, {"remove", "take one out"}}},
	},
	.new = {of = .clear},
	.clear = {about = "Start a fresh session"},
	.run = {
		word = {
			takes = "WORDS",
			about = "one prompt: its answer goes to standard output and all else to standard error. What is piped in follows the words; -- ends the flags. It exits with 0 done, 1 failed, 2 misused, 3 at a spend or usage limit, 124 out of time, 130 stopped with Ctrl-C",
			flags = {
				{.model, "the model, for its session alone"},
				{.effort, "how hard the model is to think"},
				{.session, "go on with a session"},
				{.seconds, "the longest it may take"},
				{.json, "one object at the end, in place of the answer"},
				{.profile, "use this profile"},
				{.ephemeral, "keep the session in memory only"},
			},
			own = true,
		},
	},
	.resume = {of = .sessions, about = "Go on with a session, by its ID", takes = "ID", word = {takes = "[ID]", about = "go on with a session; without ID, list the ones of this folder", most = 1, flags = {{.line, ""}}}},
	.sessions = {about = "Pick a session and switch to it", word = {about = "list every session, the last used first"}},
	.rename = {about = "Name this session, or give the made name back", takes = "[NAME]"},
	.pin = {about = "Have this session stand first in the list, or no longer"},
	.retry = {about = "Ask again what the last turn failed at, or was stopped in; what it did stays"},
	.btw = {about = "Ask something beside the conversation: /btw QUESTION"},
	.errand = {
		about = "Have a task done beside this: /errand TASK; alone it lists them, stop N ends one",
		offers = {.Fixed, {{"stop", "end one, by its number"}}},
	},
	.models = {
		about = "Pick the model: PROVIDER/MODEL, for new sessions too; with here behind it, for this one alone",
		offers = {.Models, {{"here", "for this session alone"}}},
	},
	.effort = {of = .think},
	.think = {about = "Set how hard the model reasons", takes = "[RUNG]", offers = {from = .Efforts}},
	.context_ = {about = "Show what fills the model's window"},
	.evict = {
		about = "Drop the oldest turns from what the model is sent; results drops old results alone",
		takes = "[PERCENT]",
		offers = {.Fixed, {{"results", "old results alone"}}},
	},
	.status = {about = "Overview what needs attention and what runs now"},
	.usage = {about = "Show the tokens and the cost of every session: this session, today, 7d, 30d, all"},
	.serve = {word = {about = "keep the organism running, until Ctrl-C or SIGTERM", flags = {{.while_used, ""}, {.ephemeral, ""}}}},
	.rpc = {
		word = {
			takes = "[ID]",
			about = "JSON lines, for programs; see ../docs/rpc.mdx",
			most = 1,
			flags = {{.cursor, "resume past a log position"}, {.ephemeral, "keep the session in memory only"}},
		},
	},
	.mcp = {word = {about = "a Model Context Protocol server on stdio"}},
	.acp = {word = {about = "an Agent Client Protocol agent on stdio, for editors"}},
	.login = {
		about = "Sign in to a provider, or switch between your accounts",
		word = {takes = "[NAME]", about = "sign in to nodecode.ai in a browser, or to openrouter or kilo; it saves the key", most = 1},
	},
	.doctor = {word = {about = "check the home, the compiler, git and the model's settings"}},
	.layer = {about = "list the definitions this home keeps", word = {about = "list the definitions this home keeps"}},
	.index = {about = "list what is kept, or what of it mentions a text", takes = "[TEXT]"},
	.forget = {
		about = "take out a definition, a memory or a skill",
		takes = "NAME",
		offers = {from = .Kept},
		word = {takes = "NAME", about = "take out a definition, a memory or a skill", least = 1, most = 1},
	},
	.cell = {about = "Have a cell made: /cell WHAT IT IS TO DO. You agree to what it does before it is written"},
	.cells = {
		about = "list the cells; NAME tells of one, NAME on|off|remove changes it; port FOLDER begins one from a Lisp cell",
		offers = {.Cells, {{"on", "turn it on"}, {"off", "turn it off"}, {"remove", "take its folder out"}}},
		word = {takes = "[NAME [on|off|remove]]", about = "list the cells, tell of one, or change it; port FOLDER [NAME] begins one from a cell of the Lisp build", most = 3},
	},
	.add = {word = {takes = "nc://NAME", about = "install a cell from the hub, once you have seen it", least = 1, most = 1, flags = {{.yes, "install it without asking"}}}},
	.generations = {
		about = "Browse the earlier selves this home can go back to",
		offers = {from = .Generations},
		word = {about = "list how the layer and the cells were before"},
	},
	.rollback = {
		about = "Restore generation N of the layer and the cells",
		offers = {from = .Generations},
		word = {takes = "N", about = "put them back to generation N", least = 1, most = 1},
	},
	.profile = {
		about = "Pick a profile and go on in it; help tells more",
		takes = "[VERB]",
		offers = {from = .Profiles},
		word = {takes = "[VERB]", about = "list, make, move and delete profiles; profile help tells more", own = true},
	},
	.profiles = {of = .profile, unsaid = true, word = {own = true}},
	.channels = {
		about = "the chats this organism answers in; pair NAME CODE lets somebody in, unpair NAME ID takes it back",
		word = {takes = "[NAME]", about = "the chats it answers in, and who may talk to it there; pair NAME CODE lets somebody in, unpair NAME ID takes it back", most = 3},
	},
	.web = {
		about = "the link to this machine's page, for a browser here; off closes it",
		word = {takes = "[off]", about = "the page of this organism in a browser on this machine; it prints the link and opens it", most = 1, flags = {{.print, "print the link and end"}}},
	},
	.link = {
		about = "the page from any browser: where it stands; on, off, allow CODE, remove ID",
		// A code is read aloud as two words.
		word = {takes = "[VERB]", about = "that page from any browser: on, off, allow CODE, remove ID; link help", most = 3},
	},
	.gateway = {
		about = "Whether the organism runs in the background: on, off, restart, logs",
		word = {takes = "[VERB]", about = "keep the organism running in the background; gateway help. gateway setup NAME joins a chat: telegram, discord or slack", own = true},
	},
	.import_ = {
		about = "Bring over what other agents keep here; it asks for --yes first",
		word = {takes = "[WORLD]", about = "bring over what other agents keep here; it says what it would do; import help", flags = {{.yes, "do what it said it would"}}, own = true},
	},
	.update = {
		about = "Move to the newest release; --check only says what there is",
		word = {takes = "[LABEL]", about = "move this install to the newest release, or to LABEL", flags = {{.check, "only look for a newer release"}}, own = true},
	},
	.completions = {
		word = {takes = "SHELL", about = "the script that has Tab complete all this, in bash, zsh, fish or powershell; its first lines say where it goes", own = true},
	},
	.history = {about = "Pick a past prompt into the composer"},
	.settings = {about = "Every setting, a page for each part"},
	.themes = {about = "List themes or switch the active theme", offers = {from = .Themes}},
	.review = {about = "Read what this session changed, or git has: /review [. | BRANCH | COMMIT]", offers = {from = .Branches}},
	.plan = {about = "Read the plan, and comment on its steps"},
	.annotate = {about = "Comment on the lines of an answer, or of a file: /annotate [PATH]", offers = {from = .Paths}},
	.execs = {about = "Watch an exec's live output or how it ended, or interrupt it"},
	.find = {about = "Find text in the conversation: /find [TEXT]"},
	.copy = {about = "Copy the last answer, or its last code block: /copy [code]"},
	.editor = {about = "Write a message in $VISUAL or $EDITOR"},
	.questions = {about = "Answer what the organism asks"},
	.details = {about = "Switch between the Standard and Developer viewport"},
	.export = {about = "Save this session as Markdown: /export [PATH]", offers = {from = .Paths}},
	.help = {about = "Show commands and key bindings", word = {about = "print this"}},
	.exit = {about = "Leave; what runs goes on"},
	.quit = {of = .exit},
}

// name_of is what is typed.
name_of :: proc(name: Name) -> string {
	return strings.trim_suffix(reflect.enum_string(name), "_")
}

// named is the name for what was typed.
named :: proc(text: string) -> (name: Name, known: bool) {
	for each in Name {
		if name_of(each) == text {
			return each, true
		}
	}
	return
}

// first_of is the name that a list shows for this one.
first_of :: proc(name: Name) -> Name {
	return COMMANDS[name].of.? or_else name
}

// slash_about is what a name does as a slash command, empty for one that is none.
slash_about :: proc(name: Name) -> string {
	return COMMANDS[name].about if COMMANDS[name].about != "" else COMMANDS[first_of(name)].about
}

// slash_named is the slash command for a line's first word, with its slash.
slash_named :: proc(text: string) -> (name: Name, known: bool) {
	name = named(strings.trim_prefix(text, "/")) or_return
	return name, strings.has_prefix(text, "/") && slash_about(name) != ""
}
