package profiles

import "../home"
import "core:fmt"
import "core:strings"

HELP :: `usage: nodecode-odin profile [VERB]

A profile is a home of its own: its settings, sessions, definitions and gateway.
A new one shares your memories and keys with the one it is made from, by links.
nodecode-odin -p NAME runs one.

  list                 every profile; * is the one this runs in
  use NAME             run NAME when a launch names none
  switch NAME          in the shell: go on in NAME
  create NAME [--blank | --clone-all] [--from NAME] [--description TEXT]
                       --blank begins empty; --clone-all copies the memories, the
                       keys, the definitions and every cell, and shares nothing
  delete NAME [--yes]  remove its whole home
  export NAME PATH [--whole]   write it to a tar.gz; --whole with keys and sessions
  import PATH [--name NAME]    make a profile of such a file
  install URL [--name NAME]    make one of a git repository
  update NAME          pull the repository it was installed from
`

// switched is the name to go on under, for a shell that another replaces.
switched :: proc(own, name: string) -> (next, problem: string) {
	root: string
	if root, problem = known(name); problem == "" && root == own {
		problem = fmt.aprintf("this is %s already", name)
	}
	return strings.clone(name), problem
}

// command carries out the words after "profile". code is the exit status: 2 for
// words it cannot read. confirm asks the person; nil when nobody can be asked.
command :: proc(own: string, words: []string, confirm: proc(question: string) -> bool) -> (said: string, code: int) {
	verb := words[0] if len(words) > 0 else "list"
	rest := make([dynamic]string, context.temp_allocator)
	flags := make(map[string]string, context.temp_allocator)
	Flag :: struct {
		verb, name: string,
		takes:      bool,
	}
	FLAGS := []Flag {
		{"create", "--blank", false}, {"create", "--clone-all", false}, {"create", "--from", true}, {"create", "--description", true},
		{"delete", "--yes", false}, {"export", "--whole", false}, {"import", "--name", true}, {"install", "--name", true},
	}
	reading: for i := 1; i < len(words); i += 1 {
		for flag in FLAGS {
			if flag.verb != verb || flag.name != words[i] {
				continue
			}
			if flag.takes && i + 1 == len(words) {
				return fmt.aprintf("%s needs a value", words[i]), 2
			}
			i += int(flag.takes)
			flags[flag.name] = words[i]
			continue reading
		}
		if strings.has_prefix(words[i], "-") {
			return fmt.aprintf("profile %s has no %s; profile help lists what there is", verb, words[i]), 2
		}
		append(&rest, words[i])
	}
	takes := -1
	switch verb {
	case "list", "help", "--help", "-h":
		takes = 0
	case "use", "switch", "create", "delete", "import", "install", "update":
		takes = 1
	case "export":
		takes = 2
	}
	switch {
	case takes == -1:
		return fmt.aprintf("profile has no verb %s; profile help lists them", verb), 2
	case takes != len(rest):
		return fmt.aprintf("profile %s takes %d words and got %d; profile help shows them", verb, takes, len(rest)), 2
	}

	problem: string
	switch verb {
	case "list":
		return list(own), 0
	case "use":
		said, problem = use(rest[0])
	case "switch":
		problem = fmt.aprintf("switch is the shell's; `nodecode-odin -p %s` runs it from here", rest[0])
	case "create":
		if "--blank" in flags && ("--clone-all" in flags || "--from" in flags) {
			return "--blank begins empty, so it goes with neither --clone-all nor --from", 2
		}
		kind := Kind.Blank if "--blank" in flags else .Fork if "--clone-all" in flags else .Like
		said, problem = create(own, rest[0], flags["--from"], flags["--description"], kind)
	case "delete":
		if _, problem = deletable(own, rest[0]); problem != "" {
			break
		}
		if "--yes" not_in flags {
			if confirm == nil {
				return fmt.aprintf("%s is not deleted: --yes says that its whole home may go, its sessions and definitions with it", rest[0]), 1
			}
			if !confirm(fmt.tprintf("Delete %s, its sessions and definitions with it? [y/N] ", home.root_of(rest[0], context.temp_allocator))) {
				return "nothing is deleted", 1
			}
		}
		said, problem = remove(own, rest[0])
	case "export":
		said, problem = export(rest[0], rest[1], "--whole" in flags)
	case "import":
		said, problem = unpack(rest[0], flags["--name"])
	case "install":
		said, problem = install(rest[0], flags["--name"])
	case "update":
		said, problem = update(rest[0])
	case:
		return HELP, 0
	}
	return said if problem == "" else problem, 0 if problem == "" else 1
}
