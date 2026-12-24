package adopt

import "../home"
import "../store"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

HELP :: `usage: nodecode-odin import [WORLD | OWNER/REPO] [--source PATH] [--only KINDS] [--overwrite] [--yes]

Brings what other coding agents keep here into this profile: keys, endpoints and
the model in use, rules, memories, skills and conversations. It says what it
would do and does nothing until --yes.

  WORLD            one of %s;
                   without it, every one on this machine, the last used first
  OWNER/REPO       a repository's skills: [/FOLDER] and [#REF] may follow, and an
                   https address will do. A copy of it is kept in odin/sources
  --source PATH    a home at another place
  --only KINDS     of %s
  --overwrite      replace what this profile has already
  --yes            do it

Skills are linked and read where they are. What this build has no use for is
told of and left: MCP servers, chat bots, schedules, and sign-ins, which only
the agent that made them may use.
`

// command carries out the words after "import". code is the exit status: 2 for
// words it cannot read, 1 when something went wrong.
command :: proc(h: home.Home, words: []string) -> (said: string, code: int) {
	source, path: string
	yes: bool
	plan := Plan {
		h   = h,
		now = f64(time.to_unix_seconds(time.now())),
	}
	for i := 0; i < len(words); i += 1 {
		switch word := words[i]; word {
		case "help", "--help", "-h":
			return fmt.aprintf(HELP, world_names(), strings.join(KINDS, ", ")), 0
		case "--yes":
			yes = true
		case "--overwrite":
			plan.overwrite = true
		case "--source", "--only":
			if i += 1; i == len(words) {
				return fmt.aprintf("%s needs a value", word), 2
			}
			if word == "--source" {
				path = words[i]
				continue
			}
			plan.only = strings.fields_proc(words[i], proc(r: rune) -> bool {return r == ',' || r == ' '})
			for kind in plan.only {
				if !slice.contains(KINDS, kind) {
					return fmt.aprintf("%s is no kind of piece; there are %s", kind, strings.join(KINDS, ", ")), 2
				}
			}
		case:
			if strings.has_prefix(word, "-") {
				return fmt.aprintf("import has no %s; import help lists what there is", word), 2
			}
			if source != "" {
				return "import takes one world or repository", 2
			}
			source = word
		}
	}
	problem: string
	if plan.sources, code, problem = sources_of(h.root, source, path); problem != "" {
		return problem, code
	}
	if plan.sources[0].repository {
		for kind in plan.only {
			if !slice.contains(REPOSITORY_KINDS, kind) {
				return "a repository brings its skills alone", 2
			}
		}
		plan.only = REPOSITORY_KINDS
	}
	if wants(&plan, "providers") && !home.has_catalog() {
		if problem = home.fetch_catalog(); problem != "" {
			append(&plan.sources[0].notes, fmt.aprintf("models.dev could not be asked which key is whose: %s", problem))
		}
	}
	defer if plan.log != nil {
		store.close(plan.log)
	}
	if problem = make_plan(&plan); problem != "" {
		return problem, 1
	}
	report := ""
	if yes {
		apply(&plan)
		report = home.path(h, fmt.tprintf("odin/import/report-%s.txt", file_time(plan.now)))
		if problem = home.write_private(report, text(&plan, true)); problem != "" {
			report = problem
		} else {
			report = fmt.aprintf("all of it is in %s", shown(report))
		}
	}
	for item in plan.items {
		code = 1 if item.status == .Error else code
	}
	b := strings.builder_make()
	strings.write_string(&b, text(&plan, false))
	if yes {
		fmt.sbprintln(&b, report)
	} else if counts(&plan)[.Import] > 0 {
		fmt.sbprintln(&b, "none of it is done yet; --yes does it")
	}
	return strings.to_string(b), code
}

@(private)
file_time :: proc(now: f64) -> string {
	text, _ := strings.replace_all(stamp(now)[:19], ":", "-")
	return text
}

@(private)
sources_of :: proc(root, name, path: string) -> (sources: []Source, code: int, problem: string) {
	one: Source
	world := world_named(name)
	if world == nil && name != "" {
		repository, named, wrong := repository_of(name)
		switch {
		case wrong != "":
			return nil, 2, wrong
		case !named:
			return nil, 2, fmt.aprintf("%s is no agent this build knows (%s); --source PATH reads a home by its place", name, world_names())
		case path != "":
			return nil, 2, "--source goes with an agent, not a repository"
		}
		if one, problem = fetch(root, repository); problem != "" {
			return nil, 1, problem
		}
	} else if path != "" {
		at := path
		if strings.has_prefix(at, "~/") {
			at = under(at[2:])
		}
		at = home.absolute(at)
		if !os.exists(at) {
			return nil, 1, fmt.aprintf("there is nothing at %s", at)
		}
		for &known in WORLDS {
			for relative in known.roots {
				if world == nil && at == under(relative) {
					world = &known
				}
			}
		}
		one = {world = world, name = world.name if world != nil else at, label = shown(at)}
		one.roots = make([]string, 1)
		one.roots[0] = at
	} else if world != nil {
		if one = source_of(world); len(one.roots) == 0 {
			return nil, 1, fmt.aprintf("%s has no home here: there is no ~/%s", world.label, strings.join(world.roots, ", ~/"))
		}
	} else {
		if sources = found(); len(sources) == 0 {
			return nil, 1, fmt.aprintf("no other agent's home is here (looked for %s)", world_names())
		}
		return
	}
	sources = make([]Source, 1)
	sources[0] = one
	return
}

@(private)
counts :: proc(plan: ^Plan) -> (n: [Status]int) {
	for item in plan.items {
		n[item.status] += 1
	}
	return
}

// How many alike a report shows on a screen before it counts the rest.
@(private)
SHOWN_ALIKE :: 8

// text is the report: a line to an item. No line holds a key. Unless it is to
// be whole, many alike are cut short.
@(private)
text :: proc(plan: ^Plan, whole: bool) -> string {
	STATUS := [Status]string {
		.Import   = "imported" if plan.applied else "would import",
		.Skipped  = "skipped",
		.Conflict = "conflict",
		.Error    = "error",
	}
	b := strings.builder_make()
	names := make([dynamic]string)
	for source in plan.sources {
		append(&names, source.label)
	}
	fmt.sbprintfln(&b, "from %s", strings.join(names[:], ", "))
	Alike :: struct {
		kind, world: string,
		status:      Status,
	}
	total, given: map[Alike]int
	for item in plan.items {
		total[{item.kind, item.world, item.status}] += 1
	}
	for item in plan.items {
		alike := Alike{item.kind, item.world, item.status}
		given[alike] += 1
		if !whole && given[alike] > SHOWN_ALIKE && total[alike] > SHOWN_ALIKE + 1 {
			if given[alike] == total[alike] {
				fmt.sbprintfln(&b, "  [%s] %s %s: %d more", item.kind, STATUS[item.status], shown(item.world), total[alike] - SHOWN_ALIKE)
			}
			continue
		}
		fmt.sbprintf(&b, "  [%s] %s %s", item.kind, STATUS[item.status], shown(item.world))
		if item.from != "" {
			fmt.sbprintf(&b, " %s", item.from)
		}
		if item.to != "" {
			fmt.sbprintf(&b, " → %s", item.to)
		}
		fmt.sbprintfln(&b, " — %s", item.why)
	}
	for source in plan.sources {
		for note in source.notes {
			fmt.sbprintfln(&b, "  [note] %s: %s", source.label, note)
		}
	}
	n := counts(plan)
	fmt.sbprintfln(&b, "%d %s, %d skipped, %d in conflict, %d failed", n[.Import], "imported" if plan.applied else "to import", n[.Skipped], n[.Conflict], n[.Error])
	return strings.to_string(b)
}
