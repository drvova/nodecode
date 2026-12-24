package adopt

import "../history"
import "../home"
import "../knowledge"
import "../profiles"
import "../store"
import "../vcs"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

// The pieces, in the order they are planned and land in: a key before the
// default model that needs it.
@(private)
KINDS := []string{"providers", "instructions", "memory", "skills", "mcp", "channels", "cron", "profiles", "sessions"}

// What a repository may bring.
@(private)
REPOSITORY_KINDS := []string{"skills"}

@(private)
Status :: enum {
	Import,
	Skipped,
	Conflict,
	Error,
}

@(private)
Item :: struct {
	kind:             string,
	status:           Status,
	// Whose it is, where it is read from and where it goes.
	world, from, to:  string,
	why:              string,
	landing:          Landing,
}

// Landing is what an item does when the plan is applied.
@(private)
Landing :: union {
	Key,
	Endpoint,
	Default,
	Section,
	Keep,
	Link,
	Profile,
	^Conversation,
}

@(private)
Key :: struct {
	id, key: string,
}

@(private)
Endpoint :: struct {
	id, sdk, base: string,
	models:        []string,
}

@(private)
Default :: struct {
	provider, model, effort: string,
}

@(private)
Section :: struct {
	heading, body: string,
}

@(private)
Keep :: struct {
	path, text, name: string,
	at:               time.Time,
	hot:              bool,
}

@(private)
Link :: struct {
	path, folder: string,
}

@(private)
Profile :: struct {
	name: string,
}

@(private)
Plan :: struct {
	h:         home.Home,
	overwrite: bool,
	only:      []string,
	sources:   []Source,
	items:     [dynamic]Item,
	applied:   bool,
	log:       ^store.Store,
	// When it was made, in seconds since 1970.
	now:       f64,
}

@(private)
wants :: proc(plan: ^Plan, kind: string) -> bool {
	return len(plan.only) == 0 || slice.contains(plan.only, kind)
}

@(private)
add :: proc(plan: ^Plan, kind: string, status: Status, origin: Origin, to, why: string, landing: Landing = nil) {
	append(&plan.items, Item{kind, status, origin.world, origin.at, to, why, landing if status == .Import else nil})
}

// make_plan reads the sources and says what would become of each piece.
// Nothing is written.
@(private)
make_plan :: proc(plan: ^Plan) -> (problem: string) {
	prose := wants(plan, "instructions") || wants(plan, "memory") || wants(plan, "skills")
	budget := wire.integer(plan.h.config, "import", "session_budget") or_else SESSION_BUDGET
	for &source in plan.sources {
		read_source(&source, prose)
		if wants(plan, "providers") {
			read_tally(&source, plan.now)
		}
		if wants(plan, "sessions") && !source.repository {
			read_conversations(&source, budget)
		}
	}
	for kind in KINDS {
		if !wants(plan, kind) {
			continue
		}
		switch kind {
		case "providers":
			plan_providers(plan)
		case "instructions":
			plan_rules(plan)
		case "memory":
			plan_memories(plan)
		case "skills":
			plan_skills(plan)
		case "mcp":
			tell(plan, kind, "server", "nodecode-odin runs no MCP servers", proc(source: ^Source) -> []Named {return source.servers[:]})
		case "channels":
			tell(plan, kind, "bot", "a bot answers for one program at a time; once that one has stopped, nodecode-odin gateway setup telegram, discord or slack", proc(source: ^Source) -> []Named {return source.bots[:]})
		case "cron":
			tell(plan, kind, "job", "nodecode-odin has no schedule: a cell's work can run on a timer", proc(source: ^Source) -> []Named {return source.jobs[:]})
		case "profiles":
			plan_profiles(plan)
		case "sessions":
			problem = plan_conversations(plan)
		}
	}
	return
}

// tell names what a source has that nothing here could run.
@(private)
tell :: proc(plan: ^Plan, kind, noun, why: string, of: proc(source: ^Source) -> []Named) {
	for &source in plan.sources {
		names := make([dynamic]string)
		at := ""
		for one in of(&source) {
			if !slice.contains(names[:], one.id) {
				append(&names, one.id)
				at = one.at if at == "" else at
			}
		}
		if len(names) > 0 {
			slice.sort(names[:])
			add(plan, kind, .Skipped, {source.name, at}, "", fmt.aprintf("%s: %s", counted(len(names), noun, names[:]), why))
		}
	}
}

@(private)
counted :: proc(count: int, noun: string, names: []string) -> string {
	return fmt.aprintf("%d %s%s, %s", count, noun, "" if count == 1 else "s", strings.join(names, ", "))
}

// key_here is the key this home has of a provider's, wherever it is kept.
@(private)
key_here :: proc(plan: ^Plan, id: string) -> string {
	if key := wire.str(plan.h.auth, "api_keys", id, "key"); key != "" {
		return key
	}
	if key := wire.str(plan.h.config, "providers", id, "api_key"); key != "" {
		return key
	}
	data, _ := os.read_entire_file(home.path(plan.h, fmt.tprintf("secrets/providers.%s.api_key", id)), context.allocator)
	return strings.trim_space(string(data))
}

@(private)
has_key :: proc(plan: ^Plan, id: string) -> bool {
	return key_here(plan, id) != ""
}

@(private)
is_reached :: proc(plan: ^Plan, id: string) -> bool {
	return has_key(plan, id) || wire.is_object(plan.h.config, "providers", id)
}

@(private)
all_reached :: proc(plan: ^Plan) -> []Reached {
	all := make([dynamic]Reached)
	for source in plan.sources {
		append(&all, ..source.reached[:])
	}
	return all[:]
}

// joined is one entry to a provider, the first source to name it ahead: the
// parts of one that its home keeps apart, an endpoint here and its key there,
// put together.
@(private)
joined :: proc(plan: ^Plan) -> []Reached {
	all := all_reached(plan)
	spent := make([]bool, len(all))
	for &one in all {
		if one.key != "" || one.key_env == "" {
			continue
		}
		at := -1
		for other, i in all {
			// Of its own home, if that has it.
			if other.variable == one.key_env && other.key != "" && (at < 0 || (all[at].world != one.world && other.world == one.world)) {
				at = i
			}
		}
		if at < 0 {
			if said := os.get_env(one.key_env, context.allocator); looks_secret(said) {
				one.key = said
			}
			continue
		}
		one.key = all[at].key
		if all[at].id != one.id {
			// It is that endpoint's, whatever provider the variable's name says.
			spent[at] = true
			one.origin.at = fmt.aprintf("%s, %s", one.at, all[at].at)
		}
	}
	merged := make([dynamic]Reached)
	next: for one, i in all {
		if spent[i] {
			continue
		}
		for &held in merged {
			if held.id != one.id {
				continue
			}
			if held.base == "" && one.base != "" {
				// The protocol goes with the endpoint.
				held.base, held.sdk = one.base, one.sdk
			}
			held.key = held.key if held.key != "" else one.key
			held.sdk = held.sdk if held.sdk != "" else one.sdk
			held.key_env = held.key_env if held.key_env != "" else one.key_env
			held.variable = held.variable if held.variable != "" else one.variable
			held.models = held.models if len(held.models) > 0 else one.models
			if !strings.contains(held.at, one.at) {
				held.origin.at = fmt.aprintf("%s, %s", held.at, one.at)
			}
			continue next
		}
		append(&merged, one)
	}
	return merged[:]
}

// is_own says whether an address is the one a provider has anyway.
@(private)
is_own :: proc(id, base: string) -> bool {
	own := home.plain_address(home.address_of(id))
	return own != "" && (own == home.plain_address(base) || strings.has_prefix(own, fmt.tprintf("%s/", home.plain_address(base))))
}

// domain_of is the word an address is known by, `acme` of https://api.acme.ai/v1.
@(private)
domain_of :: proc(url: string) -> string {
	host, _, _ := strings.partition(strings.to_lower(host_of(url)), ":")
	parts := strings.split(host, ".")
	return parts[len(parts) - 2] if len(parts) > 1 && strings.trim_left(host, "0123456789.") != "" else ""
}

@(private)
plan_providers :: proc(plan: ^Plan) {
	landed := make([dynamic]string)
	all := joined(plan)
	for one in all {
		one := one
		entry := fmt.aprintf("providers.%s", one.id)
		if one.key == "" && one.base == "" {
			add(plan, "providers", .Skipped, one.origin, entry, fmt.aprintf("its key is read from %s, which is not set here", one.key_env))
			continue
		}
		how := ""
		if one.key != "" && one.base == "" && one.sdk == "" && !home.is_sold(one.id) {
			// A key alone, that the catalog does not know: the endpoint another home
			// reaches on the domain its name says, when there is but one.
			word, _, _ := strings.partition(strings.to_lower(one.variable if one.variable != "" else one.id), "_")
			word, _, _ = strings.partition(word, "-")
			dialer: Reached
			several := false
			for other in all {
				if other.base != "" && other.sdk != "" && domain_of(other.base) == word {
					several ||= dialer.base != "" && (home.plain_address(dialer.base) != home.plain_address(other.base) || dialer.sdk != other.sdk)
					dialer = other
				}
			}
			if dialer.base != "" && !several {
				one.base, one.sdk = dialer.base, dialer.sdk
				how = fmt.aprintf(", at %s, where %s's %s is", one.base, label_of(dialer.world), dialer.id)
			}
		}
		known := home.protocol_of(one.id)
		if is_own(one.id, one.base) {
			one.base = ""
		}
		configured := wire.is_object(plan.h.config, "providers", one.id)
		usable := known != "" || (one.sdk != "" && one.base != "") || configured
		switch {
		case one.base == "" && known != "" && (one.sdk == "" || one.sdk == known):
			// The catalog says it all.
		case one.base == "":
			if !configured && known == "" {
				add(plan, "providers", .Skipped, one.origin, entry, "no endpoint is known for it that this build can speak to: set its base_url and sdk to use the key")
			}
		case configured && home.plain_address(wire.str(plan.h.config, "providers", one.id, "base_url")) == home.plain_address(one.base):
			add(plan, "providers", .Skipped, one.origin, entry, "it is set here already")
		case configured && !plan.overwrite:
			add(plan, "providers", .Conflict, one.origin, entry, "it is set here already; --overwrite replaces its members")
		case:
			why := fmt.aprintf("%s%s%s", one.sdk, how, fmt.tprintf(", %d model%s", len(one.models), "" if len(one.models) == 1 else "s") if len(one.models) > 0 else "")
			add(plan, "providers", .Import, one.origin, entry, why, Endpoint{one.id, one.sdk, one.base, one.models})
		}
		if one.key == "" {
			continue
		}
		if usable {
			append(&landed, one.id)
		}
		to := fmt.aprintf("auth.json api_keys.%s", one.id)
		if had := key_here(plan, one.id); had == one.key {
			add(plan, "providers", .Skipped, one.origin, to, "it is here already")
		} else if had != "" && !plan.overwrite {
			add(plan, "providers", .Conflict, one.origin, to, "there is a key for it already; --overwrite replaces it")
		} else {
			add(plan, "providers", .Import, one.origin, to, "its key", Key{one.id, one.key})
		}
	}
	told := make([dynamic]string)
	for source in plan.sources {
		for grant in source.grants {
			if one := fmt.aprintf("%s %s", grant.world, grant.id); !slice.contains(told[:], one) {
				append(&told, one)
				add(plan, "providers", .Skipped, grant.origin, "", fmt.aprintf("a sign-in of %s's own%s, which only it may use; here that takes a key", label_of(grant.world), fmt.tprintf(" to %s", grant.id) if grant.id != "" else ""))
			}
		}
	}
	plan_default(plan, landed[:])
}

@(private)
is_signed :: proc(plan: ^Plan, world: string) -> bool {
	for source in plan.sources {
		if source.name == world {
			return len(source.grants) > 0
		}
	}
	return false
}

// sold_as is what a provider sells a model under, by the catalog or by the list
// its home gave.
@(private)
sold_as :: proc(plan: ^Plan, id, model: string) -> string {
	if name := home.served_as(id, model); name != "" {
		return name
	}
	for one in all_reached(plan) {
		if one.id != id {
			continue
		}
		for listed in one.models {
			if home.bare_model(listed) == home.bare_model(model) {
				return listed
			}
		}
	}
	return ""
}

// ran_here is the models that ran on a key this home has or gets, the most used
// first. One that ran on a sign-in is left out: what a subscription paid for
// must not come to be billed to a key.
@(private)
ran_here :: proc(plan: ^Plan, landed: []string) -> []Pick {
	picks := make([dynamic]Pick)
	for source in plan.sources {
		next: for ran in source.ran {
			if ran.provider == "" && is_signed(plan, source.name) {
				continue
			}
			id := ""
			for one in source.reached {
				if one.id == ran.provider || one.claimed == ran.provider && ran.provider != "" || ran.provider == "" && sold_as(plan, one.id, ran.model) != "" {
					if id != "" && id != one.id {
						// On which of them is not known.
						continue next
					}
					id = one.id
				}
			}
			if id == "" || !(slice.contains(landed, id) || has_key(plan, id)) {
				continue
			}
			model := sold_as(plan, id, ran.model)
			model = model if model != "" else ran.model
			for &held in picks {
				if held.provider == id && held.model == model {
					held.ran.score += ran.score
					held.ran.tokens += ran.tokens
					held.ran.days += ran.days
					held.ran.last = max(held.ran.last, ran.last)
					held.ran.effort = held.ran.effort if held.ran.effort != "" else ran.effort
					held.ran.worlds = slice.concatenate([][]string{held.ran.worlds, ran.worlds})
					continue next
				}
			}
			append(&picks, Pick{origin = ran.origin, provider = id, model = model, ran = new_clone(ran)})
		}
	}
	slice.stable_sort_by(picks[:], proc(a, b: Pick) -> bool {return a.ran.score > b.ran.score})
	return picks[:]
}

// set_picks is the models the homes are set to, each on the provider it lands
// on, those nearest the top of a file first.
@(private)
set_picks :: proc(plan: ^Plan, landed: []string) -> []Pick {
	picks := make([dynamic]Pick)
	for source in plan.sources {
		for pick in source.picks {
			pick := pick
			moved := make([dynamic]string)
			for one in source.reached {
				if one.claimed != "" && one.claimed == pick.provider && !slice.contains(moved[:], one.id) {
					append(&moved, one.id)
				}
			}
			if len(moved) == 1 {
				pick.provider = moved[0]
			}
			if pick.provider == "" {
				sellers := make([dynamic]string)
				sold := ""
				for id in landed {
					if name := sold_as(plan, id, pick.model); name != "" {
						append(&sellers, id)
						sold = name
					}
				}
				pick.sellers = sellers[:]
				if len(sellers) == 1 {
					pick.provider, pick.written, pick.model = sellers[0], pick.model, sold
				}
			}
			append(&picks, pick)
		}
	}
	slice.stable_sort_by(picks[:], proc(a, b: Pick) -> bool {return a.depth < b.depth})
	return picks[:]
}

@(private)
DEFAULT :: "general.default_model"

@(private)
plan_default :: proc(plan: ^Plan, landed: []string) {
	ran, set := ran_here(plan, landed), set_picks(plan, landed)
	chosen: Pick
	switch {
	case len(ran) > 0:
		chosen = ran[0]
	case:
		for pick in set {
			if chosen.provider == "" && pick.provider != "" && slice.contains(landed, pick.provider) {
				chosen = pick
			}
		}
		for pick in set {
			if chosen.provider == "" && pick.provider != "" && is_reached(plan, pick.provider) {
				chosen = pick
			}
		}
	}
	if chosen.provider == "" {
		if len(set) > 0 {
			why := fmt.aprintf("%s is on %s, which no key here reaches", set[0].model, set[0].provider)
			if set[0].provider == "" {
				why = fmt.aprintf("nothing says whose %s is%s: /models picks one", set[0].model, fmt.tprintf(", and %s each sell it", strings.join(set[0].sellers, " and ")) if len(set[0].sellers) > 1 else ", and no key that comes over reaches it")
			}
			add(plan, "providers", .Skipped, set[0].origin, DEFAULT, why)
		}
		return
	}
	if set_here := wire.at(plan.h.config, "general", "default_model"); wire.str(set_here, "model") == chosen.model && wire.str(set_here, "provider") == chosen.provider {
		add(plan, "providers", .Skipped, chosen.origin, DEFAULT, "it is set to that already")
		return
	} else if wire.str(set_here, "model") != "" && !plan.overwrite {
		add(plan, "providers", .Conflict, chosen.origin, DEFAULT, fmt.aprintf("one is set already; --overwrite makes it %s on %s", chosen.model, chosen.provider))
		return
	}
	why, effort := fmt.aprintf("%s on %s", chosen.model, chosen.provider), ""
	if chosen.written != "" && chosen.written != chosen.model {
		why = fmt.aprintf("%s, for %s's %s", why, label_of(chosen.world), chosen.written)
	}
	if chosen.ran != nil {
		effort = chosen.ran.effort
		why = fmt.aprintf("%s, which %s ran most lately: %s tokens over %d day%s", why, labels(chosen.ran.worlds), amount(chosen.ran.tokens), chosen.ran.days, "" if chosen.ran.days == 1 else "s")
	}
	add(plan, "providers", .Import, chosen.origin, DEFAULT, why, Default{chosen.provider, chosen.model, effort})
	if chosen.ran != nil {
		passed_over(plan, landed, chosen)
	}
}

@(private)
labels :: proc(worlds: []string) -> string {
	names := make([dynamic]string)
	for world in worlds {
		if label := label_of(world); !slice.contains(names[:], label) {
			append(&names, label)
		}
	}
	return strings.join(names[:], " and ")
}

// passed_over says so when another model ran more, on what does not come over.
@(private)
passed_over :: proc(plan: ^Plan, landed: []string, chosen: Pick) {
	totals := make([dynamic]Ran)
	for source in plan.sources {
		next: for ran in source.ran {
			for &held in totals {
				if home.bare_model(held.model) == home.bare_model(ran.model) {
					held.score += ran.score
					held.tokens += ran.tokens
					held.worlds = slice.concatenate([][]string{held.worlds, ran.worlds})
					continue next
				}
			}
			append(&totals, ran)
		}
	}
	slice.sort_by(totals[:], most_run)
	if len(totals) == 0 || home.bare_model(totals[0].model) == home.bare_model(chosen.model) {
		return
	}
	routes := make([dynamic]string)
	for id in landed {
		if name := sold_as(plan, id, totals[0].model); name != "" {
			append(&routes, fmt.aprintf("%s/%s", id, name))
		}
	}
	add(plan, "providers", .Skipped, totals[0].origin, DEFAULT, fmt.aprintf("%s ran more in %s, but not on a key that comes over; %s", totals[0].model, labels(totals[0].worlds),
		fmt.tprintf("/models %s has it here, billed by the token", routes[0]) if len(routes) > 0 else "no key here reaches it"))
}

// The most a rules file may be. The Lisp build, whose file it is too, reads none of a longer one.
@(private)
MOST_RULES :: 64 * 1024

// is_heading says whether a line begins a section that an import wrote.
@(private)
is_heading :: proc(line: string) -> bool {
	if !strings.has_prefix(line, "## ") {
		return false
	}
	name, dash, file := strings.partition(line[3:], " — ")
	return dash != "" && file != "" && (world_named(name) != nil || name[0] == '~' || name[0] == '/')
}

// sections is a rules file in parts: what the person wrote ahead of the first
// heading, which has none, and each section after it.
@(private)
sections :: proc(text: string) -> []Section {
	parts := make([dynamic]Section)
	heading := ""
	b := strings.builder_make()
	settle :: proc(parts: ^[dynamic]Section, heading: string, b: ^strings.Builder) {
		if body := strings.trim(strings.to_string(b^), "\r\n"); body != "" || heading != "" {
			append(parts, Section{heading, body})
		}
		b^ = strings.builder_make()
	}
	rest := text
	for line in strings.split_lines_iterator(&rest) {
		if is_heading(line) {
			settle(&parts, heading, &b)
			heading = line
			continue
		}
		strings.write_string(&b, line)
		strings.write_byte(&b, '\n')
	}
	settle(&parts, heading, &b)
	return parts[:]
}

// with_section is a rules file's text with a section in its place, or at the end.
@(private)
with_section :: proc(parts: []Section, one: Section) -> string {
	b := strings.builder_make()
	put :: proc(b: ^strings.Builder, part: Section) {
		if strings.builder_len(b^) > 0 {
			strings.write_byte(b, '\n')
		}
		if part.heading != "" {
			fmt.sbprintf(b, "%s\n\n", part.heading)
		}
		fmt.sbprintf(b, "%s\n", part.body)
	}
	placed := false
	for part in parts {
		if part.heading == one.heading {
			put(&b, one)
			placed = true
		} else {
			put(&b, part)
		}
	}
	if !placed {
		put(&b, one)
	}
	return strings.to_string(b)
}

@(private)
rules_file :: proc(plan: ^Plan) -> string {
	data, _ := os.read_entire_file(home.path(plan.h, "AGENTS.md"), context.allocator)
	return string(data)
}

@(private)
plan_rules :: proc(plan: ^Plan) {
	text := rules_file(plan)
	seen := make([dynamic]string)
	for source in plan.sources {
		for rules in source.rules {
			to := shown(home.path(plan.h, "AGENTS.md"))
			if rules.voice {
				add(plan, "instructions", .Skipped, rules.origin, "", "a voice for an agent that chats, which nothing here reads")
				continue
			}
			if slice.contains(seen[:], rules.text) {
				continue
			}
			append(&seen, rules.text)
			one := Section{fmt.aprintf("## %s — %s", shown(rules.world), rules.at), rules.text}
			parts := sections(text)
			had := false
			for part in parts {
				had ||= part.heading == one.heading
			}
			whole := with_section(parts, one)
			switch {
			case strings.contains(text, rules.text):
				add(plan, "instructions", .Skipped, rules.origin, to, "they are in it already")
			case had && !plan.overwrite:
				add(plan, "instructions", .Conflict, rules.origin, to, "it holds others from there; --overwrite replaces that section alone")
			case len(whole) > MOST_RULES:
				add(plan, "instructions", .Skipped, rules.origin, to, fmt.aprintf("with them it would be %d bytes, and %d is the most that is read; shorten them first", len(whole), MOST_RULES))
			case:
				text = whole
				add(plan, "instructions", .Import, rules.origin, to, "rules every session reads", one)
			}
		}
	}
}

// kept_names is what is kept here, each with the file it is in.
@(private)
kept_names :: proc(plan: ^Plan) -> map[string]string {
	names := make(map[string]string)
	for entry in knowledge.read(home.path(plan.h, "odin/memory")) {
		names[entry.name] = entry.path
	}
	files, _ := entries(home.path(plan.h, "odin/layer"))
	for file in files {
		if strings.has_suffix(file, ".odin") {
			names[strings.trim_suffix(file, ".odin")] = "odin/layer"
		}
	}
	// A topic of the manual.
	names["cells"] = ""
	return names
}

@(private)
plan_memories :: proc(plan: ^Plan) {
	kept := kept_names(plan)
	seen := make(map[string]string)
	memory := home.path(plan.h, "odin/memory")
	for source in plan.sources {
		for one in source.memories {
			entry := one.entry
			path, held := kept[entry.name]
			first_from, twice := seen[entry.name]
			// A link leads to a file that is another's.
			ours := strings.has_prefix(path, fmt.tprintf("%s/", memory)) && !strings.has_prefix(path, fmt.tprintf("%s/%s/", memory, knowledge.LINKED_TOPIC))
			switch {
			case entry.name == "":
				add(plan, "memory", .Conflict, one.origin, "", "nothing of its name can be one here")
				continue
			case twice && !one.named:
				// The same text.
				continue
			case twice:
				add(plan, "memory", .Conflict, one.origin, entry.name, fmt.aprintf("one of that name comes from %s", first_from))
				continue
			case held && !ours && !strings.contains(path, fmt.tprintf("/%s/", knowledge.LINKED_TOPIC)):
				add(plan, "memory", .Conflict, one.origin, entry.name, "that is the name of something else here")
				continue
			case held && ours && !plan.overwrite:
				add(plan, "memory", .Skipped, one.origin, entry.name, "it is kept already; --overwrite replaces it")
				continue
			}
			seen[entry.name] = one.at
			if !ours {
				path = fmt.aprintf("%s/%s/%s.md", memory, entry.label, entry.name)
			}
			hot := false
			for other in plan.sources {
				hot ||= slice.contains(other.hot[:], entry.name)
			}
			add(plan, "memory", .Import, one.origin, entry.name, fmt.aprintf("%s: %s", entry.type, clipped(entry.about, 80)), Keep{path, knowledge.text(entry), entry.name, entry.written, hot})
		}
	}
}

// link_name is a folder's as the link to it is named: its path, each other sign a dash.
@(private)
link_name :: proc(folder: string) -> string {
	path := shown(folder)
	if path[0] == '/' {
		parts := pieces(folder)
		path = strings.join(parts[max(0, len(parts) - 2):], "/")
	}
	return slug(path)
}

@(private)
plan_skills :: proc(plan: ^Plan) {
	Library :: struct {
		origin: Origin,
		folder: string,
		names:  [dynamic]string,
		// Those that something kept here stands ahead of.
		behind: [dynamic]string,
	}
	kept := kept_names(plan)
	linked_under := fmt.aprintf("%s/%s/", home.path(plan.h, "odin/memory"), knowledge.LINKED_TOPIC)
	libraries := make([dynamic]Library)
	seen := make(map[string]string)
	for source in plan.sources {
		next: for skill in source.skills {
			if !skill.readable {
				add(plan, "skills", .Skipped, skill.origin, "", "its frontmatter gives it no name, so nothing would find it")
				continue
			}
			whole := strings.clone(home.resolved(skill.folder))
			folder := whole[:strings.last_index_byte(whole, '/')]
			for root in source.roots {
				if strings.clone(home.resolved(root)) == whole {
					// A home read at one skill's own path.
					folder = whole
				}
			}
			at := -1
			for library, i in libraries {
				at = i if library.folder == folder else at
			}
			if at < 0 {
				append(&libraries, Library{origin = {skill.world, shown(folder)}, folder = folder})
				at = len(libraries) - 1
			}
			library := &libraries[at]
			if slice.contains(library.names[:], skill.name) {
				continue
			}
			append(&library.names, skill.name)
			path, held := kept[skill.name]
			if from, twice := seen[skill.name]; (held && !strings.has_prefix(path, linked_under)) || (twice && from != folder) {
				append(&library.behind, skill.name)
			}
			seen[skill.name] = folder
		}
	}
	for library in libraries {
		link := Link{fmt.aprintf("%s%s", linked_under, link_name(library.folder)), library.folder}
		to := shown(link.path)
		why := fmt.aprintf("%s, read where %s", counted(len(library.names), "skill", library.names[:]), "it is" if len(library.names) == 1 else "they are")
		if len(library.behind) > 0 {
			why = fmt.aprintf("%s; ahead of %s stands another here", why, strings.join(library.behind[:], ", "))
		}
		target, is_link := os.read_link(link.path, context.allocator)
		switch {
		case is_link == nil && strings.clone(home.resolved(link.path)) == library.folder:
			add(plan, "skills", .Skipped, library.origin, to, "linked already")
		case is_link == nil && !plan.overwrite:
			add(plan, "skills", .Conflict, library.origin, to, fmt.aprintf("a link of that name leads to %s; --overwrite moves it", shown(target)))
		case is_link != nil && os.exists(link.path):
			add(plan, "skills", .Conflict, library.origin, to, "a folder of that name is there")
		case:
			add(plan, "skills", .Import, library.origin, to, why, link)
		}
	}
}

// plan_profiles makes a home for each profile of another's. What is in it comes
// over by an import of its own, since a plan is for one home.
@(private)
plan_profiles :: proc(plan: ^Plan) {
	for source in plan.sources {
		if source.world == nil {
			continue
		}
		for root in source.roots {
			_, folders := entries(fmt.tprintf("%s/profiles", root))
			for name in folders {
				if name[0] == '.' {
					continue
				}
				origin := Origin{source.name, fmt.aprintf("profiles/%s", name)}
				then := fmt.aprintf("nodecode-odin -p %s import %s --source %s/profiles/%s", name, source.name, shown(root), name)
				switch {
				case !home.is_profile(name):
					add(plan, "profiles", .Conflict, origin, "", "a profile here is named in small letters, digits, - and _")
				case os.exists(home.root_of(name)):
					add(plan, "profiles", .Skipped, origin, shown(home.root_of(name)), fmt.aprintf("there is one of that name; `%s` brings what this holds", then))
				case:
					add(plan, "profiles", .Import, origin, shown(home.root_of(name)), fmt.aprintf("an empty home; `%s` then fills it", then), Profile{name})
				}
			}
		}
	}
}

@(private)
plan_conversations :: proc(plan: ^Plan) -> (problem: string) {
	log := home.path(plan.h, "odin/history.db")
	if os.exists(log) {
		if plan.log, problem = store.open(log); problem != "" {
			return
		}
	}
	seen := make([dynamic]string)
	for &source in plan.sources {
		for &talk in source.conversations {
			held := false
			if plan.log != nil {
				if held, problem = history.known(plan.log, talk.id); problem != "" {
					return
				}
			}
			switch {
			case held:
				add(plan, "sessions", .Skipped, talk.origin, talk.id, "it is here already")
				continue
			case slice.contains(seen[:], talk.id):
				// One gone on with is in both files, whole in the newer.
				add(plan, "sessions", .Skipped, talk.origin, talk.id, "a newer file has it")
				continue
			}
			append(&seen, talk.id)
			title := talk.title if talk.title != "" else talk.exchanges[0].prompt
			why := fmt.aprintf("%s, %d turn%s: %s", talk.exchanges[0].asked[:min(10, len(talk.exchanges[0].asked))], len(talk.exchanges), "" if len(talk.exchanges) == 1 else "s", clipped(title, 60))
			if talk.dropped > 0 {
				why = fmt.aprintf("%s (%d never answered, left out)", why, talk.dropped)
			}
			if !os.is_directory(talk.folder) {
				// A session opens in its folder or not at all.
				if talk.folder != "" {
					why = fmt.aprintf("%s; %s is gone, so it opens in ~", why, talk.folder)
				}
				talk.folder = os.get_env("HOME", context.allocator)
			}
			add(plan, "sessions", .Import, talk.origin, talk.id, why, &talk)
		}
	}
	return
}

// apply lands every item. One that cannot is an error of its own, and the next
// goes on.
@(private)
apply :: proc(plan: ^Plan) {
	kept := false
	for &item in plan.items {
		if item.status != .Import {
			continue
		}
		if problem := land(plan, item); problem != "" {
			item.status, item.why = .Error, problem
			continue
		}
		kept ||= item.kind == "memory" || item.kind == "skills"
	}
	if kept {
		if warning := vcs.commit(home.path(plan.h, "odin/memory"), "import"); warning != "" {
			append(&plan.sources[0].notes, warning)
		}
	}
	plan.applied = true
}

@(private)
land :: proc(plan: ^Plan, item: Item) -> (problem: string) {
	h := plan.h
	switch it in item.landing {
	case Key:
		return home.save(h, home.AUTH, {{"api_keys", it.id, "key"}, home.quoted(it.key)})
	case Endpoint:
		changes := make([dynamic]home.Change)
		append(&changes, home.Change{{"providers", it.id, "sdk"}, home.quoted(it.sdk)}, home.Change{{"providers", it.id, "base_url"}, home.quoted(it.base)})
		if len(it.models) > 0 {
			b := strings.builder_make()
			strings.write_byte(&b, '[')
			for model in it.models {
				wire.comma(&b)
				strings.write_byte(&b, '{')
				wire.str_member(&b, "id", model)
				strings.write_byte(&b, '}')
			}
			strings.write_byte(&b, ']')
			append(&changes, home.Change{{"providers", it.id, "models"}, strings.to_string(b)})
		}
		return home.save(h, home.CONFIG, ..changes[:])
	case Default:
		// As the settings now are, with the keys above in them.
		if h, problem = home.open(h.root); problem != "" {
			return
		}
		p: home.Provider
		if p, problem = home.described(h, it.provider, it.model); problem != "" {
			return
		}
		if problem = home.choose_default(h, it.provider, it.model); problem == "" && it.effort != "" && home.fitting(p, it.effort) == it.effort {
			problem = home.save(h, home.CONFIG, {{"general", "default_model", "effort"}, home.quoted(it.effort)})
		}
		return
	case Section:
		return home.write_private(home.path(h, "AGENTS.md"), with_section(sections(rules_file(plan)), it))
	case Keep:
		if problem = home.write_private(it.path, it.text); problem == "" {
			ledger := home.path(h, "odin/usage.jsonl")
			knowledge.note_use(ledger, "keep", "", it.name, at = it.at)
			if it.hot {
				// Its home's index had it in view, so this one's begins with it.
				knowledge.note_use(ledger, "view", "", it.name)
			}
		}
		return
	case Link:
		if err := os.make_directory_all(it.path[:strings.last_index_byte(it.path, '/')]); err != nil && !os.exists(it.path[:strings.last_index_byte(it.path, '/')]) {
			return fmt.aprintf("its folder cannot be made: %v", err)
		}
		os.remove(it.path)
		if err := os.symlink(it.folder, it.path); err != nil {
			return fmt.aprintf("it cannot be linked: %v", err)
		}
		return
	case Profile:
		said, code := profiles.command(h.root, {"create", it.name, "--blank"}, nil)
		return said if code != 0 else ""
	case ^Conversation:
		if plan.log == nil {
			if err := os.make_directory_all(home.path(h, "odin")); err != nil && !os.is_directory(home.path(h, "odin")) {
				return fmt.aprintf("%s cannot be made: %v", home.path(h, "odin"), err)
			}
			if plan.log, problem = store.open(home.path(h, "odin/history.db")); problem != "" {
				return
			}
		}
		return history.adopt(plan.log, it.id, it.folder, it.title, it.exchanges)
	}
	return
}
