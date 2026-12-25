package gateway

import "../adopt"
import "../channel"
import "../home"
import "../knowledge"
import "../link"
import "../organism"
import "../release"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"

// The settings of config.jsonc that a page can show and change one at a time:
// nodecode's own, and what the cells describe in their cell.json. The lists of
// providers and models stay with who edits the file.

@(private)
Setting_Type :: enum {
	text,
	toggle,
	choice,
	number,
	list,
	// Never told: only whether there is one.
	secret,
	// PROVIDER/MODEL.
	model,
	// An object, or a list of other things than words: for the file alone.
	file,
}

@(private)
Setting :: struct {
	// Its place in the config, joined by dots.
	id, label, doc: string,
	type:           Setting_Type,
	options:        []string,
	least:          int,
	// What its number counts.
	unit:           string,
	usual, value:   string,
	set:            bool,
	// Who may talk, a secret, a model: not among what a reset gives back.
	kept:           bool,
	// What a cell's cell.json says of it; nil for nodecode's own.
	schema:         wire.Value,
}

@(private)
Section :: struct {
	key, label, group, guide: string,
	settings:                 []Setting,
	// Empty for nodecode's own.
	cell:                     string,
	channel, on:              bool,
}

@(private)
own_sections :: proc() -> []Section {
	context.allocator = context.temp_allocator
	number :: proc(id, label, doc: string, usual: int, least := 1, unit := "") -> Setting {
		return {id = id, label = label, doc = doc, type = .number, usual = fmt.tprint(usual), least = least, unit = unit}
	}
	sections := [?]Section {
		{key = "general", label = "General", guide = "How the terminal looks, and what nodecode does by itself.", settings = slice.clone([]Setting{
			{id = "general.diff_colors", label = "Diff colours", type = .choice, options = slice.clone([]string{"standard", "blue_orange"}), usual = "standard", doc = "What was added and removed in the theme's green and red, or in blue and orange, which nearly every eye tells apart. The + and − stay."},
			{id = "general.diff_layout", label = "Diff layout", type = .choice, options = slice.clone([]string{"auto", "stacked", "side_by_side"}), usual = "auto", doc = "What a file was beside what it is, or both in one column. Automatic has them side by side where the window is wide enough; s in /review switches too."},
			{id = "general.hide_secrets", label = "Hide secrets", type = .toggle, usual = "true", doc = "What a call answers reaches the model without the keys and tokens that can be told for one. It is no wall: what is encoded or in a picture gets past."},
			{id = "general.stay_awake", label = "Stay awake", type = .toggle, usual = "true", doc = "While a turn runs, the system does not fall asleep by itself. The screen may, and closing the lid still ends it."},
		})},
		{key = "models", label = "Models", guide = "The model every new session starts on, and the one that does the small work beside it.", settings = slice.clone([]Setting{
			{id = "general.default_model", label = "Default model", type = .model, kept = true, doc = "The model every new session starts on; /models picks this session's own as well."},
			{id = "general.default_model.effort", label = "Default effort", type = .choice, kept = true, doc = "How hard it reasons where nothing else is asked for."},
			{id = "general.auxiliary_model", label = "Side work", type = .model, kept = true, doc = "Naming a session runs on this model. Without one it is the session's own."},
			{id = "general.auxiliary_model.effort", label = "Side work's effort", type = .choice, kept = true, doc = "How hard that one reasons."},
		})},
		{key = "index", label = "Memory", group = "Agent", guide = "The index section at the head of every conversation lists the definitions the organism keeps -- memories, skills, the layer's -- ranked by use.", settings = slice.clone([]Setting{
			number("index.hot_budget", "Index size", "characters of the index below its first line: all described when they fit, else half for descriptions, the rest names; a small budget leaves names only", knowledge.HOT_BUDGET, knowledge.LEAST_BUDGET),
			number("index.stale_days", "Inactive after", "a skill or a definition unused this long is left out of the index; it is kept, and found by a search", knowledge.STALE_DAYS, unit = "days"),
		})},
		{key = "limits", label = "Limits", group = "Agent", guide = "What may be spent, at the prices /usage goes by. Before each request nodecode adds up what was; at the limit the turn ends and says so. A model whose price is not known counts for nothing.", settings = slice.clone([]Setting{
			{id = "limits.session_dollars", label = "A session may spend", type = .number, least = 1, unit = "dollars", kept = true, doc = "its forks' share included; without a number there is no limit"},
			{id = "limits.day_dollars", label = "A day may spend", type = .number, least = 1, unit = "dollars", kept = true, doc = "every session of this home since midnight; without a number there is no limit"},
			{id = "limits.wait_for_reset", label = "Wait for a provider's limit", type = .toggle, usual = "false", doc = "When a provider says until when its limit is reached, and no model of the failover chain is left, the turn waits for that, a day at most. It can hold a session for hours; Esc ends it."},
		})},
		{key = "workspace", label = "Workspace", group = "System", guide = "What a rewind of the conversation does to the files.", settings = slice.clone([]Setting{
			{id = "workspace.captures", label = "Copy files each turn", type = .toggle, usual = "true", doc = "A copy of the folder at every turn is what /undo and /tree put the files back from. It holds for sessions opened from then on."},
		})},
		{key = "update", label = "Updates", group = "System", guide = "Where newer releases of nodecode come from, and what is done about them.", settings = slice.clone([]Setting{
			{id = "update.mode", label = "When there is one", type = .choice, options = slice.clone([]string{"auto", "ask", "off"}), usual = "auto", doc = "auto installs it for what starts next, ask only says so, off never looks"},
			number("update.check_minutes", "Check for updates every", "how often the release host is asked", release.CHECK_MINUTES, unit = "min"),
			{id = "update.channel", label = "Channel", type = .text, usual = "stable", doc = "which line of releases this install follows"},
			{id = "update.url", label = "Release host", type = .text, kept = true, doc = "https://… or a folder as file:///…; without one, where this install came from"},
		})},
		{key = "notify", label = "Notifications", group = "System", guide = "A desktop notice when a turn ends or a question waits. A turn that you stop sends none.", settings = slice.clone([]Setting{
			{id = "notify.enabled", label = "Desktop notices", type = .toggle, usual = "false", kept = true, doc = "Any setting of this page turns them on, until this turns them off"},
			{id = "notify.scope", label = "For which turns", type = .choice, options = slice.clone([]string{"attached", "all"}), usual = "attached", doc = "attached is those a shell is open on; all has those of chat rooms and schedules too"},
			{id = "notify.command", label = "Command", type = .list, doc = "what shows one, with {title} and {body} filled in; without it notify-send, or a toast on Windows and WSL"},
		})},
		{key = "link", label = "Link", group = "System", guide = "How this machine's page is reached from other browsers.", settings = slice.clone([]Setting{
			{id = "link.relay", label = "Relay", type = .text, usual = link.RELAY, doc = "the address this machine keeps its line to"},
		})},
		{key = "import", label = "Import", group = "System", guide = "What `nodecode-odin import` brings over from other agents.", settings = slice.clone([]Setting{
			number("import.session_budget", "Conversations per import", "the most recent ones of each agent; the next import takes the rest", adopt.SESSION_BUDGET),
		})},
		{key = "fork", label = "Fork", group = "System", guide = "The forks of itself that a session has work beside it.", settings = slice.clone([]Setting{
			number("fork.seconds", "Time a fork has", "how long a fork may call tools; then it answers with what it has", FORK_SECONDS, 30, "s"),
		})},
	}
	return slice.clone(sections[:])
}

// worded is a cell's name, or a setting's, as a label.
@(private)
worded :: proc(name: string) -> string {
	text, _ := strings.replace_all(name, "_", " ", context.temp_allocator)
	return fmt.tprintf("%s%s", strings.to_upper(text[:1], context.temp_allocator), text[1:]) if text != "" else ""
}

@(private)
text_of :: proc(value: wire.Value) -> string {
	if text, is_text := value.(string); is_text {
		return text
	}
	b := strings.builder_make(context.temp_allocator)
	if items := wire.array(value); len(items) > 0 {
		for item, i in items {
			fmt.sbprintf(&b, "%s%s", " " if i > 0 else "", text_of(item))
		}
	} else if value != nil {
		wire.encode(&b, value)
	}
	text := strings.to_string(b)
	return text if text != "[]" else ""
}

// What a cell's number counts, by the end of its name.
@(private)
UNITS := [][2]string{{"_minutes", "min"}, {"_seconds", "sec"}, {"_days", "days"}, {"_mb", "MB"}, {"_ms", "ms"}, {"_tokens", "tokens"}, {"_characters", "characters"}, {"_lines", "lines"}}

@(private)
described_setting :: proc(cell, key: string, schema: wire.Value) -> (s: Setting) {
	s = {id = fmt.tprintf("cells.%s.%s", cell, key), label = worded(key), doc = wire.str(schema, "doc"), schema = schema, usual = text_of(wire.at(schema, "default"))}
	s.kept = wire.at(schema, "required").(bool) or_else false
	for unit in UNITS {
		if strings.has_suffix(key, unit[0]) {
			s.unit = unit[1]
		}
	}
	type := organism.type_of(schema)
	switch {
	case type == "secret":
		s.type, s.kept = .secret, true
	case type == "boolean":
		s.type = .toggle
		s.usual = "false" if s.usual == "" else s.usual
	case len(wire.array(schema, "enum")) > 0:
		s.type = .choice
		options := make([dynamic]string, context.temp_allocator)
		for option in wire.array(schema, "enum") {
			append(&options, text_of(option))
		}
		s.options = options[:]
	case type == "integer", type == "number":
		s.type = .number
		s.least = int(wire.number(schema, "minimum"))
	case type == "array" && organism.type_of(wire.at(schema, "items")) == "string":
		s.type = .list
	case type == "string":
		s.type = .text
	case:
		s.type = .file
	}
	return
}

// sections are all of them as config has them. It is all the temp allocator's.
@(private)
sections :: proc(g: ^Gateway, h: home.Home) -> []Section {
	context.allocator = context.temp_allocator
	all := make([dynamic]Section)
	append(&all, ..own_sections())
	system := 0
	for all[system].group != "System" {
		system += 1
	}
	access, _ := wire.parse(organism.CHANNEL_SETTINGS)
	for c in organism.declared(g.body) {
		settings := make([dynamic]Setting)
		for key in sorted(c.settings) {
			append(&settings, described_setting(c.name, key, wire.at(c.settings, key)))
		}
		if c.channel {
			for key in channel.KEYS {
				s := described_setting(c.name, key, wire.at(access, key))
				s.kept = key == "owner" || strings.has_prefix(key, "allowed_") || key == "ignored_chats"
				append(&settings, s)
			}
		}
		inject_at(&all, system, Section{key = c.name, label = worded(c.name), group = "Channels" if c.channel else "Tools", guide = c.about, settings = settings[:], cell = c.name, channel = c.channel, on = c.on})
		system += 1
	}
	slice.stable_sort_by(all[:], proc(a, b: Section) -> bool {
		place :: proc(group: string) -> int {
			place, _ := slice.linear_search([]string{"", "Agent", "Tools", "Channels", "System"}, group)
			return place
		}
		return place(a.group) < place(b.group)
	})
	for section in all {
		for &s in section.settings {
			look_at(&s, h)
		}
	}
	return all[:]
}

@(private)
sorted :: proc(value: wire.Value) -> []string {
	keys, _ := slice.map_keys(wire.object(value), context.temp_allocator)
	slice.sort(keys)
	return keys
}

@(private)
path_of :: proc(s: Setting) -> []string {
	return strings.split(s.id, ".", context.temp_allocator)
}

// look_at reads what the config has of a setting.
@(private)
look_at :: proc(s: ^Setting, h: home.Home) {
	path := path_of(s^)
	value := wire.at(h.config, ..path)
	#partial switch s.type {
	case .secret:
		parent, key := path[:len(path) - 1], path[len(path) - 1]
		section := wire.at(h.config, ..parent)
		s.set = wire.str(section, fmt.tprintf("%s_file", key)) != "" || wire.str(section, fmt.tprintf("%s_env", key)) != ""
		if variable := wire.str(s.schema, "env"); s.set || variable != "" && os.get_env(variable, context.temp_allocator) != "" {
			s.value = "set"
		}
	case .model:
		provider, model := wire.str(value, "provider"), wire.str(value, "model")
		if s.set = provider != "" && model != ""; s.set {
			s.value = fmt.tprintf("%s/%s", provider, model)
		}
	case .file:
		s.set = value != nil
		s.value = "in config.jsonc" if s.set else ""
	case:
		s.set = value != nil
		if s.id == "notify.enabled" && wire.is_object(h.config, "notify") {
			s.usual = "true"
		}
		s.value = text_of(value) if s.set else s.usual
		if s.type == .choice && s.options == nil {
			// The rungs a model has are its own.
			target := path[:len(path) - 1]
			p, _ := home.described(h, wire.str(wire.at(h.config, ..target), "provider"), wire.str(wire.at(h.config, ..target), "model"))
			if p.id != "" {
				s.options = home.ladder(p)
			}
		}
	}
}

@(private)
list_settings :: proc(g: ^Gateway) -> Answer {
	h, problem := home.open(g.root)
	if problem != "" {
		return rejected("not_done", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "file", home.path(h, home.CONFIG, context.temp_allocator))
	strings.write_string(&b, `,"sections":[`)
	for section in sections(g, h) {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "key", section.key)
		wire.str_member(&b, "label", section.label)
		wire.str_member(&b, "group", section.group)
		wire.str_member(&b, "guide", section.guide)
		strings.write_string(&b, `,"settings":[`)
		for s in section.settings {
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "id", s.id)
			wire.str_member(&b, "label", s.label)
			wire.str_member(&b, "doc", s.doc)
			wire.str_member(&b, "type", fmt.tprint(s.type))
			wire.str_member(&b, "unit", s.unit)
			wire.str_member(&b, "usual", s.usual)
			wire.str_member(&b, "value", s.value)
			wire.raw_member(&b, "least", fmt.tprint(s.least))
			wire.raw_member(&b, "set", "true" if s.set else "false")
			wire.raw_member(&b, "kept", "true" if s.kept else "false")
			strings.write_string(&b, `,"options":[`)
			for option in s.options {
				wire.comma(&b)
				wire.quote(&b, option)
			}
			strings.write_string(&b, "]}")
		}
		strings.write_string(&b, "]}")
	}
	strings.write_byte(&b, ']')
	return accepted("settings", strings.to_string(b))
}

// change_setting gives a setting what a person typed, or with no text its
// default back. What would not be read as meant is refused, not written.
@(private)
change_setting :: proc(g: ^Gateway, id: string, said: wire.Value) -> Answer {
	h, problem := home.open(g.root)
	if problem != "" {
		return rejected("not_done", problem)
	}
	for section in sections(g, h) {
		for s in section.settings {
			if s.id != id {
				continue
			}
			if problem = changed_setting(h, g.root, section, s, strings.trim_space(said.(string) or_else "")); problem != "" {
				return rejected("not_done", problem)
			}
			return settled(g, section)
		}
	}
	return rejected("unknown_setting", fmt.tprintf("there is no setting %s", id))
}

// settled has a channel that runs begin again, for it holds a line that its
// settings opened. Every other cell reads its settings as it uses them.
@(private)
settled :: proc(g: ^Gateway, section: Section) -> Answer {
	if section.channel && section.on {
		if _, problem := organism.cell_on(g.body, section.cell); problem != "" {
			return rejected("not_done", fmt.tprintf("it is saved, and %s does not start with it: %s", section.cell, problem))
		}
	}
	return list_settings(g)
}

@(private)
changed_setting :: proc(h: home.Home, root: string, section: Section, s: Setting, text: string) -> (problem: string) {
	path := path_of(s)
	member :: proc(path: []string, name: string) -> []string {
		longer := slice.concatenate([][]string{path, {name}}, context.temp_allocator)
		return longer
	}
	b := strings.builder_make(context.temp_allocator)
	#partial switch s.type {
	case .file:
		return fmt.tprintf("%s is for the file itself: %s", s.id, home.path(h, home.CONFIG, context.temp_allocator))
	case .secret:
		key := path[len(path) - 1]
		if text == "" {
			return home.save(h, home.CONFIG, {path = {"cells", section.cell, fmt.tprintf("%s_file", key)}}, {path = {"cells", section.cell, fmt.tprintf("%s_env", key)}})
		}
		if strings.contains_any(text, " \t\r\n") {
			return "a secret is one word"
		}
		return keep_secret(h, channel.folder_of(root, context.temp_allocator) if section.channel else fmt.tprintf("%s/odin/secrets", root), section.cell, key, text)
	case .model:
		provider, _, model := strings.partition(text, "/")
		if text == "" {
			return home.save(h, home.CONFIG, {path = path})
		}
		if provider == "" || model == "" {
			return "name it as PROVIDER/MODEL"
		}
		if _, problem = home.described(h, provider, model); problem != "" {
			return
		}
		// How hard the last one was to think says nothing about this one.
		return home.save(h, home.CONFIG, {member(path, "provider"), home.quoted(provider)}, {member(path, "model"), home.quoted(model)}, {path = member(path, "effort")})
	case .toggle:
		if text != "" && text != "true" && text != "false" {
			return fmt.tprintf("%s is true or false", s.id)
		}
		strings.write_string(&b, text)
	case .number:
		if text == "" {
			break
		}
		if n, whole := strconv.parse_int(text, 10); whole {
			if s.schema == nil && n < s.least {
				return fmt.tprintf("%s must be at least %d", s.label, s.least)
			}
			fmt.sbprint(&b, n)
		} else if x, ok := strconv.parse_f64(text); ok && organism.type_of(s.schema) == "number" {
			fmt.sbprint(&b, x)
		} else {
			return "Enter a whole number; nothing was saved."
		}
	case .choice:
		if text != "" && !slice.contains(s.options, text) {
			return fmt.tprintf("%s is one of %s", s.label, strings.join(s.options, ", ", context.temp_allocator))
		}
		fallthrough
	case .text:
		if text != "" {
			wire.quote(&b, text)
		}
	case .list:
		words := strings.fields_proc(text, proc(r: rune) -> bool {return r == ',' || strings.is_space(r)}, context.temp_allocator)
		if len(words) > 0 {
			strings.write_byte(&b, '[')
			for word in words {
				wire.comma(&b)
				wire.quote(&b, word)
			}
			strings.write_byte(&b, ']')
		}
	}
	change := home.Change{path, strings.to_string(b)}
	if s.schema != nil && change.value != "" {
		value, _ := wire.parse(change.value, false, context.temp_allocator)
		if problem = organism.amiss(s.schema, value, s.label); problem != "" {
			return
		}
	}
	if section.channel {
		if problem = shut_out(h, section.cell, change); problem != "" {
			return
		}
	}
	return home.save(h, home.CONFIG, change)
}

// shut_out says why a channel's section would not read as rules once the change
// is in it.
@(private)
shut_out :: proc(h: home.Home, cell: string, change: home.Change) -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	key := change.path[len(change.path) - 1]
	section := wire.at(h.config, "cells", cell)
	for name in sorted(section) {
		if name != key {
			wire.member(&b, name)
			wire.encode(&b, wire.at(section, name))
		}
	}
	if change.value != "" {
		wire.raw_member(&b, key, change.value)
	}
	strings.write_byte(&b, '}')
	then, _ := wire.parse(strings.to_string(b), false, context.temp_allocator)
	return organism.misread(then)
}

// reset_settings gives back the default of every setting that is not kept.
@(private)
reset_settings :: proc(g: ^Gateway) -> Answer {
	h, problem := home.open(g.root)
	if problem != "" {
		return rejected("not_done", problem)
	}
	changes := make([dynamic]home.Change, context.temp_allocator)
	touched := make([dynamic]Section, context.temp_allocator)
	for section in sections(g, h) {
		any: bool
		for s in section.settings {
			if s.set && !s.kept && s.type != .file {
				append(&changes, home.Change{path = path_of(s)})
				any = true
			}
		}
		if any {
			append(&touched, section)
		}
	}
	if len(changes) > 0 {
		if problem = home.save(h, home.CONFIG, ..changes[:]); problem != "" {
			return rejected("not_done", problem)
		}
	}
	answer := list_settings(g)
	for section in touched {
		if answer = settled(g, section); answer.status == .rejected {
			break
		}
	}
	return answer
}
