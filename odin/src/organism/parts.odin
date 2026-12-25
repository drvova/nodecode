package organism

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:time"

// The parts of a cell. cell.json lists every one, and the cell's code has a
// procedure for each, by the name and of the form given here:
//
//   tools.NAME with parameters         tool_NAME    proc(call: own.Name_Call) -> cell.Answer
//   tools.NAME.actions.ACTION          NAME_ACTION  proc(call: own.Name_Action) -> cell.Answer
//   commands.NAME                      command_NAME proc(args: string) -> cell.Answer
//   on: [EVENT]                        on_EVENT     as EVENTS says
//   every.NAME                         every_NAME   proc()
//
// An action without fields has a procedure without a parameter. One that is
// missing, and one of these names that cell.json does not list, are errors.

EVENT_PREFIX :: "on_"
JOB_PREFIX :: "every_"

ON_START :: "on_start"
ON_RUN :: "on_run"
ON_STOP :: "on_stop"
ON_CALL :: "on_call"
ON_PROMPT :: "on_prompt"
ON_NEWS :: "on_news"
ON_TURN :: "on_turn"

@(private)
Part :: struct {
	// The procedure's name and form.
	name, form: string,
	// How the glue calls it.
	call:       string,
	// The tool it is an action of.
	tool:       string,
	action:     string,
	// Of a cell without a cell.json: the procedure, whose name is its author's, and
	// how it is called.
	own:        string,
	act:        ^Act,
}

@(private, rodata)
EVENTS := [?][3]string {
	// Before anything else is called, on the cell's own thread.
	{ON_START, "proc()", ""},
	// A loop of the cell's own, after on_start, instead of an every.
	{ON_RUN, "proc()", ""},
	// Before the cell is turned off: it lets on_run and what else is under way end.
	{ON_STOP, "proc()", ""},
	// Whether a call may run: "", or why not.
	{ON_CALL, "proc(call: cell.Call) -> string", "nc_host.result(part(sdk.read_call(arg)))"},
	// The system prompt, changed.
	{ON_PROMPT, "proc(prompt: string) -> string", "nc_host.result(part(arg))"},
	// What the model is to be told with its next request.
	{ON_NEWS, "proc(at: cell.Moment) -> string", "nc_host.result(part(sdk.read_moment(arg)))"},
	{ON_TURN, "proc(turn: cell.Turn)", "part(sdk.read_turn(arg))"},
}

// parts_of reads cell.json for them. Nothing it does not know there passes.
@(private)
parts_of :: proc(manifest: wire.Value) -> (parts: []Part, problem: string) {
	found := make([dynamic]Part)
	tools := wire.at(manifest, "tools")
	for tool in sorted_keys(tools) {
		said := wire.at(tools, tool)
		at := fmt.tprintf("tools.%s", tool)
		if !is_word(tool) {
			return nil, fmt.aprintf("%s in cell.json cannot name a tool: letters, digits and _, a letter first", at)
		}
		if wire.str(said, "description") == "" {
			return nil, fmt.aprintf("%s in cell.json has no description", at)
		}
		actions, parameters := wire.at(said, "actions"), wire.at(said, "parameters")
		if (actions == nil) == (parameters == nil) {
			return nil, fmt.aprintf("%s in cell.json needs parameters, a JSON schema, or actions, each with its fields", at)
		}
		if parameters != nil {
			if problem = flaw(parameters, fmt.tprintf("%s.parameters", at)); problem != "" {
				return
			}
			type := call_type(tool)
			append(&found, Part{name = fmt.aprintf("%s%s", TOOL_PREFIX, tool), form = fmt.aprintf("proc(call: own.%s) -> cell.Answer", type), call = fmt.aprintf("part(nc_wire.read(own.%s, given, context.temp_allocator))", type)})
			continue
		}
		if problem = actions_flaw(said, at); problem != "" {
			return
		}
		for action in sorted_keys(actions) {
			word, ok := field_name(action)
			if !ok {
				return nil, fmt.aprintf("%s.actions in cell.json: %q cannot name an action", at, action)
			}
			p := Part{name = fmt.aprintf("%s_%s", tool, word), form = "proc() -> cell.Answer", call = "part()", tool = strings.clone(tool), action = strings.clone(action)}
			if len(wire.object(actions, action)) > 0 {
				type := call_type(tool, action)
				p.form, p.call = fmt.aprintf("proc(call: own.%s) -> cell.Answer", type), fmt.aprintf("part(nc_wire.read(own.%s, given, context.temp_allocator))", type)
			}
			append(&found, p)
		}
	}
	commands := wire.at(manifest, "commands")
	for name in sorted_keys(commands) {
		if !is_word(name) || wire.str(commands, name) == "" {
			return nil, fmt.aprintf("commands.%s in cell.json: a command is a word of letters, digits and _, and what it does", name)
		}
		append(&found, Part{name = fmt.aprintf("%s%s", COMMAND_PREFIX, name), form = "proc(args: string) -> cell.Answer", call = "part(arg)"})
	}
	on := wire.at(manifest, "on")
	if _, listed := on.(json.Array); on != nil && !listed {
		return nil, strings.clone("on in cell.json must be a list of events")
	}
	listed: for each in wire.array(on) {
		name := each.(string) or_else ""
		for event in EVENTS {
			if event[0][len(EVENT_PREFIX):] == name {
				append(&found, Part{name = event[0], form = event[1], call = event[2]})
				continue listed
			}
		}
		b := strings.builder_make(context.temp_allocator)
		for event in EVENTS {
			fmt.sbprintf(&b, "%s%s", ", " if strings.builder_len(b) > 0 else "", event[0][len(EVENT_PREFIX):])
		}
		return nil, fmt.aprintf("on in cell.json: there is no %q, but %s", name, strings.to_string(b))
	}
	every := wire.at(manifest, "every")
	for name in sorted_keys(every) {
		if !is_word(name) {
			return nil, fmt.aprintf("every.%s in cell.json cannot name a job: letters, digits and _, a letter first", name)
		}
		if _, _, problem = pace(manifest, name); problem != "" {
			return
		}
		append(&found, Part{name = fmt.aprintf("%s%s", JOB_PREFIX, name), form = "proc()"})
	}
	for p, i in found {
		for other in found[:i] {
			if other.name == p.name {
				return nil, fmt.aprintf("cell.json has two parts that would both be %s", p.name)
			}
		}
		if p.name == ON_RUN && len(wire.object(every)) > 0 {
			return nil, strings.clone("cell.json has both every and on run: the cell has one thread, so run would keep the jobs from it")
		}
	}
	return found[:], ""
}

@(private)
is_word :: proc(name: string) -> bool {
	word, ok := field_name(name)
	return ok && word == name && name[0] != '_'
}

// pace is how often a job runs: "90s", or a setting that is a number of seconds.
@(private)
pace :: proc(manifest: wire.Value, job: string) -> (every: time.Duration, setting, problem: string) {
	said := wire.str(manifest, "every", job)
	wrong := fmt.aprintf("every.%s in cell.json must be a time like \"500ms\", \"30s\", \"5m\" or \"1h\", or the name of an integer setting, in seconds", job)
	if of := wire.at(manifest, "settings", said); of != nil {
		_, usual := wire.given(of, "default")
		least, _ := wire.integer(of, "minimum")
		if type_of(of) != "integer" || least < 1 || !usual && !(wire.at(of, "required").(bool) or_else false) {
			return 0, "", fmt.aprintf("every.%s in cell.json: the setting %s must be an integer with a minimum of 1, and have a default or be required", job, said)
		}
		return 0, said, ""
	}
	ok: bool
	if every, ok = wire.duration(said); !ok || every < 1 {
		return 0, "", wrong
	}
	return every, "", ""
}

// field_of is a field of an action: what the tool's own `fields` says of it, and
// over that what the action does.
@(private)
field_of :: proc(tool: wire.Value, action, key: string, allocator := context.allocator) -> json.Object {
	whole := make(json.Object, allocator)
	for part in ([]wire.Value{wire.at(tool, "fields", key), wire.at(tool, "actions", action, key)}) {
		for name, value in wire.object(part) {
			whole[name] = value
		}
	}
	return whole
}

// action_schema describes the arguments of one action, but for `action`.
@(private)
action_schema :: proc(tool: wire.Value, action: string, allocator := context.allocator) -> wire.Value {
	properties, whole := make(json.Object, allocator), make(json.Object, allocator)
	required := make(json.Array, allocator)
	for key in sorted_keys(wire.at(tool, "actions", action)) {
		field := field_of(tool, action, key, allocator)
		if field["required"].(bool) or_else false {
			append(&required, wire.Value(key))
		}
		delete_key(&field, "required")
		properties[key] = field
	}
	whole["type"], whole["properties"], whole["required"], whole["additionalProperties"] = "object", properties, required, false
	return whole
}

// actions_flaw says what is wrong with a tool's actions. The model reads one
// flat object, in which a field can be only one thing.
@(private)
actions_flaw :: proc(tool: wire.Value, at: string) -> (problem: string) {
	actions := wire.at(tool, "actions")
	if len(wire.object(actions)) == 0 {
		return fmt.aprintf("%s.actions in cell.json must be an object of actions, each with its fields", at)
	}
	taken := make(map[string]string, context.temp_allocator)
	for action in sorted_keys(actions) {
		where_ := fmt.tprintf("%s.actions.%s", at, action)
		if !wire.is_object(actions, action) {
			return fmt.aprintf("%s in cell.json must be an object of its fields, {} for none", where_)
		}
		for key in sorted_keys(wire.at(actions, action)) {
			if key == "action" {
				return fmt.aprintf("%s in cell.json: every action has the field action already", where_)
			}
			if !wire.is_object(actions, action, key) {
				return fmt.aprintf("%s.%s in cell.json must be an object", where_, key)
			}
			field := field_of(tool, action, key, context.temp_allocator)
			if type_of(field) == "" {
				return fmt.aprintf("%s.%s in cell.json needs a type, here or in %s.fields", where_, key, at)
			}
			if must, says := field["required"]; says {
				if _, is := must.(bool); !is {
					return fmt.aprintf("%s.%s in cell.json: required must be true or false", where_, key)
				}
			}
			delete_key(&field, "required")
			if problem = flaw(field, fmt.tprintf("%s.%s", where_, key)); problem != "" {
				return
			}
			delete_key(&field, "description")
			b := strings.builder_make(context.temp_allocator)
			wire.encode(&b, field)
			if same, found := taken[key]; found && same != strings.to_string(b) {
				return fmt.aprintf("%s.%s in cell.json is not what another action's %s is. Only its description and required can differ", where_, key, key)
			}
			taken[key] = strings.to_string(b)
		}
	}
	for key in sorted_keys(wire.at(tool, "fields")) {
		if key not_in taken {
			return fmt.aprintf("%s.fields.%s in cell.json is taken by no action", at, key)
		}
	}
	return ""
}

// tool_schema is what the model is told a tool takes. That of actions is one
// object, for some providers take no choice between several: each field says
// which actions it is for.
@(private)
tool_schema :: proc(tool: wire.Value, allocator := context.allocator) -> wire.Value {
	if parameters := wire.at(tool, "parameters"); parameters != nil {
		return parameters
	}
	context.allocator = allocator
	actions := sorted_keys(wire.at(tool, "actions"))
	names := make(json.Array)
	properties, whole := make(json.Object), make(json.Object)
	for action in actions {
		append(&names, wire.Value(action))
		for key in sorted_keys(wire.at(tool, "actions", action)) {
			if key in properties {
				continue
			}
			field := field_of(tool, action, key)
			field["description"] = described(tool, actions, key)
			delete_key(&field, "required")
			properties[key] = field
		}
	}
	choice := make(json.Object)
	choice["type"], choice["enum"] = "string", names
	properties["action"] = choice
	required := make(json.Array)
	append(&required, wire.Value("action"))
	whole["type"], whole["properties"], whole["required"], whole["additionalProperties"] = "object", properties, required, false
	return whole
}

// described is "for join (needed), leave: what it says of it", for each thing
// that is said.
@(private)
described :: proc(tool: wire.Value, actions: []string, key: string) -> string {
	b := strings.builder_make()
	said := make([dynamic]string, context.temp_allocator)
	for action in actions {
		if wire.at(tool, "actions", action, key) == nil {
			continue
		}
		text := wire.str(field_of(tool, action, key, context.temp_allocator), "description")
		if slice.contains(said[:], text) {
			continue
		}
		append(&said, text)
		fmt.sbprintf(&b, "%sfor ", "; " if strings.builder_len(b) > 0 else "")
		first := true
		for other in actions {
			if wire.at(tool, "actions", other, key) == nil {
				continue
			}
			field := field_of(tool, other, key, context.temp_allocator)
			if wire.str(field, "description") == text {
				fmt.sbprintf(&b, "%s%s%s", "" if first else ", ", other, " (needed)" if field["required"].(bool) or_else false else "")
				first = false
			}
		}
		if text != "" {
			fmt.sbprintf(&b, ": %s", text)
		}
	}
	return strings.to_string(b)
}

// serves says whether a cell has something to do on a thread of its own.
@(private)
serves :: proc(names: []string) -> bool {
	for name in names {
		if name == ON_START || name == ON_RUN || strings.has_prefix(name, JOB_PREFIX) {
			return true
		}
	}
	return false
}

// unfilled compares the parts with what the cell's files declare.
@(private)
unfilled :: proc(c: ^Cell, declared: []string) -> (problem: string) {
	manifest := c.manifest
	old := wire.at(manifest, "on") == nil && wire.at(manifest, "every") == nil
	for name in declared {
		is_part := false
		for prefix in ([]string{TOOL_PREFIX, COMMAND_PREFIX, EVENT_PREFIX, JOB_PREFIX, "hook_"}) {
			is_part ||= strings.has_prefix(name, prefix)
		}
		if !is_part && !(old && (name == "run" || name == "stop")) {
			continue
		}
		for p in c.parts {
			is_part &&= p.name != name
		}
		switch {
		case !is_part && !old:
		case strings.has_prefix(name, "hook_"), name == "run", name == "stop":
			return fmt.aprintf("nodecode calls no %s in a cell. cell.json lists the events under \"on\", and each has its on_NAME; nc.help(\"cells\") has them", name)
		case is_part:
			return fmt.aprintf("%s is no part that cell.json lists, so nothing would call it", name)
		}
	}
	missing := make([dynamic]Part)
	for p in c.parts {
		if !slice.contains(declared, p.name) {
			append(&missing, p)
			if problem == "" {
				problem = fmt.aprintf("cell.json lists %s, and no Odin file here has it:\n%s :: %s", said_of(p), p.name, p.form)
			}
		}
	}
	c.missing = missing[:]
	return
}

@(private)
said_of :: proc(p: Part) -> string {
	if p.tool != "" {
		return fmt.tprintf("the action %s of the tool %s", p.action, p.tool)
	}
	for kind in ([][2]string{{TOOL_PREFIX, "the tool"}, {COMMAND_PREFIX, "the command"}, {EVENT_PREFIX, "on"}, {JOB_PREFIX, "every"}}) {
		if strings.has_prefix(p.name, kind[0]) {
			return fmt.tprintf("%s %s", kind[1], p.name[len(kind[0]):])
		}
	}
	return p.name
}

// cell_glue is the source between the host and a cell's parts. A procedure of
// another form than its part's does not pass the assignment to `part`.
@(private)
cell_glue :: proc(c: ^Cell) -> string {
	b := strings.builder_make(context.temp_allocator)
	// The cell's own procedure for a part, or nil.
	has :: proc(c: ^Cell, name: string) -> string {
		for p in c.parts {
			if p.name == name {
				return fmt.tprintf("cell.%s", own_name(p))
			}
		}
		return "nil"
	}
	serving := serves(c.names)
	fmt.sbprintf(&b, `package nc_cell
import "base:intrinsics"
import nc_host "nodecode:nc"
import nc_wire "nodecode:wire"
import sdk "nodecode:cell"
%simport cell "cells:%s"
@(export) nc_abi := u32(nc_host.ABI_VERSION)
@(export) nc_entry :: proc "c" (api: ^nc_host.Host_Api) {{
	context = nc_host.enter(api)
	defer nc_host.leave()
`, fmt.tprintf("import own \"declared:%s\"\n", c.name) if !c.typed else "", c.name)
	if serving {
		strings.write_string(&b, "\t@(static) jobs := [?]sdk.Job {\n")
		for p in c.parts {
			if !strings.has_prefix(p.name, JOB_PREFIX) {
				continue
			}
			job := p.name[len(JOB_PREFIX):]
			every, setting, _ := pace(c.manifest, job)
			fmt.sbprintf(&b, "\t\t{{name = \"%s\", run = cell.%s, every = %d", job, own_name(p), i64(every))
			if setting != "" {
				field, _ := field_name(setting)
				fmt.sbprintf(&b, ", seconds = proc() -> int {{return %s.%s}}", "sdk.settings(cell.Settings)" if c.typed else "own.settings()", field)
			}
			strings.write_string(&b, "},\n")
		}
		fmt.sbprintf(&b, "\t}}\n\tsdk.serve(%s, %s, jobs[:])\n", has(c, ON_START), has(c, ON_RUN))
	}
	fmt.sbprintf(&b, `}}
@(export) nc_call :: proc "c" (api: ^nc_host.Host_Api, name, arg: string) {{
	context = nc_host.enter(api)
	defer nc_host.leave()
	if name == "stop" {{
		sdk.halt(%s, %v)
		return
	}}
	if name == "examples" {{
		sdk.try_out(%s)
		return
	}}
%s	switch name {{
`, has(c, ON_STOP), serving, has(c, ON_START), "\tsdk.started()\n" if serving else "")
	GIVEN :: "given, _ := nc_wire.parse(arg, false, context.temp_allocator)"
	tool: string
	for p in c.parts {
		if tool != "" && tool != p.tool {
			strings.write_string(&b, "\t\t}\n")
			tool = ""
		}
		if p.act != nil {
			fmt.sbprintf(&b, "\tcase \"%s%s\":\n\t\t%s\n\t\tsdk.tell(cell.%s(", ACT_PREFIX, p.act.name, GIVEN if len(p.act.takes) > 0 else "", p.act.name)
			for it, i in p.act.takes {
				// The type is taken from the procedure itself, so it is said once.
				fmt.sbprintf(&b, "%snc_wire.read(intrinsics.type_proc_parameter_type(type_of(cell.%s), %d), nc_wire.at(given, \"%s\"), context.temp_allocator)", ", " if i > 0 else "", p.act.name, i, it.name)
			}
			strings.write_string(&b, "))\n")
			continue
		}
		if p.tool != "" && tool != p.tool {
			fmt.sbprintf(&b, "\tcase \"%s%s\":\n\t\t%s\n\t\tswitch nc_wire.str(given, \"action\") {{\n", TOOL_PREFIX, p.tool, GIVEN)
		}
		tool = p.tool
		form, _ := strings.replace_all(p.form, "cell.", "sdk.", context.temp_allocator)
		switch {
		case p.call == "":
		case p.tool != "":
			strings.write_string(&b, "\t\tcase ")
			wire.quote(&b, p.action)
			fmt.sbprintf(&b, ":\n\t\t\tpart: %s = cell.%s\n\t\t\tsdk.tell(%s)\n", form, p.name, p.call)
		case strings.has_prefix(p.name, TOOL_PREFIX), strings.has_prefix(p.name, COMMAND_PREFIX):
			fmt.sbprintf(&b, "\tcase \"%s\":\n\t\t%s\n\t\tpart: %s = cell.%s\n\t\tsdk.tell(%s)\n", p.name, GIVEN if strings.contains(p.call, "given") else "", form, p.name, p.call)
		case:
			fmt.sbprintf(&b, "\tcase \"%s\":\n\t\tpart: %s = cell.%s\n\t\t%s\n", p.name, form, own_name(p), p.call)
		}
	}
	if tool != "" {
		strings.write_string(&b, "\t\t}\n")
	}
	strings.write_string(&b, "\t}\n}\n")
	return strings.to_string(b)
}

// What the host calls an act by.
@(private)
ACT_PREFIX :: "act_"

@(private)
own_name :: proc(p: Part) -> string {
	return p.own if p.own != "" else p.name
}

// forms is how each part is to be declared, for who got one wrong.
@(private)
forms :: proc(c: ^Cell) -> string {
	b := strings.builder_make(context.temp_allocator)
	if c.typed {
		return "That is source which nodecode wrote from the cell's declarations, and it should have fitted them"
	}
	strings.write_string(&b, "cell.json gives the parts these forms:")
	for p in c.parts {
		fmt.sbprintf(&b, "\n%s :: %s", p.name, p.form)
	}
	return strings.to_string(b)
}
