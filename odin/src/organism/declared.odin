package organism

import "../channel"
import "../sys"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// What a cell.json declares is held to before the cell's code sees it, and is
// that code's own types: from each one a package is generated, which the cell
// imports as "declared:NAME".
//
// A setting and a tool's parameters are described the same way, by the part of
// JSON Schema below. A setting may also be of the type secret.

@(private)
MEMBER_TYPES :: "string, integer, number, boolean, array or object"

type_of :: proc(schema: wire.Value) -> string {
	if said := wire.str(schema, "type"); said != "" {
		return said
	}
	#partial switch _ in wire.at(schema, "default") {
	case string:
		return "string"
	case bool:
		return "boolean"
	case i64:
		return "integer"
	case f64:
		return "number"
	case json.Array:
		return "array"
	case json.Object:
		return "object"
	}
	return ""
}

@(private)
kind_of :: proc(value: wire.Value) -> string {
	switch v in value {
	case json.Null:
		return "null"
	case bool:
		return "boolean"
	case i64:
		return "integer"
	case f64:
		return "number"
	case string:
		return "string"
	case json.Array:
		return "array"
	case json.Object:
		return "object"
	}
	return "nothing"
}

// amiss says what is wrong with a value, beginning with where it is. Null is no
// value: it stands for a member that was not given.
amiss :: proc(schema, value: wire.Value, where_: string) -> (problem: string) {
	type, is := type_of(schema), kind_of(value)
	fits := type == "" || type == is
	if type == "number" {
		fits = is == "integer" || is == "number"
	} else if type == "integer" && is == "number" {
		_, fits = wire.integer(value)
	} else if type == "secret" {
		fits = is == "string"
	}
	if !fits {
		return fmt.aprintf("%s must be %s %s, not %s %s", where_, article(type), type, article(is), is)
	}
	if options := wire.array(schema, "enum"); len(options) > 0 {
		b := strings.builder_make(context.temp_allocator)
		found: bool
		for option, i in options {
			found ||= alike(option, value)
			strings.write_string(&b, ", " if i > 0 else "")
			wire.encode(&b, option)
		}
		if !found {
			return fmt.aprintf("%s must be one of %s", where_, strings.to_string(b))
		}
	}
	#partial switch v in value {
	case i64, f64:
		n := wire.number(value)
		if least, found := wire.given(schema, "minimum"); found && n < wire.number(least) {
			return fmt.aprintf("%s must be at least %v", where_, wire.number(least))
		}
		if most, found := wire.given(schema, "maximum"); found && n > wire.number(most) {
			return fmt.aprintf("%s must be at most %v", where_, wire.number(most))
		}
	case string:
		if least, _ := wire.integer(schema, "minLength"); least > 0 && len(strings.trim_space(v)) < least {
			return fmt.aprintf("%s must not be empty", where_) if least == 1 else fmt.aprintf("%s must have at least %d characters", where_, least)
		}
	case json.Array:
		if of := wire.at(schema, "items"); of != nil {
			for item, i in v {
				if problem = amiss(of, item, fmt.tprintf("%s[%d]", where_, i)); problem != "" {
					return
				}
			}
		}
	case json.Object:
		members := wire.object(schema, "properties")
		closed, says := wire.at(schema, "additionalProperties").(bool)
		for key in sorted_keys(value) {
			member, declared := members[key]
			at := fmt.tprintf("%s.%s", where_, key) if where_ != "" else key
			if !declared {
				if says && !closed {
					return fmt.aprintf("%s is not known here; there is %s", at, strings.join(sorted_keys(wire.at(schema, "properties")), ", ", context.temp_allocator))
				}
				continue
			}
			if given, found := wire.given(value, key); found {
				if problem = amiss(member, given, at); problem != "" {
					return
				}
			}
		}
		for each in wire.array(schema, "required") {
			key := each.(string) or_else ""
			if _, found := wire.given(value, key); !found {
				return fmt.aprintf("%s is missing", fmt.tprintf("%s.%s", where_, key) if where_ != "" else key)
			}
		}
	}
	return ""
}

@(private)
article :: proc(word: string) -> string {
	switch word {
	case "integer", "array", "object":
		return "an"
	case "null", "nothing":
		return ""
	}
	return "a"
}

@(private)
alike :: proc(a, b: wire.Value) -> bool {
	#partial switch v in a {
	case string:
		return v == (b.(string) or_else "\x00")
	case i64, f64:
		#partial switch _ in b {
		case i64, f64:
			return wire.number(a) == wire.number(b)
		}
	case bool:
		other, ok := b.(bool)
		return ok && v == other
	}
	return false
}

// flaw says what of a description this cannot hold to, or generate from. An
// author hears of it as the cell is turned on, not when a value comes.
@(private)
flaw :: proc(schema: wire.Value, where_: string, is_setting := false) -> (problem: string) {
	if !wire.is_object(schema) {
		return fmt.aprintf("%s in cell.json must be an object", where_)
	}
	type := type_of(schema)
	switch type {
	case "string", "integer", "number", "boolean", "array", "object":
	case "":
		if at := wire.at(schema, "type"); at != nil {
			return fmt.aprintf("%s in cell.json: its type must be one word, %s", where_, MEMBER_TYPES)
		}
	case "secret":
		if !is_setting {
			return fmt.aprintf("%s in cell.json: only a setting can be a secret", where_)
		}
		if wire.at(schema, "default") != nil {
			return fmt.aprintf("%s in cell.json: a secret has no default; \"env\" names the variable it is usually in", where_)
		}
	case:
		return fmt.aprintf("%s in cell.json: %q is no type; there is %s%s", where_, type, MEMBER_TYPES, ", and secret" if is_setting else "")
	}
	if usual, found := wire.given(schema, "default"); found {
		if problem = amiss(schema, usual, where_); problem != "" {
			return fmt.aprintf("in cell.json, the default of %s", problem)
		}
	}
	if of := wire.at(schema, "items"); of != nil {
		if problem = flaw(of, fmt.tprintf("%s.items", where_)); problem != "" {
			return
		}
	}
	members := wire.at(schema, "properties")
	for key in sorted_keys(members) {
		if problem = flaw(wire.at(members, key), fmt.tprintf("%s.%s", where_, key)); problem != "" {
			return
		}
	}
	for each in wire.array(schema, "required") {
		key := each.(string) or_else ""
		if wire.at(members, key) == nil {
			return fmt.aprintf("%s in cell.json requires %q, which it does not describe", where_, key)
		}
	}
	return ""
}

// resolved_setting is what a setting is now: what the config says under
// cells.NAME, else its default. found is false when it has neither.
@(private)
resolved_setting :: proc(c: ^Cell, config: wire.Value, key: string) -> (value: wire.Value, found: bool, problem: string) {
	said := wire.at(c.manifest, "settings", key)
	section := wire.at(config, "cells", c.name)
	where_ := fmt.tprintf("cells.%s.%s", c.name, key)
	if type_of(said) == "secret" {
		if wire.at(section, key) != nil {
			return nil, false, fmt.aprintf("%s is a secret and has no place in config.jsonc: put it in a private file and name that with %s_file, or name a variable with %s_env", where_, key, key)
		}
		secret: string
		file, variable := fmt.tprintf("%s_file", key), fmt.tprintf("%s_env", key)
		if secret, problem = secret_of(wire.str(section, file), wire.str(section, variable), wire.str(said, "env")); problem != "" {
			return nil, false, fmt.aprintf("%s %s", where_, problem)
		}
		value, found = secret, secret != ""
	} else if value, found = wire.given(section, key); found {
		if problem = amiss(said, value, where_); problem != "" {
			return nil, false, fmt.aprintf("%s, in config.jsonc", problem)
		}
	} else {
		value, found = wire.given(said, "default")
	}
	if !found && (wire.at(said, "required").(bool) or_else false) {
		doc := wire.str(said, "doc")
		if type_of(said) == "secret" {
			usual := wire.str(said, "env")
			return nil, false, fmt.aprintf("%s is needed%s%s. Name its file with %s_file or its variable with %s_env%s", where_, ": " if doc != "" else "", doc, where_, where_, fmt.tprintf(", or set %s", usual) if usual != "" else "")
		}
		return nil, false, fmt.aprintf("%s is needed in config.jsonc%s%s", where_, ": " if doc != "" else "", doc)
	}
	return
}

// resolved_settings is all of them, as the JSON the generated code reads.
@(private)
resolved_settings :: proc(o: ^Organism, c: ^Cell, running := false) -> (text, problem: string) {
	settings := wire.at(c.manifest, "settings")
	keys := sorted_keys(settings)
	config: wire.Value
	if len(keys) > 0 || is_channel(c) {
		if config, problem = settings_file(o, running); problem != "" {
			return
		}
	}
	for key in sorted_keys(wire.at(config, "cells", c.name)) {
		if is_channel(c) && slice.contains(channel.KEYS, key) {
			continue
		}
		plain := strings.trim_suffix(strings.trim_suffix(key, "_file"), "_env")
		if !slice.contains(keys, key) && (plain == key || type_of(wire.at(settings, plain)) != "secret") {
			return "", fmt.aprintf("cells.%s.%s in config.jsonc is no setting of it; it has %s%s", c.name, key, strings.join(keys, ", ", context.temp_allocator), fmt.tprintf(", and as every channel %s", strings.join(channel.KEYS, ", ", context.temp_allocator)) if is_channel(c) else "")
		}
	}
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	for key in keys {
		value, found, wrong := resolved_setting(c, config, key)
		if wrong != "" {
			return "", wrong
		}
		if found {
			wire.member(&b, key)
			wire.encode(&b, value)
		}
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b), ""
}

// setting is one, for who asks by name. Text is as it is; anything else is JSON.
@(private)
setting :: proc(o: ^Organism, c: ^Cell, key: string, running := false) -> (text, problem: string) {
	if wire.at(c.manifest, "settings", key) == nil {
		return "", fmt.aprintf("%s has no setting %s in its cell.json", c.name, key)
	}
	config: wire.Value
	if config, problem = settings_file(o, running); problem != "" {
		return
	}
	value: wire.Value
	found: bool
	if value, found, problem = resolved_setting(c, config, key); problem != "" || !found {
		return
	}
	if plain, is_text := value.(string); is_text {
		return strings.clone(plain), ""
	}
	b := strings.builder_make()
	wire.encode(&b, value)
	return strings.to_string(b), ""
}

// unfit says why a tool must not be called with these arguments.
@(private)
unfit :: proc(c: ^Cell, tool, arguments: string) -> (why: string) {
	value, ok := wire.parse(arguments if strings.trim_space(arguments) != "" else "{}")
	if !ok || !wire.is_object(value) {
		return strings.clone("the arguments must be one JSON object")
	}
	said := wire.at(c.manifest, "tools", tool)
	if wire.at(said, "actions") == nil {
		return amiss(wire.at(said, "parameters"), value, "")
	}
	action := wire.str(value, "action")
	if !slice.contains(sorted_keys(wire.at(said, "actions")), action) {
		return amiss(tool_schema(said, context.temp_allocator), value, "")
	}
	// What an action does not take is refused, unless it is null.
	given := wire.object(value)
	delete_key(&given, "action")
	for key, member in given {
		if _, none := member.(json.Null); none {
			delete_key(&given, key)
		}
	}
	if why = amiss(action_schema(said, action, context.temp_allocator), given, ""); why != "" {
		why = fmt.aprintf("action %s: %s", action, why)
	}
	return
}

// generated is the source of a cell's declared package.
@(private)
generated :: proc(c: ^Cell) -> (source, problem: string) {
	settings, tools := wire.at(c.manifest, "settings"), wire.at(c.manifest, "tools")
	b := strings.builder_make()
	// A cell built on this one is one program with both, so each has a name of its own.
	word, _ := field_name(c.name)
	fmt.sbprintf(&b, "// Generated from the cell.json of %s as it is turned on. Edit that, not this.\npackage declared_%s\n\nimport \"nodecode:nc\"\nimport \"nodecode:wire\"\n%s", c.name, word, "import \"core:time\"\nimport \"nodecode:cell\"\n" if len(wire.object(c.manifest, "every")) > 0 else "")

	// The settings as one object, of which those with a default are always there.
	all := make(json.Object, context.temp_allocator)
	properties := make(json.Object, context.temp_allocator)
	sure := make(json.Array, context.temp_allocator)
	for key in sorted_keys(settings) {
		said := wire.at(settings, key)
		if is_channel(c) && slice.contains(channel.KEYS, key) {
			return "", fmt.aprintf("settings.%s in cell.json: every channel has that setting, and nodecode reads it, not the cell", key)
		}
		if problem = flaw(said, fmt.tprintf("settings.%s", key), true); problem != "" {
			return
		}
		properties[key] = said
		if must := wire.at(said, "required").(bool) or_else false; must {
			append(&sure, wire.Value(key))
		}
	}
	all["properties"], all["required"] = properties, sure
	if len(properties) > 0 {
		if problem = write_type(&b, "Settings", all, "settings"); problem != "" {
			return
		}
		strings.write_string(&b, "\n// settings are what they are now: the operator may change one while the cell runs.\n// They are in the temporary allocator.\nsettings :: proc() -> Settings {\n\tcontext.allocator = context.temp_allocator\n\tvalue, _ := wire.parse(nc.settings())\n\treturn read_Settings(value)\n}\n")
	}
	for tool in sorted_keys(tools) {
		if parameters := wire.at(tools, tool, "parameters"); parameters != nil {
			if problem = write_type(&b, call_type(tool), parameters, tool); problem != "" {
				return
			}
		}
		for action in sorted_keys(wire.at(tools, tool, "actions")) {
			schema := action_schema(wire.at(tools, tool), action, context.temp_allocator)
			if len(wire.object(schema, "properties")) > 0 {
				if problem = write_type(&b, call_type(tool, action), schema, fmt.tprintf("%s.%s", tool, action)); problem != "" {
					return
				}
			}
		}
	}
	if every := sorted_keys(wire.at(c.manifest, "every")); len(every) > 0 {
		fmt.sbprintf(&b, "\n// Job is each every_ of cell.json.\nJob :: enum {{\n\t%s,\n}}\n", strings.join(every, ",\n\t", context.temp_allocator))
		strings.write_string(&b, "\n// again brings a job forward. In its own round it says when the next one is, later\n// than usual too.\nagain :: proc(job: Job, after: time.Duration = 0) {\n\tswitch job {\n")
		for job in every {
			fmt.sbprintf(&b, "\tcase .%s:\n\t\tcell.again(\"%s\", after)\n", job, job)
		}
		strings.write_string(&b, "\t}\n}\n")
	}
	return strings.to_string(b), ""
}

@(private)
call_type :: proc(tool: string, action := "Call") -> string {
	return fmt.tprintf("%s_%s", titled(tool), titled(action))
}

@(private)
titled :: proc(name: string) -> string {
	word, _ := field_name(name)
	return strings.to_ada_case(word, context.temp_allocator)
}

// field_name is a JSON name as Odin's.
@(private)
field_name :: proc(key: string) -> (name: string, ok: bool) {
	b := strings.builder_make(context.temp_allocator)
	for c, i in key {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '_':
			strings.write_rune(&b, c)
		case '0' ..= '9':
			if i == 0 {
				strings.write_byte(&b, '_')
			}
			strings.write_rune(&b, c)
		case:
			strings.write_byte(&b, '_')
		}
	}
	name = strings.to_string(b)
	if slice.contains(RESERVED, name) {
		name = fmt.tprintf("%s_", name)
	}
	return name, strings.trim(name, "_") != ""
}

@(private, rodata)
RESERVED := []string {
	"import", "foreign", "package", "typeid", "when", "where", "if", "else", "for", "switch", "in", "not_in", "do", "case",
	"break", "continue", "fallthrough", "defer", "return", "proc", "struct", "union", "enum", "bit_set", "bit_field", "map",
	"dynamic", "auto_cast", "cast", "transmute", "distinct", "using", "context", "or_else", "or_return", "or_break",
	"or_continue", "asm", "matrix", "nil", "true", "false", "string", "int", "f64", "bool", "len", "make", "new",
}

@(private)
Field :: struct {
	key, name, type, of, usual, doc: string,
	kind:                            string,
	optional:                        bool,
}

// write_type writes a struct for an object's description, and read_NAME, which
// reads one that amiss found nothing wrong with, into the temporary allocator. An optional member without a
// default is a Maybe, unless its type has an empty value of its own that says as much.
@(private)
write_type :: proc(b: ^strings.Builder, name: string, schema: wire.Value, about: string) -> (problem: string) {
	members := wire.at(schema, "properties")
	required := wire.array(schema, "required")
	fields := make([dynamic]Field, context.temp_allocator)
	for key in sorted_keys(members) {
		member := wire.at(members, key)
		f := Field{key = key, kind = type_of(member), doc = wire.str(member, "description")}
		if f.doc == "" {
			f.doc = wire.str(member, "doc")
		}
		ok: bool
		if f.name, ok = field_name(key); !ok {
			return fmt.aprintf("%q in %s cannot name a field", key, about)
		}
		for other in fields {
			if other.name == f.name {
				return fmt.aprintf("%q and %q in %s would both be the field %s", other.key, key, about, f.name)
			}
		}
		f.optional = true
		for each in required {
			f.optional &&= (each.(string) or_else "") != key
		}
		if usual, found := wire.given(member, "default"); found {
			f.optional = false
			encoded := strings.builder_make(context.temp_allocator)
			wire.encode(&encoded, usual)
			f.usual = strings.to_string(encoded)
		}
		nested := fmt.tprintf("%s_%s", name, titled(key))
		if f.kind == "array" {
			of := wire.at(member, "items")
			if f.of, ok = simple_type(type_of(of)); !ok {
				f.of = "wire.Value"
				if len(wire.object(of, "properties")) > 0 {
					f.of = nested
					if problem = write_type(b, nested, of, fmt.tprintf("%s.%s", about, key)); problem != "" {
						return
					}
				}
			}
			f.type = fmt.tprintf("[]%s", f.of)
		} else if f.type, ok = simple_type(f.kind); !ok {
			f.type = "wire.Value"
			if len(wire.object(member, "properties")) > 0 {
				f.type = nested
				if problem = write_type(b, nested, member, fmt.tprintf("%s.%s", about, key)); problem != "" {
					return
				}
			}
		}
		append(&fields, f)
	}
	fmt.sbprintf(b, "\n%s :: struct {{\n", name)
	for f in fields {
		if f.doc != "" {
			one_line, _ := strings.replace_all(f.doc, "\n", " ", context.temp_allocator)
			fmt.sbprintf(b, "\t// %s\n", one_line)
		}
		fmt.sbprintf(b, "\t%s: %s,\n", f.name, fmt.tprintf("Maybe(%s)", f.type) if f.optional && f.kind != "array" && f.type != "wire.Value" else f.type)
	}
	fmt.sbprintf(b, "}}\n\nread_%s :: proc(value: wire.Value) -> (it: %s) {{\n", name, name)
	for f in fields {
		fmt.sbprint(b, "\tif x, found := wire.given(value, ")
		wire.quote(b, f.key)
		if f.usual != "" {
			strings.write_string(b, ", ")
			wire.quote(b, f.usual)
		}
		strings.write_string(b, "); found {\n")
		if f.kind == "array" {
			fmt.sbprintf(b, "\t\titems := wire.array(x)\n\t\tit.%s = make(%s, len(items), context.temp_allocator)\n\t\tfor item, i in items {{\n\t\t\tit.%s[i] = %s\n\t\t}}\n", f.name, f.type, f.name, reading(f.of, "item"))
		} else {
			fmt.sbprintf(b, "\t\tit.%s = %s\n", f.name, reading(f.type, "x"))
		}
		strings.write_string(b, "\t}\n")
	}
	strings.write_string(b, "\treturn\n}\n")
	return ""
}

@(private)
simple_type :: proc(kind: string) -> (type: string, ok: bool) {
	switch kind {
	case "string", "secret":
		return "string", true
	case "integer":
		return "int", true
	case "number":
		return "f64", true
	case "boolean":
		return "bool", true
	}
	return "", false
}

@(private)
reading :: proc(type, from: string) -> string {
	switch type {
	case "string":
		return fmt.tprintf(`%s.(string) or_else ""`, from)
	case "int":
		return fmt.tprintf("wire.integer(%s)", from)
	case "f64":
		return fmt.tprintf("wire.number(%s)", from)
	case "bool":
		return fmt.tprintf("%s.(bool) or_else false", from)
	case "wire.Value":
		return from
	}
	return fmt.tprintf("read_%s(%s)", type, from)
}

@(private)
declared_file :: proc(o: ^Organism, name: string) -> string {
	return fmt.tprintf("%s/%s/declared.odin", o.declared, name)
}

// put_declared writes a cell's package to where it is imported from.
@(private)
put_declared :: proc(o: ^Organism, c: ^Cell) -> (problem: string) {
	file := declared_file(o, c.name)
	if there, err := os.read_entire_file(file, context.temp_allocator); err == nil && string(there) == c.declared {
		return ""
	}
	if err := sys.make_folders(fmt.tprintf("%s/%s", o.declared, c.name), {.Read_User, .Write_User, .Execute_User}); err != nil {
		return fmt.aprintf("%s/%s cannot be made: %v", o.declared, c.name, err)
	}
	return write_atomically(file, c.declared)
}
