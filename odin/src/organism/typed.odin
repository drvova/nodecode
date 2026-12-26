package organism

import "../programs"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import doc "core:odin/doc-format"
import "core:odin/tokenizer"
import "core:os"
import "core:reflect"
import "core:slice"
import "core:strconv"
import "core:strings"

// A cell without a cell.json is its procedures: what each is for stands in an
// attribute, what it takes in its signature, what it does in the comment above.
// The compiler says all of that (`odin doc -doc-format`), and it is made into
// what a cell.json would have said, so that everything behind this knows one form.

// The attributes of a cell's declarations. Everything that compiles one says them.
@(private)
ATTRIBUTES :: "command,tool,on,every,channel"
CELL_FLAG :: "-custom-attribute:" + ATTRIBUTES

// Act is a procedure that a command, a tool's action, or both lead to.
@(private)
Act :: struct {
	name, about:  string,
	// "cron pause", or empty.
	command:      string,
	// Of a tool that is one thing, action is empty.
	tool, action: string,
	takes:        []Taken,
}

// Taken is what one of its parameters is given.
@(private)
Taken :: struct {
	name:   string,
	schema: json.Object,
	needed: bool,
	usual:  wire.Value,
}

@(private)
Reader :: struct {
	h:        ^doc.Header,
	entities: []doc.Entity,
	types:    []doc.Type,
	files:    []doc.File,
	// What the package declares.
	own:      []doc.Scope_Entry,
	cell:     ^Cell,
	examples: [dynamic]Written_Example,
}

// Written_Example is a line of a comment, before what it calls is known.
@(private)
Written_Example :: struct {
	part:       string,
	line, want: string,
	wrong:      bool,
	where_:     string,
}

// read_typed fills in a cell from its own declarations.
@(private)
read_typed :: proc(o: ^Organism, c: ^Cell, digest: string) -> (problem: string) {
	data: []byte
	if data, problem = documented(o, c, digest); problem != "" {
		return
	}
	h, err := doc.read_from_bytes(data)
	if err != nil {
		return fmt.aprintf("this compiler writes its documentation in a form that this nodecode does not read: %v", err)
	}
	r := Reader {
		h        = h,
		entities = doc.from_array(h, h.entities),
		types    = doc.from_array(h, h.types),
		files    = doc.from_array(h, h.files),
		cell     = c,
	}
	for p in doc.from_array(h, h.pkgs) {
		if .Init in p.flags {
			r.own = doc.from_array(h, p.entries)
		}
	}
	if problem = described_by(&r); problem != "" {
		// What checks a description says where it is in a cell.json, and here is none.
		problem, _ = strings.replace_all(problem, " in cell.json", "")
		problem, _ = strings.replace_all(problem, "in cell.json, ", "")
	}
	return
}

// documented is what the compiler says of a cell's package, kept for as long as
// nothing it was made from changes.
@(private)
documented :: proc(o: ^Organism, c: ^Cell, digest: string) -> (data: []byte, problem: string) {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n%s\n%s\n%s\n", o.sdk, o.compiler_version, ATTRIBUTES, digest)
	for other in c.depends {
		if at := cell_named(o, other); at != nil {
			fmt.sbprintf(&b, "%s %s\n", other, at.key)
		}
	}
	path := fmt.tprintf("%s/layers/%s.odin-doc", o.cache, digest_text(strings.to_string(b)))
	err: os.Error
	if data, err = os.read_entire_file(path, context.allocator); err == nil {
		return
	}
	beside := fmt.tprintf("%s.%d", library_path(o), os.get_pid())
	defer os.remove(beside)
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, o.compiler, "doc", c.folder, "-doc-format", "-terse-errors", fmt.tprintf("-out:%s", beside))
	append(&argv, ..seen_by_cells(o))
	ran := programs.run({argv = argv[:], timeout = COMPILE_LIMIT}, context.temp_allocator)
	if data, err = os.read_entire_file(beside, context.allocator); err != nil {
		return nil, told_by_compiler(ran, {o.cells_folder})
	}
	place(beside, path)
	return
}

@(private)
described_by :: proc(r: ^Reader) -> (problem: string) {
	c := r.cell
	settings, tools, commands, every := make(json.Object), make(json.Object), make(json.Object), make(json.Object)
	events := make([dynamic]Part)
	acts := make([dynamic]Act)
	whole := make(json.Object)
	whole["name"], whole["description"] = c.name, c.about

	for e in in_order(r) {
		name := doc.from_string(r.h, e.name)
		at := placed(r, e)
		said: [Attribute]string
		has: bit_set[Attribute]
		for a in doc.from_array(r.h, e.attributes) {
			which, known := reflect.enum_from_name(Attribute, strings.to_ada_case(doc.from_string(r.h, a.name), context.temp_allocator))
			if !known {
				continue
			}
			text, _ := constant(r, doc.from_string(r.h, a.value)).(string)
			if text == "" && which != .Channel {
				return fmt.aprintf("%s: %s of %s must be a text, as in @(%s = \"…\")", at, doc.from_string(r.h, a.name), name, doc.from_string(r.h, a.name))
			}
			said[which], has = text, has + {which}
		}
		if e.kind == .Type_Name && name == "Settings" {
			if problem = settings_in(r, e, &settings); problem != "" {
				return
			}
			continue
		}
		if has == {} {
			// One of a cell with a cell.json: without a word it would never be called.
			for prefix in ([]string{TOOL_PREFIX, COMMAND_PREFIX, EVENT_PREFIX, JOB_PREFIX}) {
				if e.kind == .Procedure && strings.has_prefix(name, prefix) {
					kind := strings.trim_suffix(prefix, "_")
					return fmt.aprintf("%s: nothing calls %s. Without a cell.json a procedure is a part of the cell by its attribute, here @(%s = \"%s\")", at, name, kind, name[len(prefix):] if prefix != JOB_PREFIX else "30s")
				}
			}
			continue
		}
		if e.kind == .Constant && has == {.Tool} {
			text, _ := constant(r, doc.from_string(r.h, e.init_string)).(string)
			if text == "" {
				return fmt.aprintf("%s: %s must be a text, which tells the model of the tool %s", at, name, said[.Tool])
			}
			tool := tool_in(&tools, said[.Tool])
			if _, whole_one := tool["parameters"]; whole_one || !is_word(said[.Tool]) {
				return fmt.aprintf("%s: %s describes the tool %q, which is no tool with actions", at, name, said[.Tool])
			}
			tool["description"] = text
			if _, tool["fields"], problem = comment_of(r, e, "", nil); problem != "" {
				return
			}
			tools[said[.Tool]] = tool
			continue
		}
		if e.kind == .Constant && has == {.Channel} {
			text, _ := constant(r, doc.from_string(r.h, e.init_string)).(string)
			asks := make(json.Array)
			for key in strings.fields(said[.Channel]) {
				append(&asks, wire.Value(key))
			}
			setup := make(json.Object)
			setup["steps"], setup["asks"] = text, asks
			whole["channel"], whole["setup"] = true, setup
			continue
		}
		if e.kind != .Procedure {
			return fmt.aprintf("%s: %s is no procedure, and only one can be called", at, name)
		}
		if .On in has || .Every in has {
			if card(has) > 1 {
				return fmt.aprintf("%s: %s goes by the clock or by an event, and can be nothing else besides", at, name)
			}
			part: Part
			if .Every in has {
				part = {name = fmt.aprintf("%s%s", JOB_PREFIX, name), own = name, form = "proc()"}
				every[name] = said[.Every]
			} else if part, problem = event_part(said[.On]); problem != "" {
				return fmt.aprintf("%s: %s", at, problem)
			}
			part.own = name
			if !has_form(r, e, part.form) {
				return fmt.aprintf("%s: %s must be %s", at, name, part.form)
			}
			for other in events {
				if other.name == part.name {
					return fmt.aprintf("%s: %s and %s are both for %s; one of them is to call the other", at, other.own, name, said[.On])
				}
			}
			append(&events, part)
			if part.name == ON_CALL {
				if _, _, problem = comment_of(r, e, part.name, nil); problem != "" {
					return
				}
			}
			continue
		}
		act := Act{name = name, command = strings.join(strings.fields(said[.Command], context.temp_allocator), " ")}
		act.tool, _, act.action = strings.partition(said[.Tool], " ")
		act.action = strings.trim_space(act.action)
		if problem = act_in(r, e, &act); problem != "" {
			return
		}
		for other in acts {
			if act.command != "" && strings.equal_fold(act.command, other.command) {
				return fmt.aprintf("%s: %s and %s are both /%s", at, other.name, name, act.command)
			}
			if act.tool != "" && other.tool == act.tool && (other.action == act.action || other.action == "" || act.action == "") {
				return fmt.aprintf("%s: %s and %s are both the tool %s", at, other.name, name, strings.trim_space(fmt.tprintf("%s %s", act.tool, act.action)) if other.action == act.action else fmt.tprintf("%s, which is one thing or has actions", act.tool))
			}
		}
		append(&acts, act)
		if act.tool != "" {
			if problem = tool_of(&tools, act); problem != "" {
				return fmt.aprintf("%s: %s", at, problem)
			}
		}
	}
	for &act in acts {
		if act.command == "" {
			continue
		}
		word, _, more := strings.partition(act.command, " ")
		if more == "" {
			commands[word] = first_sentence(act.about)
		} else if word not_in commands {
			commands[word] = c.about
		}
	}
	for name in sorted_keys(wire.Value(tools)) {
		if wire.str(tools, name, "description") == "" {
			return fmt.aprintf("the tool %s has actions, and nothing says what it is for: @(tool = \"%s\") NAME :: \"what it does and when to call it\"", name, name)
		}
		if wire.at(tools, name, "actions") == nil && wire.at(tools, name, "parameters") == nil {
			return fmt.aprintf("the tool %s has a description, and no procedure with @(tool = \"%s ACTION\")", name, name)
		}
		if wire.at(tools, name, "actions") != nil {
			if problem = actions_flaw(wire.at(tools, name), name); problem != "" {
				return
			}
		}
	}
	on := make(json.Array)
	for part in events {
		if strings.has_prefix(part.name, EVENT_PREFIX) {
			append(&on, wire.Value(part.name[len(EVENT_PREFIX):]))
		}
	}
	whole["settings"], whole["tools"], whole["commands"], whole["every"], whole["on"] = settings, tools, commands, every, on
	c.manifest = whole
	for part in events {
		if part.name == ON_RUN && len(every) > 0 {
			return strings.clone("it has both an every and an on run: the cell has one thread, so run would keep the jobs from it")
		}
		if strings.has_prefix(part.name, JOB_PREFIX) {
			if _, _, problem = pace(c.manifest, part.own); problem != "" {
				return
			}
		}
	}
	c.acts = acts[:]
	parts := make([dynamic]Part, 0, len(events) + len(acts))
	append(&parts, ..events[:])
	for &act in c.acts {
		append(&parts, Part{name = act.name, own = act.name, tool = act.tool, action = act.action, act = &act})
	}
	c.parts = parts[:]
	c.names = names_of(c)
	c.examples, problem = examples_in(r)
	return
}

@(private)
Attribute :: enum {
	Command,
	Tool,
	On,
	Every,
	Channel,
}

// in_order is what the package declares as it stands in its files.
@(private)
in_order :: proc(r: ^Reader) -> []doc.Entity {
	found := make([]doc.Entity, len(r.own), context.temp_allocator)
	for entry, i in r.own {
		found[i] = r.entities[entry.entity]
	}
	context.user_ptr = r
	slice.sort_by(found, proc(a, b: doc.Entity) -> bool {
		r := (^Reader)(context.user_ptr)
		if a.pos.file != b.pos.file {
			return doc.from_string(r.h, r.files[a.pos.file].name) < doc.from_string(r.h, r.files[b.pos.file].name)
		}
		return a.pos.offset < b.pos.offset
	})
	return found
}

// placed is a declaration's place, as the compiler writes one.
@(private)
placed :: proc(r: ^Reader, e: doc.Entity) -> string {
	path := doc.from_string(r.h, r.files[e.pos.file].name)
	return fmt.tprintf("%s(%d)", path[strings.last_index_any(path, `/\`) + 1:], e.pos.line)
}

// constant is the value of a constant expression: a literal, the name of a
// constant here that is one, texts that are added, and lengths of time.
@(private)
constant :: proc(r: ^Reader, source: string, depth := 0) -> (value: wire.Value) {
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "", quiet)
	negative := false
	joined := tokenizer.Token_Kind.Invalid
	for {
		token := tokenizer.scan(&t)
		if token.kind == .Semicolon || token.kind == .EOF {
			return value
		}
		each: wire.Value
		#partial switch token.kind {
		case .Add, .Mul:
			if value == nil || joined != .Invalid {
				return nil
			}
			joined = token.kind
			continue
		case .Sub:
			negative = true
			continue
		case .String:
			text, _, err := strconv.unquote_string(token.text)
			if err != nil {
				return nil
			}
			each = text
		case .Integer:
			n, ok := strconv.parse_i64(token.text)
			if !ok {
				return nil
			}
			each = -n if negative else n
		case .Float:
			n, ok := strconv.parse_f64(token.text)
			if !ok {
				return nil
			}
			each = -n if negative else n
		case .Ident:
			switch token.text {
			case "true", "false":
				each = token.text == "true"
			case "nil":
				each = json.Null{}
			case "time":
				tokenizer.scan(&t)
				unit := tokenizer.scan(&t).text
				number, _ := value.(i64)
				if joined != .Mul && value != nil {
					return nil
				}
				if value == nil {
					number = 1
				}
				for known in ([][2]string{{"Millisecond", "ms"}, {"Second", "s"}, {"Minute", "m"}, {"Hour", "h"}}) {
					if known[0] == unit {
						each = fmt.aprintf("%d%s", number, known[1])
					}
				}
				value, joined = nil, .Invalid
			case:
				for entry in r.own {
					e := r.entities[entry.entity]
					if e.kind == .Constant && doc.from_string(r.h, entry.name) == token.text && depth < 10 {
						each = constant(r, doc.from_string(r.h, e.init_string), depth + 1)
					}
				}
			}
		case .Open_Brace:
			each = json.Null{}
			if tokenizer.scan(&t).kind != .Close_Brace {
				return nil
			}
		}
		if each == nil {
			return nil
		}
		if value == nil {
			value = each
			continue
		}
		one, is_text := value.(string)
		other, is_other := each.(string)
		if joined != .Add || !is_text || !is_other {
			return nil
		}
		value, joined = strings.concatenate({one, other}), .Invalid
	}
}

// settings_in reads the struct Settings.
@(private)
settings_in :: proc(r: ^Reader, e: doc.Entity, settings: ^json.Object) -> (problem: string) {
	schema: json.Object
	if schema, problem = schema_of(r, e.type, fmt.tprintf("%s: Settings", placed(r, e)), true); problem != "" {
		return
	}
	for key, said in wire.object(schema, "properties") {
		if wire.str(said, "doc") == "" {
			return fmt.aprintf("%s: the setting %s needs a doc:\"what it is for\" in its tag, which the operator reads", placed(r, e), key)
		}
		if problem = flaw(said, fmt.tprintf("settings.%s", key), true); problem != "" {
			return
		}
		settings[key] = said
	}
	for each in wire.array(schema, "required") {
		field := settings[each.(string) or_else ""].(json.Object)
		field["required"] = true
		settings[each.(string) or_else ""] = field
	}
	return
}

// TAGS are what the tag of a field may say.
@(private, rodata)
TAGS := []string{"default", "doc", "required", "minimum", "maximum", "secret", "env", "json"}

// schema_of describes a type of Odin's as JSON. A Maybe is described as what it
// may be. is_setting has a struct's fields told as settings are.
@(private)
schema_of :: proc(r: ^Reader, index: doc.Type_Index, at: string, is_setting := false) -> (schema: json.Object, problem: string) {
	t := r.types[index]
	name := doc.from_string(r.h, t.name)
	of := doc.from_array(r.h, t.types)
	schema = make(json.Object)
	#partial switch t.kind {
	case .Named:
		switch {
		case name == "Value":
			return
		case name == "Object":
			schema["type"] = "object"
			return
		case name == "Array":
			schema["type"] = "array"
			return
		case name == "Duration":
			schema["type"], schema["pattern"] = "string", wire.TIME_WORD
			return
		}
		return schema_of(r, of[0], at, is_setting)
	case .Union:
		// A Maybe: its one variant.
		if len(of) == 1 {
			return schema_of(r, of[0], at)
		}
	case .Basic:
		switch name {
		case "string":
			schema["type"] = "string"
			return
		case "bool":
			schema["type"] = "boolean"
			return
		case "f64", "f32":
			schema["type"] = "number"
			return
		case "int", "i64", "i32", "i16", "i8", "uint", "u64", "u32", "u16", "u8":
			schema["type"] = "integer"
			if name[0] == 'u' {
				schema["minimum"] = i64(0)
			}
			return
		}
	case .Enum:
		names := make(json.Array)
		for each in doc.from_array(r.h, t.entities) {
			append(&names, wire.Value(wire.enum_word(doc.from_string(r.h, r.entities[each].name), context.allocator)))
		}
		schema["type"], schema["enum"] = "string", names
		return
	case .Slice:
		schema["type"] = "array"
		schema["items"], problem = schema_of(r, of[0], at)
		return
	case .Struct:
		properties, required := make(json.Object), make(json.Array)
		tags := doc.from_array(r.h, t.tags)
		for each, i in doc.from_array(r.h, t.entities) {
			field := r.entities[each]
			key := doc.from_string(r.h, field.name)
			where_ := fmt.tprintf("%s.%s", at, key)
			tag := reflect.Struct_Tag(doc.from_string(r.h, tags[i])) if i < len(tags) else ""
			said: json.Object
			if said, problem = schema_of(r, field.type, where_); problem != "" {
				return
			}
			if said, problem = tagged(said, tag, where_, is_setting); problem != "" {
				return
			}
			if named := reflect.struct_tag_get(tag, "json"); named != "" {
				key = named
			}
			_, has_usual := said["default"]
			if reflect.struct_tag_get(tag, "required") != "" {
				append(&required, wire.Value(key))
			} else if _, is_enum := said["enum"]; is_enum && !has_usual && !is_maybe(r, field.type) {
				return nil, fmt.aprintf("%s: without a default nothing would tell its first name from none at all; give it one, or make it a Maybe", where_)
			}
			properties[key] = said
		}
		schema["type"], schema["properties"], schema["additionalProperties"] = "object", properties, false
		if len(required) > 0 {
			schema["required"] = required
		}
		return
	}
	return nil, fmt.aprintf("%s: there are no words for its type%s. Use string, int, f64, bool, an enum, time.Duration, a struct, a slice of these, wire.Value for any JSON, or a Maybe of one", at, fmt.tprintf(" %s", name) if name != "" else "")
}

@(private)
is_maybe :: proc(r: ^Reader, index: doc.Type_Index) -> bool {
	return strings.has_prefix(doc.from_string(r.h, r.types[index].name), "Maybe(")
}

// tagged adds to a field's description what its tag says.
@(private)
tagged :: proc(schema: json.Object, tag: reflect.Struct_Tag, at: string, is_setting: bool) -> (said: json.Object, problem: string) {
	said = schema
	known := 0
	for key in TAGS {
		text, given := reflect.struct_tag_lookup(tag, key)
		if !given {
			continue
		}
		known += 1
		// It is a part of what it is given if nothing in it is escaped, so that has to last.
		plain, _, _ := strconv.unquote_string(fmt.aprintf("\"%s\"", text))
		switch key {
		case "default":
			kind := wire.str(said, "type")
			usual := wire.usual_value(text, kind == "string")
			if usual == nil {
				return nil, fmt.aprintf("%s: default:%q is not JSON", at, text)
			}
			said["default"] = usual
			if problem = amiss(said, usual, ""); problem != "" {
				return nil, fmt.aprintf("%s: its default%s", at, problem)
			}
		case "doc":
			said["doc" if is_setting else "description"] = plain
		case "minimum", "maximum":
			bound := wire.usual_value(text, false)
			if is := kind_of(bound); is != "integer" && is != "number" {
				return nil, fmt.aprintf("%s: %s:%q is no number", at, key, text)
			}
			said[least_of(type_of(said) == "string") if key == "minimum" else key] = bound
		case "secret":
			said["type"] = "secret"
		case "env":
			said["env"] = plain
		}
	}
	// The rest of it would be passed over without a word.
	if strings.count(strings.trim_space(string(tag)), `:"`) > known {
		for word in strings.split(string(tag), " ", context.temp_allocator) {
			if key, colon, _ := strings.partition(word, `:"`); colon != "" && !slice.contains(TAGS, key) {
				return nil, fmt.aprintf("%s: its tag says %s, and a tag can say %s", at, key, strings.join(TAGS, ", ", context.temp_allocator))
			}
		}
	}
	return
}

// least_of is what a schema calls the lower bound: of a text it is its length.
@(private)
least_of :: proc(is_text: bool) -> string {
	return "minLength" if is_text else "minimum"
}

@(private)
event_part :: proc(event: string) -> (part: Part, problem: string) {
	b := strings.builder_make(context.temp_allocator)
	for each in EVENTS {
		name := each[0][len(EVENT_PREFIX):]
		if name == event {
			return {name = each[0], form = each[1], call = each[2]}, ""
		}
		fmt.sbprintf(&b, "%s%s", ", " if strings.builder_len(b) > 0 else "", name)
	}
	return {}, fmt.aprintf("there is no event %q, but %s", event, strings.to_string(b))
}

// has_form compares a procedure's types with a form's, whatever its parameters are called.
@(private)
has_form :: proc(r: ^Reader, e: doc.Entity, form: string) -> bool {
	b := strings.builder_make(context.temp_allocator)
	lists := doc.from_array(r.h, r.types[e.type].types)
	for list, i in lists {
		if i == 1 && len(doc.from_array(r.h, r.types[list].entities)) > 0 {
			strings.write_string(&b, "-> ")
		}
		for each in doc.from_array(r.h, r.types[list].entities) {
			fmt.sbprintf(&b, "%s ", doc.from_string(r.h, r.types[r.entities[each].type].name))
		}
	}
	wants := strings.builder_make(context.temp_allocator)
	takes, _, gives := strings.partition(strings.trim_prefix(form, "proc("), ")")
	if _, colon, type := strings.partition(takes, ": "); colon != "" {
		fmt.sbprintf(&wants, "%s ", strings.trim_prefix(type, "cell."))
	}
	if gives != "" {
		fmt.sbprintf(&wants, "%s ", strings.trim_space(gives))
	}
	return strings.to_string(b) == strings.to_string(wants)
}

// act_in reads what a procedure takes and says of itself.
@(private)
act_in :: proc(r: ^Reader, e: doc.Entity, act: ^Act) -> (problem: string) {
	at := placed(r, e)
	word, _, _ := strings.partition(act.command, " ")
	switch {
	case act.command != "" && !is_word(word):
		return fmt.aprintf("%s: /%s: a command is a word of letters, digits and _, and may have more behind it", at, act.command)
	case act.tool != "" && !is_word(act.tool):
		return fmt.aprintf("%s: %q cannot name a tool: letters, digits and _, a letter first", at, act.tool)
	case strings.contains(act.action, " "):
		return fmt.aprintf("%s: %q cannot name an action: one word", at, act.action)
	}
	lists := doc.from_array(r.h, r.types[e.type].types)
	given := doc.from_array(r.h, r.types[lists[1]].entities)
	gives := doc.from_string(r.h, r.types[r.entities[given[0]].type].name) if len(given) == 1 else ""
	if gives != "Answer" && gives != "string" && !(gives == "Reply" && act.tool == "") {
		return fmt.aprintf("%s: %s must answer with one cell.Answer, or a string%s", at, act.name, "; a cell.Reply only as a command that is no tool" if gives == "Reply" else "")
	}
	params := doc.from_array(r.h, r.types[lists[0]].entities)
	takes := make([]Taken, len(params))
	for each, i in params {
		p := r.entities[each]
		it := &takes[i]
		it.name = doc.from_string(r.h, p.name)
		here := fmt.tprintf("%s: %s of %s", at, it.name, act.name)
		if it.name == "action" || it.name == "example" || it.name == "wrong" {
			return fmt.aprintf("%s: that name has a meaning of its own; take another", here)
		}
		if .Param_Ellipsis in p.flags {
			return fmt.aprintf("%s: a list is a slice, []T, and not ..T", here)
		}
		if it.schema, problem = schema_of(r, p.type, here); problem != "" {
			return
		}
		usual := doc.from_string(r.h, p.init_string)
		it.needed = usual == "" && !is_maybe(r, p.type)
		if usual == "" {
			continue
		}
		if _, is_enum := it.schema["enum"]; is_enum && usual != "nil" {
			it.usual = wire.enum_word(usual[strings.last_index_byte(usual, '.') + 1:], context.allocator)
		} else {
			it.usual = constant(r, usual)
		}
		if it.usual == nil || amiss(it.schema, it.usual, "") != "" {
			if _, is_null := it.usual.(json.Null); !is_null {
				return fmt.aprintf("%s: its default, %s, must be a literal of its type, or a constant here that is one", here, usual)
			}
		}
		// What is empty anyway need not be said.
		switch v in it.usual {
		case json.Null:
			it.usual = nil
		case string:
			if v == "" {
				it.usual = nil
			}
		case bool, i64, f64, json.Array, json.Object:
		}
		if no, is_bool := it.usual.(bool); is_bool && !no {
			it.usual = nil
		}
		if it.usual != nil {
			it.schema["default"] = it.usual
		}
	}
	lines: json.Object
	if act.about, lines, problem = comment_of(r, e, act.name, takes); problem != "" {
		return
	}
	if act.about == "" {
		return fmt.aprintf("%s: %s needs a comment above it that says what it does", at, act.name)
	}
	for &it in takes {
		if line, there := lines[it.name].(json.Object); there {
			for key, value in line {
				it.schema[key] = value
			}
		}
		if it.usual != nil {
			if problem = amiss(it.schema, it.usual, ""); problem != "" {
				return fmt.aprintf("%s: %s of %s: its default%s", at, it.name, act.name, problem)
			}
		}
	}
	act.takes = takes
	return
}

// comment_of reads the comment above a declaration: what it does, and behind
// that a line for each thing that is said of a parameter, as "id: the job's
// number" or with its bounds "days (1..30): how long", and for each example, as
// "example: 3 -> paused" or "wrong: 99 -> no job". A line goes on until the next
// one of these or an empty one.
@(private)
comment_of :: proc(r: ^Reader, e: doc.Entity, part: string, takes: []Taken) -> (about: string, lines: json.Object, problem: string) {
	at := placed(r, e)
	lines = make(json.Object)
	text := strings.builder_make()
	key := ""
	for whole in strings.split_lines(strings.trim_space(doc.from_string(r.h, e.docs)), context.temp_allocator) {
		line := strings.trim_space(whole)
		head, colon, rest := strings.partition(line, ":")
		name, _, bounds := strings.partition(head, " ")
		is_line := colon != "" && (rest == "" || rest[0] == ' ') && (bounds == "" || strings.contains(bounds, "..")) && (is_word(name) || part == "" && name != "") && name[0] >= 'a'
		if !is_line {
			if line == "" {
				if key == "" && strings.builder_len(text) > 0 {
					strings.write_string(&text, "\n")
				}
				key = ""
			} else if key != "" {
				said := lines[key].(json.Object)
				said["description"] = strings.trim_space(fmt.aprintf("%s %s", wire.str(lines[key], "description"), line))
				lines[key] = said
			} else {
				said := strings.to_string(text)
				fmt.sbprintf(&text, "%s%s", " " if said != "" && !strings.has_suffix(said, "\n") else "", line)
			}
			continue
		}
		rest = strings.trim_space(rest)
		if part != "" && (name == "example" || name == "wrong") {
			call, arrow, want := rest, "", ""
			if i := strings.last_index(rest, "->"); i >= 0 {
				call, arrow, want = strings.trim_space(rest[:i]), "->", strings.trim_space(rest[i + 2:])
			}
			if arrow == "" {
				return "", nil, fmt.aprintf("%s: %q needs what it is to answer: %s: WORDS -> a text the answer has in it", at, line, name)
			}
			append(&r.examples, Written_Example{part, strings.clone(call), strings.clone(want), name == "wrong", strings.clone(at)})
			key = ""
			continue
		}
		known := part == ""
		is_text := false
		for it in takes {
			if it.name == name {
				known, is_text = true, type_of(it.schema) == "string"
			}
		}
		if !known {
			return "", nil, fmt.aprintf("%s: the comment says what %q is, and there is no parameter of that name", at, name)
		}
		said := make(json.Object)
		if rest != "" {
			said["description"] = strings.clone(rest)
		}
		low, _, high := strings.partition(strings.trim(bounds, "()"), "..")
		for bound, i in ([]string{low, high}) {
			if bound != "" {
				n := constant(r, bound)
				if n == nil {
					return "", nil, fmt.aprintf("%s: the bounds of %s are numbers: %s (1..30): …", at, name, name)
				}
				if is_text && i == 1 {
					return "", nil, fmt.aprintf("%s: %s is a text, and has a least length only: %s (1..): …", at, name, name)
				}
				said["maximum" if i == 1 else least_of(is_text)] = n
			}
		}
		key = strings.clone(name)
		lines[key] = said
	}
	return strings.trim_space(strings.to_string(text)), lines, ""
}

@(private)
tool_in :: proc(tools: ^json.Object, name: string) -> json.Object {
	tool, there := tools[name].(json.Object)
	return tool if there else make(json.Object)
}

// tool_of tells of an act among the tools, as a cell.json does.
@(private)
tool_of :: proc(tools: ^json.Object, act: Act) -> (problem: string) {
	tool := tool_in(tools, act.tool)
	if act.action == "" {
		if _, described := tool["description"]; described {
			return fmt.aprintf("the tool %s has a description of its own, and %s says it in its comment", act.tool, act.name)
		}
		properties, required, parameters := make(json.Object), make(json.Array), make(json.Object)
		for it in act.takes {
			properties[it.name] = it.schema
			if it.needed {
				append(&required, wire.Value(it.name))
			}
		}
		parameters["type"], parameters["properties"], parameters["required"], parameters["additionalProperties"] = "object", properties, required, false
		tool["description"], tool["parameters"] = act.about, parameters
	} else {
		actions, _ := tool["actions"].(json.Object)
		if actions == nil {
			actions = make(json.Object)
		}
		fields := make(json.Object)
		for it in act.takes {
			field := make(json.Object)
			for key, value in it.schema {
				field[key] = value
			}
			if it.needed {
				field["required"] = true
			}
			fields[it.name] = field
		}
		actions[act.action] = fields
		tool["actions"] = actions
	}
	tools[act.tool] = tool
	return
}

// names_of is what the host calls the parts by: a command and a tool by its
// first word, whatever is behind that.
@(private)
names_of :: proc(c: ^Cell) -> []string {
	names := make([dynamic]string)
	add :: proc(names: ^[dynamic]string, prefix, name: string) {
		if whole := fmt.tprintf("%s%s", prefix, name); !slice.contains(names[:], whole) {
			append(names, strings.clone(whole))
		}
	}
	for p in c.parts {
		switch {
		case p.act == nil:
			add(&names, "", fmt.tprintf("%s%s", TOOL_PREFIX, p.tool) if p.tool != "" else p.name)
		case:
			if p.act.tool != "" {
				add(&names, TOOL_PREFIX, p.act.tool)
			}
			if word, _, _ := strings.partition(p.act.command, " "); word != "" {
				add(&names, COMMAND_PREFIX, word)
			}
		}
	}
	return names[:]
}

// sentence_in is what a cell is for: the first sentence above the package line of
// its file NAME.odin. It is read without the compiler, for who only lists cells.
@(private)
sentence_in :: proc(folder, name: string) -> (about, problem: string) {
	file := main_file(name)
	data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, file), context.allocator)
	if err != nil {
		return "", fmt.aprintf("it has neither a cell.json nor the file %s, which says above its package line what the cell is for", file)
	}
	if about = sentence_of(string(data)); about == "" {
		problem = fmt.aprintf("%s needs a comment above its package line: a sentence that says what the cell is for", file)
	}
	return
}

@(private)
main_file :: proc(name: string) -> string {
	word, _ := strings.replace_all(name, "-", "_", context.temp_allocator)
	return fmt.tprintf("%s.odin", word)
}

@(private)
sentence_of :: proc(source: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	rest := source
	for line in strings.split_lines_iterator(&rest) {
		if strings.has_prefix(line, "package ") {
			break
		}
		if strings.has_prefix(line, "//") {
			fmt.sbprintf(&b, "%s\n", strings.trim_space(line[2:]))
		} else {
			// Only what is right above it.
			strings.builder_reset(&b)
		}
	}
	paragraph, _, _ := strings.partition(strings.trim_space(strings.to_string(b)), "\n\n")
	joined, _ := strings.replace_all(paragraph, "\n", " ", context.temp_allocator)
	return strings.clone(first_sentence(joined))
}

// first_sentence has no period, as what stands in a list has none. Three in a row end none.
@(private)
first_sentence :: proc(text: string) -> string {
	line, _, _ := strings.partition(text, "\n")
	for c, i in line {
		if c == '.' && (i + 1 == len(line) || line[i + 1] == ' ') && !strings.has_suffix(line[:i], ".") {
			return line[:i]
		}
	}
	return line
}
