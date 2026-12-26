package port

import "../wire"
import "core:fmt"
import "core:odin/tokenizer"
import "core:os"
import "core:slice"
import "core:strings"

// Result is the files of the Odin cell, by name, and what a person hears of it.
Result :: struct {
	files:              [dynamic][2]string,
	// The functions and other forms left to translate, and their lines.
	left, lines:        int,
	settings, tools:    int,
	commands, constants: int,
}

// Item is a definition of the cell that is not data.
@(private)
Item :: struct {
	name, kind, source, file: string,
	form:                     Form,
	seen:                     bool,
}

@(private)
Source :: struct {
	name, text: string,
	forms:      []Form,
}

@(private)
Port :: struct {
	name:      string,
	sources:   []Source,
	names:     Names,
	contracts: map[string]Form,
	items:     [dynamic]Item,
	index:     map[string]int,
	// What a person must know that the files do not say by themselves.
	notes:     [dynamic]string,
	constants: strings.Builder,
	entries:   strings.Builder,
	taken:     map[string]bool,
	result:    Result,
}

// cell_name is what a folder's cell is called here.
cell_name :: proc(folder: string) -> string {
	base := folder[strings.last_index_byte(strings.trim_right(folder, "/"), '/') + 1:]
	return strings.trim_prefix(strings.to_lower(strings.trim_right(base, "/")), "nodecode-")
}

// port reads the cell in a folder. It allocates freely: give it an arena.
port :: proc(folder, name: string) -> (result: Result, problem: string) {
	p: Port
	p.name = name
	if p.sources, problem = sources_of(folder); problem != "" {
		return
	}
	declaration: Form
	where_: Source
	for source in p.sources {
		for form in source.forms {
			switch bare(head(form)) {
			case "defparameter", "defconstant", "define-constant", "defvar":
				if len(form.items) > 2 {
					p.names[bare(form.items[1].text)] = form.items[2]
				}
			case "define-contract":
				if len(form.items) > 1 {
					p.contracts[bare(form.items[1].text)] = form
				}
			case "define-cell":
				if declaration.items != nil {
					return {}, "it declares two cells; port them one at a time, from a folder each"
				}
				declaration, where_ = form, source
			}
		}
	}
	if declaration.items == nil {
		// One that starts itself by hand still declares its settings.
		found: for source in p.sources {
			for form in source.forms {
				if bare(head(form)) == "define-section" {
					clauses := make([]Form, 3)
					clauses[2] = form
					declaration, where_ = Form{items = clauses, start = form.start, end = form.end}, source
					break found
				}
			}
		}
		if declaration.items == nil {
			return {}, "none of its files has a define-cell or a define-section, which is what this reads"
		}
		note(&p, "It has no define-cell: it adds its tools and commands as it starts. Write their procedures and their part of cell.json by hand.")
	}
	collect(&p)
	about := description_of(folder)
	manifest: Object
	put(&manifest, "name", name)
	put(&manifest, "description", about if about != "" else fmt.tprintf("%s, from the Lisp build.", name))
	settings, tools, commands: Object
	events := make([dynamic]Value)
	summary, manual: string
	starts := false
	for clause in declaration.items[min(2, len(declaration.items)):] {
		if head(clause) == "" {
			continue
		}
		switch head(clause) {
		case ":section", "nlk:define-section", "define-section":
			settings = section(&p, clause)
		case ":tool":
			tool(&p, where_, clause, &tools)
		case ":command":
			command(&p, where_, clause, &commands)
		case ":help":
			if len(clause.items) > 3 {
				said, has_summary := valued(p.names, clause.items[2])
				text, has_text := valued(p.names, clause.items[3])
				summary, manual = said.(string) or_else "", text.(string) or_else ""
				if !has_summary || !has_text {
					note(&p, "Its `(help %s)` is built as it runs. Write it as SKILL.md: a name, a description, and the text.", clause.items[1].text)
				}
			}
		case ":settings":
			note(&p, "`:settings %s` made the settings the cell ran on. What is said in cell.json is checked before the cell starts. Do the rest where `own.settings()` is read.", slice_of(where_, clause.items[1]))
			lambda(&p, where_, clause.items[1], "read_settings")
		case ":start":
			starts = true
			target := lambda(&p, where_, clause.items[1], "start")
			append(&events, Value("start"))
			fmt.sbprintf(&p.entries, "\n// Before anything else of the cell is called. What repeats is an `every` of\n// cell.json, and what else this leaves running, on_stop :: proc() ends.\non_start :: proc() {{\n\t%s()\n}}\n", target)
		case ":hook":
			if hook(&p, where_, clause) {
				append(&events, Value("call"))
			}
		case:
			note(&p, "`%s` has no counterpart here: `%s`", head(clause), one_line(slice_of(where_, clause)))
		}
	}
	put(&manifest, "depends_on", []Value{})
	put(&manifest, "settings", settings)
	put(&manifest, "commands", commands)
	put(&manifest, "tools", tools)
	put(&manifest, "on", events[:])
	p.result.settings, p.result.tools, p.result.commands = len(settings), len(tools), len(commands)

	b := strings.builder_make()
	write_json(&b, manifest)
	strings.write_byte(&b, '\n')
	add(&p, "cell.json", strings.to_string(b))
	if manual != "" && summary != "" {
		_, mark, rest := strings.partition(summary, ": ")
		s := strings.builder_make()
		fmt.sbprintf(&s, "---\nname: %s\ndescription: ", name)
		wire.quote(&s, one_line(rest if mark != "" else summary))
		fmt.sbprintf(&s, "\n---\n\n%s\n", strings.trim_space(manual))
		add(&p, "SKILL.md", strings.to_string(s))
		note(&p, "SKILL.md is the Lisp cell's `help`, as it was. Where it tells the model to evaluate Lisp, say what to call here.")
	}
	constants_of(&p)
	add(&p, fmt.tprintf("%s.odin", identifier(name)), source_text(&p, folder, starts))
	add(&p, "PORT.md", instructions(&p, folder))
	for each in ([]string{"LICENSE", "NOTICE"}) {
		if data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, each), context.allocator); err == nil {
			add(&p, each, string(data))
		}
	}
	return p.result, ""
}

@(private)
add :: proc(p: ^Port, name, text: string) {
	append(&p.result.files, [2]string{name, text})
}

@(private)
note :: proc(p: ^Port, format: string, args: ..any) {
	append(&p.notes, fmt.aprintf(format, ..args))
}

@(private)
sources_of :: proc(folder: string) -> (sources: []Source, problem: string) {
	entries, err := os.read_all_directory_by_path(folder, context.allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", folder, err)
	}
	slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
	found := make([dynamic]Source)
	for entry in entries {
		if !strings.has_suffix(entry.name, ".lisp") {
			continue
		}
		data, read_err := os.read_entire_file(entry.fullpath, context.allocator)
		if read_err != nil {
			return nil, fmt.aprintf("%s cannot be read: %v", entry.fullpath, read_err)
		}
		forms, at, ok := read(string(data))
		if !ok {
			return nil, fmt.aprintf("%s cannot be followed from line %d", entry.fullpath, strings.count(string(data)[:at], "\n") + 1)
		}
		append(&found, Source{strings.clone(entry.name), string(data), forms})
	}
	if len(found) == 0 {
		return nil, fmt.aprintf("%s has no Lisp files", folder)
	}
	return found[:], ""
}

// collect gathers the definitions there are to translate.
@(private)
collect :: proc(p: ^Port) {
	for source in p.sources {
		before := 0
		for form in source.forms {
			// The comment above a definition goes with it.
			start := form.start
			if lead := source.text[before:start]; true {
				kept := lead
				if gap := strings.last_index(kept, "\n\n"); gap >= 0 {
					kept = kept[gap + 2:]
				}
				start -= len(strings.trim_left(kept, " \t\n"))
			}
			before = form.end
			kind := bare(head(form))
			switch kind {
			case "defpackage", "in-package", "define-peripheral", "define-cell", "define-contract", "define-section", "declaim", "export", "access":
				continue
			case "defparameter", "defconstant", "define-constant":
				if len(form.items) > 2 {
					if value, ok := valued(p.names, form.items[2]); ok && is_constant(value) {
						continue
					}
				}
			}
			item := Item{kind = kind, form = form, source = source.text[start:form.end], file = source.name}
			if len(form.items) > 1 {
				named := form.items[1]
				if named.kind == .List && len(named.items) > 0 {
					named = named.items[0]
				}
				item.name = bare(named.text)
			}
			p.index[item.name] = len(p.items)
			append(&p.items, item)
		}
	}
}

@(private)
slice_of :: proc(source: Source, form: Form) -> string {
	return source.text[form.start:form.end]
}

@(private)
one_line :: proc(text: string) -> string {
	return strings.join(strings.fields(text), " ")
}

// lambda names a clause's function: its own name, or usual for one written in
// place, which becomes something to translate.
@(private)
lambda :: proc(p: ^Port, source: Source, form: Form, usual: string) -> string {
	inner := form
	if form.kind == .Marked && len(form.items) == 1 {
		inner = form.items[0]
	}
	if inner.kind == .Symbol {
		return identifier(inner.text)
	}
	append(&p.items, Item{name = usual, kind = "lambda", form = form, source = slice_of(source, form), file = source.name})
	return identifier(usual)
}

// section is cell.json's settings. A secret, and the settings that say where it
// is, are one here.
@(private)
section :: proc(p: ^Port, clause: Form) -> (settings: Object) {
	entries := make([dynamic]Form)
	rules := make([dynamic]Form)
	for item in clause.items[min(2, len(clause.items)):] {
		if item.kind != .List || len(item.items) == 0 {
			continue
		}
		if item.items[0].kind == .Text && len(item.items) > 1 {
			append(&entries, item)
			continue
		}
		switch head(item) {
		case ":guide":
			if text, ok := valued(p.names, item.items[1]); ok {
				note(p, "What the operator was told of the settings: %s", one_line(text.(string) or_else ""))
			}
		case ":owner":
		case:
			append(&rules, item)
		}
	}
	if len(clause.items) > 1 && clause.items[1].kind == .List {
		path := strings.builder_make()
		for part, i in clause.items[1].items {
			fmt.sbprintf(&path, "%s%s", "." if i > 0 else "", part.text)
		}
		note(p, "Its settings were under `%s` in config.jsonc, and are under `cells.%s` here.", strings.to_string(path), p.name)
	}
	type_named :: proc(entries: []Form, name: string) -> (entry: Form, type: string) {
		for each in entries {
			if each.items[0].text == name {
				return each, each.items[1].text
			}
		}
		return
	}
	done := make(map[string]bool)
	for entry in entries {
		name, type := entry.items[0].text, entry.items[1].text
		base := name
		if type == ":env" {
			base = strings.trim_suffix(name, "_env")
		} else if type == ":path" && strings.has_suffix(name, "_file") {
			_, env := type_named(entries[:], fmt.tprintf("%s_env", strings.trim_suffix(name, "_file")))
			_, inline := type_named(entries[:], strings.trim_suffix(name, "_file"))
			if env == ":env" || inline == ":secret" {
				base = strings.trim_suffix(name, "_file")
			}
		}
		is_secret := type == ":secret" || base != name
		if done[base] {
			continue
		}
		done[base] = true
		said: Object
		doc, _ := key(entry, ":doc", 2)
		text := said_text(p, doc)
		required, _ := key(entry, ":required", 2)
		if is_secret {
			put(&said, "type", "secret")
			env, env_type := type_named(entries[:], fmt.tprintf("%s_env", base))
			if type == ":env" {
				env, env_type = entry, type
			}
			if env_type == ":env" {
				if usual, found := key(env, ":default", 2); found {
					if variable := said_text(p, usual); variable != "" {
						put(&said, "env", variable)
					}
				}
			}
			inline, inline_type := type_named(entries[:], base)
			if inline_type == ":secret" {
				inline_doc, _ := key(inline, ":doc", 2)
				if better := said_text(p, inline_doc); better != "" {
					text = better
				}
				note(p, "`%s` could be written into config.jsonc. Here a secret is only named: `%s_file` or `%s_env`.", base, base, base)
			}
			if required.text == "t" {
				put(&said, "required", true)
			}
			if text != "" {
				put(&said, "doc", text)
			}
			put(&settings, base, said)
			continue
		}
		json_type := "string"
		switch type {
		case ":integer":
			json_type = "integer"
		case ":boolean":
			json_type = "boolean"
		case ":list":
			json_type = "array"
		}
		put(&said, "type", json_type)
		if json_type == "array" {
			items: Object
			put(&items, "type", "string")
			put(&said, "items", items)
		}
		options: []Value
		if given, found := key(entry, ":options", 2); found {
			listed, known := valued(p.names, given)
			options, known = listed.([]Value)
			if known && all_text(options) {
				put(&said, "enum", options)
			} else {
				options = nil
				note(p, "The choices of the setting `%s` are worked out as it runs: `%s`. Write them as its \"enum\" in cell.json.", name, one_line(slice_of_any(p, given)))
			}
		}
		if usual, found := key(entry, ":default", 2); found {
			usual_value(p, &said, usual, json_type, options, name)
		}
		if least, found := key(entry, ":min", 2); found {
			if n, ok := valued(p.names, least); ok {
				put(&said, "minimum", n)
			}
		}
		if required.text == "t" {
			put(&said, "required", true)
		}
		if text != "" {
			put(&said, "doc", text)
		}
		put(&settings, name, said)
	}
	for rule in rules {
		// That a secret is named in one way only is what its type says.
		kept: bool
		for word in rule.items[1:] {
			plain := strings.trim_suffix(strings.trim_suffix(word.text, "_env"), "_file")
			known, _ := at(settings, plain)
			type, _ := at(known.(Object) or_else nil, "type")
			kept ||= word.kind != .Text || (type.(string) or_else "") != "secret"
		}
		if kept || head(rule) != ":one-of" {
			note(p, "The settings had a rule that cell.json cannot say: `%s`. Check it where `own.settings()` is read.", one_line(slice_of_any(p, rule)))
		}
	}
	return
}

@(private)
said_text :: proc(p: ^Port, form: Form) -> string {
	value, _ := valued(p.names, form)
	return value.(string) or_else ""
}

@(private)
all_text :: proc(values: []Value) -> bool {
	for value in values {
		if _, ok := value.(string); !ok {
			return false
		}
	}
	return len(values) > 0
}

// usual_value writes a default, when it is one the type can have.
@(private)
usual_value :: proc(p: ^Port, said: ^Object, form: Form, type: string, options: []Value, name: string) {
	value, ok := valued(p.names, form)
	fits: bool
	switch type {
	case "string":
		text, is_text := value.(string)
		fits = is_text
		if options != nil {
			fits = false
			for option in options {
				fits ||= option.(string) == text && is_text
			}
			if is_text && !fits {
				note(p, "The default of `%s`, %q, is none of its choices: read an unset one as that.", name, text)
				return
			}
		}
	case "integer":
		_, fits = value.(i64)
	case "number":
		_, fits = value.(f64)
		if !fits {
			_, fits = value.(i64)
		}
	case "boolean":
		_, fits = value.(bool)
		if _, no := value.(Nil); no || form.text == ":false" {
			value, fits, ok = false, true, true
		}
	case "array":
		_, fits = value.([]Value)
		if _, none := value.(Nil); none {
			value, fits = []Value{}, true
		}
	}
	if ok && fits {
		put(said, "default", value)
		return
	}
	if _, none := value.(Nil); ok && none {
		// No default is what nil says of any other type.
		return
	}
	note(p, "The default of `%s` is not one cell.json can say: `%s`", name, one_line(slice_of_any(p, form)))
}

// slice_of_any finds the file a form was read from: its text, or its items, lie
// in one place only.
@(private)
slice_of_any :: proc(p: ^Port, form: Form) -> string {
	holds :: proc(outer, inner: Form) -> bool {
		if outer.start == inner.start && outer.end == inner.end && raw_data(outer.items) == raw_data(inner.items) && raw_data(outer.text) == raw_data(inner.text) {
			return true
		}
		for item in outer.items {
			if holds(item, inner) {
				return true
			}
		}
		return false
	}
	for source in p.sources {
		for each in source.forms {
			if holds(each, form) {
				return slice_of(source, form)
			}
		}
	}
	return form.text
}

@(private)
contract_schema :: proc(p: ^Port, name: string, depth := 0) -> (schema: Object, about: string, ok: bool) {
	form := p.contracts[name] or_return
	if depth > 8 {
		return
	}
	properties: Object
	required := make([dynamic]Value)
	closed: bool
	for item in form.items[2:] {
		if item.kind != .List || len(item.items) < 2 {
			continue
		}
		if item.items[0].kind != .Text {
			switch head(item) {
			case ":doc":
				about = said_text(p, item.items[1])
			case ":unknown":
				closed = item.items[1].text == ":refuse"
			}
			continue
		}
		member: Object
		called, type := item.items[0].text, strings.trim_prefix(item.items[1].text, ":")
		of, has_of := key(item, ":of", 2)
		if type == "object" && has_of {
			nested, _, found := contract_schema(p, bare(of.text), depth + 1)
			if found {
				member = nested
			}
		}
		if len(member) == 0 && type != "any" {
			put(&member, "type", "string" if type == "text" else type)
		}
		if type == "text" {
			put(&member, "minLength", i64(1))
		}
		options: []Value
		if given, found := key(item, ":options", 2); found {
			listed, _ := valued(p.names, given)
			options, _ = listed.([]Value)
			if len(options) > 0 {
				put(&member, "enum", options)
			} else {
				note(p, "The choices of `%s` in `%s` are worked out as it runs: `%s`. Write them as its \"enum\" in cell.json.", called, name, one_line(slice_of_any(p, given)))
			}
		}
		if type == "array" && has_of {
			if of.text[0] == ':' {
				if element := of.text[1:]; element != "any" {
					items: Object
					put(&items, "type", "string" if element == "text" else element)
					put(&member, "items", items)
				}
			} else if nested, _, found := contract_schema(p, bare(of.text), depth + 1); found {
				put(&member, "items", nested)
			}
		}
		if usual, found := key(item, ":default", 2); found {
			// An empty text is none, and so is a default of one.
			if type != "text" || said_text(p, usual) != "" {
				usual_value(p, &member, usual, "string" if type == "text" else type, options, called)
			}
		}
		if doc, found := key(item, ":doc", 2); found {
			if text := said_text(p, doc); text != "" {
				put(&member, "description", text)
			}
		}
		if must, _ := key(item, ":required", 2); must.text == "t" {
			append(&required, called)
		}
		put(&properties, called, member)
	}
	put(&schema, "type", "object")
	put(&schema, "properties", properties)
	if len(required) > 0 {
		put(&schema, "required", required[:])
	}
	if closed {
		put(&schema, "additionalProperties", false)
	}
	return schema, about, true
}

// listed_schema reads the two ways cells commonly wrote a schema by a function of
// their own: (NAME DESCRIPTION) for a tool that takes nothing, and (NAME
// DESCRIPTION '((MEMBER TYPE DOC REQUIRED) ...)).
@(private)
listed_schema :: proc(p: ^Port, given: Form) -> (schema: Object, about: string, ok: bool) {
	form := given
	if form.kind == .Symbol {
		form = p.names[bare(form.text)] or_return
	}
	name := bare(head(form))
	if !strings.contains(name, "schema") && !strings.contains(name, "argument") || len(form.items) < 2 {
		return
	}
	about = said_text(p, form.items[1])
	if about == "" {
		return
	}
	properties: Object
	required := make([dynamic]Value)
	switch {
	case len(form.items) == 2 && strings.contains(name, "no-arg"):
	case len(form.items) == 3:
		listed := valued(p.names, form.items[2]) or_return
		for each in listed.([]Value) or_return {
			row := each.([]Value) or_return
			if len(row) < 3 || len(row) > 4 {
				return
			}
			member: Object
			called, type := row[0].(string) or_return, row[1].(string) or_return
			doc := row[2].(string) or_return
			switch type {
			case "string", "integer", "number", "boolean", "array", "object":
			case:
				return
			}
			put(&member, "type", type)
			put(&member, "description", doc)
			put(&properties, called, member)
			if len(row) == 4 {
				must := row[3].(bool) or_else false
				if _, optional := row[3].(Nil); !must && !optional {
					return
				}
				if must {
					append(&required, called)
				}
			}
		}
	case:
		return
	}
	put(&schema, "type", "object")
	put(&schema, "properties", properties)
	if len(required) > 0 {
		put(&schema, "required", required[:])
	}
	return schema, about, true
}

@(private)
tool :: proc(p: ^Port, source: Source, clause: Form, tools: ^Object) {
	if len(clause.items) < 4 {
		return
	}
	given, known := valued(p.names, clause.items[1])
	name := given.(string) or_else ""
	if !known || name == "" || identifier(name) != name {
		note(p, "A tool's name is not one an Odin procedure can carry: `%s`. Write it by hand.", one_line(slice_of_any(p, clause)))
		return
	}
	said: Object
	schema, about := Object{}, ""
	ok: bool
	form := clause.items[2]
	if strings.has_suffix(head(form), "contract") && len(form.items) > 1 {
		contract := form.items[1]
		if contract.kind == .Marked {
			contract = contract.items[0]
		}
		schema, about, ok = contract_schema(p, bare(contract.text))
	} else if value, worked := valued(p.names, form); worked {
		// (list :description TEXT :parameters SCHEMA), or the schema by itself.
		if plist, is_list := value.([]Value); is_list {
			for i := 0; i + 1 < len(plist); i += 2 {
				word, _ := plist[i].(Keyword)
				switch word.name {
				case "description":
					about = plist[i + 1].(string) or_else ""
				case "parameters":
					schema, ok = plist[i + 1].(Object)
				}
			}
		} else if schema, ok = value.(Object); ok {
			text, _ := at(schema, "description")
			about = text.(string) or_else ""
		}
	}
	if !ok {
		schema, about, ok = listed_schema(p, form)
	}
	put(&said, "description", about)
	target := lambda(p, source, clause.items[3], fmt.tprintf("%s_answer", name))
	entry := fmt.tprintf("tool_%s", name)
	fmt.sbprintf(&p.entries, "\n%s :: proc(call: own.%s_Call) -> cell.Answer {{\n\treturn %s(call)\n}}\n", entry, strings.to_ada_case(name), target)
	if ok {
		put(&said, "parameters", schema)
	} else {
		note(p, "The parameters of the tool `%s` are worked out as it runs: `%s`. Write its \"parameters\" in cell.json; without them the cell is refused.", name, one_line(slice_of_any(p, form)))
	}
	put(tools, name, said)
}

@(private)
command :: proc(p: ^Port, source: Source, clause: Form, commands: ^Object) {
	if len(clause.items) < 3 {
		return
	}
	name := said_text(p, clause.items[1])
	word := identifier(name)
	if name == "" {
		note(p, "A command's name is worked out as it runs: `%s`. Write it by hand.", one_line(slice_of_any(p, clause)))
		return
	}
	if word != name {
		note(p, "`/%s` is `/%s` here: a command is named by its procedure.", name, word)
	}
	about, _ := key(clause, ":description", 3)
	said := said_text(p, about)
	put(commands, word, said if said != "" else fmt.tprintf("the /%s of the Lisp build", name))
	target := lambda(p, source, clause.items[2], fmt.tprintf("%s_answer", word))
	fmt.sbprintf(&p.entries, "\ncommand_%s :: proc(args: string) -> cell.Answer {{\n\treturn %s(args)\n}}\n", word, target)
}

@(private)
hook :: proc(p: ^Port, source: Source, clause: Form) -> (calls: bool) {
	if len(clause.items) < 3 {
		return
	}
	if clause.items[1].text != ":tool" {
		note(p, "It hooks `%s`, which has no hook here: `%s`. There is on_call, before a call, on_prompt, on_news, before a request, and on_turn, after a turn; cell.json lists each under \"on\".", slice_of(source, clause.items[1]), one_line(slice_of(source, clause)))
		return
	}
	if p.taken["on_call"] {
		note(p, "It hooks the tools twice; call `%s` from on_call too.", one_line(slice_of(source, clause.items[2])))
		return
	}
	p.taken["on_call"] = true
	target := lambda(p, source, clause.items[2], "tool_hook")
	fmt.sbprintf(&p.entries, "\n// The Lisp hook ran the call itself with `next`. This one is asked before it: \"\"\n// lets it run, and anything else is why not.\non_call :: proc(call: cell.Call) -> string {{\n\treturn %s(call)\n}}\n", target)
	note(p, "The Lisp `:tool` hook could see and change a call's result. on_call only lets a call run or refuses it.")
	return true
}

@(private)
is_constant :: proc(value: Value) -> bool {
	switch v in value {
	case string, i64, f64:
		return true
	case bool:
		return v
	case []Value:
		return all_text(v)
	case Nil, Keyword, Object:
	}
	return false
}

// constants_of writes what was a literal as one here.
@(private)
constants_of :: proc(p: ^Port) {
	b := &p.constants
	written := make(map[string]bool)
	for source in p.sources {
		for form in source.forms {
			switch bare(head(form)) {
			case "defparameter", "defconstant", "define-constant":
			case:
				continue
			}
			if len(form.items) < 3 {
				continue
			}
			value, ok := valued(p.names, form.items[2])
			if !ok || !is_constant(value) {
				continue
			}
			name := strings.to_upper(identifier(form.items[1].text))
			if written[name] {
				note(p, "`%s` is defined twice under one Odin name, %s; the first is written.", form.items[1].text, name)
				continue
			}
			written[name] = true
			p.result.constants += 1
			strings.write_byte(b, '\n')
			if len(form.items) > 3 && form.items[3].kind == .Text {
				doc := form.items[3].text
				for line in strings.split_lines_iterator(&doc) {
					fmt.sbprintf(b, "// %s\n", strings.trim_space(line))
				}
			}
			#partial switch v in value {
			case string:
				fmt.sbprintf(b, "%s :: ", name)
				literal(b, v)
				strings.write_byte(b, '\n')
			case []Value:
				fmt.sbprintf(b, "@(rodata)\n%s := []string{{\n", name)
				for item in v {
					strings.write_byte(b, '\t')
					literal(b, item.(string))
					strings.write_string(b, ",\n")
				}
				strings.write_string(b, "}\n")
			case f64:
				fmt.sbprintf(b, "%s :: %v\n", name, v)
			case i64:
				fmt.sbprintf(b, "%s :: %d\n", name, v)
			case bool:
				fmt.sbprintf(b, "%s :: true\n", name)
			}
		}
	}
}

// literal writes text of several lines as it reads, when nothing in it forbids that.
@(private)
literal :: proc(b: ^strings.Builder, text: string) {
	if strings.contains_rune(text, '\n') && !strings.contains_any(text, "`\r\x00") {
		fmt.sbprintf(b, "`%s`", text)
		return
	}
	wire.quote(b, text)
}

@(private)
source_text :: proc(p: ^Port, folder: string, starts: bool) -> string {
	b := strings.builder_make()
	entries := strings.to_string(p.entries)
	fmt.sbprintf(&b, "// Ported from %s, a cell of the Lisp build. PORT.md says what is left.\npackage %s\n", folder[strings.last_index_byte(strings.trim_right(folder, "/"), '/') + 1:], identifier(p.name))
	if strings.contains(entries, "own.") || p.result.settings > 0 {
		fmt.sbprintf(&b, "\nimport own \"declared:%s\"", p.name)
	}
	if strings.contains(entries, "cell.") {
		strings.write_string(&b, "\nimport \"nodecode:cell\"")
	}
	strings.write_byte(&b, '\n')
	strings.write_string(&b, strings.to_string(p.constants))
	strings.write_string(&b, entries)
	return strings.to_string(b)
}

// is_odins says whether a name is a word of Odin's, which nothing else may have, or one of
// its own that would be missed.
is_odins :: proc(name: string) -> bool {
	for kind in tokenizer.Token_Kind {
		if tokenizer.is_keyword(kind) && int(kind) < len(tokenizer.tokens) && tokenizer.tokens[kind] == name {
			return true
		}
	}
	return slice.contains([]string{"nil", "true", "false", "string", "int", "f64", "bool", "len", "make", "new"}, name)
}

// What the procedures written here call, and what they are given.
@(private, rodata)
USED := []string{"delete", "append", "min", "max", "own", "nc", "cell", "call", "args", "arguments"}

// identifier is a Lisp name as an Odin one that nodecode will not take for a
// name it looks for.
identifier :: proc(symbol: string) -> string {
	b := strings.builder_make()
	for c in strings.trim(bare(symbol), "+*%") {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '_':
			strings.write_rune(&b, c)
		case '-', '/', '.', '>', '<', '=':
			strings.write_byte(&b, '_')
		case '?', '!', '*', '+', '%', '&', '$':
		case:
			strings.write_byte(&b, '_')
		}
	}
	name := strings.to_string(b)
	if name == "" || name[0] >= '0' && name[0] <= '9' || is_odins(name) || slice.contains(USED, name) || strings.has_prefix(name, "tool_") || strings.has_prefix(name, "command_") || strings.has_prefix(name, "on_") || strings.has_prefix(name, "every_") {
		return fmt.aprintf("do_%s", name)
	}
	return name
}

// description_of is what the cell's system definition says it does.
@(private)
description_of :: proc(folder: string) -> string {
	entries, _ := os.read_all_directory_by_path(folder, context.allocator)
	for entry in entries {
		if !strings.has_suffix(entry.name, ".asd") {
			continue
		}
		data, err := os.read_entire_file(entry.fullpath, context.allocator)
		if err != nil {
			continue
		}
		forms, _, _ := read(string(data))
		for form in forms {
			if bare(head(form)) == "defsystem" {
				if said, found := key(form, ":description", 2); found && said.kind == .Text {
					return one_line(said.text)
				}
			}
		}
	}
	return ""
}
