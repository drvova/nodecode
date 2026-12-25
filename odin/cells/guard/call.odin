package guard

import "core:encoding/json"
import "core:odin/ast"
import "core:odin/parser"
import "core:odin/tokenizer"
import "core:strconv"
import "core:strings"
import "nodecode:cell"
import "nodecode:wire"

// The one tool eval writes files and starts programs alike, so its code is read,
// not searched: the calls that start a program are found in it, and what each is
// told to run is worked out. Only that meets the rules, and a comment, a file's
// text or a test's string never does.
//
// A command that is made as the code runs cannot be worked out. It is made of the
// code's strings, so then each of them is read as a command by itself. Two that
// stand side by side are never one command: the names a script compares are none.

Call :: struct {
	// What it runs, each cut into its commands.
	commands: [][]string,
	// All of it but comments.
	lines:    []string,
	// What a question shows of it.
	shown:    string,
	// What the strict modes ask about: each command and each file, as far as the
	// code says it, whether some of it cannot be told, and the code itself.
	acts:     []Act,
	unclear:  bool,
	// The same, of a file alone.
	unclear_file: bool,
	code:     string,
}

Takes :: enum {
	// Its first argument is a line for a shell.
	Shell,
	// Its first argument is an os.Process_Desc.
	Process,
	// Its first argument is a programs.Options.
	Options,
	// Its first argument is the words.
	Words,
	// Nothing that is worked out here.
	Other,
}

Starter :: struct {
	pkg, name: string,
	takes:     Takes,
}

// What that argument is called.
@(rodata)
NAMED := [Takes]string {
	.Shell   = "command",
	.Process = "desc",
	.Options = "options",
	.Words   = "argv",
	.Other   = "",
}

@(rodata)
STARTERS := []Starter {
	{"nc", "sh", .Shell},
	{"nc", "sh_status", .Shell},
	{"os", "process_exec", .Process},
	{"os", "process_start", .Process},
	{"programs", "run", .Options},
	{"programs", "open", .Words},
	{"programs", "attend", .Words},
	{"programs", "detach", .Words},
	{"libc", "system", .Shell},
	{"posix", "system", .Shell},
	{"posix", "popen", .Shell},
	{"posix", "execl", .Other},
	{"posix", "execle", .Other},
	{"posix", "execlp", .Other},
	{"posix", "execv", .Other},
	{"posix", "execvp", .Other},
	{"posix", "execve", .Other},
	{"posix", "fexecve", .Other},
	{"posix", "posix_spawn", .Other},
	{"posix", "posix_spawnp", .Other},
	{"linux", "execve", .Other},
	{"linux", "execveat", .Other},
	{"windows", "CreateProcessW", .Other},
	{"windows", "CreateProcessAsUserW", .Other},
	{"windows", "CreateProcessWithLogonW", .Other},
	{"windows", "ShellExecuteW", .Other},
	{"windows", "ShellExecuteExW", .Other},
}

// read_call reads what on_call is given. Arguments that do not read are refused by
// nodecode.
read_call :: proc(call: cell.Call) -> Call {
	arguments, _ := wire.parse(call.arguments)
	if call.tool == "eval" {
		return read_code(wire.str(arguments, "run"), wire.str(arguments, "define"), wire.at(arguments, "strings"))
	}
	// Another tool runs no code of the model's: only what reads the whole call reads it.
	b := strings.builder_make()
	write_texts(&b, arguments)
	text := strings.to_string(b)
	return {lines = strings.split_lines(text), shown = text}
}

// Reader walks the code twice: first for what each name is given, then for the
// calls that start a program.
@(private)
Reader :: struct {
	// What nc.text reads.
	texts:    wire.Value,
	// The last part of each import's path, by the name it has here.
	imports:  map[string]string,
	// The whole of it.
	paths:    map[string]string,
	// The values a name is given, nil for one that cannot be told.
	given:    map[string][dynamic]^ast.Expr,
	commands: [dynamic][]string,
	shown:    [dynamic]string,
	// A call runs what cannot be worked out.
	hidden:   bool,
	// Every string outside of the commands that could be.
	literals: [dynamic]string,
	// For the strict modes, as in Call.
	acts:     [dynamic]Act,
	unclear, unclear_file: bool,
	// The nc.write_file and nc.edit that are called where they are named.
	writers:  map[^ast.Node]bool,
}

read_code :: proc(run, define: string, texts: wire.Value) -> Call {
	r := Reader{texts = texts}
	// As nodecode puts them together, which takes imports off the top of run.
	head, body := strings.builder_make(), strings.builder_make()
	rest, top := run, true
	for line in strings.split_lines_iterator(&rest) {
		trimmed := strings.trim_space(line)
		top &&= trimmed == "" || strings.has_prefix(trimmed, "import ")
		strings.write_string(&head if top else &body, line)
		strings.write_byte(&head if top else &body, '\n')
	}
	source := strings.concatenate({"package call\n", define, "\n", strings.to_string(head), "\nnc_run :: proc() {\n", strings.to_string(body), "\n}\n"})

	p := parser.default_parser()
	p.err, p.warn = quiet, quiet
	file := ast.File{src = source, fullpath = "call"}
	if parser.parse_file(&p, &file) && file.syntax_error_count == 0 {
		naming := ast.Visitor{visit = name_node, data = &r}
		for decl in file.decls {
			ast.walk(&naming, decl)
		}
		finding := ast.Visitor{visit = find_node, data = &r}
		for decl in file.decls {
			ast.walk(&finding, decl)
		}
	} else {
		// The compiler may still read what this parser does not.
		read_tokens(&r, source)
		r.unclear = true
	}
	if r.hidden {
		for text in r.literals {
			append(&r.commands, cut_commands(text))
		}
	}

	b := strings.builder_make()
	write_code(&b, define)
	write_code(&b, run)
	write_texts(&b, texts)
	text := strings.trim_space(strings.to_string(b))
	shown := strings.join(r.shown[:], "\n") if len(r.shown) > 0 && !r.hidden else text
	return {r.commands[:], strings.split_lines(text), shown, r.acts[:], r.unclear || r.hidden, r.unclear_file, text}
}

@(private)
quiet :: proc(pos: tokenizer.Pos, format: string, args: ..any) {}

@(private)
name_node :: proc(v: ^ast.Visitor, node: ^ast.Node) -> ^ast.Visitor {
	if node == nil {
		return nil
	}
	r := (^Reader)(v.data)
	give :: proc(r: ^Reader, name: string, value: ^ast.Expr) {
		if name == "" {
			return
		}
		if name not_in r.given {
			r.given[name] = make([dynamic]^ast.Expr)
		}
		append(&r.given[name], value)
	}
	give_all :: proc(r: ^Reader, names, values: []^ast.Expr) {
		for name, i in names {
			_, part := name.derived.(^ast.Index_Expr)
			give(r, name_of(name), values[i] if len(names) == len(values) && !part else nil)
		}
	}
	#partial switch n in node.derived {
	case ^ast.Import_Decl:
		path := strings.trim(n.relpath.text, "\"`")
		last := path[strings.last_index_any(path, ":/") + 1:]
		name := n.name.text if n.name.text != "" else last
		r.imports[name], r.paths[name] = last, path
	case ^ast.Value_Decl:
		if len(n.values) > 0 {
			give_all(r, n.names, n.values)
		}
	case ^ast.Assign_Stmt:
		give_all(r, n.lhs, n.rhs if n.op.kind == .Eq else nil)
	case ^ast.Range_Stmt:
		give_all(r, n.vals, nil)
	case ^ast.Proc_Type:
		if n.params != nil {
			for field in n.params.list {
				give_all(r, field.names, nil)
			}
		}
	case ^ast.Unary_Expr:
		// Who has its address may change it: append(&argv, "more").
		if n.op.kind == .And {
			give(r, name_of(n.expr), nil)
		}
	}
	return v
}

// name_of is how a place is known: x, x.y, and for x[i] the x it is part of.
@(private)
name_of :: proc(e: ^ast.Expr) -> string {
	if e == nil {
		return ""
	}
	#partial switch n in e.derived {
	case ^ast.Ident:
		return n.name
	case ^ast.Selector_Expr:
		if base := name_of(n.expr); base != "" && n.field != nil {
			return strings.concatenate({base, ".", n.field.name})
		}
	case ^ast.Index_Expr:
		return name_of(n.expr)
	}
	return ""
}

@(private)
find_node :: proc(v: ^ast.Visitor, node: ^ast.Node) -> ^ast.Visitor {
	if node == nil {
		return nil
	}
	r := (^Reader)(v.data)
	#partial switch n in node.derived {
	case ^ast.Import_Decl:
		return nil
	case ^ast.Foreign_Import_Decl, ^ast.Foreign_Block_Decl:
		r.unclear = true
	case ^ast.Call_Expr:
		starter, starts := called(r, n)
		if !starts {
			note_call(r, n)
			break
		}
		told, others := first_argument(n.args, NAMED[starter.takes])
		if !run_by(r, starter.takes, told) {
			r.hidden = true
			break
		}
		for other in others {
			ast.walk(v, other)
		}
		return nil
	case ^ast.Selector_Expr:
		// Named but not called, it is called by another name: say :: nc.sh
		if _, starts := named(r, n); starts {
			r.hidden = true
		}
		note_selector(r, n)
	case ^ast.Basic_Lit, ^ast.Binary_Expr:
		if text, ok := text_of(r, (^ast.Expr)(node)); ok {
			append(&r.literals, text)
			return nil
		}
	}
	return v
}

// called is the starter a call names. One without its package is a procedure of
// that name in the code itself, a foreign one for example.
@(private)
called :: proc(r: ^Reader, call: ^ast.Call_Expr) -> (starter: Starter, ok: bool) {
	callee := ast.unparen_expr(call.expr)
	if callee == nil {
		return
	}
	#partial switch n in callee.derived {
	case ^ast.Selector_Expr:
		return named(r, n)
	case ^ast.Ident:
		for s in STARTERS {
			if s.name == n.name {
				return s, true
			}
		}
	}
	return
}

@(private)
named :: proc(r: ^Reader, e: ^ast.Selector_Expr) -> (starter: Starter, ok: bool) {
	base := package_of(r, e)
	for s in STARTERS {
		if e.field != nil && s.name == e.field.name && s.pkg == base {
			return s, true
		}
	}
	return
}

// package_of is the package a selector reads from. One that is not imported is
// known to nodecode by its own name.
@(private)
package_of :: proc(r: ^Reader, e: ^ast.Selector_Expr) -> string {
	base, is_name := e.expr.derived.(^ast.Ident)
	if !is_name {
		return ""
	}
	return r.imports[base.name] or_else base.name
}

@(private)
first_argument :: proc(args: []^ast.Expr, name: string) -> (first: ^ast.Expr, others: []^ast.Expr) {
	rest := make([dynamic]^ast.Expr)
	for arg, i in args {
		field, is_named := arg.derived.(^ast.Field_Value)
		switch {
		case !is_named && i == 0:
			first = arg
		case is_named && name_of(field.field) == name:
			first = field.value
		case:
			append(&rest, arg)
		}
	}
	return first, rest[:]
}

// run_by notes what a call runs. It is false when that cannot be worked out.
@(private)
run_by :: proc(r: ^Reader, takes: Takes, told: ^ast.Expr) -> bool {
	switch takes {
	case .Shell:
		line := text_of(r, told) or_return
		append(&r.commands, cut_commands(line))
		append(&r.shown, line)
		append(&r.acts, act_of(line))
		return true
	case .Process, .Options, .Words:
		said := told
		#partial switch takes {
		case .Process:
			said = argv_of(r, told, "command", 1)
		case .Options:
			said = argv_of(r, told, "argv", 0)
		}
		words := words_of(r, said) or_return
		line := strings.join(words, " ")
		append(&r.shown, line)
		if script, found := shell_script(words); found {
			append(&r.commands, cut_commands(script))
			append(&r.acts, act_of(script))
		} else {
			// No shell reads it, so nothing in it parts commands.
			one := make([]string, 1)
			one[0] = one_line(line)
			append(&r.commands, one)
			append(&r.acts, Act{line = line, words = words})
		}
		return true
	case .Other:
	}
	return false
}

// argv_of is the words of an os.Process_Desc or programs.Options, whose field has a
// name and a place: in the literal, or given to it afterwards.
@(private)
argv_of :: proc(r: ^Reader, told: ^ast.Expr, field_name: string, place: int) -> ^ast.Expr {
	literal := value_of(r, told)
	command: ^ast.Expr
	if literal != nil {
		lit, is_literal := literal.derived.(^ast.Comp_Lit)
		if !is_literal {
			return nil
		}
		for elem, i in lit.elems {
			if field, is_named := elem.derived.(^ast.Field_Value); is_named {
				if name_of(field.field) == field_name {
					command = field.value
				}
			} else if i == place {
				command = elem
			}
		}
	}
	name := name_of(told)
	if name == "" {
		return command
	}
	later := r.given[strings.concatenate({name, ".", field_name})]
	switch {
	case len(later) == 0:
		return command
	case len(later) == 1 && command == nil && len(r.given[name]) < 2:
		return later[0]
	}
	return nil
}

// value_of follows a name to the one value it is given, and is nil when it has
// none, or several.
@(private)
value_of :: proc(r: ^Reader, e: ^ast.Expr) -> ^ast.Expr {
	e := e
	// Names may go round: a := b; b = a
	for _ in 0 ..< 8 {
		if e == nil {
			return nil
		}
		e = ast.unparen_expr(e)
		name := ""
		#partial switch n in e.derived {
		case ^ast.Ident, ^ast.Selector_Expr:
			name = name_of(e)
		case ^ast.Slice_Expr:
			if n.low != nil || n.high != nil {
				return nil
			}
			e = n.expr
			continue
		case:
			return e
		}
		values := r.given[name]
		if len(values) != 1 {
			return nil
		}
		e = values[0]
	}
	return nil
}

// text_of is the string an expression is, when the code alone says so.
@(private)
text_of :: proc(r: ^Reader, e: ^ast.Expr) -> (text: string, ok: bool) {
	value := value_of(r, e)
	if value == nil {
		return
	}
	#partial switch n in value.derived {
	case ^ast.Basic_Lit:
		if n.tok.kind == .String {
			return unquoted(n.tok.text)
		}
	case ^ast.Binary_Expr:
		if n.op.kind == .Add {
			left := text_of(r, n.left) or_return
			right := text_of(r, n.right) or_return
			return strings.concatenate({left, right}), true
		}
	case ^ast.Call_Expr:
		callee, is_selector := ast.unparen_expr(n.expr).derived.(^ast.Selector_Expr)
		if is_selector && callee.field != nil && callee.field.name == "text" && package_of(r, callee) == "nc" && len(n.args) == 1 {
			name := text_of(r, n.args[0]) or_return
			return wire.at(r.texts, name).(string)
		}
	}
	return
}

// words_of is the list of strings an expression is, when the code alone says so.
@(private)
words_of :: proc(r: ^Reader, e: ^ast.Expr) -> (words: []string, ok: bool) {
	value := value_of(r, e)
	if value == nil {
		return
	}
	lit := value.derived.(^ast.Comp_Lit) or_return
	found := make([dynamic]string)
	for elem in lit.elems {
		append(&found, text_of(r, elem) or_return)
	}
	return found[:], len(found) > 0
}

@(private)
unquoted :: proc(literal: string) -> (text: string, ok: bool) {
	err: strconv.Error
	text, _, err = strconv.unquote_string(literal)
	return text, err == nil
}

// read_tokens stands in for the walk where the code does not parse: when it names
// a starter anywhere, all its strings are read.
@(private)
read_tokens :: proc(r: ^Reader, source: string) {
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "call", quiet)
	for {
		token := tokenizer.scan(&t)
		#partial switch token.kind {
		case .EOF:
			return
		case .Ident:
			for s in STARTERS {
				r.hidden ||= s.name == token.text
			}
		case .String:
			if text, ok := unquoted(token.text); ok {
				append(&r.literals, text)
			}
		}
	}
}

// write_code writes code without its comments.
@(private)
write_code :: proc(b: ^strings.Builder, source: string) {
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "call", quiet)
	from := 0
	for {
		token := tokenizer.scan(&t)
		if token.kind == .EOF {
			break
		}
		if token.kind == .Comment {
			strings.write_string(b, source[from:token.pos.offset])
			from = token.pos.offset + len(token.text)
		}
	}
	strings.write_string(b, source[from:])
	strings.write_byte(b, '\n')
}

// write_texts writes every string in a JSON value, each from a line of its own.
@(private)
write_texts :: proc(b: ^strings.Builder, value: wire.Value) {
	#partial switch v in value {
	case string:
		strings.write_string(b, v)
		strings.write_byte(b, '\n')
	case json.Array:
		for each in v {
			write_texts(b, each)
		}
	case json.Object:
		for _, each in v {
			write_texts(b, each)
		}
	}
}
