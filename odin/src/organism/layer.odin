package organism

import "../../sdk/files"
import "../proc_run"
import "../sys"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:odin/ast"
import "core:odin/parser"
import "core:odin/tokenizer"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// The layer is what the agent has defined and kept: one Odin declaration a
// file, <home>/odin/layer/<name>.odin, all of package `you`, under git with a
// commit per keep.

Definition :: struct {
	name, text: string,
}

// A module exports nc_call for these, by name:
//   command_NAME   proc(args: string) -> string     the slash command /NAME
//   hook_prompt    proc(prompt: string) -> string   the system prompt, rewritten
//   hook_tool      proc(call: string) -> string     why a tool call is refused, or ""
//   hook_news      proc(at: string) -> string       what the model is told now, or ""
//   hook_turn      proc(turn: string) -> string     hears that a turn ended
// and for a cell's tool_NAME, proc(arguments: string) -> string, too.
COMMAND_PREFIX :: "command_"
TOOL_PREFIX :: "tool_"
HOOK_PROMPT :: "hook_prompt"
HOOK_TOOL :: "hook_tool"
HOOK_NEWS :: "hook_news"
HOOK_TURN :: "hook_turn"
@(private)
HOOKS := [?]string{HOOK_PROMPT, HOOK_TOOL, HOOK_NEWS, HOOK_TURN}

// Packages evaluated code may name without importing them.
@(private)
KNOWN_IMPORTS := [?][2]string {
	{"nc", "nodecode:nc"},
	{"base64", "core:encoding/base64"},
	{"bufio", "core:bufio"},
	{"bytes", "core:bytes"},
	{"c", "core:c"},
	{"csv", "core:encoding/csv"},
	{"filepath", "core:path/filepath"},
	{"fmt", "core:fmt"},
	{"hex", "core:encoding/hex"},
	{"intrinsics", "base:intrinsics"},
	{"io", "core:io"},
	{"json", "core:encoding/json"},
	{"math", "core:math"},
	{"mem", "core:mem"},
	{"net", "core:net"},
	{"os", "core:os"},
	{"rand", "core:math/rand"},
	{"regex", "core:text/regex"},
	{"runtime", "base:runtime"},
	{"slice", "core:slice"},
	{"sort", "core:sort"},
	{"strconv", "core:strconv"},
	{"strings", "core:strings"},
	{"sync", "core:sync"},
	{"thread", "core:thread"},
	{"time", "core:time"},
	{"unicode", "core:unicode"},
	{"utf8", "core:unicode/utf8"},
}

// imports_for writes the import lines a piece of source needs: the ones given
// with it, then every known package it names and does not import itself.
@(private)
imports_for :: proc(source: string, given: []string) -> string {
	b := strings.builder_make()
	named := make(map[string]bool, context.temp_allocator)
	for line in given {
		fmt.sbprintf(&b, "%s; ", line)
		named[import_name(line)] = true
	}
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "", quiet)
	previous, before: tokenizer.Token
	for {
		token := tokenizer.scan(&t)
		if token.kind == .EOF {
			break
		}
		if token.kind == .Period && previous.kind == .Ident && before.kind != .Period && !named[previous.text] {
			for known in KNOWN_IMPORTS {
				if known[0] == previous.text {
					fmt.sbprintf(&b, "import \"%s\"; ", known[1])
					named[previous.text] = true
				}
			}
		}
		before, previous = previous, token
	}
	return strings.to_string(b)
}

// import_name is what an import line binds: its alias, or the path's last part.
@(private)
import_name :: proc(line: string) -> string {
	words := strings.trim_space(strings.trim_prefix(strings.trim_space(line), "import"))
	quote := strings.index_any(words, "\"`")
	if quote < 0 {
		return words
	}
	if alias := strings.trim_space(words[:quote]); alias != "" {
		return alias
	}
	path := strings.trim(words[quote:], "\"`; ")
	return path[strings.last_index_any(path, ":/") + 1:]
}

@(private)
quiet :: proc(pos: tokenizer.Pos, format: string, args: ..any) {}

@(private)
Parse_Problem :: struct {
	text: string,
}

// split reads top-level declarations into one definition each, with the
// comments and attributes above a declaration as part of it.
@(private)
split :: proc(source: string) -> (definitions: []Definition, imports: []string, problem: string) {
	HEAD :: "package you; "
	first_error: Parse_Problem
	context.user_ptr = &first_error
	p := parser.default_parser()
	p.err = proc(pos: tokenizer.Pos, format: string, args: ..any) {
		if first := (^Parse_Problem)(context.user_ptr); first.text == "" {
			column := pos.column - len(HEAD) if pos.line == 1 else pos.column
			first.text = fmt.aprintf("define(%d:%d) %s", pos.line, column, fmt.tprintf(format, ..args))
		}
	}
	p.warn = quiet
	file := ast.File{src = strings.concatenate({HEAD, source}, context.temp_allocator), fullpath = "define"}
	if !parser.parse_file(&p, &file) || first_error.text != "" {
		return nil, nil, first_error.text if first_error.text != "" else "define does not parse"
	}

	found := make([dynamic]Definition)
	lines := make([dynamic]string)
	from := len(HEAD)
	for decl in file.decls {
		text := strings.trim(file.src[from:decl.end.offset], " \t\r\n;")
		from = decl.end.offset
		#partial switch d in decl.derived {
		case ^ast.Import_Decl:
			append(&lines, strings.clone(file.src[d.import_tok.pos.offset:d.relpath.pos.offset + len(d.relpath.text)]))
		case ^ast.Value_Decl:
			if len(d.names) != 1 {
				return nil, nil, "declare one name at a time: each is kept as a file of its own"
			}
			name := d.names[0].derived.(^ast.Ident)
			if strings.has_prefix(name.name, "nc_") || name.name == "main" {
				return nil, nil, fmt.aprintf("%s is a name nodecode generates; choose another", name.name)
			}
			for other in found {
				if strings.equal_fold(other.name, name.name) {
					return nil, nil, fmt.aprintf("%s and %s would be one file", other.name, name.name)
				}
			}
			append(&found, Definition{strings.clone(name.name), strings.clone(text)})
		case:
			return nil, nil, fmt.aprintf("only NAME :: ... and NAME := ... declarations are kept, not: %s", text)
		}
	}
	return found[:], lines[:], ""
}

@(private)
source_of :: proc(d: Definition, imports: []string) -> string {
	return fmt.aprintf("package you; %s\n%s\n", imports_for(d.text, imports), d.text)
}

// Sources of the layer on disk, whole files, by name.
@(private)
read_layer :: proc(o: ^Organism) -> (files: []Definition, problem: string) {
	found := make([dynamic]Definition)
	entries, err := os.read_all_directory_by_path(o.layer, context.temp_allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", o.layer, err)
	}
	for entry in entries {
		if entry.type != .Regular || !strings.has_suffix(entry.name, ".odin") {
			continue
		}
		data, read_err := os.read_entire_file(entry.fullpath, context.allocator)
		if read_err != nil {
			return nil, fmt.aprintf("%s cannot be read: %v", entry.fullpath, read_err)
		}
		append(&found, Definition{strings.clone(strings.trim_suffix(entry.name, ".odin")), string(data)})
	}
	slice.sort_by(found[:], proc(a, b: Definition) -> bool {return a.name < b.name})
	return found[:], ""
}

@(private)
overlay :: proc(files: []Definition, changed: []Definition) -> []Definition {
	all := slice.clone_to_dynamic(files)
	outer: for new in changed {
		for &old in all {
			if old.name == new.name {
				old.text = new.text
				continue outer
			}
		}
		append(&all, new)
	}
	return all[:]
}

// clash names a kept definition whose file a new one would share on a file
// system that ignores case.
@(private)
clash :: proc(files, changed: []Definition) -> string {
	for new in changed {
		for old in files {
			if old.name != new.name && strings.equal_fold(old.name, new.name) {
				return fmt.aprintf("%s differs from the kept %s only in case; choose another name", new.name, old.name)
			}
		}
	}
	return ""
}

// glue is the source that joins package `you` to the host's table.
@(private)
glue :: proc(files: []Definition) -> string {
	b := strings.builder_make()
	strings.write_string(&b, `package you
import nc_host "nodecode:nc"
@(export) nc_abi := u32(nc_host.ABI_VERSION)
@(export) nc_entry :: proc "c" (api: ^nc_host.Host_Api) { context = nc_host.enter(api); defer nc_host.leave(); nc_run() }
@(export) nc_call :: proc "c" (api: ^nc_host.Host_Api, name, arg: string) {
	context = nc_host.enter(api)
	defer nc_host.leave()
	switch name {
`)
	for file in files {
		if strings.has_prefix(file.name, COMMAND_PREFIX) || slice.contains(HOOKS[:], file.name) {
			fmt.sbprintf(&b, "\tcase \"%s\": nc_host.result(%s(arg))\n", file.name, file.name)
		}
	}
	strings.write_string(&b, "\t}\n}\n")
	return strings.to_string(b)
}

// compile builds the files, and the body to run if there is one, as a shared
// library at `library`.
@(private)
compile :: proc(o: ^Organism, files: []Definition, run: string, imports: []string, library: string, cancel: ^bool = nil) -> (problem: string) {
	work, err := os.make_directory_temp(o.cache, "build-*", context.temp_allocator)
	if err != nil {
		return fmt.aprintf("no folder to build in: %v", err)
	}
	work = sys.slashes(work)
	defer os.remove_all(work)
	put :: proc(work, name, text: string) -> bool {
		return os.write_entire_file(fmt.tprintf("%s/%s.odin", work, name), text) == nil
	}
	written := put(work, "nc_glue", glue(files))
	body, hoisted := hoist_imports(run, imports)
	// On one line, so the compiler counts lines as the caller wrote them.
	written &= put(work, "run", fmt.tprintf("package you; %s nc_run :: proc() {{ %s\n}}\n", imports_for(body, hoisted), body))
	for file in files {
		written &= put(work, file.name, file.text)
	}
	if !written {
		return fmt.aprintf("%s cannot be written", work)
	}
	return build(o, work, library, cancel = cancel)
}

// build compiles a folder of sources, nc_glue.odin among them, to a library.
@(private)
build :: proc(o: ^Organism, work, library: string, forms: string = LAYER_FORMS, checks: []string = nil, cancel: ^bool = nil) -> (problem: string) {
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, o.compiler, "build", work, "-build-mode:shared", "-o:none", "-terse-errors")
	append(&argv, ..checks)
	append(&argv, fmt.tprintf("-out:%s", library))
	append(&argv, ..seen_by_cells(o))
	r := proc_run.run({argv = argv[:], timeout = COMPILE_LIMIT, cancel = cancel}, context.temp_allocator)
	when ODIN_OS == .Windows {
		// The linker leaves these beside a library, for programs linked to it.
		for suffix in ([]string{".lib", ".exp"}) {
			os.remove(fmt.tprintf("%s%s", strings.trim_suffix(library, LIBRARY), suffix))
		}
	}
	if r.ending == .Exited && r.exit_code == 0 && os.exists(library) {
		return ""
	}
	message := told_by_compiler(r, {work, o.cells_folder})
	if strings.contains(message, "nc_glue.odin") {
		// The error is in generated source, which its author never saw.
		return fmt.aprintf("%s\n%s", message, forms)
	}
	return message
}

// seen_by_cells is what the compiler is told for everything built here: where
// the packages are, and the attributes that say what a cell's procedures are for.
@(private)
seen_by_cells :: proc(o: ^Organism) -> []string {
	flags := make([]string, 4, context.temp_allocator)
	flags[0] = fmt.tprintf("-collection:nodecode=%s", o.sdk)
	flags[1] = fmt.tprintf("-collection:cells=%s", o.cells_folder)
	flags[2] = fmt.tprintf("-collection:declared=%s", o.declared)
	flags[3] = CELL_FLAG
	return flags
}

// told_by_compiler is what it said of what it did not build, with paths from the folders.
@(private)
told_by_compiler :: proc(r: proc_run.Result, folders: []string) -> string {
	if r.ending == .Cancelled {
		return strings.clone(STOPPED_EARLY)
	}
	if r.ending != .Exited {
		return fmt.aprintf("the compiler did not finish: %v", r.ending)
	}
	message := r.output
	for folder in folders {
		for shown in ([]string{fmt.tprintf("%s/", folder), sys.native(fmt.tprintf("%s/", folder))}) {
			message, _ = strings.replace_all(message, shown, "", context.temp_allocator)
		}
	}
	return strings.clone(strings.trim_space(message))
}

@(private)
LAYER_FORMS :: COMMAND_PREFIX + "NAME and the hooks (" + HOOK_TOOL + ", " + HOOK_PROMPT + ", " + HOOK_NEWS + ", " + HOOK_TURN + ") must be proc(_: string) -> string"

@(private)
COMPILE_LIMIT :: 2 * time.Minute

// hoist_imports takes import lines off the top of a body: Odin allows them at
// file scope only. Each leaves an empty line, so the count still holds.
@(private)
hoist_imports :: proc(run: string, given: []string) -> (body: string, imports: []string) {
	b := strings.builder_make()
	all := slice.clone_to_dynamic(given)
	rest := run
	for line in strings.split_lines_iterator(&rest) {
		trimmed := strings.trim_space(line)
		if !strings.has_prefix(trimmed, "import ") {
			if trimmed != "" {
				strings.write_string(&b, line)
				strings.write_byte(&b, '\n')
				break
			}
		} else {
			append(&all, strings.trim_right(trimmed, ";"))
		}
		strings.write_byte(&b, '\n')
	}
	strings.write_string(&b, rest)
	return strings.to_string(b), all[:]
}

// layer_key names a build of the layer: the same files, SDK and compiler make
// the same library.
@(private)
layer_key :: proc(o: ^Organism, files: []Definition) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n%s\n", o.sdk, o.compiler_version)
	for file in files {
		fmt.sbprintf(&b, "%s %d\n%s", file.name, len(file.text), file.text)
		// A definition may be built on a cell.
		if strings.contains(file.text, `"cells:`) {
			for name in cell_names(o) {
				if strings.contains(file.text, fmt.tprintf(`"cells:%s`, name)) {
					digest, _, _ := digest_of(fmt.tprintf("%s/%s", o.cells_folder, name))
					fmt.sbprintf(&b, "\n%s %s", name, digest)
				}
			}
		}
	}
	digest := hash.hash_string(.SHA256, strings.to_string(b), context.temp_allocator)
	return string(hex.encode(digest))
}

@(private)
write_atomically :: proc(path, text: string) -> (problem: string) {
	// Beside the target, because a rename does not cross file systems.
	@(static)
	count: int
	beside := fmt.tprintf("%s.%d-%d.tmp", path, os.get_pid(), sync.atomic_add(&count, 1))
	mode := os.Permissions_Read_All + {.Write_User}
	if info, err := os.stat(path, context.temp_allocator); err == nil {
		mode = info.mode
	}
	if err := os.write_entire_file(beside, text, mode); err != nil {
		return fmt.aprintf("%s cannot be written: %v", path, err)
	}
	if err := files.replace(beside, path); err != nil {
		os.remove(beside)
		return fmt.aprintf("%s cannot be written: %v", path, err)
	}
	return ""
}

// place gives a file its name, which is that of its contents or of what it is
// made from. So one that is there already is as good, and Windows refuses to
// replace one that another process reads or has loaded.
@(private)
place :: proc(beside, path: string) -> os.Error {
	err := os.rename(beside, path)
	if err != nil && os.exists(path) {
		os.remove(beside)
		return nil
	}
	return err
}

// signature is a kept file's declaration line, without the imports above it
// and the body after it.
signature :: proc(source: string) -> string {
	rest := source
	for line in strings.split_lines_iterator(&rest) {
		trimmed := strings.trim_space(line)
		if trimmed == "" || strings.has_prefix(trimmed, "package ") || strings.has_prefix(trimmed, "//") || strings.has_prefix(trimmed, "@") {
			continue
		}
		if strings.contains(line, "::") || strings.contains(line, ":=") || strings.contains(line, ":") {
			body := strings.index(line, " {")
			text := line[:body] if body > 0 else line
			return text[:min(len(text), 200)]
		}
	}
	return ""
}

// already_kept refuses to let a fork redefine what the layer has.
@(private)
already_kept :: proc(files, changed: []Definition) -> string {
	for new in changed {
		for old in files {
			if old.name == new.name {
				return fmt.aprintf("%s is kept already, and a fork cannot change it: use a name of your own", new.name)
			}
		}
	}
	return ""
}

// own_definitions is what a fork defined.
own_definitions :: proc(seat: ^Seat) -> (own: []Definition, forked: bool) {
	sync.guard(&seat.lock)
	return seat.own, seat.forked
}
