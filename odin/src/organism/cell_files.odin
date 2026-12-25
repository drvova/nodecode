package organism

import "../wire"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:mem/virtual"
import "core:odin/ast"
import "core:odin/parser"
import "core:odin/tokenizer"
import "core:os"
import "core:slice"
import "core:strings"

// What a cell's folder says of it.

// cell_names is the folders there are, in order.
@(private)
cell_names :: proc(o: ^Organism) -> []string {
	entries, err := os.read_all_directory_by_path(o.cells_folder, context.temp_allocator)
	if err != nil {
		return nil
	}
	names := make([dynamic]string, context.temp_allocator)
	for entry in entries {
		if entry.name[0] != '.' && os.is_directory(fmt.tprintf("%s/%s", o.cells_folder, entry.name)) {
			append(&names, strings.clone(entry.name, context.temp_allocator))
		}
	}
	slice.sort(names[:])
	return names[:]
}

// digest_of names a folder's files by what is in them, and counts the links
// among them. git's own folder and the hub's mark are no part of it.
@(private)
digest_of :: proc(folder: string) -> (digest: string, links: int, problem: string) {
	walk :: proc(b: ^strings.Builder, folder, under: string, links: ^int) -> (problem: string) {
		entries, err := os.read_all_directory_by_path(folder, context.temp_allocator)
		if err != nil {
			return fmt.aprintf("%s cannot be read: %v", folder, err)
		}
		slice.sort_by(entries, proc(a, b: os.File_Info) -> bool {return a.name < b.name})
		for entry in entries {
			if under == "" && (entry.name == ".git" || entry.name == HUB_MARK || entry.name == BUNDLED_MARK) {
				continue
			}
			name := fmt.tprintf("%s%s", under, entry.name)
			path := fmt.tprintf("%s/%s", folder, entry.name)
			#partial switch entry.type {
			case .Directory:
				if problem = walk(b, path, fmt.tprintf("%s/", name), links); problem != "" {
					return
				}
				continue
			case .Symlink:
				links^ += 1
			}
			data, read_err := os.read_entire_file(path, context.temp_allocator)
			if read_err != nil && entry.type == .Regular {
				return fmt.aprintf("%s cannot be read: %v", path, read_err)
			}
			whole := hash.hash_bytes(.SHA256, data, context.temp_allocator)
			fmt.sbprintf(b, "%s\x00%s\n", name, string(hex.encode(whole, context.temp_allocator)))
		}
		return ""
	}
	b := strings.builder_make(context.temp_allocator)
	if problem = walk(&b, folder, "", &links); problem != "" {
		return
	}
	return string(hex.encode(hash.hash_string(.SHA256, strings.to_string(b), context.temp_allocator))), links, ""
}

// read_cell reads a cell off the disk as it is now. One with a problem has its
// name and folder all the same.
@(private)
read_cell :: proc(o: ^Organism, name: string) -> (c: ^Cell) {
	c = new(Cell)
	context.allocator = virtual.arena_allocator(&c.memory)
	c.name, c.folder = strings.clone(name), fmt.aprintf("%s/%s", o.cells_folder, name)
	c.problem = read_manifest(c)
	if c.problem != "" {
		return
	}
	sources, _ := sources_of(c.folder)
	names := make([dynamic]string)
	imported := make([dynamic]string, context.temp_allocator)
	declared := make([dynamic]string, context.temp_allocator)
	for source in sources {
		if c.problem = survey(source, &names, &imported, &declared); c.problem != "" {
			return
		}
	}
	c.names = names[:]
	if len(sources) == 0 && c.manifest == nil {
		c.problem = "it has neither a cell.json nor an Odin file"
		return
	}
	for other in declared {
		if other != c.name {
			c.problem = fmt.aprintf("it imports declared:%s, which is another's; its own is declared:%s", other, c.name)
			return
		}
	}
	if c.declared, c.problem = generated(c); c.problem != "" {
		return
	}
	digest: string
	if digest, _, c.problem = digest_of(c.folder); c.problem != "" {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n%s\n%s\n%s\n", o.sdk, o.compiler_version, digest, c.declared)
	for other in imported {
		if !slice.contains(c.depends, other) {
			c.problem = fmt.aprintf("it imports cells:%s, which its depends_on does not name", other)
			return
		}
	}
	for other in c.depends {
		if at := cell_named(o, other); at != nil {
			fmt.sbprintf(&b, "%s %s\n", other, at.key)
		}
	}
	c.key = string(hex.encode(hash.hash_string(.SHA256, strings.to_string(b), context.temp_allocator)))
	for each in names {
		if strings.has_prefix(each, TOOL_PREFIX) {
			tool := wire.at(c.manifest, "tools", each[len(TOOL_PREFIX):])
			if wire.str(tool, "description") == "" || !wire.is_object(tool, "parameters") {
				c.problem = fmt.aprintf("cell.json says nothing of %s: tools.%s needs a description and parameters, a JSON schema", each, each[len(TOOL_PREFIX):])
				return
			}
		}
	}
	return
}

// drop_cell lets go of one that stands for nothing.
@(private)
drop_cell :: proc(c: ^Cell) {
	virtual.arena_destroy(&c.memory)
	free(c)
}

@(private)
read_manifest :: proc(c: ^Cell) -> (problem: string) {
	path := fmt.tprintf("%s/cell.json", c.folder)
	if !os.exists(path) {
		if entries, _ := os.read_all_directory_by_path(c.folder, context.temp_allocator); entries != nil {
			for entry in entries {
				if strings.has_suffix(entry.name, ".asd") {
					return "it is a cell of the Lisp build, which this one cannot load"
				}
			}
		}
		return "it has no cell.json"
	}
	data, err := os.read_entire_file(path, context.temp_allocator)
	if err != nil {
		return fmt.aprintf("cell.json cannot be read: %v", err)
	}
	ok: bool
	c.manifest, ok = wire.parse(string(data))
	if !ok || !wire.is_object(c.manifest) {
		return "cell.json is not a JSON object"
	}
	if name := wire.str(c.manifest, "name"); name != c.name {
		return fmt.aprintf("cell.json names it %q, and its folder %q", name, c.name)
	}
	c.about = wire.str(c.manifest, "description")
	if c.about == "" {
		return "cell.json has no description"
	}
	depends := make([dynamic]string)
	for each in wire.array(c.manifest, "depends_on") {
		append(&depends, each.(string) or_else "")
	}
	c.depends = depends[:]
	return ""
}

@(private)
sources_of :: proc(folder: string) -> (paths: []string, problem: string) {
	found := make([dynamic]string, context.temp_allocator)
	entries, err := os.read_all_directory_by_path(folder, context.temp_allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", folder, err)
	}
	for entry in entries {
		if strings.has_suffix(entry.name, ".odin") && !strings.has_suffix(entry.name, "_test.odin") {
			append(&found, fmt.tprintf("%s/%s", folder, entry.name))
		}
	}
	return found[:], ""
}

// survey adds what a source file declares for the host, and the cells it imports.
@(private)
survey :: proc(path: string, names, imported, declared: ^[dynamic]string) -> (problem: string) {
	data, err := os.read_entire_file(path, context.allocator)
	if err != nil {
		return fmt.aprintf("%s cannot be read: %v", path, err)
	}
	first: Parse_Problem
	context.user_ptr = &first
	p := parser.default_parser()
	p.err = proc(pos: tokenizer.Pos, format: string, args: ..any) {
		if at := (^Parse_Problem)(context.user_ptr); at.text == "" {
			at.text = fmt.aprintf("%s(%d:%d) %s", pos.file[strings.last_index_byte(pos.file, '/') + 1:], pos.line, pos.column, fmt.tprintf(format, ..args))
		}
	}
	p.warn = quiet
	file := ast.File{src = string(data), fullpath = path}
	if !parser.parse_file(&p, &file) || first.text != "" {
		return first.text if first.text != "" else fmt.aprintf("%s does not parse", path)
	}
	for decl in file.decls {
		#partial switch d in decl.derived {
		case ^ast.Import_Decl:
			said := strings.trim(d.relpath.text, "\"`")
			if strings.has_prefix(said, "declared:") {
				append(declared, strings.clone(said[len("declared:"):]))
			}
			if strings.has_prefix(said, "cells:") {
				other, _, _ := strings.partition(said[len("cells:"):], "/")
				append(imported, other)
			}
		case ^ast.Value_Decl:
			for each in d.names {
				ident, is_ident := each.derived.(^ast.Ident)
				if !is_ident {
					continue
				}
				switch {
				case strings.has_prefix(ident.name, COMMAND_PREFIX), strings.has_prefix(ident.name, TOOL_PREFIX), slice.contains(HOOKS[:], ident.name), ident.name == "run", ident.name == "stop":
					append(names, strings.clone(ident.name))
				}
			}
		}
	}
	return ""
}

// A tool's procedure takes the text of its arguments, or the type generated for them.
@(private)
TYPED_CALL :: `import own "declared:%s"
import nc_wire "nodecode:wire"
typed :: proc(tool: proc(arguments: $T) -> string, text: string, read: proc(value: nc_wire.Value) -> $U) -> string {{
	when T == string {{
		return tool(text)
	}} else {{
		value, _ := nc_wire.parse(text)
		return tool(read(value))
	}}
}}
`

@(private)
cell_glue :: proc(c: ^Cell) -> string {
	b := strings.builder_make(context.temp_allocator)
	has_tool: bool
	for name in c.names {
		has_tool ||= strings.has_prefix(name, TOOL_PREFIX)
	}
	fmt.sbprintf(&b, `package nc_cell
import nc_host "nodecode:nc"
import cell "cells:%s"
%s@(export) nc_abi := u32(nc_host.ABI_VERSION)
@(export) nc_entry :: proc "c" (api: ^nc_host.Host_Api) {{ context = nc_host.enter(api); defer nc_host.leave(); %s }}
@(export) nc_call :: proc "c" (api: ^nc_host.Host_Api, name, arg: string) {{
	context = nc_host.enter(api)
	defer nc_host.leave()
	switch name {{
`, c.name, fmt.tprintf(TYPED_CALL, c.name) if has_tool else "", "cell.run()" if slice.contains(c.names, "run") else "")
	for name in c.names {
		switch name {
		case "run":
		case "stop":
			strings.write_string(&b, "\tcase \"stop\": cell.stop()\n")
		case:
			if strings.has_prefix(name, TOOL_PREFIX) {
				fmt.sbprintf(&b, "\tcase \"%s\": nc_host.result(typed(cell.%s, arg, own.read_%s))\n", name, name, call_type(name[len(TOOL_PREFIX):]))
				continue
			}
			fmt.sbprintf(&b, "\tcase \"%s\": nc_host.result(cell.%s(arg))\n", name, name)
		}
	}
	strings.write_string(&b, "\t}\n}\n")
	return strings.to_string(b)
}
