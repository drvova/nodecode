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

@(private)
cell_names :: proc(o: ^Organism) -> []string {
	names, _ := cells_there(o)
	return names
}

// cells_there is the folders there are, in order. That they cannot be read is
// not that there are none.
@(private)
cells_there :: proc(o: ^Organism) -> (found: []string, problem: string) {
	entries, err := os.read_all_directory_by_path(o.cells_folder, context.temp_allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", o.cells_folder, err)
	}
	names := make([dynamic]string, context.temp_allocator)
	for entry in entries {
		if entry.name[0] == '.' {
			continue
		}
		// A link is asked where it leads.
		if entry.type == .Directory || (entry.type != .Regular && os.is_directory(fmt.tprintf("%s/%s", o.cells_folder, entry.name))) {
			append(&names, strings.clone(entry.name, context.temp_allocator))
		}
	}
	slice.sort(names[:])
	return names[:], ""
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
	return digest_text(strings.to_string(b)), links, ""
}

@(private)
digest_text :: proc(text: string) -> string {
	return string(hex.encode(hash.hash_string(.SHA256, text, context.temp_allocator)))
}

// read_cell reads a cell off the disk as it is now. One with a problem has its
// name and folder all the same.
@(private)
read_cell :: proc(o: ^Organism, name: string) -> (c: ^Cell) {
	c = new(Cell)
	context.allocator = virtual.arena_allocator(&c.memory)
	c.name, c.folder = strings.clone(name), fmt.aprintf("%s/%s", o.cells_folder, name)
	seen: Surveyed
	if seen, c.problem = first_look(c); c.problem != "" {
		return
	}
	digest: string
	if digest, _, c.problem = digest_of(c.folder); c.problem != "" {
		return
	}
	if c.typed {
		if c.problem = read_typed(o, c, digest); c.problem != "" {
			return
		}
		if slice.contains(seen.names[:], "Settings") && len(wire.object(c.manifest, "settings")) == 0 {
			c.problem = strings.clone("Settings has nothing that nodecode can read: it is private, or has no field")
			return
		}
	} else {
		for other in seen.declared {
			if other != c.name {
				c.problem = fmt.aprintf("it imports declared:%s, which is another's; its own is declared:%s", other, c.name)
				return
			}
		}
		if c.parts, c.problem = parts_of(c.manifest); c.problem != "" {
			return
		}
		c.names = names_of(c)
		if c.declared, c.problem = generated(c); c.problem != "" {
			return
		}
		if c.examples, c.problem = examples_of(c); c.problem != "" {
			return
		}
		// Last of what cell.json alone says, so that a cell without its code has the rest.
		if c.problem = unfilled(c, seen.names[:]); c.problem != "" {
			return
		}
	}
	left := make([dynamic]string)
	for p in c.parts {
		if slice.contains(seen.unwritten[:], own_name(p)) {
			append(&left, own_name(p))
		}
	}
	c.unwritten = left[:]
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n%s\n%s\n%s\n", o.sdk, o.compiler_version, digest, c.declared)
	for other in seen.imported {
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
	c.key = digest_text(strings.to_string(b))
	return
}

// first_look reads what a cell is for and what it is built on, without the
// compiler: from its cell.json, or from its source.
@(private)
first_look :: proc(c: ^Cell) -> (seen: Surveyed, problem: string) {
	c.typed = !os.exists(fmt.tprintf("%s/cell.json", c.folder))
	if !c.typed {
		if problem = read_manifest(c); problem != "" {
			return
		}
	}
	sources, _ := sources_of(c.folder)
	if c.typed && len(sources) == 0 && is_lisp(c.folder) {
		return {}, "it is a cell of the Lisp build, which this one cannot load"
	}
	seen = {names = make([dynamic]string), unwritten = make([dynamic]string), imported = make([dynamic]string), declared = make([dynamic]string)}
	for source in sources {
		if problem = survey(source, &seen); problem != "" {
			return
		}
	}
	if c.typed {
		// What it is built on it says by importing it.
		c.depends = seen.imported[:]
		c.about, problem = sentence_in(c.folder, c.name)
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
	data, err := os.read_entire_file(fmt.tprintf("%s/cell.json", c.folder), context.temp_allocator)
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
is_lisp :: proc(folder: string) -> bool {
	entries, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
	for entry in entries {
		if strings.has_suffix(entry.name, ".asd") {
			return true
		}
	}
	return false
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

// Surveyed is the names that a cell's files declare, those of them that are still to
// be written, and the cells and generated packages they import.
@(private)
Surveyed :: struct {
	names, unwritten, imported, declared: [dynamic]string,
}

@(private)
survey :: proc(path: string, seen: ^Surveyed) -> (problem: string) {
	// A syntax tree is many times its source, and a cell that is on would keep it.
	arena: virtual.Arena
	defer virtual.arena_destroy(&arena)
	data, err := os.read_entire_file(path, virtual.arena_allocator(&arena))
	if err != nil {
		return fmt.aprintf("%s cannot be read: %v", path, err)
	}
	file: ast.File
	{
		context.allocator = virtual.arena_allocator(&arena)
		file, problem = parsed(path, string(data))
	}
	if problem != "" {
		return strings.clone(problem)
	}
	for d in file.imports {
		said := strings.trim(d.relpath.text, "\"`")
		if strings.has_prefix(said, "declared:") {
			append(&seen.declared, strings.clone(said[len("declared:"):]))
		}
		if strings.has_prefix(said, "cells:") {
			other, _, _ := strings.partition(said[len("cells:"):], "/")
			if !slice.contains(seen.imported[:], other) {
				append(&seen.imported, strings.clone(other))
			}
		}
	}
	for decl in file.decls {
		d := decl.derived.(^ast.Value_Decl) or_continue
		if problem = unseen(d); problem != "" {
			return
		}
		for each in d.names {
			if ident, is_ident := each.derived.(^ast.Ident); is_ident {
				append(&seen.names, strings.clone(ident.name))
				if has_no_body(d) {
					append(&seen.unwritten, strings.clone(ident.name))
				}
			}
		}
	}
	return ""
}

// unseen says why the compiler would not tell of a declaration that has a cell's
// attribute: what is private it leaves out.
@(private)
unseen :: proc(d: ^ast.Value_Decl) -> (problem: string) {
	is_part, is_private := false, false
	for attribute in d.attributes {
		for each in attribute.elems {
			name := each
			if pair, is_pair := each.derived.(^ast.Field_Value); is_pair {
				name = pair.field
			}
			if ident, is_ident := name.derived.(^ast.Ident); is_ident {
				is_part ||= slice.contains(strings.split(ATTRIBUTES, ",", context.temp_allocator), ident.name)
				is_private ||= ident.name == "private"
			}
		}
	}
	if is_part && is_private {
		problem = fmt.aprintf("%s(%d): it is private, so nodecode cannot call it", d.pos.file[strings.last_index_byte(d.pos.file, '/') + 1:], d.pos.line)
	}
	return
}

@(private)
parsed :: proc(path, source: string) -> (file: ast.File, problem: string) {
	first: Parse_Problem
	context.user_ptr = &first
	p := parser.default_parser()
	p.err = proc(pos: tokenizer.Pos, format: string, args: ..any) {
		if at := (^Parse_Problem)(context.user_ptr); at.text == "" {
			at.text = fmt.aprintf("%s(%d:%d) %s", pos.file[strings.last_index_byte(pos.file, '/') + 1:], pos.line, pos.column, fmt.tprintf(format, ..args))
		}
	}
	p.warn = quiet
	file = {src = source, fullpath = path}
	if !parser.parse_file(&p, &file) || first.text != "" {
		problem = first.text if first.text != "" else fmt.aprintf("%s does not parse", path)
	}
	return
}
