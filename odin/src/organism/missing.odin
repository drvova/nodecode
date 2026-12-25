package organism

import "core:fmt"
import "core:odin/ast"
import "core:os"
import "core:strings"

// A part that cell.json lists and no file has yet is written into the cell, with
// its name and form, for its author to say what it does. Until that is said its
// body is a call of unimplemented(), and the cell is not turned on.

// has_no_body says whether a declaration is one that is still to be written.
@(private)
has_no_body :: proc(d: ^ast.Value_Decl) -> bool {
	if len(d.values) != 1 {
		return false
	}
	lit := d.values[0].derived.(^ast.Proc_Lit) or_return
	if lit.body == nil {
		return false
	}
	body := lit.body.derived.(^ast.Block_Stmt) or_return
	for stmt in body.stmts {
		said := stmt.derived.(^ast.Expr_Stmt) or_continue
		call := said.expr.derived.(^ast.Call_Expr) or_continue
		callee := call.expr.derived.(^ast.Ident) or_continue
		if callee.name == "unimplemented" {
			return true
		}
	}
	return false
}

// write_missing adds the parts that are missing to the cell's first file, and to
// that the imports their forms need. said is what it did, or empty.
@(private)
write_missing :: proc(c: ^Cell) -> (said, problem: string) {
	if len(c.missing) == 0 {
		return
	}
	context.allocator = context.temp_allocator
	word, _ := strings.replace_all(c.name, "-", "_")
	path := fmt.tprintf("%s/%s.odin", c.folder, word)
	if !os.exists(path) {
		sources: []string
		if sources, problem = sources_of(c.folder); problem != "" {
			return
		}
		first := ""
		for source in sources {
			if first == "" || source < first {
				first = source
			}
		}
		if first != "" {
			path = first
		}
	}
	source := fmt.tprintf("// %s\npackage %s\n", c.about, word)
	if os.exists(path) {
		data, err := os.read_entire_file(path, context.allocator)
		if err != nil {
			return "", fmt.aprintf("%s cannot be read: %v", path, err)
		}
		source = string(data)
	}
	file: ast.File
	if file, problem = parsed(path, source); problem != "" {
		return
	}
	b, names := strings.builder_make(), strings.builder_make()
	at := file.pkg_token.pos.offset
	if line := strings.index_byte(source[at:], '\n'); line >= 0 {
		at += line + 1
	} else {
		at = len(source)
	}
	strings.write_string(&b, source[:at])
	first := true
	for need in ([][3]string{{"own", "own.", fmt.tprintf("import own \"declared:%s\"", c.name)}, {"cell", "cell.", `import "nodecode:cell"`}}) {
		wanted, there := false, false
		for p in c.missing {
			wanted ||= strings.contains(p.form, need[1])
		}
		for each in file.imports {
			there ||= imported_as(each) == need[0]
		}
		if wanted && !there {
			fmt.sbprintf(&b, "%s%s\n", "\n" if first else "", need[2])
			first = false
		}
	}
	strings.write_string(&b, source[at:])
	if !strings.has_suffix(source, "\n") {
		strings.write_byte(&b, '\n')
	}
	for p, i in c.missing {
		fmt.sbprintf(&b, "\n%s :: %s {{\n\tunimplemented()\n}}\n", p.name, p.form)
		fmt.sbprintf(&names, "%s%s", ", " if i > 0 else "", p.name)
	}
	if problem = write_atomically(path, strings.to_string(b)); problem != "" {
		return
	}
	return fmt.tprintf("%s now has %s", path[strings.last_index_byte(path, '/') + 1:], strings.to_string(names)), ""
}

// imported_as is the name a file knows an import by.
@(private)
imported_as :: proc(d: ^ast.Import_Decl) -> string {
	if d.name.text != "" {
		return d.name.text
	}
	path := strings.trim(d.relpath.text, "\"`")
	return path[strings.last_index_any(path, ":/") + 1:]
}
