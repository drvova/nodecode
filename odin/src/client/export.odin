package client

import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:path/filepath"
import "core:strings"

// export writes the link's session to a Markdown file, and says where. `asked`
// is a file or a folder as a person writes it in the folder `from`; empty is
// that folder. A file that is there already is replaced.
export :: proc(link: ^Link, asked, from: string) -> (said: string, ok: bool) {
	response, problem := ask(link, "export", link.session)
	if problem != "" {
		return problem, false
	}
	// A name with a blank may stand in quotes, as a shell has it.
	asked := asked
	if len(asked) > 1 && asked[0] == '"' && asked[len(asked) - 1] == '"' {
		asked = asked[1:len(asked) - 1]
	}
	file := resolve_path(asked, from)
	if asked == "" || strings.has_suffix(asked, "/") || os.is_directory(file) {
		file = fmt.tprintf("%s/%s", strings.trim_right(file, "/"), wire.str(response, "name"))
	}
	if err := os.write_entire_file(file, transmute([]byte)wire.str(response, "text")); err != nil {
		return fmt.tprintf("%s cannot be written: %v", file, err), false
	}
	return fmt.tprintf("exported to %s", file), true
}

// resolve_path is a path a person wrote as the system takes it. The answer is
// the temp allocator's.
resolve_path :: proc(asked, from: string) -> string {
	path := sys.slashes(sys.from_home(asked))
	if !sys.is_absolute(path) {
		path = fmt.tprintf("%s/%s", from, path)
	}
	clean, _ := filepath.clean(path, context.temp_allocator)
	return sys.slashes(clean)
}
