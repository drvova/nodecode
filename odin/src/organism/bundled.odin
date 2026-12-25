package organism

import "../home"
import "../git"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// The cells that come with the program. Their source is written among the
// others when one is first turned on, or a channel set up, and is from then on a
// cell like any other, but for a mark with its digest: while that holds, a newer
// program brings the newer one.

@(private)
Bundled :: struct {
	name:    string,
	files:   []runtime.Load_Directory_File,
	// A channel is set up, and not only turned on.
	channel: bool,
	// It is on without a word, for its one command, which has its name. It is brought
	// when that is first given, so that a start compiles nothing for who never does.
	starts_on: bool,
	inside:  []Inside,
}

// Inside is a folder in a cell's own, by its path there.
@(private)
Inside :: struct {
	folder: string,
	files:  []runtime.Load_Directory_File,
}

@(private)
BUNDLED := [?]Bundled {
	{name = "board", files = #load_directory("../../cells/board")},
	{name = "check", files = #load_directory("../../cells/check")},
	{
		name = "chrome",
		files = #load_directory("../../cells/chrome"),
		inside = {{"browser-extension", #load_directory("../../cells/chrome/browser-extension")}, {"chrome", #load_directory("../../cells/chrome/chrome")}},
	},
	{name = "commit", files = #load_directory("../../cells/commit"), starts_on = true},
	{name = "context", files = #load_directory("../../cells/context")},
	{name = "cron", files = #load_directory("../../cells/cron"), inside = {{"cron", #load_directory("../../cells/cron/cron")}}},
	{name = "cyber-security", files = #load_directory("../../cells/cyber-security"), inside = {{"check-and-patch-a-site", #load_directory("../../cells/cyber-security/check-and-patch-a-site")}}},
	{name = "discord", files = #load_directory("../../cells/discord"), channel = true},
	{name = "experience", files = #load_directory("../../cells/experience")},
	{name = "goal", files = #load_directory("../../cells/goal")},
	{name = "guard", files = #load_directory("../../cells/guard")},
	{name = "inspect", files = #load_directory("../../cells/inspect")},
	{name = "mcp", files = #load_directory("../../cells/mcp")},
	{name = "prs", files = #load_directory("../../cells/prs")},
	{name = "qa", files = #load_directory("../../cells/qa")},
	{name = "slack", files = #load_directory("../../cells/slack"), channel = true},
	{name = "team", files = #load_directory("../../cells/team"), inside = {{"team-work", #load_directory("../../cells/team/team-work")}}},
	{name = "telegram", files = #load_directory("../../cells/telegram"), channel = true},
	{name = "websearch", files = #load_directory("../../cells/websearch")},
}

@(private)
BUNDLED_MARK :: ".bundled"

// bring puts a cell that comes with the program among the others, off. It does
// nothing for one that is there, or that the program does not have. The caller
// holds the lock.
@(private)
bring :: proc(o: ^Organism, name: string) -> (problem: string) {
	folder := fmt.tprintf("%s/%s", o.cells_folder, name)
	b := bundled_named(name)
	if b == nil || os.exists(folder) {
		return ""
	}
	if problem = write_bundled(b^, folder); problem != "" {
		return
	}
	if problem = set_off(o, name, true); problem != "" {
		return
	}
	c := read_cell(o, name)
	c.state = .Off
	put_cell(o, c)
	return
}

// waits says whether a cell is on that is to be brought yet: nobody turned it off.
@(private)
waits :: proc(o: ^Organism, b: ^Bundled) -> bool {
	return b != nil && b.starts_on && !o.pristine && !os.exists(fmt.tprintf("%s/%s", o.cells_folder, b.name)) && !slice.contains(off_names(o), b.name)
}

@(private)
bundled_named :: proc(name: string) -> ^Bundled {
	for &b in BUNDLED {
		if b.name == name {
			return &b
		}
	}
	return nil
}

// offered is what one is for that was not brought yet. Channels are listed with
// the channels.
@(private)
offered :: proc(o: ^Organism, b: Bundled) -> (about: string, found: bool) {
	if b.channel || os.exists(fmt.tprintf("%s/%s", o.cells_folder, b.name)) {
		return
	}
	for file in b.files {
		if file.name == "cell.json" {
			manifest, _ := wire.parse(string(file.data), false, context.temp_allocator)
			return strings.clone(wire.str(manifest, "description")), true
		}
	}
	for file in b.files {
		if file.name == main_file(b.name) {
			return sentence_of(string(file.data)), true
		}
	}
	return
}

// about_in is what the cell in a folder says it is for.
@(private)
about_in :: proc(o: ^Organism, name: string) -> (about: string) {
	if !os.exists(fmt.tprintf("%s/%s/cell.json", o.cells_folder, name)) {
		about, _ = sentence_in(fmt.tprintf("%s/%s", o.cells_folder, name), name)
		return
	}
	manifest, _ := home.read_settings({root = o.cells_folder}, fmt.tprintf("%s/cell.json", name), false)
	return wire.str(manifest, "description")
}

// cells_in lists a home's cells and those that come with the program, by name and
// what they are for. It is for who has no organism, and changes nothing.
cells_in :: proc(root: string) -> []Cell_Row {
	o := Organism {
		cells_folder = fmt.aprintf("%s/odin/cells", root),
	}
	rows := make([dynamic]Cell_Row)
	names, _ := cells_there(&o)
	for name in names {
		append(&rows, Cell_Row{name = name, about = about_in(&o, name)})
	}
	for b in BUNDLED {
		if about, found := offered(&o, b); found {
			append(&rows, Cell_Row{name = b.name, about = about})
		}
	}
	return rows[:]
}

@(private)
write_bundled :: proc(b: Bundled, folder: string) -> (problem: string) {
	if err := os.make_directory(folder); err != nil && !os.is_directory(folder) {
		return fmt.aprintf("%s cannot be made: %v", folder, err)
	}
	entries, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
	for entry in entries {
		if entry.name != ".git" {
			os.remove_all(entry.fullpath)
		}
	}
	for file in shipped(b) {
		parent := file.name[:max(0, strings.last_index_byte(file.name, '/'))]
		if err := os.make_directory_all(fmt.tprintf("%s/%s", folder, parent)); err != nil && err != .Exist {
			return fmt.aprintf("%s/%s cannot be made: %v", folder, parent, err)
		}
		if problem = write_atomically(fmt.tprintf("%s/%s", folder, file.name), string(file.data)); problem != "" {
			return
		}
	}
	digest: string
	if digest, _, problem = digest_of(folder); problem != "" {
		return
	}
	if problem = write_atomically(fmt.tprintf("%s/%s", folder, BUNDLED_MARK), fmt.tprintf("%s\n%s\n", digest, whole_of(b))); problem == "" {
		// A failure costs the cell's history, and nothing else.
		git.commit(folder, "as it comes with nodecode")
	}
	return
}

// shipped is its files by their path in its folder, the tests left out.
@(private)
shipped :: proc(b: Bundled) -> []runtime.Load_Directory_File {
	files := sources_among(b.files)
	for each in b.inside {
		for file in each.files {
			append(&files, runtime.Load_Directory_File{fmt.tprintf("%s/%s", each.folder, file.name), file.data})
		}
	}
	return files[:]
}

// sources_among is a folder's files without its tests.
@(private)
sources_among :: proc(files: []runtime.Load_Directory_File) -> [dynamic]runtime.Load_Directory_File {
	found := make([dynamic]runtime.Load_Directory_File, context.temp_allocator)
	for file in files {
		if !strings.has_suffix(file.name, "_test.odin") {
			append(&found, file)
		}
	}
	return found
}

// whole_of names what the program has of one.
@(private)
whole_of :: proc(b: Bundled) -> string {
	all := strings.builder_make(context.temp_allocator)
	for file in shipped(b) {
		fmt.sbprintf(&all, "%s\x00%d\x00%s", file.name, len(file.data), string(file.data))
	}
	return string(hex.encode(hash.hash_string(.SHA256, strings.to_string(all), context.temp_allocator), context.temp_allocator))
}

// renew_bundled brings those a person did not edit up to this program. The
// caller holds the lock.
@(private)
renew_bundled :: proc(o: ^Organism) -> (warning: string) {
	for b in BUNDLED {
		folder := fmt.tprintf("%s/%s", o.cells_folder, b.name)
		data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, BUNDLED_MARK), context.temp_allocator)
		if err != nil {
			continue
		}
		lines := strings.split_lines(string(data), context.temp_allocator)
		if len(lines) < 2 || lines[1] == whole_of(b) {
			continue
		}
		if now, _, _ := digest_of(folder); now != lines[0] {
			continue
		}
		if problem := write_bundled(b, folder); problem != "" {
			warning = fmt.aprintf("the cell %s is not brought up to date: %s", b.name, problem)
		}
	}
	return
}
