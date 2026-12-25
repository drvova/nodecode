package organism

import "../hub"
import "../sys"
import "../vcs"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// What came from the hub carries a mark: where from, at which commit, in which
// folder of the repository, and the digest of what was installed.
@(private)
HUB_MARK :: ".hub"

@(private)
mark_of :: proc(folder: string) -> (entry: hub.Entry, digest: string, found: bool) {
	data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, HUB_MARK), context.allocator)
	if err != nil {
		return
	}
	lines := strings.split_lines(string(data), context.temp_allocator)
	if len(lines) < 4 {
		return
	}
	entry = {name = folder[strings.last_index_byte(folder, '/') + 1:], git = lines[0], commit = lines[1], path = lines[2]}
	return entry, lines[3], true
}

// unchanged refuses to take a folder away that was edited since it came.
@(private)
unchanged :: proc(folder, name: string) -> (problem: string) {
	_, was, found := mark_of(folder)
	now: string
	if now, _, problem = digest_of(folder); problem == "" && found && now != was {
		problem = fmt.aprintf("%s was edited here since it came from the hub, and that would be lost. Undo it, or copy the folder under another name: %s", name, folder)
	}
	return
}

// look_up is what a person reads before they add a cell.
look_up :: proc(o: ^Organism, name: string) -> (entry: hub.Entry, said, problem: string) {
	if entry, problem = hub.find(name); problem != "" {
		return
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s: %s\nlisted by %s\nfrom %s\nat commit %s", entry.name, entry.about, entry.by, entry.git, entry.commit)
	if entry.path != "" {
		fmt.sbprintf(&b, "\nfolder %s", entry.path)
	}
	if len(entry.depends) > 0 {
		fmt.sbprintf(&b, "\nneeds %s", strings.join(entry.depends, ", ", context.temp_allocator))
	}
	if had, _, found := mark_of(fmt.tprintf("%s/%s", o.cells_folder, name)); found {
		fmt.sbprintf(&b, "\nhere at commit %s, whose folder it replaces", had.commit)
	}
	strings.write_string(&b, "\nIts code runs inside nodecode, with everything you can reach: your files, your keys, the network.")
	return entry, strings.to_string(b), ""
}

// add installs a cell from the hub at the commit a person saw, and turns it on.
add :: proc(o: ^Organism, name, commit: string) -> (said, problem: string) {
	entry: hub.Entry
	if entry, problem = hub.find(name); problem != "" {
		return
	}
	if entry.commit != commit {
		return "", fmt.aprintf("the hub now lists %s at %s, not the commit you saw", name, entry.commit)
	}
	{
		sync.guard(&o.lock)
		if problem = install(o, entry, true); problem != "" {
			return
		}
		if problem = set_off(o, name, false); problem != "" {
			return
		}
		if problem = turn_on(o, name, trying = true); problem != "" {
			seal(o, fmt.tprintf("%s added", name))
			return "", fmt.aprintf("%s is installed and not on: %s", name, problem)
		}
		said = fmt.aprintf("%s is on%s", name, with_line(seal(o, fmt.tprintf("%s added", name))))
		sync.atomic_add(&o.gone, 1)
	}
	tell(o)
	return
}

// install puts the folder of an entry in its place, checked whole before it
// moves there. listed says that an index vouched for what its cell.json is to
// say. The caller holds the lock.
@(private)
install :: proc(o: ^Organism, entry: hub.Entry, listed: bool) -> (problem: string) {
	target := fmt.tprintf("%s/%s", o.cells_folder, entry.name)
	if _, _, found := mark_of(target); os.exists(target) {
		if !found {
			return fmt.aprintf("%s is there already, and is not from the hub", target)
		}
		if problem = unchanged(target, entry.name); problem != "" {
			return
		}
	}
	// Beside the cells, so that the move is one rename.
	work, err := os.make_directory_temp(fmt.tprintf("%s/odin", o.root), "adding-*", context.temp_allocator)
	if err != nil {
		return fmt.aprintf("no folder to fetch into: %v", err)
	}
	work = sys.slashes(work)
	defer os.remove_all(work)
	folder: string
	if folder, problem = hub.fetch(entry, fmt.tprintf("%s/clone", work)); problem != "" {
		return
	}
	digest: string
	links: int
	if digest, links, problem = digest_of(folder); problem != "" {
		return
	}
	if links > 0 {
		return fmt.aprintf("%s holds a symbolic link, which could lead outside it; it is not installed", entry.name)
	}
	c := new(Cell)
	defer drop_cell(c)
	c.name, c.folder = entry.name, folder
	if problem = read_manifest(c); problem != "" {
		return fmt.aprintf("%s is not installed: %s", entry.name, problem)
	}
	if listed {
		if c.about != entry.about {
			return fmt.aprintf("%s is not installed: its cell.json describes it as %q, and the index as %q", entry.name, c.about, entry.about)
		}
		same := len(c.depends) == len(entry.depends)
		for other in entry.depends {
			same &= slice.contains(c.depends, other)
		}
		if !same {
			return fmt.aprintf("%s is not installed: its cell.json needs %v, and the index says %v", entry.name, c.depends, entry.depends)
		}
	}
	there := cell_names(o)
	for other in c.depends {
		if !slice.contains(there, other) {
			return fmt.aprintf("%s needs %s, which is not here; add that first", entry.name, other)
		}
	}
	mark := fmt.tprintf("%s\n%s\n%s\n%s\n", entry.git, entry.commit, entry.path, digest)
	if problem = write_atomically(fmt.tprintf("%s/%s", folder, HUB_MARK), mark); problem != "" {
		return
	}
	aside := fmt.tprintf("%s/before", work)
	had := os.exists(target)
	if had {
		if err = os.rename(target, aside); err != nil {
			return fmt.aprintf("%s cannot be moved: %v", target, err)
		}
	}
	if err = os.rename(folder, target); err != nil {
		if had {
			os.rename(aside, target)
		}
		return fmt.aprintf("%s cannot be written: %v", target, err)
	}
	return ""
}

@(private)
revision_of :: proc(o: ^Organism, name: string) -> string {
	return vcs.head(fmt.tprintf("%s/%s", o.cells_folder, name))
}
