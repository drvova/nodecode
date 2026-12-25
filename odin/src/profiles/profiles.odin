// profiles makes homes, and lists, moves and removes them.
//
// A home holds what both builds share and what this one keeps, under odin/.
// ENTRIES says of each what happens to it, and nothing here knows it by another
// way. What only the Lisp build reads, its cells and its log among it, stays
// where it is.
package profiles

import "../home"
import "../release"
import "../proc_run"
import "../service"
import "../store"
import "../sys"
import "../vcs"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

@(private)
Fate :: enum {
	// Every new profile gets a copy.
	Copied,
	// A new profile reads the one there is, by a link: it is the person's, not
	// the home's. A fork gets a copy.
	Shared,
	// Only a fork gets a copy.
	Forked,
	// Only an archive of the whole home has it.
	Whole,
}

@(private)
Entry :: struct {
	path: string,
	fate: Fate,
	// Whether an archive for others has it.
	open: bool,
}

@(private)
ENTRIES := []Entry {
	{"config.jsonc", .Copied, true},
	{"SOUL.md", .Copied, true},
	{"AGENTS.md", .Copied, true},
	{"themes.json", .Copied, true},
	{"secrets", .Shared, false},
	{"auth.json", .Shared, false},
	{"odin/memory", .Shared, true},
	{"odin/layer", .Forked, true},
	// Of these a new profile that is no fork gets those from the hub.
	{"odin/cells", .Forked, true},
	{"odin/cells.off", .Copied, true},
	{"odin/data", .Whole, false},
	{"odin/channels", .Whole, false},
	{"odin/images", .Whole, false},
	{"odin/generations", .Whole, false},
	{MANIFEST, .Whole, true},
}

@(private)
MANIFEST :: "profile.jsonc"
@(private)
ORIGIN :: "distribution.json"
@(private)
LOG :: "odin/history.db"

// What a launch, or the shell that runs it, takes for something else.
@(private)
RESERVED := []string{"default", "profiles", "nodecode", "test", "tmp", "root", "sudo", "serve", "trial", "setup", "import", "profile", "gateway", "resume", "warm", "warm-dump", "web"}

// Kind is what a new profile has of the one it is made from.
Kind :: enum {
	Like,
	Blank,
	Fork,
}

// names is every profile there is, the default one first. They are the temp
// allocator's.
names :: proc() -> []string {
	names := make([dynamic]string, context.temp_allocator)
	append(&names, home.DEFAULT_PROFILE)
	folder, _ := home.base(context.temp_allocator)
	entries, _ := os.read_all_directory_by_path(fmt.tprintf("%s/profiles", folder), context.temp_allocator)
	for entry in entries {
		if home.is_profile(entry.name) && os.is_directory(entry.fullpath) {
			append(&names, entry.name)
		}
	}
	slice.sort(names[1:])
	return names[:]
}

// Profile is what there is to say of one.
Profile :: struct {
	name, root:    string,
	// What it was made for, in the words of who made it.
	about:         string,
	// The provider and the model of a new session in it.
	model:         string,
	// Runs when a launch names none.
	active:        bool,
	// Its keys are another home's, by a link.
	shares:        bool,
	// The process that serves it, 0 when none does.
	served_by:     int,
	// When its log was written last; the zero time for one that never ran.
	used:          time.Time,
}

// all is every profile, in the order of names. The texts are the temp allocator's.
all :: proc() -> []Profile {
	context.allocator = context.temp_allocator
	active := home.active()
	found := make([dynamic]Profile)
	for name in names() {
		p := Profile{name = name, root = home.root_of(name), active = name == active}
		log := fmt.tprintf("%s/%s", p.root, LOG)
		p.served_by = store.holder(log)
		p.used, _ = os.modification_time_by_path(log)
		if info, err := os.lstat(fmt.tprintf("%s/auth.json", p.root), context.allocator); err == nil {
			p.shares = info.type == .Symlink
		}
		said, _ := home.read_settings({root = p.root}, MANIFEST, true)
		p.about = wire.str(said, "description")
		settings, _ := home.read_settings({root = p.root}, home.CONFIG, true)
		if model := wire.at(settings, "general", "default_model"); wire.str(model, "model") != "" {
			p.model = fmt.tprintf("%s/%s", wire.str(model, "provider"), wire.str(model, "model"))
		}
		append(&found, p)
	}
	return found[:]
}

@(private)
list :: proc(own: string) -> string {
	b := strings.builder_make()
	for p, i in all() {
		if i > 0 {
			strings.write_byte(&b, '\n')
		}
		fmt.sbprintf(&b, "%s %s  %s", "*" if p.root == own else " ", p.name, p.root)
		if p.served_by != 0 {
			fmt.sbprintf(&b, "  served by process %d", p.served_by)
		}
		if p.active {
			strings.write_string(&b, "  runs by default")
		}
		if p.about != "" {
			fmt.sbprintf(&b, "  - %s", p.about)
		}
	}
	return strings.to_string(b)
}

@(private)
known :: proc(name: string) -> (root, problem: string) {
	root = home.root_of(name)
	if !home.is_profile(name) || !os.is_directory(root) {
		return "", fmt.aprintf("there is no profile %s; profile list names them", name)
	}
	return
}

// vacant is where a new profile's home goes.
@(private)
vacant :: proc(name: string) -> (root, problem: string) {
	root = home.root_of(name)
	switch {
	case !home.is_profile(name):
		problem = fmt.aprintf("%q cannot name a profile: a-z, 0-9, _ and -, at most 64, beginning with a letter or a digit", name)
	case slice.contains(RESERVED, name):
		problem = fmt.aprintf("%s is reserved, choose another name", name)
	case os.exists(root):
		problem = fmt.aprintf("there is a profile %s already, at %s", name, root)
	}
	return
}

// staging is a folder beside the profiles, whose name is none's: a home is
// made there and moved into place whole.
@(private)
staging :: proc() -> (folder, problem: string) {
	above, _ := home.base(context.temp_allocator)
	parent := fmt.tprintf("%s/profiles", above)
	sys.make_folders(parent, {.Read_User, .Write_User, .Execute_User})
	made, err := os.make_directory_temp(parent, ".making-*", context.allocator)
	if err != nil {
		return "", fmt.aprintf("no folder can be made in %s: %v", parent, err)
	}
	return made, ""
}

// create makes a profile from another, or from the one this runs in.
create :: proc(own, name, from, about: string, kind: Kind) -> (said, problem: string) {
	root: string
	if root, problem = vacant(name); problem != "" {
		return
	}
	source := own
	if from != "" {
		if source, problem = known(from); problem != "" {
			return
		}
	}
	work: string
	if work, problem = staging(); problem != "" {
		return
	}
	defer os.remove_all(work)
	if err := os.make_directory(fmt.tprintf("%s/odin", work)); err != nil {
		return "", fmt.aprintf("%s cannot be written: %v", work, err)
	}
	shared := make([dynamic]string, context.temp_allocator)
	if kind != .Blank {
		// There before it is linked, or each would begin one of its own.
		sys.make_folders(fmt.tprintf("%s/odin/memory", source), {.Read_User, .Write_User, .Execute_User})
		for entry in ENTRIES {
			at, to := fmt.tprintf("%s/%s", source, entry.path), fmt.tprintf("%s/%s", work, entry.path)
			switch {
			case entry.fate == .Whole || !os.exists(at):
			case entry.fate == .Shared && kind == .Like:
				if problem = home.link(at, to); problem != "" {
					return
				}
				append(&shared, entry.path)
			case entry.fate == .Forked && kind == .Like:
				if entry.path == "odin/cells" {
					problem = copy_hub_cells(at, to)
				}
			case:
				// Of one that shares, what its links lead to.
				problem = home.copy_tree(home.resolved(at), to)
			}
			if problem != "" {
				return
			}
		}
		// A bot answers for one home.
		if os.exists(fmt.tprintf("%s/%s", work, home.CONFIG)) {
			if problem = home.save({root = work}, home.CONFIG, {path = {"channels"}}); problem != "" {
				return
			}
		}
		if problem = channels_off(work); problem != "" {
			return
		}
	}
	origin := "" if kind == .Blank else from if from != "" else home.name_of(own) if home.name_of(own) != "" else own
	if problem = home.save({root = work}, MANIFEST, {{"name"}, home.quoted(name)}, {{"description"}, home.quoted(about)}, {{"created_at"}, home.quoted(now())}, {{"source"}, home.quoted(origin)}); problem != "" {
		return
	}
	if err := os.rename(work, root); err != nil {
		return "", fmt.aprintf("%s cannot be made: %v", root, err)
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "created %s at %s", name, root)
	switch kind {
	case .Blank:
	case .Like:
		fmt.sbprintf(&b, ", with the settings of %s", origin)
	case .Fork:
		fmt.sbprintf(&b, ", a fork of %s", origin)
	}
	if len(shared) > 0 {
		fmt.sbprintf(&b, ", sharing its %s", strings.join(shared[:], ", ", context.temp_allocator))
	}
	strings.write_string(&b, runs_with(name))
	return strings.to_string(b), ""
}

// channels_off keeps the cells that answer in a chat from starting in a new home.
@(private)
channels_off :: proc(root: string) -> (problem: string) {
	cells, _ := os.read_all_directory_by_path(fmt.tprintf("%s/odin/cells", root), context.temp_allocator)
	path := fmt.tprintf("%s/odin/cells.off", root)
	already, _ := os.read_entire_file(path, context.temp_allocator)
	off := string(already)
	for cell in cells {
		data, _ := os.read_entire_file(fmt.tprintf("%s/cell.json", cell.fullpath), context.temp_allocator)
		manifest, _ := wire.parse(string(data), false, context.temp_allocator)
		is_channel := wire.at(manifest, "channel").(bool) or_else false
		// One without a cell.json says so in its source.
		sources, _ := os.read_all_directory_by_path(cell.fullpath, context.temp_allocator)
		for source in sources {
			if strings.has_suffix(source.name, ".odin") {
				text, _ := os.read_entire_file(source.fullpath, context.temp_allocator)
				is_channel ||= strings.contains(string(text), "@(channel")
			}
		}
		if is_channel {
			off = fmt.tprintf("%s%s\n", off, cell.name)
		}
	}
	if off != string(already) {
		if err := os.write_entire_file(path, off); err != nil {
			return fmt.aprintf("%s cannot be written: %v", path, err)
		}
	}
	return
}

@(private)
runs_with :: proc(name: string) -> string {
	text := fmt.tprintf("\n`nodecode-odin -p %s` runs it", name)
	if write_command(name) {
		text = fmt.tprintf("%s, and so does %s", text, command_file(name))
	}
	return text
}

// remove deletes a profile that nothing runs in, its whole home.
remove :: proc(own, name: string) -> (said, problem: string) {
	root: string
	if root, problem = deletable(own, name); problem != "" {
		return
	}
	// What the Lisp build put for this home into the folder it shares.
	secrets := fmt.tprintf("%s/secrets", root)
	if info, err := os.lstat(secrets, context.temp_allocator); err == nil && info.type == .Symlink {
		files, _ := os.read_all_directory_by_path(secrets, context.temp_allocator)
		for file in files {
			if strings.has_prefix(file.name, fmt.tprintf("profiles.%s.", name)) {
				os.remove(fmt.tprintf("%s/%s", secrets, file.name))
			}
		}
	}
	was_active := home.active() == name
	if err := os.remove_all(root); err != nil {
		return "", fmt.aprintf("%s is not all removed: %v", root, err)
	}
	if is_our_command(name) {
		os.remove(command_file(name))
	}
	if was_active {
		os.remove(home.active_file())
	}
	return fmt.aprintf("deleted %s", name), ""
}

// deletable refuses to take away a home that something runs in, or would.
deletable :: proc(own, name: string) -> (root, problem: string) {
	if name == home.DEFAULT_PROFILE {
		folder, _ := home.base(context.temp_allocator)
		return "", fmt.aprintf("the default profile is %s itself, and holds the others; it is not deleted", folder)
	}
	if root, problem = known(name); problem != "" {
		return
	}
	if root == own {
		return "", fmt.aprintf("%s is the profile this runs in; delete it from another", name)
	}
	pid := store.holder(fmt.tprintf("%s/%s", root, LOG))
	if pid == 0 {
		pid = sys.locked_by(fmt.tprintf("%s/history.db.lock", root))
	}
	if pid != 0 {
		return "", fmt.aprintf("process %d serves %s; stop it first", pid, name)
	}
	if program := service.keeper(name); program != "" {
		return "", fmt.aprintf("its gateway is on, and would start it again: `%s -p %s gateway off` first", program, name)
	}
	return
}

// use has a launch that names no profile run this one.
use :: proc(name: string) -> (said, problem: string) {
	if _, problem = known(name); problem != "" {
		return
	}
	file := home.active_file()
	if name == home.DEFAULT_PROFILE {
		if err := os.remove(file); err != nil && os.exists(file) {
			return "", fmt.aprintf("%s cannot be removed: %v", file, err)
		}
	} else if err := os.write_entire_file(file, fmt.tprintf("%s\n", name)); err != nil {
		return "", fmt.aprintf("%s cannot be written: %v", file, err)
	}
	return fmt.aprintf("%s runs from the next launch on that names no profile", name), ""
}

// export writes a home as a tar.gz of one folder. whole is the home to come
// back to: its keys and its sessions too, for its owner's eyes only.
@(private)
export :: proc(name, to: string, whole: bool) -> (said, problem: string) {
	root: string
	if root, problem = known(name); problem != "" {
		return
	}
	target := home.absolute(to, context.temp_allocator)
	if os.is_directory(target) {
		return "", fmt.aprintf("%s is a folder; name the file to write", target)
	}
	work: string
	if work, problem = staging(); problem != "" {
		return
	}
	defer os.remove_all(work)
	folder := fmt.tprintf("%s/%s", work, name)
	sys.make_folders(fmt.tprintf("%s/odin", folder), {.Read_User, .Write_User, .Execute_User})
	count := 0
	for entry in ENTRIES {
		at := fmt.tprintf("%s/%s", root, entry.path)
		if !(entry.open || whole) || !os.exists(at) {
			continue
		}
		// A link into another home is nothing where the archive goes.
		if entry.fate == .Shared {
			at = home.resolved(at)
		}
		if problem = home.copy_tree(at, fmt.tprintf("%s/%s", folder, entry.path)); problem != "" {
			return
		}
		count += 1
	}
	if log := fmt.tprintf("%s/%s", root, LOG); whole && os.exists(log) {
		if problem = store.copy_to(log, fmt.tprintf("%s/%s", folder, LOG)); problem != "" {
			return
		}
		count += 1
	}
	if count == 0 {
		return "", fmt.aprintf("%s holds nothing yet that an archive carries", name)
	}
	packed := fmt.tprintf("%s/home.tar.gz", work)
	if problem = checked("tar", "-czf", packed, "-C", work, name); problem != "" {
		return
	}
	os.chmod(packed, {.Read_User, .Write_User} if whole else {.Read_User, .Write_User, .Read_Group, .Read_Other})
	// Beside its place first: the folder it goes to may be another disk.
	beside := fmt.tprintf("%s.%d.tmp", target, os.get_pid())
	defer os.remove(beside)
	if problem = checked("cp", "-p", "--", packed, beside); problem != "" {
		return
	}
	if err := os.rename(beside, target); err != nil {
		return "", fmt.aprintf("%s cannot be written: %v", target, err)
	}
	return fmt.aprintf("exported %s to %s%s", name, target, ". It holds its keys and its sessions: keep it as you keep passwords" if whole else ", without its keys and its sessions"), ""
}

@(private)
unpack :: proc(from, as: string) -> (said, problem: string) {
	archive := home.absolute(from, context.temp_allocator)
	if !os.is_file(archive) {
		return "", fmt.aprintf("there is no archive %s", from)
	}
	work: string
	if work, problem = staging(); problem != "" {
		return
	}
	defer os.remove_all(work)
	if problem = checked("tar", "-xzf", archive, "-C", work); problem != "" {
		return
	}
	entries, _ := os.read_all_directory_by_path(work, context.temp_allocator)
	if len(entries) != 1 || entries[0].type != .Directory {
		return "", fmt.aprintf("%s is no profile: it holds %d things at its top, and not one folder", from, len(entries))
	}
	name: string
	if name, problem = adopt(entries[0].fullpath, as, strings.trim_left(entries[0].name, ".")); problem != "" {
		return
	}
	return fmt.aprintf("imported %s from %s%s\n%s", name, archive, runs_with(name), TRUST), ""
}

@(private)
TRUST :: "The definitions and cells that came with it run when it starts, with everything you can reach"

// adopt makes a folder that is a whole home a profile's.
@(private)
adopt :: proc(folder, as, fallback: string) -> (name, problem: string) {
	name = strings.clone(as)
	if name == "" {
		said: wire.Value
		if said, problem = home.read_settings({root = folder}, MANIFEST, true); problem != "" {
			return
		}
		name = strings.clone(wire.str(said, "name"))
	}
	if name == "" {
		name = strings.clone(fallback)
	}
	root: string
	if root, problem = vacant(name); problem != "" {
		return "", fmt.aprintf("%s; --name NAME chooses another", problem)
	}
	if err := os.rename(folder, root); err != nil {
		return "", fmt.aprintf("%s cannot be made: %v", root, err)
	}
	os.chmod(root, {.Read_User, .Write_User, .Execute_User})
	return
}

@(private)
install :: proc(url, as: string) -> (said, problem: string) {
	work: string
	if work, problem = staging(); problem != "" {
		return
	}
	defer os.remove_all(work)
	folder := fmt.tprintf("%s/home", work)
	if text, ok := vcs.git(work, "clone", "--quiet", "--depth", "1", "--", url, folder); !ok {
		return "", fmt.aprintf("%s cannot be cloned: %s", url, text)
	}
	links, listed := vcs.git(folder, "ls-files", "--stage")
	if !listed {
		return "", fmt.aprintf("%s cannot be read: %s", url, links)
	}
	for line in strings.split_lines_iterator(&links) {
		if strings.has_prefix(line, "120000 ") {
			_, _, file := strings.partition(line, "\t")
			return "", fmt.aprintf("%s has a symbolic link, %s, which could lead outside it; it is not installed", url, file)
		}
	}
	last := strings.trim_right(url, "/")
	last = strings.trim_suffix(last[strings.last_index_any(last, "/:") + 1:], ".git")
	// What the home makes for itself is none of the repository's.
	kept := "/odin\n/secrets\n/auth.json\n/cells\n/history.db*\n/generations\n/distribution.json\n/profile.jsonc.*\n"
	if err := os.write_entire_file(fmt.tprintf("%s/.git/info/exclude", folder), kept); err != nil {
		return "", fmt.aprintf("%s cannot be written: %v", folder, err)
	}
	if problem = home.save({root = folder}, ORIGIN, {{"source"}, home.quoted(url)}, {{"installed_at"}, home.quoted(now())}); problem != "" {
		return
	}
	name: string
	if name, problem = adopt(folder, as, last); problem != "" {
		return
	}
	return fmt.aprintf("installed %s from %s%s; `profile update %s` pulls it\n%s", name, url, runs_with(name), name, TRUST), ""
}

@(private)
update :: proc(name: string) -> (said, problem: string) {
	root: string
	if root, problem = known(name); problem != "" {
		return
	}
	if !os.exists(fmt.tprintf("%s/%s", root, ORIGIN)) || !vcs.has_history(root) {
		return "", fmt.aprintf("%s was not installed from a repository, so there is nothing to pull", name)
	}
	before := vcs.head(root)
	if text, ok := vcs.git(root, "pull", "--ff-only", "--autostash", "--quiet"); !ok {
		return "", fmt.aprintf("%s is not updated: %s", name, text)
	}
	after := vcs.head(root)
	return fmt.aprintf("%s is up to date", name) if before == after else fmt.aprintf("%s went from %s to %s", name, before[:10], after[:10]), ""
}

@(private)
MARK :: "# nodecode profile wrapper: "

@(private)
command_file :: proc(name: string) -> string {
	return fmt.tprintf("%s/.local/bin/%s", sys.own_home(), name)
}

@(private)
is_our_command :: proc(name: string) -> bool {
	data, err := os.read_entire_file(command_file(name), context.temp_allocator)
	return err == nil && strings.contains(string(data), fmt.tprintf("%s%s\n", MARK, name))
}

// write_command makes NAME a command that runs the profile. A person's own of
// that name stays.
@(private)
write_command :: proc(name: string) -> bool {
	when ODIN_OS == .Windows {
		// No shell there would run it.
		return false
	}
	file := command_file(name)
	if os.exists(file) && !is_our_command(name) {
		return false
	}
	self, known := release.program()
	if !known {
		return false
	}
	quoted, _ := strings.replace_all(self, "'", `'\''`, context.temp_allocator)
	sys.make_folders(file[:strings.last_index_byte(file, '/')])
	text := fmt.tprintf("#!/bin/sh\n%s%s\nexec '%s' -p %s \"$@\"\n", MARK, name, quoted, name)
	return os.write_entire_file(file, text, {.Read_User, .Write_User, .Execute_User, .Read_Group, .Execute_Group, .Read_Other, .Execute_Other}) == nil
}

@(private)
now :: proc() -> string {
	text, _ := time.time_to_rfc3339(time.now(), 0, false, context.temp_allocator)
	return text
}

@(private)
copy_hub_cells :: proc(at, to: string) -> (problem: string) {
	os.make_directory(to)
	cells, _ := os.read_all_directory_by_path(at, context.temp_allocator)
	for cell in cells {
		if os.exists(fmt.tprintf("%s/.hub", cell.fullpath)) {
			if problem = home.copy_tree(cell.fullpath, fmt.tprintf("%s/%s", to, cell.name)); problem != "" {
				return
			}
		}
	}
	return
}

@(private)
checked :: proc(argv: ..string) -> (problem: string) {
	r := proc_run.run({argv = argv, timeout = 10 * time.Minute})
	if r.ending != .Exited || r.exit_code != 0 {
		return fmt.aprintf("%s failed: %s", argv[0], strings.trim_space(r.output))
	}
	return ""
}
