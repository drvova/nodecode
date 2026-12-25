package git

import "../programs"
import "../sys"
import "core:crypto/hash"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"

// What changed in a person's own repository, for them to read. Nothing here
// writes to it, not even what git would only bring up to date; runs a hook, or a
// program the repository names for its diffs; or takes a name for an option.

// More files than these are counted, and past so many lines or bytes only named.
MOST_FILES, MOST_LINES, MOST_BYTES :: 200, 20_000, 2 << 20
// A file from this size on is not looked into. It is what TOO_LARGE says.
@(private)
LARGE :: 1 << 20
@(private)
WIDEST :: 1000
@(private)
LIST_LIMIT :: 32 << 20

Repository :: struct {
	// Where its files begin, and the folder asked about from there, with a slash
	// behind it or empty.
	top, prefix: string,
	// The folder of its own, of this worktree.
	inside:      string,
	// The commit it stands at; empty before the first.
	head:        string,
	cancel:      ^bool,
	// Read in place of its own, for git writes that one.
	index:       string,
	// Every worktree there is, the first the one all began with. Only `repository`
	// looks for them.
	worktrees:   []Worktree,
}

// find_repository is the one that a folder is in.
find_repository :: proc(folder: string, cancel: ^bool = nil) -> (r: Repository, problem: string) {
	r.cancel, r.top = cancel, folder
	said := look(r, {"rev-parse", "--show-toplevel", "--absolute-git-dir", "--show-prefix"}, errors = true)
	if said.ending == .Not_Started {
		return r, "git is not installed"
	}
	if said.ending != .Exited || said.exit_code != 0 {
		line, _, _ := strings.partition(strings.trim_space(said.output), "\n")
		if line == "" || strings.contains(line, "not a git repository") {
			return r, NO_REPOSITORY
		}
		return r, strings.trim_prefix(line, "fatal: ")
	}
	lines := strings.split(said.output, "\n")
	if len(lines) < 3 {
		return r, NO_REPOSITORY
	}
	r.top, r.inside, r.prefix = strings.trim_suffix(lines[0], "\r"), strings.trim_suffix(lines[1], "\r"), strings.trim_suffix(lines[2], "\r")
	r.head = commit_of(r, "HEAD")
	return
}

NO_REPOSITORY :: "there is no git repository"

// look runs a git that only reads, in r.top, which is all of r that it needs. errors
// has what git says of a failure in the output.
look :: proc(r: Repository, args: []string, limit := LIST_LIMIT, errors := false, timeout := GIT_LIMIT) -> programs.Result {
	program, found := sys.program_of("git")
	if !found {
		return {ending = .Not_Started, exit_code = -1}
	}
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, program, "--no-pager", "-C", r.top, "-c", "core.hooksPath=/dev/null", "-c", "log.showSignature=false", "-c", "core.fsmonitor=", "-c", "core.quotepath=false", "-c", "core.splitIndex=false", "-c", "core.bigFileThreshold=1m", "-c", "diff.suppressBlankEmpty=false")
	if args[0] != "check-ignore" {
		// That one has no such paths, and refuses to be told.
		append(&argv, "--literal-pathspecs")
	}
	append(&argv, ..args)
	environment := make([dynamic]string, context.temp_allocator)
	append(&environment, "GIT_DIR", "GIT_WORK_TREE", "GIT_EXTERNAL_DIFF", "GIT_DIFF_OPTS", "GIT_LITERAL_PATHSPECS", "GIT_OPTIONAL_LOCKS=0", "GIT_TERMINAL_PROMPT=0", "LC_ALL=C")
	append(&environment, "GIT_INDEX_FILE" if r.index == "" else fmt.tprintf("GIT_INDEX_FILE=%s", r.index))
	return programs.run({argv = argv[:], environment = environment[:], timeout = timeout, cancel = r.cancel, stdout_only = !errors, limit = limit})
}

// line_from is what git answers in one line, or nothing.
line_from :: proc(r: Repository, args: ..string) -> string {
	said := look(r, args)
	return strings.trim_space(said.output) if said.ending == .Exited && said.exit_code == 0 else ""
}

// commit_of is the commit that a name stands for, or nothing.
commit_of :: proc(r: Repository, name: string) -> string {
	return line_from(r, "rev-parse", "--verify", "-q", "--end-of-options", fmt.tprintf("%s^{{commit}}", name))
}

// under_way is what stands in the middle there: a rebase, or nothing.
under_way :: proc(r: Repository) -> string {
	for known in ([][2]string{{"rebase-merge", "rebase"}, {"rebase-apply", "rebase"}, {"MERGE_HEAD", "merge"}, {"CHERRY_PICK_HEAD", "cherry-pick"}, {"REVERT_HEAD", "revert"}, {"BISECT_LOG", "bisect"}}) {
		if os.exists(fmt.tprintf("%s/%s", r.inside, known[0])) {
			return known[1]
		}
	}
	return ""
}

// Comparison is two states of the files, of which the second is those there are
// if it is empty.
Comparison :: struct {
	from, to: string,
	// What it is, for a person.
	about:    string,
}

// comparison is what a name asks for: "." the files against the last commit; a
// branch, the files against where the two part; a commit, against its first parent.
comparison :: proc(r: Repository, name: string) -> (c: Comparison, problem: string) {
	if name == "." {
		c = {r.head, "", "uncommitted"}
		if c.from == "" {
			c.from = nothing(r)
		}
		return
	}
	branch := ""
	for place in ([]string{"refs/heads/", "refs/remotes/"}) {
		ref := fmt.tprintf("%s%s", place, name)
		if said := look(r, {"show-ref", "--verify", "-q", ref}); branch == "" && said.ending == .Exited && said.exit_code == 0 {
			branch = commit_of(r, ref)
		}
	}
	if branch != "" {
		if r.head != "" {
			c.from = line_from(r, "merge-base", r.head, branch)
		}
		if c.from == "" {
			return c, fmt.aprintf("%s and what is here have no commit in common", name)
		}
		c.about = fmt.aprintf("since %s (%s)", name, line_from(r, "rev-parse", "--short", c.from))
		return
	}
	if c.to = commit_of(r, name); c.to == "" {
		return c, fmt.aprintf("there is no branch or commit %s", name)
	}
	if c.from = commit_of(r, fmt.tprintf("%s^1", c.to)); c.from == "" {
		c.from = nothing(r)
	}
	c.about = line_from(r, "log", "-1", "--format=%h %s", c.to)
	return
}

// nothing is the tree without a file, as this repository names it.
@(private)
nothing :: proc(r: Repository) -> (tree: string) {
	algorithm := hash.Algorithm.SHA256 if line_from(r, "rev-parse", "--show-object-format") == "sha256" else .Insecure_SHA1
	return hex_of(hash.hash_string(algorithm, "tree 0\x00", context.temp_allocator))
}

@(private)
hex_of :: proc(bytes: []byte) -> string {
	b := strings.builder_make()
	for c in bytes {
		fmt.sbprintf(&b, "%02x", c)
	}
	return strings.to_string(b)
}

Changed_File :: struct {
	using difference: Difference,
	// Git does not know it yet.
	untracked:        bool,
	// Nobody reads it line by line: a lock file, or one marked as generated.
	lock, generated:  bool,
	// It is past the bounds, so there is no more than its name and its counts.
	too_large:        bool,
}

// read_changes is what became of the files, by their paths from the top, and how
// many more there are than are told.
read_changes :: proc(r: Repository, c: Comparison) -> (files: []Changed_File, more: int, problem: string) {
	r := r
	compared := make([dynamic]string, context.temp_allocator)
	append(&compared, c.from)
	if c.to != "" {
		append(&compared, c.to)
	} else {
		// To compare the files git reads the index, and writes it when a file was only
		// touched. That is to happen to a copy.
		folder, err := os.make_directory_temp("", "nodecode-index-*", context.temp_allocator)
		if err != nil {
			return nil, 0, fmt.aprintf("a temporary folder cannot be made: %v", err)
		}
		r.index = fmt.tprintf("%s/index", folder)
		// Before anything was staged there is none.
		index := fmt.tprintf("%s/index", r.inside)
		// By the time it was written git knows which files may have changed unseen
		// since, so the copy has to be as old. In doubt all are looked into.
		written, time_err := os.modification_time_by_path(index)
		if time_err != nil {
			written = time.unix(1, 0)
		}
		if data, read_err := os.read_entire_file(index, context.allocator); read_err == nil {
			err = os.write_entire_file(r.index, data)
			delete(data)
			if err == nil {
				err = os.change_times(r.index, written, written)
			}
			if err != nil {
				os.remove_all(folder)
				return nil, 0, fmt.aprintf("%s cannot be written: %v", r.index, err)
			}
		}
	}
	defer if r.index != "" {
		os.remove_all(r.index[:len(r.index) - len("/index")])
	}

	args := make([dynamic]string, context.temp_allocator)
	append(&args, "diff")
	append(&args, ..PATCH)
	append(&args, "--no-relative", "-M", "-U3")
	common := len(args)
	append(&args, "--numstat")
	append(&args, ..compared[:])
	append(&args, "--")
	said := look(r, args[:])
	if problem = why_not(said); problem != "" {
		return
	}
	found := make([dynamic]Changed_File)
	rest := said.output
	for strings.has_prefix(rest, ":") {
		d := read_raw(&rest) or_break
		append(&found, Changed_File{difference = d})
	}
	rest = strings.trim_prefix(rest, "\x00")
	counts := read_counts(&rest)
	for &file in found {
		if count, there := counts[file.path]; there {
			file.added, file.removed = max(count[0], 0), max(count[1], 0)
			file.binary = count[0] < 0
		}
	}
	if c.to == "" {
		said = look(r, {"ls-files", "--others", "--exclude-standard", "-z"})
		if problem = why_not(said); problem != "" {
			return
		}
		rest = said.output
		for path in strings.split_iterator(&rest, "\x00") {
			if path != "" {
				append(&found, Changed_File{difference = {path = path, status = 'A'}, untracked = true})
			}
		}
	}
	slice.stable_sort_by(found[:], proc(a, b: Changed_File) -> bool {
		return a.path < b.path
	})
	more = max(len(found) - MOST_FILES, 0)
	files = found[:len(found) - more]
	mark(r, files)

	lines, bytes := MOST_LINES, MOST_BYTES
	// Those that are read line by line go first.
	for quiet in ([]bool{false, true}) {
		wanted := make([dynamic]string, context.temp_allocator)
		take :: proc(file: ^Changed_File, lines: ^int) -> bool {
			file.too_large = file.added + file.removed > lines^
			if !file.too_large {
				lines^ -= file.added + file.removed
			}
			return !file.too_large
		}
		for &file in files {
			if (file.lock || file.generated) != quiet || file.binary {
				continue
			}
			if file.untracked {
				read_new(r, &file, bytes)
				if file.too_large || !take(&file, &lines) {
					file.diff = ""
				}
				bytes -= len(file.diff)
			} else if take(&file, &lines) {
				append(&wanted, file.path)
				if file.was != "" {
					append(&wanted, file.was)
				}
			}
		}
		for paths := wanted[:]; len(paths) > 0; {
			resize(&args, common)
			append(&args, "-p")
			append(&args, ..compared[:])
			append(&args, "--")
			append(&args, ..next_paths(&paths))
			// A list of the files is ahead of the patches.
			said = look(r, args[:], limit = max(bytes, 0) + 1 << 16)
			if said.ending != .Output_Limit {
				if problem = why_not(said); problem != "" {
					return
				}
			}
			bytes -= len(said.output)
			patches := read_patches(said.output, max(int), WIDEST, cut = said.ending == .Output_Limit)
			for &file in files {
				for d in patches {
					if d.path == file.path && !file.untracked {
						if d.whole {
							file.difference = d
						} else if d.status != 'U' {
							file.too_large = true
						}
					}
				}
			}
		}
	}
	return
}

@(private)
why_not :: proc(said: programs.Result) -> string {
	#partial switch said.ending {
	case .Exited:
		return "" if said.exit_code == 0 else "git cannot read the changes"
	case .Cancelled:
		return "stopped"
	case .Output_Limit:
		return "too much changed to be listed"
	case .Timed_Out:
		return "git did not answer in time"
	}
	return "git could not be started"
}

// next_paths takes as many off the list as a command line holds on any system.
@(private)
next_paths :: proc(paths: ^[]string) -> []string {
	ROOM :: 20_000
	size, count := 0, 0
	for count < len(paths) && (count == 0 || size + len(paths[count]) < ROOM) {
		size += len(paths[count]) + 3
		count += 1
	}
	taken := paths[:count]
	paths^ = paths[count:]
	return taken
}

// read_counts reads what --numstat writes: lines that came and went, TAB between,
// then the path, or for one renamed nothing and both paths. -1 is a binary file.
@(private)
read_counts :: proc(rest: ^string) -> map[string][2]int {
	counts := make(map[string][2]int, context.temp_allocator)
	for entry in strings.split_iterator(rest, "\x00") {
		added, _, behind := strings.partition(entry, "\t")
		removed, _, path := strings.partition(behind, "\t")
		if path == "" {
			_ = strings.split_iterator(rest, "\x00") or_break
			path = strings.split_iterator(rest, "\x00") or_break
		}
		counts[path] = {strconv.parse_int(added, 10) or_else -1, strconv.parse_int(removed, 10) or_else -1}
	}
	return counts
}

@(private)
LOCK_FILES := []string{
	"package-lock.json", "npm-shrinkwrap.json", "yarn.lock", "pnpm-lock.yaml", "bun.lock", "bun.lockb", "deno.lock", "Cargo.lock", "go.sum", "go.work.sum", "Gemfile.lock", "composer.lock",
	"poetry.lock", "uv.lock", "pdm.lock", "Pipfile.lock", "pixi.lock", "mix.lock", "pubspec.lock", "Podfile.lock", "Package.resolved", "flake.lock", "gradle.lockfile", "packages.lock.json", ".terraform.lock.hcl",
}

@(private)
mark :: proc(r: Repository, files: []Changed_File) {
	paths := make([]string, len(files), context.temp_allocator)
	for &file, i in files {
		paths[i] = file.path
		file.lock = slice.contains(LOCK_FILES, file.path[strings.last_index_byte(file.path, '/') + 1:])
	}
	for left := paths; len(left) > 0; {
		args := make([dynamic]string, context.temp_allocator)
		append(&args, "check-attr", "-z", "linguist-generated", "--")
		append(&args, ..next_paths(&left))
		rest := look(r, args[:]).output
		for path in strings.split_iterator(&rest, "\x00") {
			_ = strings.split_iterator(&rest, "\x00") or_break
			value := strings.split_iterator(&rest, "\x00") or_break
			if value == "set" || value == "true" {
				for &file in files {
					file.generated ||= file.path == path
				}
			}
		}
	}
}

// read_new makes the difference of a file that git does not know.
@(private)
read_new :: proc(r: Repository, file: ^Changed_File, most: int) {
	if strings.has_suffix(file.path, "/") {
		// Another repository.
		file.module = true
		return
	}
	place := fmt.tprintf("%s/%s", r.top, file.path)
	info, err := os.lstat(place, context.temp_allocator)
	if err != nil {
		return
	}
	text: string
	#partial switch info.type {
	case .Symlink:
		text, _ = os.read_link(place, context.allocator)
	case .Regular:
		if info.size > i64(min(most, LARGE)) {
			file.too_large = true
			return
		}
		data, _ := os.read_entire_file(place, context.allocator)
		text = string(data)
	}
	if strings.index_byte(text, 0) >= 0 {
		file.binary = true
		return
	}
	if text == "" {
		return
	}
	b := strings.builder_make()
	strings.write_string(&b, "@@ -0 +1 @@\n")
	text = strings.trim_suffix(text, "\n")
	for line in strings.split_iterator(&text, "\n") {
		file.added += 1
		strings.write_byte(&b, '+')
		strings.write_string(&b, clipped(strings.trim_suffix(line, "\r"), WIDEST))
		strings.write_byte(&b, '\n')
	}
	file.diff, file.whole = strings.to_string(b), true
}

// path_from is a path from the top as it is named in the folder asked about.
path_from :: proc(r: Repository, path: string) -> string {
	prefix, path := r.prefix, path
	for {
		slash := strings.index_byte(prefix, '/')
		if slash < 0 || !strings.has_prefix(path, prefix[:slash + 1]) {
			break
		}
		prefix, path = prefix[slash + 1:], path[slash + 1:]
	}
	b := strings.builder_make()
	for _ in 0 ..< strings.count(prefix, "/") {
		strings.write_string(&b, "../")
	}
	strings.write_string(&b, path)
	return strings.to_string(b)
}
