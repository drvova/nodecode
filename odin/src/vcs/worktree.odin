package vcs

import "../proc_run"
import "../sys"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:unicode"

// Worktrees of a person's own repository. Theirs are the settings and the
// filters, so that files come out as they went in; their index, their stash and
// the files of the folder are only read. All that is answered here is the temp
// allocator's.

Repository :: struct {
	// The folder's top, and what leads from there to the folder: "a/b/" or "".
	top, prefix: string,
	git_dir:     string,
	commit:      string,
	// Every worktree there is, the first the one all began with.
	worktrees:   []Worktree,
}

Worktree :: struct {
	path, commit: string,
	// Empty when it stands on none.
	branch:       string,
	bare:         bool,
}

@(private)
LISTING_LIMIT :: 64 * 1024 * 1024

@(private)
Ask :: struct {
	index:  string,
	cancel: ^bool,
	// The output is read, and git's words of failure are not in it.
	parsed: bool,
}

// asked runs git with nobody's hooks. problem is git's own sentence.
@(private)
asked :: proc(folder: string, ask: Ask, args: ..string) -> (output, problem: string) {
	context.allocator = context.temp_allocator
	if !sys.has_program("git") {
		return "", "git is not installed"
	}
	argv := make([dynamic]string)
	append(&argv, "git", "-C", folder)
	for setting in ([]string{"core.hooksPath=/dev/null", "core.fsmonitor=false", "core.longpaths=true", "core.safecrlf=false", "submodule.recurse=false", "advice.addEmbeddedRepo=false"}) {
		append(&argv, "-c", setting)
	}
	append(&argv, ..args)
	environment := []string {
		"GIT_DIR", "GIT_WORK_TREE", "GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE", "GIT_PREFIX",
		"GIT_TERMINAL_PROMPT=0", "GIT_OPTIONAL_LOCKS=0", "LC_ALL=C", fmt.tprintf("GIT_INDEX_FILE=%s", ask.index) if ask.index != "" else "GIT_INDEX_FILE",
	}
	r := proc_run.run({argv = argv[:], environment = environment, timeout = GIT_LIMIT, cancel = ask.cancel, limit = LISTING_LIMIT, stdout_only = ask.parsed})
	switch {
	case r.ending == .Exited && r.exit_code == 0:
		return r.output, ""
	case r.ending == .Cancelled:
		return "", "stopped"
	case r.ending != .Exited:
		return "", fmt.tprintf("git %s did not come to an end (%v)", args[0], r.ending)
	}
	said := strings.trim_space(r.output)
	rest := said
	for line in strings.split_lines_iterator(&rest) {
		for mark in ([]string{"fatal: ", "error: "}) {
			if strings.has_prefix(line, mark) {
				return "", line[len(mark):]
			}
		}
	}
	return "", said if said != "" && !ask.parsed else fmt.tprintf("git %s failed", args[0])
}

@(private)
line_from :: proc(folder: string, args: ..string) -> string {
	said, _ := asked(folder, {parsed = true}, ..args)
	return strings.trim_right(said, "\r\n")
}

// repository is what a folder is in. problem says why nothing can branch off
// there.
repository :: proc(folder: string) -> (r: Repository, problem: string) {
	context.allocator = context.temp_allocator
	inside, why := asked(folder, {}, "rev-parse", "--is-bare-repository", "--is-inside-work-tree")
	switch {
	case strings.has_prefix(why, "not a git repository"):
		return {}, fmt.tprintf("%s is in no git repository", folder)
	case why != "":
		return {}, why
	case strings.has_prefix(inside, "true"):
		return {}, "this repository is bare: it has no files to work on"
	case !strings.contains(inside, "true"):
		return {}, "this is the inside of a repository, and no folder of work"
	}
	r.top, r.prefix = line_from(folder, "rev-parse", "--show-toplevel"), line_from(folder, "rev-parse", "--show-prefix")
	r.git_dir = line_from(folder, "rev-parse", "--absolute-git-dir")
	if r.commit = line_from(folder, "rev-parse", "--verify", "-q", "HEAD^{commit}"); r.commit == "" {
		return {}, "this repository has no commit yet: make the first one, then there is something to branch off"
	}
	listed: string
	if listed, problem = asked(folder, {parsed = true}, "worktree", "list", "--porcelain"); problem != "" {
		return
	}
	found := make([dynamic]Worktree)
	for line in strings.split_lines_iterator(&listed) {
		key, _, value := strings.partition(line, " ")
		if key == "worktree" {
			append(&found, Worktree{path = value})
		}
		if len(found) == 0 {
			continue
		}
		last := &found[len(found) - 1]
		switch key {
		case "HEAD":
			last.commit = value
		case "branch":
			last.branch = strings.trim_prefix(value, "refs/heads/")
		case "bare":
			last.bare = true
		}
	}
	r.worktrees = found[:]
	return
}

// under_way is what the repository is in the middle of, a merge or the like.
under_way :: proc(r: Repository) -> string {
	for each in ([][2]string{{"MERGE_HEAD", "merge"}, {"rebase-merge", "rebase"}, {"rebase-apply", "rebase"}, {"CHERRY_PICK_HEAD", "cherry-pick"}, {"REVERT_HEAD", "revert"}}) {
		if os.exists(fmt.tprintf("%s/%s", r.git_dir, each[0])) {
			return each[1]
		}
	}
	return ""
}

// unfit_branch says why no branch can be made with that name.
unfit_branch :: proc(r: Repository, branch: string) -> string {
	if _, why := asked(r.top, {}, "check-ref-format", "--branch", branch); why != "" || strings.has_prefix(branch, "@{") {
		return fmt.tprintf("a branch cannot be named %q", branch)
	}
	if _, why := asked(r.top, {parsed = true}, "show-ref", "--verify", "-q", fmt.tprintf("refs/heads/%s", branch)); why == "" {
		return fmt.tprintf("%s exists; name another", branch)
	}
	return ""
}

// files_now is a tree of the files at a repository's top as they are, but for
// the ignored ones. It is made on a copy of the index, which knows what did not
// change since. What `begun` has, a tree that the files began as, counts as
// known, so that none of it seems gone because it is ignored.
files_now :: proc(r: Repository, cancel: ^bool = nil, begun := "") -> (tree, problem: string) {
	context.allocator = context.temp_allocator
	// A folder is nobody else's, whoever makes one at the same moment.
	folder, err := os.make_directory_temp("", "nodecode-index-*", context.allocator)
	if err != nil {
		return "", fmt.tprintf("a temporary folder cannot be made: %v", err)
	}
	defer os.remove_all(folder)
	index := fmt.tprintf("%s/index", sys.slashes(folder))
	if own := fmt.tprintf("%s/index", r.git_dir); os.exists(own) {
		if copied := os.copy_file(index, own); copied != nil {
			return "", fmt.tprintf("the index cannot be read: %v", copied)
		}
		// By its age git tells which files may have changed right after it was written.
		if info, told := os.stat(own, context.allocator); told == nil {
			os.change_times(index, info.modification_time, info.modification_time)
		}
	}
	if begun != "" {
		if _, problem = asked(r.top, {index = index, cancel = cancel}, "read-tree", "--reset", begun); problem != "" {
			return
		}
	}
	if _, problem = asked(r.top, {index = index, cancel = cancel}, "add", "-A"); problem != "" {
		return "", fmt.tprintf("the files cannot be read: %s", problem)
	}
	tree, problem = asked(r.top, {index = index, cancel = cancel, parsed = true}, "write-tree")
	return strings.trim_space(tree), problem
}

// changed is the paths that differ between two trees or commits.
changed :: proc(r: Repository, from, to: string) -> (paths: []string, problem: string) {
	context.allocator = context.temp_allocator
	listed: string
	if listed, problem = asked(r.top, {parsed = true}, "diff-tree", "-r", "-z", "--name-only", "--no-renames", from, to); problem != "" {
		return
	}
	return strings.split(strings.trim_right(listed, "\x00"), "\x00") if listed != "" else nil, ""
}

// ignored is what stands ignored at the top, by name.
ignored :: proc(r: Repository) -> []string {
	context.allocator = context.temp_allocator
	listed, _ := asked(r.top, {parsed = true}, "ls-files", "-z", "--others", "--ignored", "--exclude-standard", "--directory")
	found := make([dynamic]string)
	for path in strings.split_iterator(&listed, "\x00") {
		if name := strings.trim_suffix(path, "/"); name != "" && !strings.contains(name, "/") {
			append(&found, name)
		}
	}
	return found[:]
}

// put_worktree makes a worktree at the repository's commit with a tree's files
// in it, so that what differs is changed there and not committed. Without a
// branch it stands on none. What was made of it is gone again when it fails.
put_worktree :: proc(r: Repository, path, branch, tree: string, cancel: ^bool = nil) -> (problem: string) {
	context.allocator = context.temp_allocator
	if err := sys.make_folders(path[:strings.last_index_byte(path, '/')]); err != nil {
		return fmt.tprintf("%s cannot be made: %v", path, err)
	}
	if branch == "" {
		_, problem = asked(r.top, {cancel = cancel}, "worktree", "add", "-q", "--no-checkout", "--detach", path, r.commit)
	} else {
		_, problem = asked(r.top, {cancel = cancel}, "worktree", "add", "-q", "--no-checkout", "--no-track", "-b", branch, path, r.commit)
	}
	if problem == "" {
		_, problem = asked(path, {cancel = cancel}, "read-tree", "-u", "--reset", tree)
	}
	if problem == "" {
		_, problem = asked(path, {cancel = cancel}, "reset", "-q", r.commit)
	}
	if problem == "" {
		// Git keeps no empty folder, and the session may stand in one.
		if err := sys.make_folders(fmt.tprintf("%s/%s", path, r.prefix)); err != nil {
			problem = fmt.tprintf("%s/%s cannot be made: %v", path, r.prefix, err)
		}
	}
	if problem != "" {
		undo_worktree(r, path, branch)
	}
	return
}

// undo_worktree takes back what put_worktree did.
undo_worktree :: proc(r: Repository, path, branch: string) {
	drop_worktree(r.top, path)
	if branch != "" && line_from(r.top, "rev-parse", "--verify", "-q", fmt.tprintf("refs/heads/%s", branch)) == r.commit {
		asked(r.top, {}, "branch", "-q", "-D", branch)
	}
}

has_submodules :: proc(r: Repository) -> bool {
	return os.exists(fmt.tprintf("%s/.gitmodules", r.top))
}

// drop_worktree takes one of nodecode's own away with all that is in it. from
// is any other folder of the repository.
drop_worktree :: proc(from, path: string) {
	asked(from, {}, "worktree", "remove", "--force", "--force", path)
	if os.exists(path) {
		os.remove_all(path)
		// Now that the folder is gone, git lets go of its name.
		asked(from, {}, "worktree", "remove", "--force", "--force", path)
	}
}

// home_of is a folder of the repository that a worktree belongs to, and which
// stays when that goes.
home_of :: proc(path: string) -> string {
	context.allocator = context.temp_allocator
	common := line_from(path, "rev-parse", "--path-format=absolute", "--git-common-dir")
	return common if os.exists(common) else ""
}

// unsaved is how many paths a worktree has that are not committed.
unsaved :: proc(path: string) -> (count: int, problem: string) {
	listed: string
	if listed, problem = asked(path, {parsed = true}, "status", "--porcelain", "--untracked-files=normal", "--ignore-submodules=none"); problem == "" {
		count = strings.count(listed, "\n")
	}
	return
}

// ahead is how many commits stand on a worktree's branch and nowhere else.
ahead :: proc(r: Repository, w: Worktree) -> (count: int, problem: string) {
	context.allocator = context.temp_allocator
	args := make([dynamic]string)
	append(&args, "rev-list", "--count", w.commit, "--not", fmt.tprintf("--exclude=%s", w.branch), "--branches", "--remotes", "--tags")
	for other in r.worktrees {
		if other.path != w.path && other.branch == "" && other.commit != "" && !other.bare {
			append(&args, other.commit)
		}
	}
	said: string
	said, problem = asked(r.top, {parsed = true}, ..args[:])
	count, _ = strconv.parse_int(strings.trim_space(said), 10)
	return
}

// take_away removes a worktree in which nothing is unsaved, and its branch when
// no commit would go with it.
take_away :: proc(r: Repository, w: Worktree) -> (kept: int, problem: string) {
	if kept, problem = ahead(r, w); problem != "" {
		return
	}
	if kept > 0 && w.branch == "" {
		return kept, fmt.tprintf("%d commit%s in it %s on no branch: git switch -c NAME there keeps %s", kept, "" if kept == 1 else "s", "is" if kept == 1 else "are", "it" if kept == 1 else "them")
	}
	if _, problem = asked(r.worktrees[0].path, {}, "worktree", "remove", w.path); problem != "" {
		return
	}
	if kept == 0 && w.branch != "" {
		_, problem = asked(r.worktrees[0].path, {}, "branch", "-q", "-D", w.branch)
	}
	return
}

// write_patch writes what leads from one tree to another, binary files too. It is
// diff-tree, for settings of diff such as noprefix have the patch go to other
// files.
write_patch :: proc(r: Repository, from, to, path: string) -> (problem: string) {
	_, problem = asked(r.top, {}, "diff-tree", "-r", "-p", "-U3", "--binary", "--full-index", "--no-renames", "--no-color", "--no-ext-diff", "--no-textconv", fmt.tprintf("--output=%s", path), from, to)
	return
}

// apply_patch brings a patch into the files, whole or not at all. The index
// stays as it is.
apply_patch :: proc(r: Repository, path: string) -> (problem: string) {
	if _, problem = asked(r.top, {}, "apply", "--check", "--whitespace=nowarn", path); problem == "" {
		_, problem = asked(r.top, {}, "apply", "--whitespace=nowarn", path)
	}
	return
}

// folder_named is a name for a folder on both systems.
folder_named :: proc(text: string) -> string {
	MOST :: 80
	context.allocator = context.temp_allocator
	b := strings.builder_make()
	count := 0
	for c in text {
		if count == MOST {
			break
		}
		if unicode.is_letter(c) || unicode.is_digit(c) || c == '.' || c == '_' {
			strings.write_rune(&b, c)
		} else if s := strings.to_string(b); s != "" && s[len(s) - 1] != '-' {
			strings.write_byte(&b, '-')
		}
		count += 1
	}
	name := strings.trim(strings.to_string(b), "-. ")
	if name == "" {
		return "work"
	}
	// What Windows keeps for devices, with any ending.
	stem, _, _ := strings.partition(name, ".")
	stem = strings.to_upper(stem)
	device := slice.contains([]string{"CON", "PRN", "AUX", "NUL"}, stem) || len(stem) == 4 && (stem[:3] == "COM" || stem[:3] == "LPT") && stem[3] >= '0' && stem[3] <= '9'
	return fmt.tprintf("_%s", name) if device else name
}

// slug_of is a title as the end of a branch's name.
slug_of :: proc(title: string) -> string {
	MOST :: 40
	context.allocator = context.temp_allocator
	text, _ := strings.replace_all(folder_named(strings.cut(strings.to_lower(title), 0, MOST)), ".", "-")
	return strings.trim(text, "-_")
}

// free_folder is a path in a folder that nothing has, by a name or a number
// behind it.
free_folder :: proc(folder, name: string) -> string {
	path := fmt.tprintf("%s/%s", folder, name)
	for i := 2; os.exists(path); i += 1 {
		path = fmt.tprintf("%s/%s-%d", folder, name, i)
	}
	return path
}
