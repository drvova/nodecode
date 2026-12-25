package gateway

import "../sys"
import "../git"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

// Forks that work apart: each has a git worktree with the folder's files as
// they were at the call, and what it changed there is brought back at the end,
// in the order of the tasks.

@(private)
Apart :: struct {
	on:         bool,
	repository: git.Repository,
	folder:     string,
	// The files that all of them begin with.
	start:      string,
	trees:      [dynamic]string,
	// Whose changes are in, by path.
	changed_by: map[string]int,
}

// How long a patch nobody took, or what a crash left, is kept.
@(private)
FORKS_KEPT :: 7 * 24 * time.Hour

@(private)
forks_folder :: proc(g: ^Gateway) -> string {
	return fmt.tprintf("%s/forks", worktrees_of(g))
}

@(private)
start_apart :: proc(a: ^Apart, live: ^Live, cancel: ^bool) -> (problem: string) {
	context.allocator = context.temp_allocator
	if a.repository, problem = git.repository(live.past.folder); problem != "" {
		return
	}
	if a.start, problem = git.files_now(a.repository, cancel); problem != "" {
		return
	}
	a.on, a.folder = true, forks_folder(live.g)
	a.trees.allocator = context.temp_allocator
	a.changed_by.allocator = context.temp_allocator
	return ""
}

// put_apart makes a fork's worktree, and answers the folder in it that is the
// session's.
@(private)
put_apart :: proc(a: ^Apart, id: string, cancel: ^bool) -> (folder, problem: string) {
	path := fmt.tprintf("%s/%s", a.folder, id)
	if problem = git.put_worktree(a.repository, path, "", a.start, cancel); problem != "" {
		return "", strings.clone(problem)
	}
	append(&a.trees, path)
	return strings.trim_right(fmt.tprintf("%s/%s", path, a.repository.prefix), "/"), ""
}

// bring_back puts what a fork changed into the files, or into a patch beside
// them, and says which.
@(private)
bring_back :: proc(a: ^Apart, n: int, well: bool) -> string {
	context.allocator = context.temp_allocator
	path, r := a.trees[n], a.repository
	patch := fmt.tprintf("%s.patch", path)
	paths: []string
	there, problem := git.repository(path)
	after: string
	if problem == "" {
		after, problem = git.files_now(there, begun = a.start)
	}
	if problem == "" {
		paths, problem = git.changed(r, a.start, after)
	}
	if problem == "" && len(paths) > 0 {
		problem = git.write_patch(r, a.start, after, patch)
	}
	count := fmt.tprintf("%d file%s", len(paths), "" if len(paths) == 1 else "s")
	switch {
	case problem != "":
		// Better a folder too many than work that is lost.
		a.trees[n] = ""
		return fmt.tprintf("its changes cannot be brought back: %s. They are in %s", problem, path)
	case len(paths) == 0:
		return "it changed no files"
	case !well:
		return fmt.tprintf("it did not finish, so its changes were not applied: %s. They are in %s", count, patch)
	}
	if problem = git.apply_patch(r, patch); problem != "" {
		return fmt.tprintf("its changes did not apply: %s. They are in %s", in_the_way(a, paths, problem), patch)
	}
	os.remove(patch)
	for changed in paths {
		a.changed_by[changed] = n + 1
	}
	return fmt.tprintf("its changes are in: %s", count)
}

// in_the_way is why a patch does not fit: who else changed the same files.
@(private)
in_the_way :: proc(a: ^Apart, paths: []string, otherwise: string) -> string {
	MOST :: 3
	reasons := make([dynamic]string)
	now, _ := git.files_now(a.repository)
	since, _ := git.changed(a.repository, a.start, now)
	for path in paths {
		if by := a.changed_by[path]; by > 0 {
			append(&reasons, fmt.tprintf("%s was changed by fork %d too", path, by))
		} else if slice.contains(since, path) {
			append(&reasons, fmt.tprintf("%s was changed here meanwhile", path))
		}
	}
	return strings.join(reasons[:min(len(reasons), MOST)], ", ") if len(reasons) > 0 else otherwise
}

@(private)
end_apart :: proc(a: ^Apart) {
	for path in a.trees {
		if path != "" {
			git.drop_worktree(a.repository.top, path)
		}
	}
}

// sweep_forks takes away what is too old for anybody to come back to.
@(private)
sweep_forks :: proc(g: ^Gateway) {
	context.allocator = context.temp_allocator
	entries, _ := os.read_all_directory_by_path(forks_folder(g), context.allocator)
	for entry in entries {
		if time.since(entry.modification_time) < FORKS_KEPT {
			continue
		}
		path := sys.slashes(entry.fullpath)
		if entry.type == .Directory {
			git.drop_worktree(git.home_of(path), path)
		} else {
			os.remove(path)
		}
	}
}
