package vcs

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:testing"

@(private = "file")
put :: proc(folder, name, text: string) {
	path := fmt.tprintf("%s/%s", folder, name)
	_ = os.make_directory_all(path[:strings.last_index_byte(path, '/')])
	assert(os.write_entire_file(path, text) == nil)
}

@(private = "file")
got :: proc(folder, name: string) -> string {
	data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, name), context.allocator)
	return string(data) if err == nil else "(absent)"
}

@(private = "file")
does :: proc(t: ^testing.T, folder: string, args: ..string, loc := #caller_location) -> string {
	said, ok := git(folder, ..args)
	testing.expect(t, ok, said, loc = loc)
	return said
}

// place is a temporary folder with a repository in it that has a commit.
@(private = "file")
place :: proc(t: ^testing.T) -> (root, w: string) {
	root, _ = os.make_directory_temp("", "nodecode-worktree-*", context.allocator)
	root, _ = strings.replace_all(root, "\\", "/")
	w = fmt.tprintf("%s/app", root)
	put(w, "kept.txt", "kept\n")
	put(w, "edited.txt", "one\ntwo\nthree\n")
	put(w, "deleted.txt", "gone soon\n")
	put(w, "sub/deep.txt", "deep\n")
	put(w, ".gitignore", ".env\nnode_modules/\n")
	does(t, w, "init", "-q", "-b", "main")
	does(t, w, "config", "core.autocrlf", "false")
	does(t, w, "add", "-A")
	does(t, w, "commit", "-q", "-m", "first")
	return
}

BINARY :: "\x00\x01\xff\r\n\x00bin"

@(test)
a_worktree_has_what_is_not_committed_and_the_folder_stays :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	put(w, "edited.txt", "one\n2\nthree\n")
	put(w, "staged.txt", "staged\n")
	does(t, w, "add", "staged.txt")
	put(w, "new/file.bin", BINARY)
	os.remove(fmt.tprintf("%s/deleted.txt", w))
	put(w, ".env", "SECRET=1")
	put(w, "node_modules/x/y.js", "x")
	index, status := got(w, ".git/index"), does(t, w, "status", "--porcelain")

	r, problem := repository(fmt.tprintf("%s/sub", w))
	testing.expect_value(t, problem, "")
	testing.expect(t, strings.has_suffix(r.top, "/app") && r.prefix == "sub/" && len(r.worktrees) == 1, fmt.tprint(r))
	testing.expect_value(t, unfit_branch(r, "nodecode/x"), "")
	testing.expect_value(t, unfit_branch(r, "main"), "main exists; name another")
	testing.expect_value(t, unfit_branch(r, "a b"), `a branch cannot be named "a b"`)
	tree: string
	tree, problem = files_now(r)
	testing.expect_value(t, problem, "")
	paths, _ := changed(r, r.commit, tree)
	testing.expect_value(t, strings.join(paths, " "), "deleted.txt edited.txt new/file.bin staged.txt")
	stand := ignored(r)
	testing.expect_value(t, strings.join(stand, " "), ".env node_modules")

	at := fmt.tprintf("%s/trees/app-x", root)
	testing.expect_value(t, put_worktree(r, at, "nodecode/x", tree), "")
	testing.expect_value(t, got(at, "edited.txt"), "one\n2\nthree\n")
	testing.expect_value(t, got(at, "staged.txt"), "staged\n")
	testing.expect_value(t, got(at, "new/file.bin"), BINARY)
	testing.expect_value(t, got(at, "deleted.txt"), "(absent)")
	testing.expect_value(t, got(at, ".env"), "(absent)")
	testing.expect_value(t, does(t, at, "status", "--porcelain"), "D deleted.txt\n M edited.txt\n?? new/\n?? staged.txt")
	testing.expect_value(t, does(t, at, "branch", "--show-current"), "nodecode/x")
	// The person's own is as it was, to the byte.
	testing.expect_value(t, does(t, w, "status", "--porcelain"), status)
	testing.expect(t, got(w, ".git/index") == index)
	testing.expect_value(t, got(w, "deleted.txt"), "(absent)")

	// What stands in it keeps it, and a commit of its own keeps the branch.
	count: int
	count, problem = unsaved(at)
	testing.expect(t, count == 4 && problem == "", problem)
	r, _ = repository(w)
	testing.expect_value(t, len(r.worktrees), 2)
	made := r.worktrees[1]
	testing.expect_value(t, made.branch, "nodecode/x")
	_, problem = take_away(r, made)
	testing.expect(t, problem != "" && os.exists(at), problem)
	does(t, at, "add", "-A")
	does(t, at, "commit", "-q", "-m", "second")
	r, _ = repository(w)
	count, problem = take_away(r, r.worktrees[1])
	testing.expect_value(t, problem, "")
	testing.expect_value(t, count, 1)
	testing.expect(t, !os.exists(at))
	testing.expect_value(t, does(t, w, "branch", "--list", "nodecode/x"), "nodecode/x")
	// One with none goes with it.
	testing.expect_value(t, put_worktree(r, at, "nodecode/y", tree), "")
	does(t, at, "checkout", "-q", "-f")
	does(t, at, "clean", "-qfd")
	r, _ = repository(w)
	count, problem = take_away(r, r.worktrees[1])
	testing.expect(t, count == 0 && problem == "", problem)
	testing.expect_value(t, does(t, w, "branch", "--list", "nodecode/y"), "")
}

@(test)
a_worktree_that_fails_leaves_nothing :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	r, _ := repository(w)
	at := fmt.tprintf("%s/trees/x", root)
	testing.expect(t, put_worktree(r, at, "nodecode/x", "0000000000000000000000000000000000000001") != "")
	testing.expect(t, !os.exists(at))
	testing.expect_value(t, does(t, w, "branch", "--list", "nodecode/x"), "")
	testing.expect_value(t, len(strings.split_lines(does(t, w, "worktree", "list"))), 1)
}

@(test)
what_cannot_branch_off_says_why :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	_, problem := repository(root)
	testing.expect(t, strings.has_suffix(problem, "is in no git repository"), problem)
	empty := fmt.tprintf("%s/empty", root)
	does(t, root, "init", "-q", empty)
	_, problem = repository(empty)
	testing.expect(t, strings.has_prefix(problem, "this repository has no commit yet"), problem)
	bare := fmt.tprintf("%s/bare", root)
	does(t, root, "init", "-q", "--bare", bare)
	_, problem = repository(bare)
	testing.expect(t, strings.has_prefix(problem, "this repository is bare"), problem)

	r, _ := repository(w)
	testing.expect_value(t, under_way(r), "")
	does(t, w, "checkout", "-q", "-b", "other")
	put(w, "kept.txt", "other\n")
	does(t, w, "commit", "-q", "-a", "-m", "other")
	does(t, w, "checkout", "-q", "main")
	put(w, "kept.txt", "mine\n")
	does(t, w, "commit", "-q", "-a", "-m", "mine")
	git(w, "merge", "other")
	testing.expect_value(t, under_way(r), "merge")
}

@(test)
a_patch_comes_whole_or_not_at_all :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	put(w, "staged.txt", "staged\n")
	does(t, w, "add", "staged.txt")
	r, _ := repository(w)
	before, _ := files_now(r)
	at, patch := fmt.tprintf("%s/trees/one", root), fmt.tprintf("%s/one.patch", root)
	testing.expect_value(t, put_worktree(r, at, "", before), "")
	put(at, "edited.txt", "one\ntwo\n3\n")
	put(at, "new.bin", BINARY)
	os.remove(fmt.tprintf("%s/deleted.txt", at))
	there, problem := repository(at)
	testing.expect_value(t, problem, "")
	after: string
	after, problem = files_now(there)
	testing.expect_value(t, problem, "")
	paths, _ := changed(r, before, after)
	testing.expect(t, slice.equal(paths, []string{"deleted.txt", "edited.txt", "new.bin"}), fmt.tprint(paths))
	testing.expect_value(t, write_patch(r, before, after, patch), "")
	index := got(w, ".git/index")

	// Somebody changed the same line: nothing of it comes.
	put(w, "edited.txt", "one\ntwo\ndrei\n")
	testing.expect(t, apply_patch(r, patch) != "")
	testing.expect(t, got(w, "new.bin") == "(absent)" && got(w, "deleted.txt") == "gone soon\n")
	put(w, "edited.txt", "one\ntwo\nthree\n")
	testing.expect_value(t, apply_patch(r, patch), "")
	testing.expect(t, got(w, "new.bin") == BINARY && got(w, "deleted.txt") == "(absent)" && got(w, "edited.txt") == "one\ntwo\n3\n")
	testing.expect(t, got(w, ".git/index") == index)

	belongs := home_of(at)
	testing.expect(t, strings.has_suffix(belongs, "/app/.git"), belongs)
	drop_worktree(belongs, at)
	testing.expect(t, !os.exists(at))
	testing.expect_value(t, len(strings.split_lines(does(t, w, "worktree", "list"))), 1)
}

// brought is what a fork's folder at `at` comes to in w, as gateway/apart.odin does it.
@(private = "file")
brought :: proc(t: ^testing.T, root, w: string, change: proc(at: string)) {
	r, _ := repository(w)
	start, problem := files_now(r)
	testing.expect_value(t, problem, "")
	at, patch := fmt.tprintf("%s/trees/one", root), fmt.tprintf("%s/one.patch", root)
	testing.expect_value(t, put_worktree(r, at, "", start), "")
	change(at)
	there, _ := repository(at)
	after: string
	after, problem = files_now(there, begun = start)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, write_patch(r, start, after, patch), "")
	testing.expect_value(t, apply_patch(r, patch), "")
}

@(test)
a_patch_goes_to_its_own_files_whatever_a_person_has_set :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	put(w, "deep.txt", "deep\n")
	for setting in ([][2]string{{"diff.noprefix", "true"}, {"diff.mnemonicPrefix", "true"}, {"diff.context", "0"}, {"color.ui", "always"}}) {
		does(t, w, "config", setting[0], setting[1])
	}
	brought(t, root, w, proc(at: string) {put(at, "sub/deep.txt", "deeper\n")})
	testing.expect_value(t, got(w, "sub/deep.txt"), "deeper\n")
	testing.expect_value(t, got(w, "deep.txt"), "deep\n")
}

@(test)
what_a_fork_has_ignored_stays :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	put(w, "notes.log", "mine\n")
	put(w, ".env", "SECRET=1")
	does(t, w, "add", "-f", ".env")
	brought(t, root, w, proc(at: string) {
		put(at, ".gitignore", ".env\nnode_modules/\n*.log\n")
		put(at, "edited.txt", "two\n")
	})
	testing.expect_value(t, got(w, "edited.txt"), "two\n")
	testing.expect_value(t, got(w, "notes.log"), "mine\n")
	testing.expect_value(t, got(w, ".env"), "SECRET=1")
}

@(test)
commits_on_no_branch_are_not_taken_away :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, w := place(t)
	defer os.remove_all(root)
	r, _ := repository(w)
	at := fmt.tprintf("%s/trees/x", root)
	testing.expect_value(t, put_worktree(r, at, "nodecode/x", r.commit), "")
	does(t, at, "checkout", "-q", "--detach")
	put(at, "kept.txt", "work\n")
	does(t, at, "commit", "-q", "-a", "-m", "work")
	r, _ = repository(w)
	_, problem := take_away(r, r.worktrees[1])
	testing.expect_value(t, problem, "1 commit in it is on no branch: git switch -c NAME there keeps it")
	testing.expect_value(t, got(at, "kept.txt"), "work\n")
}

@(test)
names_fit_both_systems :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for c in ([][2]string{
			{"app-feature/x:y", "app-feature-x-y"},
			{"a//b  c?", "a-b-c"},
			{"../..", "work"},
			{"aux.c-main", "_aux.c-main"},
			{"com1", "_com1"},
			{"company", "company"},
			{"Übung.", "Übung"},
		}) {
		testing.expect_value(t, folder_named(c[0]), c[1])
	}
	testing.expect_value(t, slug_of("Fix: the parser / lexer, v1.2!"), "fix-the-parser-lexer-v1-2")
	testing.expect_value(t, slug_of("???"), "work")
}
