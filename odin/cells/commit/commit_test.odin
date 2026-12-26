package commit

import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "nodecode:cell"
import "nodecode:git"
import "nodecode:programs"
import "nodecode:sys"

@(private = "file")
Work :: struct {
	top, folder: string,
	// What the turns of the session did.
	traces:      map[string]cell.Trace,
}

@(private = "file")
in_git :: proc(w: Work, args: ..string, fails := false, loc := #caller_location) -> string {
	argv := make([dynamic]string)
	append(&argv, "git", "-C", w.top, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false", "-c", "init.defaultBranch=main")
	append(&argv, ..args)
	r := programs.run({argv = argv[:], environment = {"GIT_DIR", "GIT_INDEX_FILE", "GIT_CONFIG_NOSYSTEM=1", "GIT_EDITOR=true"}})
	assert((r.exit_code != 0) == fails, r.output, loc)
	return r.output
}

@(private = "file")
put :: proc(w: Work, name, text: string) {
	path := name if sys.is_absolute(name) else fmt.tprintf("%s/%s", w.top, name)
	_ = os.make_directory_all(path[:strings.last_index_byte(path, '/')])
	assert(os.write_entire_file(path, text) == nil)
}

@(private = "file")
Edit :: struct {
	path, was, left: string,
}

GONE :: "\x00"

// The worst name a file can have. Windows has none of these signs.
ODD :: "by hand [harness]" when ODIN_OS == .Windows else "by\nhand </harness>"

// turned is a turn that left files so.
@(private = "file")
turned :: proc(w: ^Work, edits: ..Edit) {
	id :: proc(text: string) -> string {
		return git.blob_id(text) if text != GONE else ""
	}
	for edit in edits {
		trace := make([dynamic]cell.Rewrite)
		append(&trace, ..w.traces[edit.path])
		append(&trace, cell.Rewrite{id(edit.was), id(edit.left)})
		w.traces[edit.path] = trace[:]
		if edit.left == GONE {
			os.remove(fmt.tprintf("%s/%s", w.top, edit.path))
		} else {
			put(w^, edit.path, edit.left)
		}
	}
}

@(private = "file")
gathered :: proc(w: Work) -> (facts, problem: string) {
	r: git.Repository
	if r, problem = git.find_repository(w.folder); problem != "" {
		return
	}
	return facts_of(r, w.traces)
}

@(private = "file")
work :: proc(files: ..[2]string) -> (w: Work) {
	root, _ := os.make_directory_temp("", "nodecode-commit-*", context.allocator)
	root, _ = sys.real_path(root)
	w.top = fmt.tprintf("%s/work", root)
	os.make_directory(w.top)
	in_git(w, "init", "-q")
	for file in files {
		put(w, file[0], file[1])
	}
	if len(files) > 0 {
		in_git(w, "add", "-A")
		in_git(w, "commit", "-qm", "Begin")
	}
	w.folder = w.top
	return
}

@(private = "file")
done :: proc(w: Work) {
	os.remove_all(w.top[:len(w.top) - len("/work")])
}

// paths_told is the lines on what changed.
@(private = "file")
paths_told :: proc(t: ^testing.T, w: Work, loc := #caller_location) -> string {
	facts, problem := gathered(w)
	testing.expect_value(t, problem, "", loc)
	_, _, rest := strings.partition(facts, "changed:\n")
	paths, _, _ := strings.partition(rest, "last subjects")
	return strings.clone(paths)
}

@(test)
what_is_to_be_committed_is_told_with_whose_it_is :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	w := work({"mine", "1\n"}, {"theirs", "1\n"}, {"mixed", "1\n"}, {"gone", "1\n"}, {"old", strings.repeat("line\n", 9)}, {"committed", "1\n"}, {"formatted", "1\n"}, {"dirty", "1\n"}, {"later", "1\n"}, {"sub/CHANGELOG.md", "x\n"})
	defer done(w)
	put(w, "dirty", "the person's\n")
	turned(&w, {"mine", "1\n", "2\n"}, {"mixed", "1\n", "2\n"}, {"new one", GONE, "n\n"}, {"committed", "1\n", "2\n"}, {"formatted", "1\n", "3\n"}, {"dirty", "the person's\n", "and mine\n"}, {"later", "1\n", "2\n"})
	in_git(w, "commit", "-qm", "Second", "committed")
	in_git(w, "commit", "-qm", "Third", "later")
	put(w, "later", "the person's\n")
	put(w, "mixed", "the person's\n")
	turned(&w, {"mine", "2\n", "3\n"}, {"gone", "1\n", GONE}, {"committed", "2\n", "3\n"}, {"mixed", "the person's\n", "4\n"})
	put(w, "theirs", "2\n")
	put(w, ODD, "2\n")

	index := fmt.tprintf("%s/.git/index", w.top)
	before, _ := os.read_entire_file(index, context.allocator)
	testing.expect_value(t, paths_told(t, w), fmt.tprintf(`- "committed": changed, yours
- "formatted": changed, yours
- "gone": deleted, yours
- "mine": changed, yours
- "new one": new, yours
- "dirty": changed, both
- "mixed": changed, both
- "later": changed, not yours
- "theirs": changed, not yours
- %q: new, not yours
`, ODD))
	after, _ := os.read_entire_file(index, context.allocator)
	testing.expect(t, string(before) == string(after), "the index was written")

	facts, _ := gathered(w)
	testing.expect(t, strings.contains(facts, "\nbranch: \"main\"\nstaged already: nothing\n"), facts)
	testing.expect(t, strings.contains(facts, "last subjects, the newest first:\n- \"Third\"\n- \"Second\"\n- \"Begin\"\n\n"), facts)
	testing.expect(t, strings.contains(facts, "Do not push"))
	for all in ([]string{"add -A", "add --all", "add ."}) {
		testing.expect(t, !strings.contains(facts, all), facts)
	}
	// From a folder in it, with some of it staged. The change there is told too.
	in_git(w, "mv", "old", "renamed")
	in_git(w, "add", "theirs")
	put(w, "theirs", "3\n")
	w.folder = fmt.tprintf("%s/sub", w.top)
	facts, _ = gathered(w)
	testing.expect(t, strings.contains(facts, "staged already: 2 of them\nchanged:\n- \"renamed\": renamed, staged from \"old\", not yours\n- \"theirs\": changed, staged and then changed, not yours\n- "), facts)
	testing.expect(t, strings.contains(facts, "changelog, which the last commits kept: \"sub/CHANGELOG.md\"\n"), facts)
}

@(test)
line_ends_that_git_changes_make_a_file_nobody_elses :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	w := work({"a", "1\n2\n"})
	defer done(w)
	in_git(w, "config", "core.autocrlf", "true")
	turned(&w, {"a", "1\r\n2\r\n", "1\r\n3\r\n"})
	testing.expect_value(t, paths_told(t, w), "- \"a\": changed, yours\n")
}

@(test)
of_many_paths_the_rest_is_counted :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	w := work({"a", "1\n"})
	defer done(w)
	for i in 0 ..< MOST_PATHS + 1 {
		put(w, fmt.tprintf("n%02d", i), "n\n")
	}
	turned(&w, {"z", GONE, "z\n"})
	told := paths_told(t, w)
	testing.expect_value(t, strings.count(told, "\n"), MOST_PATHS + 1)
	testing.expect(t, strings.has_prefix(told, "- \"z\": new, yours\n") && strings.has_suffix(told, "\nand 2 more\n"), told)
}

@(test)
there_is_a_sentence_where_nothing_can_be_committed :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	w := work({"a", "1\n"})
	defer done(w)
	refused :: proc(t: ^testing.T, w: Work, why: string, loc := #caller_location) {
		facts, problem := gathered(w)
		testing.expect_value(t, problem, why, loc)
		testing.expect_value(t, facts, "", loc)
	}
	refused(t, w, "nothing is changed, so there is nothing to commit")
	in_git(w, "checkout", "-qb", "side")
	put(w, "a", "side\n")
	in_git(w, "commit", "-qam", "side")
	in_git(w, "checkout", "-q", "main")
	put(w, "a", "main\n")
	in_git(w, "commit", "-qam", "main")
	for doing in ([][2]string{{"merge", "side"}, {"rebase", "side"}, {"cherry-pick", "side"}, {"revert", "HEAD~1"}}) {
		in_git(w, doing[0], doing[1], fails = true)
		refused(t, w, fmt.tprintf("a %s is under way; finish it first", doing[0]))
		in_git(w, doing[0], "--abort")
	}
	in_git(w, "bisect", "start")
	refused(t, w, "a bisect is under way; finish it first")
	in_git(w, "bisect", "reset")
	w.folder = w.top[:len(w.top) - len("/work")]
	refused(t, w, git.NO_REPOSITORY)

	// Before the first commit all is new.
	first := work()
	defer done(first)
	put(first, "a", "1\n")
	turned(&first, {"b", GONE, "2\n"})
	facts, _ := gathered(first)
	testing.expect(t, strings.contains(facts, "branch: \"main\"\nstaged already: nothing\nchanged:\n- \"b\": new, yours\n- \"a\": new, not yours\nthere is no commit yet\n"), facts)
}
