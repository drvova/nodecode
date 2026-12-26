package snapshot

import "../sys"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"

// A name as odd as the system lets one be.
@(private = "file")
ODD :: "dir/deep name" when ODIN_OS == .Windows else "dir/deep name\n"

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

@(test)
a_turn_is_reverted_and_nobody_elses_work_is_touched :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-snapshot-*", context.allocator)
	defer os.remove_all(root)
	w := fmt.tprintf("%s/w", root)
	put(w, ".gitattributes", "* text eol=lf\n")
	put(w, ".gitignore", "*.log\n")
	put(w, "crlf", "one\r\n")
	put(w, "gone", "was here")
	put(w, "both", "mine")
	put(w, "swap", "a file")
	put(w, ODD, "x")

	f, problem := open(root, w, nil)
	testing.expect_value(t, problem, "")
	start, end: string
	start, problem = capture(f, "t/start")
	testing.expect_value(t, problem, "")

	put(w, "crlf", "two\r\n")
	os.remove(fmt.tprintf("%s/gone", w))
	put(w, "both", "the turn's")
	put(w, "new/file", "n")
	os.remove(fmt.tprintf("%s/swap", w))
	put(w, "swap/inside", "s")
	put(w, ODD, "y")
	end, problem = capture(f, "t/end")
	testing.expect_value(t, problem, "")

	// Since the turn: someone edits a file it wrote, makes another, and an
	// ignored file takes the place of one the turn deleted.
	put(w, "both", "someone's")
	put(w, "other", "someone's")
	restored, left_alone: []string
	restored, left_alone, problem = revert(f, end, start)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(left_alone), 1)
	testing.expect_value(t, len(restored), 6)
	testing.expect_value(t, got(w, "crlf"), "one\r\n")
	testing.expect_value(t, got(w, "gone"), "was here")
	testing.expect_value(t, got(w, "both"), "someone's")
	testing.expect_value(t, got(w, "other"), "someone's")
	testing.expect_value(t, got(w, "new/file"), "(absent)")
	testing.expect_value(t, got(w, "swap"), "a file")
	testing.expect_value(t, got(w, ODD), "x")

	// Forward again, as redo goes.
	put(w, "both", "mine")
	restored, left_alone, problem = revert(f, start, end)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(left_alone), 0)
	testing.expect_value(t, got(w, "swap/inside"), "s")
	testing.expect_value(t, got(w, "gone"), "(absent)")
	testing.expect_value(t, got(w, "both"), "the turn's")
}

@(test)
what_the_copies_cannot_see_is_not_overwritten :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-snapshot-*", context.allocator)
	defer os.remove_all(root)
	w := fmt.tprintf("%s/w", root)
	put(w, "out.log", "tracked")
	put(w, "lib", "a file")
	f, _ := open(root, w, nil)
	start, _ := capture(f, "t/start")
	os.remove(fmt.tprintf("%s/out.log", w))
	os.remove(fmt.tprintf("%s/lib", w))
	put(w, ".gitignore", "*.log\n")
	end, problem := capture(f, "t/end")
	testing.expect_value(t, problem, "")

	put(w, "out.log", "someone's, and ignored")
	put(w, "lib/kept.log", "someone's, and ignored")
	_, left_alone, revert_problem := revert(f, end, start)
	testing.expect_value(t, revert_problem, "")
	testing.expect_value(t, len(left_alone), 2)
	testing.expect_value(t, got(w, "out.log"), "someone's, and ignored")
	testing.expect_value(t, got(w, "lib/kept.log"), "someone's, and ignored")
}

@(test)
only_a_project_is_copied :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	home := real(sys.own_home())
	for folder in ([]string{home[:strings.index_byte(home, '/') + 1], home, fmt.tprintf("%s/.nodecode", home), fmt.tprintf("%s/.nodecode/odin", home)}) {
		testing.expect(t, !is_project(folder), folder)
	}
	for shared in sys.shared_folders() {
		if there := real(shared); there != "" {
			testing.expect(t, !is_project(there), there)
		}
	}
	testing.expect(t, is_project(fmt.tprintf("%s/.nodecode-notes", home)))
	testing.expect(t, is_project(fmt.tprintf("%s/.nodecode/odin/worktrees/app-x", home)) && !is_project(fmt.tprintf("%s/.nodecode/odin/worktrees", home)))
	testing.expect(t, is_project(fmt.tprintf("%s/work", real(os.get_env("TEMP", context.temp_allocator) if ODIN_OS == .Windows else "/tmp"))))
}
