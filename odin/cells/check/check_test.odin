package check

import "core:fmt"
import "core:slice"
import "core:strings"
import "core:testing"
import "nodecode:cell"

@(test)
test_a_line_is_the_same_wherever_it_moved :: proc(t: ^testing.T) {
	for c in ([][2]string {
			{"./a.go:12:5: x declared and not used: 3", "./a.go:#:#: x declared and not used: 3"},
			{"a.odin(12:5) Error: 2 values", "a.odin(#:#) Error: 2 values"},
			{"a.ts(12,5): error TS2304: x", "a.ts(#,#): error TS2304: x"},
			{`File "x.py", line 12, in f1`, `File "x.py", line #, in f1`},
			{"  12:5  error  no-undef", "  #:#  error  no-undef"},
			{" 12 | let x = 1;", " # | let x = 1;"},
			{"--- FAIL: TestOne (0.02s)", "--- FAIL: TestOne (#s)"},
			{"FAIL\texample/m2\t1.204s", "FAIL\texample/m2\t#s"},
			{"3 problems", "# problems"},
			{"lines 3-5, 4", "lines 3-5, 4"},
			{"a:3-5 v2.0 3sum", "a:#-# v2.0 3sum"},
			{"", ""},
		}) {
		testing.expect_value(t, unnumbered(c[0]), c[1])
	}
}

@(test)
test_only_what_is_new_is_told :: proc(t: ^testing.T) {
	before := counted(problems("a.go:1: one\n\na.go:2: two\r\na.go:3: two\n"))
	now := fresh(problems("a.go:7: two\na.go:8: one\na.go:9: two\na.go:10: two\nb.go:1: one\n"), before)
	testing.expect(t, slice.equal(now, []string{"a.go:10: two", "b.go:1: one"}), fmt.tprint(now))
	testing.expect_value(t, len(fresh(problems("a.go:4: one\n"), before)), 0)
	testing.expect(t, slice.equal(problems(" \n"), []string{"it failed and printed nothing"}))
	many := make([]string, 30, context.temp_allocator)
	for &line, i in many {
		line = fmt.tprint("line", i)
	}
	told := listed(many, 20)
	testing.expect(t, strings.count(told, "\n") == 21 && strings.has_suffix(told, "line 19\nand 10 more"), told)
	testing.expect_value(t, listed(many[:2], 2), "\nline 0\nline 1")
}

@(test)
test_a_rule_is_for_the_files_that_fit :: proc(t: ^testing.T) {
	written := []string{"a.go", "src/b.go", "src/x/c.go", "b.txt"}
	testing.expect_value(t, len(matching({files = "*.go"}, written)), 3)
	testing.expect(t, slice.equal(matching({files = "src/*.go"}, written), []string{"src/b.go"}))
	testing.expect_value(t, len(matching({files = "*"}, written)), 4)
	path, ok := inside("/w/a", "/w/a/b/c")
	testing.expect(t, ok && path == "b/c")
	path, ok = inside("/", "/b")
	testing.expect(t, ok && path == "b")
	_, ok = inside("/w/a", "/w/ab")
	testing.expect(t, !ok)
	testing.expect_value(t, filled("vet {files} -x", {"a b's.go", "-c.go"}), `vet 'a b'\''s.go' './-c.go' -x`)
	testing.expect_value(t, filled("vet", {"a"}), "vet")
}

@(test)
test_the_command_is_what_stands_in_quotes :: proc(t: ^testing.T) {
	command, rest, closed := cell.unquoted(`"grep \"a b\" x\y"  *.go`)
	testing.expect(t, closed && command == `grep "a b" x\y` && rest == "*.go", command)
	_, _, closed = cell.unquoted("go vet")
	testing.expect(t, !closed)
	_, _, closed = cell.unquoted(`"go vet`)
	testing.expect(t, !closed)
	testing.expect(t, is_pattern("*.go") && !is_pattern("*.go *.c"))
}
