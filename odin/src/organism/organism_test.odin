package organism

import "../git"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:time"

// These run the real compiler and load real modules. They need `odin` on PATH
// or NODECODE_ODIN. Each has a home of its own; what an organism keeps for the
// process's life is not the test allocator's to count.

@(private = "file")
Bench :: struct {
	t:    ^testing.T,
	root: string,
	o:    ^Organism,
	seat: ^Seat,
}

@(private = "file")
bench :: proc(t: ^testing.T) -> Bench {
	root, _ := os.make_directory_temp("", "nc-organism-*", context.allocator)
	return again({t = t, root = root})
}

// again opens the same home as a new launch would.
@(private = "file")
again :: proc(b: Bench) -> Bench {
	b := b
	warning, problem: string
	b.o, warning, problem = create(b.root)
	testing.expect_value(b.t, problem, "")
	testing.expect_value(b.t, warning, "")
	b.seat = sit(b.o, b.root)
	return b
}

@(private = "file")
says :: proc(b: Bench, input: Input, wanted: ..string, loc := #caller_location) -> string {
	got := eval(b.seat, input)
	for want in wanted {
		testing.expectf(b.t, strings.contains(got, want), "wanted %q in:\n%s", want, got, loc = loc)
	}
	return got
}

@(test)
a_definition_is_kept_redefined_and_forgotten :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	says(b, {run = `nc.print("1 +", 1)`}, "1 + 1\n")
	says(b, {define = "// Doubles.\ntwice :: proc(n: int) -> int { return n * 2 }\nquad :: proc(n: int) -> int { return twice(twice(n)) }", run = "nc.print(quad(3))"}, "12\n", "[layer: kept twice, quad]")
	// A new twice reaches quad, which was compiled before it.
	says(b, {define = "twice :: proc(n: int) -> int { return n * 10 }"}, "[layer: kept twice]")
	says(b, {run = "nc.print(quad(3))"}, "300\n")

	b = again(b)
	says(b, {run = "nc.print(quad(1))"}, "100\n")
	said, ok := forget(b.seat, "twice")
	testing.expect(t, !ok && strings.contains(said, "does not build without it"), said)
	said, ok = forget(b.seat, "quad")
	testing.expect(t, ok, said)
	testing.expect_value(t, len(definitions(b.o)), 1)
	log, _ := git.run(b.o.layer, "log", "--format=%s")
	testing.expect_value(t, log, "forget quad\nkeep twice\nkeep twice, quad")
}

@(test)
code_that_fails_keeps_nothing_and_harms_nothing :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	bad := "f :: proc() -> int { return 1 }"
	says(b, {define = bad, run = "x := []int{1}; i := f() + 4\nnc.print(x[i])"}, "ERROR", "run.odin(2:", "5 is out of range 0..<1", "not kept")
	says(b, {define = bad, run = `p: ^int; nc.print("before"); x := p^; nc.print(x)`}, "before", "nil pointer", "not kept")
	says(b, {define = bad, run = `panic("on purpose")`}, "on purpose", "not kept")
	says(b, {define = bad, run = "zero := f() - 1; nc.print(1 / zero)"}, "ERROR", "not kept")
	says(b, {define = "deep :: proc(n: int) -> int { a: [4096]int; a[n % 9] = n; return deep(n + 1) + a[(n + 1) % 9] }", run = "nc.print(deep(1))"}, "stack ran out", "not kept")
	says(b, {define = bad, run = "nc.print(nope)"}, "nothing ran", "run.odin(1:", "nope")
	says(b, {define = "g :: proc( { }"}, "nothing ran", "define(1:")
	// An initializer that crashes would run inside the loader.
	says(b, {define = "v := boom()\nboom :: proc \"contextless\" () -> int { p: ^int; return p^ }", run = "nc.print(v)"}, "nothing ran", "initializer crashed")
	says(b, {define = "command_x :: proc(n: int) {}"}, "nothing ran", "must be proc(_: string) -> string")
	testing.expect_value(t, len(definitions(b.o)), 0)
	// Unused, it is kept, and must not crash the loader when it is first used.
	says(b, {define = "v := boom()\nboom :: proc \"contextless\" () -> int { p: ^int; return p^ }"}, "kept")
	says(b, {run = "nc.print(v)"}, "nothing ran", "initializer crashed")
	says(b, {run = `nc.print("alive")`}, "alive")
}

@(test)
a_call_that_outlives_its_window_goes_on_and_can_be_stopped :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	says(b, {define = "slow :: 1", run = `nc.print("a"); time.sleep(400 * time.Millisecond); nc.print("b")`, yield_ms = 200}, "a\n", "running in the background as eval 1")
	// What it kept is compiled before it ends, which a busy machine takes its time for.
	ended: string
	for began := time.tick_now(); ended == "" && time.tick_since(began) < 30 * time.Second; {
		time.sleep(50 * time.Millisecond)
		ended = finished(b.seat)
	}
	testing.expect(t, strings.contains(ended, "[eval 1 ended]\nb\n[layer: kept slow]"), ended)
	testing.expect_value(t, finished(b.seat), "")

	// A person still sees how it went.
	kept := execs(b.seat, 1)
	testing.expect_value(t, len(kept), 1)
	testing.expect_value(t, kept[0].state, "done")
	testing.expect_value(t, kept[0].output, "a\nb")

	says(b, {run = "n := 0; for { n += 1 }", yield_ms = 50}, "eval 2")
	says(b, {run = "nc.print(nc.eval_stop(2))"}, "[stopped]")
	// What it had started goes with it.
	says(b, {run = `nc.sh("(sleep 1; touch late) & sleep 27")`, yield_ms = 50}, "eval 4")
	// On a busy machine the window may end before the command has begun.
	begun := false
	for began := time.tick_now(); !begun && time.tick_since(began) < 30 * time.Second; {
		begun = strings.has_prefix(execs(b.seat, 4)[0].output, "$ (sleep 1")
		time.sleep(5 * time.Millisecond)
	}
	testing.expect(t, begun)
	testing.expect(t, interrupt(b.seat, 4))
	time.sleep(1500 * time.Millisecond)
	testing.expect(t, !os.exists(fmt.tprintf("%s/late", b.root)))
	says(b, {run = "nc.print(nc.eval_status(4))"}, "[stopped]")
}

@(test)
a_stop_does_not_wait_for_the_compiler_or_for_another_that_compiles :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	stopped := true
	b.seat = sit(b.o, b.root, stopped = &stopped)
	says(b, {define = "f :: 1", run = `nc.print("ran")`}, "nothing ran", "stopped")
	sync.lock(&b.o.lock)
	says(b, {run = `nc.print("ran")`}, "nothing ran", "stopped")
	sync.unlock(&b.o.lock)
	testing.expect_value(t, len(definitions(b.o)), 0)
}

@(test)
the_helpers_work_in_the_sessions_folder :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	texts, _ := wire.parse(`{"body": "a \"b\" \\n\nline\n"}`)
	says(b, {run = `nc.write_file("d/f.txt", nc.text("body")); nc.edit("d/f.txt", "line", "LINE"); nc.print(nc.read_file("d/f.txt"))`, strings = texts}, "a \"b\" \\n\nLINE\n")
	says(b, {run = `nc.edit("d/f.txt", "absent", "x")`}, "edit d/f.txt: the old text is not in the file, and nothing in it is like the old text")
	says(b, {run = `nc.write_file("d/i.txt", "x\n\tif a {\n\t\tb\n\t}\n"); nc.edit("d/i.txt", "if a {\n\tb\n}\n", "if c {\n\tb\n}\n"); nc.print(nc.read_file("d/i.txt"))`}, "edit d/i.txt: matched at line 2 but for its indentation\nx\n\tif c {\n\t\tb\n\t}\n")
	says(b, {run = `nc.print(nc.sh("cat d/f.txt; exit 4"))`}, "LINE\n[exit 4]")
	says(b, {run = `nc.text("other")`}, `no "other"`)
	says(b, {run = `nc.print(nc.sh("echo a; sleep 30", seconds = 1))`}, "a\n[killed: not over after 1 s]\n[exit 124]")
	says(b, {run = `nc.write_file("/dev/null", "x"); nc.print(len(nc.read_file("/dev/null")))`}, "0\n")
	when ODIN_OS != .Windows {
		// An edit keeps the mode, and writes through a link instead of replacing it.
		// What is no file is not waited on, nor put away for one.
		says(b, {run = `nc.sh("mkfifo d/pipe"); _ = nc.read_file("d/pipe")`, yield_ms = 5000}, "ERROR: d/pipe cannot be read: it is a named pipe")
		says(b, {run = `nc.write_file("d/pipe", "x")`, yield_ms = 5000}, "ERROR: d/pipe cannot be written: it is a named pipe")
		says(b, {run = `nc.print(nc.sh("test -p d/pipe && echo still"))`}, "still")
		says(b, {run = `_ = nc.read_file("/dev/zero")`, yield_ms = 5000}, "it is a device")
		says(b, {run = `nc.sh("chmod 750 d/f.txt; ln -s f.txt d/l"); nc.edit("d/l", "LINE", "twice"); nc.print(nc.sh("stat -c %a d/f.txt; test -L d/l && cat d/f.txt"))`}, "750", "twice")
	}
	says(b, {run = `nc.state_set("k", "v")`}, "done")
	says(b, {run = `nc.print(nc.state_get("k"))`}, "v\n")
	says(b, {run = "import \"core:hash\"\nnc.print(hash.crc32(transmute([]byte)string(\"a\")))"}, "3904355907")
	big := says(b, {run = `for i in 0 ..< 20000 { nc.print(i) }`}, "bytes cut", "\n19999\n")
	testing.expect(t, len(big) < RESULT_LIMIT + 200, fmt.tprint(len(big)))
}

@(test)
commands_and_hooks_are_called_by_name :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	says(b, {define = `command_shout :: proc(args: string) -> string { return strings.to_upper(args) }
hook_prompt :: proc(prompt: string) -> string { return prompt[1000:] }`}, "kept")
	said, ok := call(b.seat, "command_shout", "hey")
	testing.expect(t, ok && said == "HEY", said)
	said, ok = call(b.seat, "hook_prompt", "short")
	testing.expect(t, !ok && strings.contains(said, "out of range"), said)
	_, ok = call(b.seat, "command_absent", "")
	testing.expect(t, !ok)
}

@(test)
running_out_of_stack_never_reaches_another_thread :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	// Frames far larger than a page, over a thread whose stack was mapped next.
	says(b, {define = "deep :: proc(n: int) -> int { a: [131072]int; for &x in a { x = n }; return deep(n + 1) + a[n % 9] }", run = "time.sleep(1500 * time.Millisecond); nc.print(deep(1))", yield_ms = 1}, "eval 1")
	says(b, {run = `a: [900000]u8; for &x in a { x = 7 }
time.sleep(2 * time.Second)
bad := 0; for x in a { if x != 7 { bad += 1 } }
nc.print("changed", bad)`}, "changed 0\n")
	ended := finished(b.seat)
	testing.expect(t, strings.contains(ended, "stack ran out"), ended)
}

@(test)
a_file_another_put_there_and_reads_is_as_good :: proc(t: ^testing.T) {
	root, _ := os.make_directory_temp("", "nc-organism-*", context.temp_allocator)
	defer os.remove_all(root)
	beside, path := fmt.tprintf("%s/beside", root), fmt.tprintf("%s/file", root)
	testing.expect_value(t, os.write_entire_file(beside, "same"), nil)
	testing.expect_value(t, os.write_entire_file(path, "same"), nil)
	reader, err := os.open(path)
	testing.expect_value(t, err, nil)
	defer os.close(reader)
	testing.expect_value(t, place(beside, path), nil)
	testing.expect(t, !os.exists(beside) && os.exists(path))
	testing.expect(t, place(beside, fmt.tprintf("%s/none", root)) != nil)
}

@(test)
a_kept_file_shows_as_its_declaration :: proc(t: ^testing.T) {
	testing.expect_value(t, signature("package you; import \"core:fmt\"; \n// Doc: a :: b\ntwice :: proc(n: int) -> int { return n }\n"), "twice :: proc(n: int) -> int")
	testing.expect_value(t, signature("package you; \nLIMIT :: 3\n"), "LIMIT :: 3")
}

@(test)
a_diff_has_the_lines_that_changed :: proc(t: ^testing.T) {
	Case :: struct {
		old, new, diff: string,
		added, removed: int,
	}
	for c in ([]Case{
		{"a\nb\nc\nd\ne\nf\n", "a\nb\nc\nX\ne\nf\n", "@@ -2 +2 @@\n b\n c\n-d\n+X\n e\n f\n", 1, 1},
		{"a\nc\n", "a\nb\nc\n", "@@ -1 +1 @@\n a\n+b\n c\n", 1, 0},
		{"", "a\nb", "@@ -1 +1 @@\n+a\n+b\n", 2, 0},
		{"a\n", "", "@@ -1 +1 @@\n-a\n", 0, 1},
		{"same\n", "same\n", "", 0, 0},
		{"return foo", "return food", "@@ -1 +1 @@\n-return foo\n+return food\n", 1, 1},
		// Two changes far apart are two hunks.
		{"1\n2\n3\n4\n5\n6\n7\n8\n", "x\n2\n3\n4\n5\n6\n7\ny\n", "@@ -1 +1 @@\n-1\n+x\n 2\n 3\n@@ -6 +6 @@\n 6\n 7\n-8\n+y\n", 2, 2},
		{"a\x00b\n", "a\x00c\n", "", 0, 0},
	}) {
		diff, added, removed := line_diff(c.old, c.new)
		defer delete(diff)
		testing.expect_value(t, diff, c.diff)
		testing.expect_value(t, added, c.added)
		testing.expect_value(t, removed, c.removed)
	}
}

@(test)
a_long_text_has_only_its_changed_lines_in_a_diff :: proc(t: ^testing.T) {
	middle := strings.builder_make(context.temp_allocator)
	for i in 0 ..< 5000 {
		fmt.sbprintf(&middle, "line %d\n", i)
	}
	same := strings.to_string(middle)
	old := strings.concatenate({"a\n", same, "b\n"}, context.temp_allocator)
	new := strings.concatenate({"x\n", same, "y\nz\n"}, context.temp_allocator)
	diff, added, removed := line_diff(old, new)
	defer delete(diff)
	testing.expect_value(t, diff, "@@ -1 +1 @@\n-a\n+x\n line 0\n line 1\n@@ -5000 +5000 @@\n line 4998\n line 4999\n-b\n+y\n+z\n")
	testing.expect_value(t, added, 3)
	testing.expect_value(t, removed, 2)
}

@(test)
an_edit_finds_its_text_but_for_blanks_and_line_endings :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	long := strings.repeat("line of a long file\n", 100_000)
	Case :: struct {
		text, old, new: string,
		// What comes of it, and either how it matched or why not.
		want, but_for, problem: string,
		line: int,
	}
	for c in ([]Case{
		{text = "a\nb\nc\n", old = "b", new = "x\ny", want = "a\nx\ny\nc\n", line = 2},
		// Exactly there, it is not looked for in any other way.
		{text = "  b\nb \n", old = "b \n", new = "c\n", want = "  b\nc\n", line = 2},
		{text = "b\nb\n  b \n", old = "b", problem = "the old text occurs 3 times, at lines 1, 2 and 3; include more of what is around it"},
		{text = "b\nb\nb\nb\nb\nb\nb\n", old = "b", problem = "the old text occurs 7 times, first at lines 1, 2, 3, 4 and 5; include more"},
		{text = "a", old = "", problem = "occurs 0 times"},

		{text = "a\r\nb\r\nc\r\n", old = "a\nb\n", new = "x\ny\nz\n", want = "x\r\ny\r\nz\r\nc\r\n", but_for = "its line endings", line = 1},
		{text = "a\nb\nc\n", old = "b\r\nc\r\n", new = "x\r\n", want = "a\nx\n", but_for = "its line endings", line = 2},
		{text = "a\r\nb\r\na\r\nb\r\n", old = "a\nb", problem = "but for its line endings, the old text occurs 2 times, at lines 1 and 3;"},
		// A file with both kinds is left to an exact match.
		{text = "a\r\nb\nc\n", old = "a\nb", problem = "the old text is not in the file"},
		{text = "a\r\nb\nc\n", old = "b\nc", new = "d", want = "a\r\nd\n", line = 2},

		{text = "x\n    if a {\n        b\n\n    }\ny\n", old = "if a {\n    b\n\n}", new = "if c {\n    b\n\n    d\n}", want = "x\n    if c {\n        b\n\n        d\n    }\ny\n", but_for = "its indentation", line = 2},
		{text = "x\n\ta\n\t\tb\n", old = "\t\ta\n\t\t\tb\n", new = "\t\tc\n", want = "x\n\tc\n", but_for = "its indentation", line = 2},
		{text = "\ta\n\tb\n", old = "\t\ta\n\t\tb\n", new = "c\n", problem = "less indentation"},
		{text = "\ta\r\n\tb\r\nc\r\n", old = "a\nb", new = "d\ne", want = "\td\r\n\te\r\nc\r\n", but_for = "its indentation", line = 1},
		{text = "a \nb\t\nc", old = "a\nb\n", new = "d\n", want = "d\nc", but_for = "blanks at line ends", line = 1},
		{text = "a \nb", old = "a\nb\n", new = "d\n", want = "d", but_for = "blanks at line ends", line = 1},
		// Not one shift for all, another kind of blank, another word, and inner blanks.
		{text = "  a\n    b\n", old = "a\nb\n", problem = "The nearest place, line 1:\n1:   a\n2:     b"},
		{text = "\ta\n\tb\n", old = "    a\n    b\n", problem = "not in the file"},
		{text = "  a\n  b = 1\n", old = "a\nb = 2\n", problem = "not in the file"},
		{text = "  a\n  b  = 1\n", old = "a\nb = 1\n", problem = "not in the file"},
		{text = "  a\n  b\n    a\n    b\n", old = "a\nb\n", problem = "but for blanks, the old text occurs 2 times, at lines 1 and 3;"},
		{text = "a\n\nb\n", old = "  \n", problem = "nothing in it is like the old text; read the file again"},

		{text = "1\n2\n3\n4\n5\nfoo {\n\tone\n\ttwo\n}\n6\n7\n8\n9\n10\n11\n12\n", old = "foo {\n\tone\n\tthree\n}", problem = "The nearest place, line 6:\n5: 5\n6: foo {\n7: \tone\n8: \ttwo\n9: }\n10: 6\n11: 7\n12: 8\n13: 9\n14: 10\n15: 11\n16: 12"},
		{text = long, old = "line of a long file\nand no more\n", problem = "the old text is not in the file"},
		{text = "a \xff\nb\n", old = "a \xff \nb", problem = "the old text is not in the file"},
	}) {
		edited, line, but_for, problem := replaced(c.text, c.old, c.new)
		testing.expect_value(t, edited, c.want)
		testing.expect_value(t, line, c.line)
		testing.expect_value(t, but_for, c.but_for)
		testing.expectf(t, strings.contains(problem, c.problem) && (problem == "") == (c.problem == ""), "%q, not %q", problem, c.problem)
		testing.expect(t, strings.count(problem, "\n") <= 12, problem)
	}
	_, _, _, problem := replaced(long, "line of a long file\nand no more\n", "x")
	testing.expect_value(t, problem, "the old text is not in the file")
}

@(test)
output_that_is_cut_is_kept_in_a_file :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	b.seat = sit(b.o, b.root, session = "s-ONE")
	kept_at :: proc(said: string) -> string {
		_, _, after := strings.partition(said, "bytes cut; all of it is in ")
		path, _, _ := strings.partition(after, " ...]")
		return path
	}
	said := says(b, {run = `for i in 0 ..< 20000 { nc.print(i) }`}, "bytes cut; all of it is in ", "\n19999\n")
	path := kept_at(said)
	testing.expect_value(t, path, fmt.tprintf("%s/odin/outputs/s-ONE/1-1.txt", b.root))
	whole, err := os.read_entire_file(path, context.allocator)
	testing.expect(t, err == nil && len(whole) == 108_890 && strings.has_prefix(string(whole), "0\n1\n") && strings.has_suffix(string(whole), "\n19999\n"))
	when ODIN_OS != .Windows {
		for at, i in ([]string{path, path[:len(path) - len("/1-1.txt")]}) {
			info, _ := os.stat(at, context.allocator)
			testing.expect_value(t, info.mode, os.Permissions{.Read_User, .Write_User} if i == 0 else os.Permissions{.Read_User, .Write_User, .Execute_User})
		}
	}
	// Loaded again, a session numbers its evaluations from 1 and leaves what was kept.
	b.seat = sit(b.o, b.root, session = "s-ONE")
	testing.expect(t, strings.has_suffix(kept_at(says(b, {run = `for i in 0 ..< 20000 { nc.print(i) }`})), "/1-2.txt"))

	said = says(b, {run = `said, code := nc.sh_status("yes 12345678 | head -c 3000000; exit 7"); nc.print(code, len(said)); nc.print(said[:9], said[len(said) - 9:]); at := strings.index(said, "[..."); nc.print(said[at:][:strings.index(said[at:], "\n")])`}, "7 512", "2488000 bytes cut; all of it is in ")
	info, _ := os.stat(kept_at(said), context.allocator)
	testing.expect_value(t, info.size, 3_000_000)
	says(b, {run = `nc.sh("yes")`}, "ERROR: stopped: it printed more than 16 MB; the first 16 MB are in ")
	says(b, {run = `for _ in 0 ..< 3 { nc.print(strings.repeat("a", 600_000)) }`}, "bytes cut", "\n[more was printed than is kept]\n")
	testing.expect(t, !strings.contains(says(b, {run = `nc.print("a")`}), "more was printed"))

	// Without a place to put it, it is as if none was wanted.
	folder := b.o.outputs
	b.o.outputs = fmt.aprintf("%s/none", path)
	says(b, {run = `for i in 0 ..< 20000 { nc.print(i) }`}, "bytes cut; print less, or write it to a file ...]")
	says(b, {run = `said, code := nc.sh_status("yes | head -c 3000000; exit 7"); nc.print(code); at := strings.index(said, "[..."); nc.print(said[at:][:60])`}, "7\n", "bytes cut; print less")
	os.remove_all(folder)
	b.o, _, _ = create(b.root, ephemeral = true)
	b.seat = sit(b.o, b.root, session = "s-ONE")
	says(b, {run = `for i in 0 ..< 20000 { nc.print(i) }`}, "bytes cut; print less, or write it to a file ...]")
	testing.expect(t, !os.exists(folder))
}

@(test)
kept_outputs_go_when_old_or_too_many :: proc(t: ^testing.T) {
	root, _ := os.make_directory_temp("", "nc-outputs-*", context.temp_allocator)
	defer os.remove_all(root)
	put :: proc(root, name: string, days: int) {
		path := fmt.tprintf("%s/%s", root, name)
		os.make_directory(path[:strings.last_index_byte(path, '/')])
		_ = os.write_entire_file(path, "0123456789")
		at := time.time_add(time.now(), -time.Duration(days) * 24 * time.Hour)
		_ = os.change_times(path, at, at)
	}
	put(root, "a/8", 8)
	put(root, "b/6", 6)
	put(root, "b/2", 2)
	put(root, "c/3", 3)
	there :: proc(root, name: string) -> bool {
		return os.exists(fmt.tprintf("%s/%s", root, name))
	}
	sweep_outputs(root)
	testing.expect(t, !there(root, "a") && there(root, "b/6") && there(root, "b/2") && there(root, "c/3"))
	sweep_outputs(root, 29)
	testing.expect(t, !there(root, "b/6") && there(root, "b/2") && there(root, "c/3"))
	sweep_outputs(root, 10)
	testing.expect(t, there(root, "b/2") && !there(root, "c"))
}

@(test)
what_a_terminal_alone_understands_is_left_out :: proc(t: ^testing.T) {
	same :: "y\ny\ny\n"
	for c in ([][2]string{
		{"", ""},
		{"\x1b[1;31mred\x1b[0m and \x1b(B\x1b[mplain\n", "red and plain\n"},
		{"a  10%\r a  50%\r a 100%\nb", " a 100%\nb"},
		{"10%\r20%\r", "20%"},
		{"one\r\ntwo\r\n\r\n", "one\r\ntwo\r\n\r\n"},
		{"1%\r2%\r\nb\r\n", "2%\r\nb\r\n"},
		{same, same},
		{"x\n" + same + "y\nz", "x\ny\n[the same line 3 more times]\nz"},
		{same + "y", "y\n[the same line 3 more times]"},
		{"y\n\ny\n\ny\n\ny\n", "y\n\ny\n\ny\n\ny\n"},
		{"y\r\ny\r\ny\r\ny\r\n", "y\r\n[the same line 3 more times]\r\n"},
		{"see \x1b]8;;http://a.example\x1b\\the page\x1b]8;;\x1b\\ \x1b]0;title\a.", "see the page ."},
		// Broken off by what follows, and by the end.
		{"a\x1b[31\nb\x1b]0;tit\nc\x1b\x1b[1md", "a\nb\ncd"},
		{"a\x1b[3", "a"},
		{"a\x1b]0;tit", "a"},
		{"a\x1b", "a"},
		{"a\tb\x07\x08\x00c\x7f \u00e9", "a\tbc \u00e9"},
		{"\xff\x1b[1m\xfe\r\xfd\n", "\xfd\n"},
	}) {
		got := plain(c[0])
		defer delete(got)
		testing.expect_value(t, got, c[1])
	}
	context.allocator = context.temp_allocator
	testing.expect_value(t, plain(strings.repeat("y\n", 38)), "y\n[the same line 37 more times]\n")
}

@(test)
only_what_the_model_reads_is_cleaned :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	says(b, {run = `said := nc.sh("printf '\\033[1mbold\\033[0m\\n'"); nc.print(len(said)); nc.print(said)`}, "13\nbold\n")
	// A bar that was drawn a thousand times pushes nothing out.
	said := says(b, {run = `nc.print("before"); for i in 0 ..= 9999 { nc.printf("\r%d of 9999", i) }; nc.print("\nafter")`}, "before\n9999 of 9999\nafter\n")
	testing.expect(t, !strings.contains(said, "bytes cut"))
	said = says(b, {run = `nc.printf("\x1b[1m\r"); for i in 0 ..< 20000 { nc.print(i) }`}, "all of it is in ")
	testing.expect(t, strings.has_prefix(said, "0\n1\n"))
	kept, _ := os.read_entire_file(fmt.tprintf("%s/odin/outputs/none/3-1.txt", b.root), context.allocator)
	testing.expect(t, strings.has_prefix(string(kept), "\x1b[1m\r0\n1\n"))
}

@(test)
a_file_that_changed_since_it_was_seen_is_not_overwritten :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	b := bench(t)
	defer os.remove_all(b.root)
	path := fmt.tprintf("%s/a.txt", b.root)
	from_outside :: proc(path, text: string) {
		_ = os.write_entire_file(path, text)
	}
	holds :: proc(b: Bench, path, wanted: string, loc := #caller_location) {
		data, _ := os.read_entire_file(path, context.temp_allocator)
		testing.expect_value(b.t, string(data), wanted, loc = loc)
	}
	write :: `nc.write_file("a.txt", "mine\n")`

	// Never seen, and only seen in part.
	from_outside(path, "1\n2\n3\n")
	says(b, {run = `_ = nc.sh("head -n 1 a.txt"); ` + write}, "done")
	// Its own, and touched but the same.
	says(b, {run = write}, "done")
	from_outside(path, "mine\n")
	says(b, {run = `nc.write_file("a.txt", "1\n2\n3\n")`}, "done")

	says(b, {run = `_ = nc.read_file("a.txt")`}, "done")
	from_outside(path, "1\nx\ny\n3\n")
	says(b, {run = write}, "ERROR: a.txt changed since you last saw it (+2 -1), so it was not written. What changed:\n@@ -1 +1 @@\n 1\n-2\n+x\n+y\n 3\nWrite it again to replace it, or edit the new text.")
	holds(b, path, "1\nx\ny\n3\n")
	says(b, {run = write}, "done")
	holds(b, path, "mine\n")

	// After an edit it is the whole of the new text that is known.
	from_outside(path, "theirs\nmine\n")
	says(b, {run = `nc.edit("a.txt", "mine", "ours")`}, "done")
	says(b, {run = write}, "done")
	// By another way to the same file.
	when ODIN_OS == .Windows {
		from_outside(path, "theirs\n")
		says(b, {run = `nc.write_file("A.TXT", "mine\n")`}, "changed since you last saw it")
	} else {
		says(b, {run = `nc.sh("ln -s a.txt link; echo theirs >a.txt"); nc.write_file("link", "x")`}, "link changed since you last saw it")
	}
	// One that is gone is made again.
	from_outside(path, "theirs\n")
	os.remove(path)
	says(b, {run = write}, "done")
	// The session moved in its tree.
	from_outside(path, "undone\n")
	restore(b.seat, nil)
	says(b, {run = write}, "done")

	long := strings.repeat("a line\n", 40_000)
	says(b, {run = `nc.write_file("a.txt", strings.repeat("a line\n", 40_000))`}, "done")
	from_outside(path, fmt.tprintf("%smore\n", long))
	says(b, {run = write}, "a.txt changed since you last saw it, so it was not written. Write it again")
	says(b, {run = write}, "done")
	// The most of a difference.
	from_outside(path, strings.repeat("a line\n", 300))
	said := says(b, {run = write}, "(+300 -1)")
	testing.expect_value(t, strings.count(said, "\n"), 42)

	// The one that was not used for longest goes first.
	says(b, {run = `nc.write_file("first", "1"); nc.write_file("second", "1"); for i in 0 ..< 497 { nc.write_file(fmt.tprintf("n%d", i), "1") }; _ = nc.read_file("first"); nc.write_file("last", "1")`}, "done")
	testing.expect_value(t, len(b.seat.seen), 500)
	from_outside(path, "theirs\n")
	from_outside(fmt.tprintf("%s/first", b.root), "theirs\n")
	from_outside(fmt.tprintf("%s/second", b.root), "theirs\n")
	says(b, {run = `nc.write_file("first", "x")`}, "first changed since")
	says(b, {run = `nc.write_file("second", "x")`}, "second changed since")
	says(b, {run = write}, "done")
}
