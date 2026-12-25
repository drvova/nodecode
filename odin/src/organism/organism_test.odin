package organism

import "../vcs"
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
	log, _ := vcs.git(b.o.layer, "log", "--format=%s")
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
	says(b, {run = `nc.edit("d/f.txt", "absent", "x")`}, "occurs 0 times")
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
