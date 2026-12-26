package git

import "../programs"
import "../sys"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:time"

_ :: sync

@(private = "file")
Place :: struct {
	root, top: string,
	r:         Repository,
}

@(private = "file")
sh :: proc(p: Place, args: ..string, loc := #caller_location) -> string {
	argv := make([dynamic]string)
	append(&argv, "git", "-C", p.top, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false", "-c", "init.defaultBranch=main", "-c", "protocol.file.allow=always")
	append(&argv, ..args)
	r := programs.run({argv = argv[:], environment = {"GIT_DIR", "GIT_INDEX_FILE", "GIT_CONFIG_NOSYSTEM=1"}})
	assert(r.exit_code == 0, r.output, loc)
	return strings.trim_space(r.output)
}

@(private = "file")
put :: proc(p: Place, name, text: string, loc := #caller_location) {
	path := fmt.tprintf("%s/%s", p.top, name)
	_ = os.make_directory_all(path[:strings.last_index_byte(path, '/')])
	assert(os.write_entire_file(path, text) == nil, loc = loc)
}

// place is a repository with a commit of the files given, or without one.
@(private = "file")
place :: proc(t: ^testing.T, files: ..[2]string) -> (p: Place) {
	p.root, _ = os.make_directory_temp("", "nodecode-git-*", context.allocator)
	p.root, _ = sys.real_path(p.root)
	p.top = fmt.tprintf("%s/my work", p.root)
	os.make_directory(p.top)
	sh(p, "init", "-q")
	for file in files {
		put(p, file[0], file[1])
	}
	if len(files) > 0 {
		sh(p, "add", "-A")
		sh(p, "commit", "-qm", "first")
	}
	problem: string
	p.r, problem = find_repository(p.top)
	testing.expect_value(t, problem, "")
	return
}

// told is what a name asks for, a line for each file.
@(private = "file")
told :: proc(t: ^testing.T, p: Place, name := ".", loc := #caller_location) -> string {
	c, problem := comparison(p.r, name)
	testing.expect_value(t, problem, "", loc)
	files, more, why := read_changes(p.r, c)
	testing.expect_value(t, why, "", loc)
	b := strings.builder_make()
	for file in files {
		fmt.sbprintf(&b, "%c %q", rune(file.status), file.path)
		if file.was != "" {
			fmt.sbprintf(&b, " from %q", file.was)
		}
		fmt.sbprintf(&b, " +%d -%d%s%s%s%s%s", file.added, file.removed, " binary" if file.binary else "", " lock" if file.lock else "", " generated" if file.generated else "", " module" if file.module else "", " large" if file.too_large else "")
		if file.diff != "" {
			lines := strings.split_lines(strings.trim_suffix(file.diff, "\n"))
			fmt.sbprintf(&b, " %s", strings.join(lines[:min(len(lines), 6)], "/"))
		}
		strings.write_byte(&b, '\n')
	}
	if more > 0 {
		fmt.sbprintf(&b, "and %d", more)
	}
	return strings.to_string(b)
}

@(test)
every_kind_of_change_is_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t, {"changed", "one\ntwo\n"}, {"crlf", "a\r\nb\r\nc\r\n"}, {"gone", "-- x\n"}, {"old name", strings.repeat("line\n", 9)}, {"bin", "\x00a"}, {"package-lock.json", "{}\n"}, {".gitattributes", "*.gen linguist-generated\n"}, {"a.gen", "1\n"}, {"touched", "as it was\n"}, {".gitignore", "*.log\n"})
	defer os.remove_all(p.root)
	put(p, "changed", "one\n2\n++ three\n")
	put(p, "crlf", "a\r\nB\r\nc\r\n")
	os.remove(fmt.tprintf("%s/gone", p.top))
	sh(p, "mv", "old name", "new \"näme\"" when ODIN_OS != .Windows else "new näme")
	put(p, "bin", "\x00b")
	put(p, "package-lock.json", "{ }\n")
	put(p, "a.gen", "2\n")
	put(p, "staged", "s\n")
	sh(p, "add", "staged")
	put(p, "sub/日本", "new\nlast")
	put(p, "empty", "")
	put(p, "seen.log", "ignored")
	time.sleep(20 * time.Millisecond)
	put(p, "touched", "as it was\n")

	index := fmt.tprintf("%s/.git/index", p.top)
	before, _ := os.read_entire_file(index, context.allocator)
	NAME :: `"new \"näme\""` when ODIN_OS != .Windows else `"new näme"`
	testing.expect_value(t, told(t, p), strings.concatenate({`M "a.gen" +1 -1 generated @@ -1 +1 @@/-1/+2
M "bin" +0 -0 binary
M "changed" +2 -1 @@ -1 +1 @@/ one/-two/+2/+++ three
M "crlf" +1 -1 @@ -1 +1 @@/ a/-b/+B/ c
A "empty" +0 -0
D "gone" +0 -1 @@ -1 +0 @@/--- x
R `, NAME, ` from "old name" +0 -0
M "package-lock.json" +1 -1 lock @@ -1 +1 @@/-{}/+{ }
A "staged" +1 -0 @@ -0 +1 @@/+s
A "sub/日本" +2 -0 @@ -0 +1 @@/+new/+last
`}))
	// Nothing of the repository was written, though a file was touched.
	after, _ := os.read_entire_file(index, context.allocator)
	testing.expect(t, string(before) == string(after), "the index was written")
	testing.expect(t, !os.exists(fmt.tprintf("%s.lock", index)))

	// From a folder in it, paths are as they are named there.
	inside, _ := find_repository(fmt.tprintf("%s/sub", p.top))
	testing.expect_value(t, inside.top, p.r.top)
	testing.expect_value(t, path_from(inside, "sub/日本"), "日本")
	testing.expect_value(t, path_from(inside, "changed"), "../changed")
	testing.expect_value(t, path_from(p.r, "sub/x"), "sub/x")
}

@(test)
a_change_right_after_a_commit_is_seen :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t, {"a", "1\n"})
	defer os.remove_all(p.root)
	for i in 0 ..< 30 {
		put(p, "a", "2\n" if i % 2 == 0 else "1\n")
		sh(p, "commit", "-qam", "again")
		// Of the same size, and maybe in the same moment.
		put(p, "a", "3\n")
		p.r, _ = find_repository(p.top)
		testing.expect_value(t, len(told(t, p)) > 0, true)
	}
}

@(test)
a_name_is_a_branch_or_a_commit_and_never_an_option :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t, {"a", "1\n"}, {"topic", "a file\n"})
	defer os.remove_all(p.root)
	root := sh(p, "rev-parse", "--short", "HEAD")
	sh(p, "branch", "topic")
	put(p, "a", "2\n")
	sh(p, "commit", "-qam", "second one")
	sh(p, "checkout", "-q", "topic")
	put(p, "b", "b\n")
	sh(p, "add", "b")
	sh(p, "commit", "-qm", "on topic")
	put(p, "c", "c\n")
	p.r, _ = find_repository(p.top)

	c, problem := comparison(p.r, "main")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, c.about, fmt.tprintf("since main (%s)", root))
	// What main did meanwhile is no change of this one.
	testing.expect_value(t, told(t, p, "main"), "A \"b\" +1 -0 @@ -0 +1 @@/+b\nA \"c\" +1 -0 @@ -0 +1 @@/+c\n")
	c, _ = comparison(p.r, "topic")
	testing.expect(t, strings.has_prefix(c.about, "since topic ("), c.about)
	c, _ = comparison(p.r, "main~0")
	testing.expect(t, strings.has_suffix(c.about, " second one"), c.about)
	testing.expect_value(t, told(t, p, "main~0"), "M \"a\" +1 -1 @@ -1 +1 @@/-1/+2\n")
	testing.expect_value(t, told(t, p, root), "A \"a\" +1 -0 @@ -0 +1 @@/+1\nA \"topic\" +1 -0 @@ -0 +1 @@/+a file\n")

	for name in ([]string{"--output=x", "-p", "nope", "main..topic", "", "a", "HEAD:a"}) {
		_, problem = comparison(p.r, name)
		testing.expect_value(t, problem, fmt.tprintf("there is no branch or commit %s", name))
	}
	testing.expect(t, !os.exists(fmt.tprintf("%s/x", p.top)))
	sh(p, "checkout", "-q", "--orphan", "apart")
	sh(p, "commit", "-qm", "alone")
	p.r, _ = find_repository(p.top)
	_, problem = comparison(p.r, "main")
	testing.expect_value(t, problem, "main and what is here have no commit in common")

	_, problem = find_repository(p.root)
	testing.expect_value(t, problem, NO_REPOSITORY)
}

@(test)
before_the_first_commit_all_is_new :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t)
	defer os.remove_all(p.root)
	testing.expect_value(t, told(t, p), "")
	put(p, "a", "1\n")
	put(p, "b", "2\n")
	sh(p, "add", "a")
	testing.expect_value(t, told(t, p), "A \"a\" +1 -0 @@ -0 +1 @@/+1\nA \"b\" +1 -0 @@ -0 +1 @@/+2\n")
	_, problem := comparison(p.r, "main")
	testing.expect_value(t, problem, "there is no branch or commit main")
}

@(test)
past_the_bounds_files_are_named_and_counted :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t, {"m.txt", strings.repeat("x\n", 9000)}, {"yarn.lock", "1\n"})
	defer os.remove_all(p.root)
	put(p, "yarn.lock", strings.repeat("y\n", 15_000))
	put(p, "m.txt", strings.repeat("y\n", 9000))
	put(p, "large", strings.repeat("0123456789abcde\n", 1 << 16 + 1))
	put(p, "zlate", strings.repeat("z\n", 2001))
	put(p, "small", "s\n")
	said := told(t, p)
	// The lock file goes last, whatever its name.
	for part in ([]string{"A \"large\" +0 -0 large\n", "A \"zlate\" +2001 -0 large\n", "M \"m.txt\" +9000 -9000 @@", "A \"small\" +1 -0 @@", "M \"yarn.lock\" +15000 -1 lock large\n"}) {
		testing.expect(t, strings.contains(said, part), said)
	}
	for i in 0 ..< 250 {
		put(p, fmt.tprintf("n/%03d", i), "n\n")
	}
	said = told(t, p)
	testing.expect_value(t, strings.count(said, "\n"), MOST_FILES)
	testing.expect(t, strings.has_suffix(said, "and 55"), said[len(said) - 40:])
}

@(test)
no_program_that_a_repository_names_shows_a_change :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p := place(t, {"a.x", "1\n"}, {".gitattributes", "*.x diff=shown\n"})
	defer os.remove_all(p.root)
	ran := fmt.tprintf("%s/ran", p.root)
	program := fmt.tprintf("touch '%s'; cat", ran)
	sh(p, "config", "diff.external", program)
	sh(p, "config", "diff.shown.textconv", program)
	sh(p, "config", "diff.shown.command", program)
	sh(p, "config", "core.fsmonitor", program)
	sh(p, "config", "diff.noprefix", "true")
	sh(p, "config", "diff.submodule", "log")
	sh(p, "config", "color.diff", "always")
	os.remove(ran)
	put(p, "a.x", "2\n")
	testing.expect_value(t, told(t, p), "M \"a.x\" +1 -1 @@ -1 +1 @@/-1/+2\n")
	testing.expect(t, !os.exists(ran), "a program of the repository ran")
}

@(test)
to_read_runs_no_hook_and_checks_no_signature :: proc(t: ^testing.T) {
	when ODIN_OS != .Windows {
		context.allocator = context.temp_allocator
		p := place(t, {"a", "1\n"}, {"touched", "as it was\n"})
		defer os.remove_all(p.root)
		ran := fmt.tprintf("%s/ran", p.root)
		program := fmt.tprintf("#!/bin/sh\necho x >>'%s'\necho signed by nobody\n", ran)
		for name in ([]string{"post-index-change", "program"}) {
			put(p, fmt.tprintf(".git/hooks/%s", name), program)
			os.chmod(fmt.tprintf("%s/.git/hooks/%s", p.top, name), os.Permissions_All)
		}
		sh(p, "config", "log.showSignature", "true")
		sh(p, "config", "gpg.program", fmt.tprintf("%s/.git/hooks/program", p.top))
		signed, _ := strings.replace(sh(p, "cat-file", "commit", "HEAD"), "\n\n", "\ngpgsig -----BEGIN PGP SIGNATURE-----\n \n x\n -----END PGP SIGNATURE-----\n\n", 1)
		put(p, ".git/signed", signed)
		sh(p, "update-ref", "HEAD", sh(p, "hash-object", "-t", "commit", "-w", ".git/signed"))
		time.sleep(20 * time.Millisecond)
		put(p, "touched", "as it was\n")
		put(p, "a", "2\n")
		os.remove(ran)
		p.r, _ = find_repository(p.top)

		testing.expect_value(t, told(t, p), "M \"a\" +1 -1 @@ -1 +1 @@/-1/+2\n")
		_, problem := read_states(p.r)
		testing.expect_value(t, problem, "")
		c, _ := comparison(p.r, "HEAD")
		testing.expect(t, strings.has_suffix(c.about, " first") && !strings.contains(c.about, "\n"), c.about)
		testing.expect_value(t, strings.join(subjects_of(p.r, 5), "|"), "first")
		testing.expect(t, !os.exists(ran), "a hook or a program of the repository ran")
	}
}

@(test)
other_repositories_links_and_changed_kinds_are_told :: proc(t: ^testing.T) {
	when ODIN_OS != .Windows {
		context.allocator = context.temp_allocator
		p := place(t, {"was a file", "text\n"}, {"q", "1\n"})
		defer os.remove_all(p.root)
		sh(p, "init", "-q", "within")
		within := p
		within.top = fmt.tprintf("%s/within", p.top)
		sh(within, "commit", "-q", "--allow-empty", "-m", "x")
		os.remove(fmt.tprintf("%s/was a file", p.top))
		os.symlink("/dev/zero", fmt.tprintf("%s/was a file", p.top))
		os.symlink("/dev/zero", fmt.tprintf("%s/link", p.top))
		put(p, "z", "z\n")
		testing.expect_value(t, told(t, p), "A \"link\" +1 -0 @@ -0 +1 @@/+/dev/zero\nT \"was a file\" +1 -1 @@ -1 +0 @@/-text/@@ -0 +1 @@/+/dev/zero\nA \"within/\" +0 -0 module\nA \"z\" +1 -0 @@ -0 +1 @@/+z\n")
		sh(p, "add", "within")
		said := told(t, p)
		testing.expect(t, strings.contains(said, "A \"within\" +1 -0 module @@ -0 +1 @@/+Subproject commit "), said)
	}
}

@(test)
a_slow_git_ends_when_it_is_told_to :: proc(t: ^testing.T) {
	when ODIN_OS != .Windows {
		context.allocator = context.temp_allocator
		p := place(t, {"a", "1\n"}, {".gitattributes", "a filter=slow\n"})
		defer os.remove_all(p.root)
		pid := fmt.tprintf("%s/pid", p.root)
		sh(p, "config", "filter.slow.clean", fmt.tprintf("echo $$ > '%s'; exec sleep 60", pid))
		put(p, "a", "22\n")
		Slow :: struct {
			r:       Repository,
			stop:    bool,
			problem: string,
			over:    bool,
		}
		slow := new(Slow)
		slow.r = p.r
		slow.r.cancel = &slow.stop
		sys.apart(slow, proc(slow: ^Slow) {
			c, _ := comparison(slow.r, ".")
			_, _, slow.problem = read_changes(slow.r, c)
			sync.atomic_store(&slow.over, true)
		})
		id := ""
		started := time.tick_now()
		for id == "" && time.tick_since(started) < 20 * time.Second {
			data, _ := os.read_entire_file(pid, context.allocator)
			id = strings.trim_space(string(data))
			time.sleep(time.Millisecond)
		}
		testing.expect(t, id != "", "git did not begin")
		sync.atomic_store(&slow.stop, true)
		for !sync.atomic_load(&slow.over) && time.tick_since(started) < 40 * time.Second {
			time.sleep(time.Millisecond)
		}
		testing.expect_value(t, slow.problem, "stopped")
		for os.exists(fmt.tprintf("/proc/%s", id)) && time.tick_since(started) < 40 * time.Second {
			time.sleep(time.Millisecond)
		}
		testing.expect(t, !os.exists(fmt.tprintf("/proc/%s", id)), "what git ran goes on")
	}
}
