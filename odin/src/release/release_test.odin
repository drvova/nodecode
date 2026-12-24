package release

import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"

@(private = "file")
place :: proc(t: ^testing.T, file, text: string) {
	folder, _ := os.split_path(file)
	os.make_directory_all(folder)
	testing.expect_value(t, os.write_entire_file(file, text), nil)
}

// point makes a release current as install.sh does.
@(private = "file")
point :: proc(t: ^testing.T, root, label: string) {
	path := fmt.tprintf("%s/current", root)
	when ODIN_OS == .Windows {
		place(t, path, fmt.tprintf("%s\n", label))
	} else {
		testing.expect_value(t, os.symlink(label, path), nil)
	}
}

@(private = "file")
settled :: proc(i: Install, config: string) -> (Settings, string) {
	value, _ := wire.parse(config, true, context.temp_allocator)
	return settings_of({config = value}, i)
}

@(test)
test_labels :: proc(t: ^testing.T) {
	for good in ([]string{"3e54ab901", "v1.2-rc_1+x"}) {
		testing.expect(t, is_label(good), good)
	}
	for bad in ([]string{"", ".", "..", ".hidden", "a/b", "a b", "é", strings.repeat("a", 64, context.temp_allocator)}) {
		testing.expect(t, !is_label(bad), bad)
	}
}

@(test)
test_install_is_known_by_its_layout :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-release-*", context.temp_allocator)
	defer os.remove_all(root)
	program := fmt.tprintf("%s/abc/nodecode-odin", root)
	place(t, fmt.tprintf("%s/abc/release", root), "abc 100\n")

	// Unpacked by hand, it is no install.
	_, ok := install_of(program)
	testing.expect(t, !ok)
	point(t, root, "abc")
	i: Install
	i, ok = install_of(program)
	testing.expect(t, ok)
	testing.expect_value(t, i, Install{root, {"abc", 100}})
	// Nor is a copy under another name.
	place(t, fmt.tprintf("%s/other/release", root), "abc 100\n")
	_, ok = install_of(fmt.tprintf("%s/other/nodecode-odin", root))
	testing.expect(t, !ok)
}

@(test)
test_host_of_the_settings :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-release-*", context.temp_allocator)
	defer os.remove_all(root)
	i := Install{root, {"abc", 100}}

	_, problem := settled(i, "{}")
	testing.expect(t, strings.contains(problem, "no release host"), problem)
	place(t, fmt.tprintf("%s/host", root), "https://kept.example/dl/\n")
	s: Settings
	s, problem = settled(i, "{}")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, s, Settings{.Auto, "stable", "https://kept.example/dl", CHECK_MINUTES})
	s, problem = settled(i, `{"update": {"mode": "ask", "channel": "next", "url": "file:///srv/r", "check_minutes": 5}}`)
	testing.expect_value(t, s, Settings{.Ask, "next", "file:///srv/r", 5})
	for bad in ([]string{`{"update": {"url": "http://plain.example"}}`, `{"update": {"mode": "sometimes"}}`, `{"update": {"channel": "../x"}}`}) {
		_, problem = settled(i, bad)
		testing.expect(t, problem != "", bad)
	}
}

// What the poller does without a person: it neither goes back nor lifts a hold,
// and in ask mode it installs nothing.
@(test)
test_poller_only_says_what_is_not_its_to_do :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-release-*", context.temp_allocator)
	defer os.remove_all(root)
	i := Install{root, {"abc", 100}}
	place(t, fmt.tprintf("%s/abc/release", root), "abc 100\n")
	point(t, root, "abc")
	pointer := fmt.tprintf("%s/%s-stable-%s", root, PROGRAM, PLATFORM)
	s := Settings{.Auto, "stable", fmt.tprintf("%s%s", FOLDER, root), 30}

	says :: proc(t: ^testing.T, i: Install, s: Settings, part: string, loc := #caller_location) {
		said, problem := look(i, s)
		testing.expect_value(t, problem, "", loc)
		testing.expectf(t, said == "" if part == "" else strings.contains(said, part), "%q lacks %q", said, part, loc = loc)
		testing.expect_value(t, current(i.root), "abc", loc)
	}
	_, problem := look(i, s)
	testing.expect(t, strings.contains(problem, "did not answer"), problem)
	place(t, pointer, "abc 100\n")
	says(t, i, s, "")
	place(t, pointer, "old 99\n")
	says(t, i, s, "older than abc")
	place(t, pointer, "new 101\n")
	asking := s
	asking.mode = .Ask
	says(t, i, asking, "new is out")
	testing.expect_value(t, hold(i, "abc"), "")
	says(t, i, s, "held at abc")
	testing.expect_value(t, hold(i, ""), "")
	place(t, pointer, "<html>\n")
	_, problem = look(i, s)
	testing.expect(t, strings.contains(problem, "names no release"), problem)
}
