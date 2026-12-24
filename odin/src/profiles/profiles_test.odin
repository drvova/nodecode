package profiles

import "../home"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"

@(private)
put :: proc(t: ^testing.T, root, file, text: string) {
	path := fmt.tprintf("%s/%s", root, file)
	os.make_directory_all(path[:strings.last_index_byte(path, '/')])
	testing.expect_value(t, os.write_entire_file(path, text), nil)
}

@(private)
says :: proc(t: ^testing.T, own: string, words: []string, code: int, piece: string, loc := #caller_location) {
	said, got := command(own, words, nil)
	testing.expectf(t, got == code && strings.contains(said, piece), "%v: %d, %s", words, got, said, loc = loc)
}

@(private)
get :: proc(root, file: string) -> string {
	data, _ := os.read_entire_file(fmt.tprintf("%s/%s", root, file), context.temp_allocator)
	return string(data)
}

// One test, since HOME is the whole process's.
@(test)
test_profiles :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	user, _ := os.make_directory_temp("", "nodecode-profiles-*", context.temp_allocator)
	defer os.remove_all(user)
	os.set_env("HOME", user)
	os.unset_env("NODECODE_HOME")
	os.unset_env("XDG_CONFIG_HOME")
	own := home.root_of("default")
	put(t, own, "config.jsonc", "{\n  // mine\n  \"general\": {\"theme\": \"x\"},\n  \"channels\": {\"telegram\": {\"enabled\": true}}\n}\n")
	put(t, own, "secrets/providers.a.api_key", "sk-1\n")
	put(t, own, "auth.json", "{}")
	put(t, own, "odin/memory/a.md", "remember")
	put(t, own, "odin/cells/hub/.hub", "{}")
	put(t, own, "odin/cells/own/cell.json", "{}")
	put(t, own, "odin/layer/f.odin", "f")

	says(t, own, {"create", "work", "--description", "For work"}, 0, "sharing its secrets, auth.json, odin/memory")
	work := home.root_of("work")
	testing.expect(t, strings.contains(get(work, "config.jsonc"), "// mine"))
	testing.expect(t, !strings.contains(get(work, "config.jsonc"), "telegram"))
	testing.expect(t, os.exists(fmt.tprintf("%s/odin/cells/hub/.hub", work)))
	testing.expect(t, !os.exists(fmt.tprintf("%s/odin/cells/own", work)) && !os.exists(fmt.tprintf("%s/odin/layer", work)))
	put(t, work, "odin/memory/b.md", "too")
	testing.expect_value(t, get(own, "odin/memory/b.md"), "too")
	testing.expect(t, is_our_command("work") == (ODIN_OS != .Windows))

	says(t, own, {"create", "fork", "--clone-all"}, 0, "a fork of default")
	fork := home.root_of("fork")
	put(t, fork, "odin/memory/c.md", "own")
	testing.expect(t, !os.exists(fmt.tprintf("%s/odin/memory/c.md", own)))
	testing.expect_value(t, get(fork, "odin/layer/f.odin"), "f")
	// A fork of one that shares gets what the links lead to.
	says(t, own, {"create", "again", "--clone-all", "--from", "work"}, 0, "a fork of work")
	put(t, home.root_of("again"), "odin/memory/d.md", "own")
	testing.expect(t, !os.exists(fmt.tprintf("%s/odin/memory/d.md", own)))

	says(t, own, {"create", "bare", "--blank"}, 0, "created bare")
	testing.expect(t, !os.exists(fmt.tprintf("%s/config.jsonc", home.root_of("bare"))))
	says(t, own, {"create", "work"}, 1, "already")
	says(t, own, {"create", "serve"}, 1, "reserved")
	says(t, own, {"create", "../x"}, 1, "cannot name")
	says(t, own, {"create", "x", "--blank", "--from", "work"}, 2, "neither")
	says(t, own, {"nope"}, 2, "no verb")
	says(t, own, {"use"}, 2, "takes 1")

	says(t, own, {"use", "work"}, 0, "next launch")
	root, _ := home.locate("")
	testing.expect_value(t, root, work)
	root, _ = home.locate("default")
	testing.expect_value(t, root, own)
	os.set_env("NODECODE_HOME", fork)
	root, _ = home.locate("")
	testing.expect_value(t, root, fork)
	os.unset_env("NODECODE_HOME")
	_, problem := home.locate("gone")
	testing.expect(t, strings.contains(problem, "no profile named gone"))
	says(t, own, {"list"}, 0, "work  runs by default  - For work")

	// Out and back in, without what is nobody else's.
	open, whole := fmt.tprintf("%s/open.tgz", user), fmt.tprintf("%s/whole.tgz", user)
	says(t, own, {"export", "work", open}, 0, "without its keys")
	says(t, own, {"import", open}, 1, "--name NAME chooses another")
	says(t, own, {"import", open, "--name", "back"}, 0, "imported back")
	back := home.root_of("back")
	testing.expect_value(t, get(back, "odin/memory/a.md"), "remember")
	testing.expect(t, !os.exists(fmt.tprintf("%s/secrets", back)) && !os.exists(fmt.tprintf("%s/auth.json", back)))
	put(t, back, "odin/memory/e.md", "own")
	testing.expect(t, !os.exists(fmt.tprintf("%s/odin/memory/e.md", own)))
	says(t, own, {"export", "work", whole, "--whole"}, 0, "keep it as you keep passwords")
	says(t, own, {"import", whole, "--name", "full"}, 0, "imported full")
	testing.expect_value(t, get(home.root_of("full"), "secrets/providers.a.api_key"), "sk-1\n")
	info, _ := os.stat(whole, context.temp_allocator)
	testing.expect_value(t, info.mode if ODIN_OS != .Windows else {.Read_User, .Write_User}, os.Permissions{.Read_User, .Write_User})

	says(t, own, {"delete", "default", "--yes"}, 1, "not deleted")
	says(t, work, {"delete", "work", "--yes"}, 1, "this runs in")
	says(t, own, {"delete", "work"}, 1, "--yes says")
	when ODIN_OS != .Windows {
		put(t, user, ".config/systemd/user/nodecode-gateway-work.service", "")
		says(t, own, {"delete", "work", "--yes"}, 1, "gateway off")
	}
	os.remove(fmt.tprintf("%s/.config/systemd/user/nodecode-gateway-work.service", user))
	put(t, own, "secrets/profiles.work.web", "x")
	says(t, own, {"delete", "work", "--yes"}, 0, "deleted work")
	testing.expect(t, !os.exists(work) && !os.exists(command_file("work")) && home.active() == "default")
	// What it shared is still there, but for what was only its own.
	testing.expect_value(t, get(own, "secrets/providers.a.api_key"), "sk-1\n")
	testing.expect(t, !os.exists(fmt.tprintf("%s/secrets/profiles.work.web", own)))
	testing.expect_value(t, get(own, "odin/memory/a.md"), "remember")

	// A person's own command of that name stays.
	put(t, user, ".local/bin/tool", "mine")
	says(t, own, {"create", "tool"}, 0, "created tool")
	testing.expect_value(t, get(user, ".local/bin/tool"), "mine")
	left, _ := os.read_all_directory_by_path(fmt.tprintf("%s/profiles", own), context.temp_allocator)
	for entry in left {
		testing.expectf(t, entry.name[0] != '.', "%s was left behind", entry.name)
	}
}
