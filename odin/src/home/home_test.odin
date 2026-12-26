package home

import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:path/filepath"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:time"

// The settings a test reads are its own and the catalog's here, not this
// machine's. This file is in ordinary builds too, where they must be the person's.
_ :: runtime
when ODIN_TEST {
	@(init, private = "file")
	apart :: proc "contextless" () {
		context = runtime.default_context()
		for name in ([]string{"PROVIDER", "MODEL", "ENDPOINT", "API_KEY", "CONTEXT_TOKENS", "REASONING_EFFORT"}) {
			os.unset_env(strings.concatenate({"NODECODE_", name}, context.temp_allocator))
		}
		os.set_env("NODECODE_MODELS_CATALOG", "/dev/null/api.json")
	}
}

// Held by a test that has the catalog be what it likes.
@(private)
catalog_borrowed: sync.Mutex

@(private)
with :: proc(config: string, auth := "{}") -> Home {
	h := Home{root = "/nowhere"}
	h.config, _ = wire.parse(config, true)
	h.auth, _ = wire.parse(auth)
	return h
}

@(test)
a_provider_is_read_from_the_config :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	h := with(`{"general": {"default_model": {"provider": "local", "model": "m", "effort": "high"}},
	  "providers": {"local": {"sdk": "openai-completions", "base_url": "http://127.0.0.1:1/v1//", "request_max_retries": 0,
	    "models": [{"id": "m", "reasoning_options": [{"type": "effort", "values": ["low", "high"]}]}]}}}`,
	  `{"api_keys": {"local": {"key": " k "}}}`)
	p, problem := provider(h)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, p.endpoint, "http://127.0.0.1:1/v1/chat/completions")
	testing.expect_value(t, p.key, "k")
	testing.expect_value(t, p.effort, "high")
	testing.expect_value(t, len(p.efforts), 2)
	testing.expect_value(t, p.request_retries, 0)
	testing.expect_value(t, p.stream_retries, 5)
}

@(test)
what_cannot_run_says_what_to_write :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	_, problem := provider(with(`{}`))
	testing.expect(t, strings.contains(problem, "default_model"), problem)
	_, problem = provider(with(`{"providers": {"x": {}}}`), "x", "m")
	testing.expect(t, strings.contains(problem, "providers.x.sdk"), problem)
	_, problem = provider(with(`{"providers": {"x": {"sdk": "anthropic"}}}`), "x", "m")
	testing.expect(t, strings.contains(problem, "providers.x.base_url"), problem)
	_, problem = provider(with(`{"providers": {"x": {"sdk": "grpc"}}}`), "x", "m")
	testing.expect(t, strings.contains(problem, "openai-responses"), problem)
}

@(test)
a_key_command_runs_and_its_failure_keeps_the_command_quiet :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p, problem := provider(with(`{"providers": {"anthropic": {"api_key": "!echo sk-1"}}}`), "anthropic", "m")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, p.key, "sk-1")
	_, problem = provider(with(`{"providers": {"anthropic": {"api_key": "!false hunter2"}}}`), "anthropic", "m")
	testing.expect(t, problem != "" && !strings.contains(problem, "hunter2"), problem)
}

@(test)
the_nearest_instructions_come_last :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nc-home-*", context.temp_allocator)
	defer os.remove_all(root)
	inner := strings.concatenate({root, "/a"})
	_ = os.make_directory(inner)
	_ = os.write_entire_file(strings.concatenate({root, "/CLAUDE.md"}), "far")
	_ = os.write_entire_file(strings.concatenate({inner, "/AGENTS.md"}), "near")
	_ = os.write_entire_file(strings.concatenate({inner, "/CLAUDE.md"}), "unread")
	text, _ := instructions(Home{root = "/nowhere"}, inner)
	testing.expect(t, strings.index(text, "far") < strings.index(text, "near"), text)
	testing.expect(t, !strings.contains(text, "unread"), text)
}

// lay writes files under a folder, given as pairs of a path and a text.
@(private = "file")
lay :: proc(root: string, files: ..[2]string) {
	for file in files {
		path := strings.concatenate({root, "/", file[0]})
		_ = sys.make_folders(path[:strings.last_index_byte(path, '/')])
		_ = os.write_entire_file(path, file[1])
	}
}

@(private = "file")
folder_for_rules :: proc() -> string {
	made, _ := os.make_directory_temp("", "nc-rules-*", context.temp_allocator)
	root, _ := sys.real_path(made)
	return root
}

// Without anything new the text is what it always was, whatever the file has in it.
@(test)
rules_alone_are_unchanged :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root := folder_for_rules()
	defer os.remove_all(root)
	RULES :: "# Rules\r\n\n- ask @anna, not a@b.c\n```\n@lib.md\n```\nuse `@lib.md` and ``x ` @lib.md`` \n\n  end"
	lay(root, {"p/.git/HEAD", "x"}, {"p/lib.md", "LIB"}, {"p/AGENTS.md", strings.concatenate({"\n", RULES, "\n\n"})}, {"home/AGENTS.md", "mine"})
	text, warning := instructions(Home{root = strings.concatenate({root, "/home"})}, strings.concatenate({root, "/p"}))
	testing.expect_value(t, text, fmt.tprintf("<harness kind=\"operator-rules\">\nFrom %s/home/AGENTS.md:\nmine\n</harness>\n<harness kind=\"instructions\">\nFrom %s/p/AGENTS.md:\n%s\n</harness>\n", root, root, RULES))
	testing.expect_value(t, warning, "")
	lay(root, {"p/AGENTS.md", "\ufeffplain"})
	text, _ = instructions(Home{root = "/nowhere"}, strings.concatenate({root, "/p"}))
	testing.expect(t, strings.contains(text, ":\nplain\n"), text)
}

@(test)
rules_take_in_what_they_name :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root := folder_for_rules()
	defer os.remove_all(root)
	p := strings.concatenate({root, "/p"})
	h := Home{root = "/nowhere"}
	lay(root, {"secret.md", "SECRET"}, {"p/.git/HEAD", "x"}, {"p/AGENTS.md", "top\r\n@docs/a.md\r\nSee @docs/b.md, too.\n@docs/a.md again"},
		{"p/docs/a.md", "A\n@../AGENTS.md\n@b.md"}, {"p/docs/b.md", "B"}, {"p/AGENTS.local.md", "LOCAL"}, {"p/.github/copilot-instructions.md", "PILOT"})
	text, warning := instructions(h, p)
	testing.expect_value(t, text, fmt.tprintf("<harness kind=\"instructions\">\nFrom %s/AGENTS.md:\ntop\r\n<file path=\"%s/docs/a.md\">\nA\n@../AGENTS.md\n<file path=\"%s/docs/b.md\">\nB\n</file>\n</file>\nSee @docs/b.md, too.\n@docs/a.md again\nFrom %s/AGENTS.local.md:\nLOCAL\n</harness>\n", p, p, p, p))
	testing.expect_value(t, warning, "")
	files := rule_files(text)
	testing.expect_value(t, len(files), 4)
	testing.expect(t, files[1].path == fmt.tprintf("%s/docs/a.md", p) && files[1].text == "A\n@../AGENTS.md", files[1].text)

	// In the middle of a line.
	lay(root, {"p/AGENTS.md", "See @docs/b.md, too."})
	text, _ = instructions(h, p)
	testing.expect(t, strings.contains(text, fmt.tprintf("See \n<file path=\"%s/docs/b.md\">\nB\n</file>\n, too.\n", p)), text)

	// Five deep, and no further.
	for i in 1 ..= 6 {
		lay(root, {fmt.tprintf("p/%d.md", i), fmt.tprintf("level %d\n@%d.md", i, i + 1)})
	}
	lay(root, {"p/AGENTS.md", "@1.md"})
	text, warning = instructions(h, p)
	testing.expect(t, strings.contains(text, "level 5\n@6.md\n") && !strings.contains(text, "level 6"), text)
	testing.expect(t, strings.contains(warning, "@6.md, as it is more than 5 files deep"), warning)

	// Nothing from outside, by a path or by a link.
	lay(root, {"p/AGENTS.md", fmt.tprintf("@../secret.md\n@%s/secret.md\n@out.md\n@~/x", root)})
	_ = os.symlink(fmt.tprintf("%s/secret.md", root), fmt.tprintf("%s/out.md", p))
	text, warning = instructions(h, p)
	testing.expect(t, !strings.contains(text, "SECRET") && strings.contains(text, "\n@../secret.md\n"), text)
	testing.expect(t, strings.count(warning, "the rules name") == 1 && strings.contains(warning, "@../secret.md, as it is outside of the project"), warning)
	when ODIN_OS != .Windows {
		testing.expect(t, strings.contains(warning, "@out.md, as"), warning)
	}

	// At most 32.
	b := strings.builder_make()
	for i in 0 ..< 33 {
		lay(root, {fmt.tprintf("p/n/%d.md", i), fmt.tprintf("n%d.", i)})
		fmt.sbprintfln(&b, "@n/%d.md", i)
	}
	lay(root, {"p/AGENTS.md", strings.to_string(b)})
	text, warning = instructions(h, p)
	testing.expect(t, strings.contains(text, "n31.") && !strings.contains(text, "n32.") && strings.contains(warning, "@n/32.md, as 32 are taken in already"), warning)
}

@(test)
the_homes_own_rules_may_name_any_file :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root := folder_for_rules()
	defer os.remove_all(root)
	mine, err := os.make_directory_temp(sys.own_home(), ".nc-rules-*", context.temp_allocator)
	if !testing.expect(t, err == nil) {
		return
	}
	defer os.remove_all(mine)
	lay(mine, {"house.md", "HOUSE"})
	lay(root, {"home/AGENTS.md", fmt.tprintf("@~/%s/house.md\n@../beside.md", filepath.base(mine))}, {"beside.md", "BESIDE"}, {"p/x", ""})
	text, warning := instructions(Home{root = strings.concatenate({root, "/home"})}, strings.concatenate({root, "/p"}))
	testing.expect(t, strings.contains(text, "\nHOUSE\n") && strings.contains(text, "\nBESIDE\n") && warning == "", text)
}

@(test)
rules_with_patterns_are_a_line :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root := folder_for_rules()
	defer os.remove_all(root)
	lay(root, {".git/HEAD", "x"}, {".github/copilot-instructions.md", "PILOT"}, {"a/x", ""},
		{".cursor/rules/always.mdc", "---\ndescription: d\nalwaysApply: true\n---\nALWAYS"},
		{".cursor/rules/react.mdc", "---\r\ndescription: how components are written\r\nglobs: *.tsx\r\nalwaysApply: false\r\n---\r\nREACT"},
		{".cursor/rules/told.mdc", "---\ndescription: releases, @x\n---\nTOLD"}, {".cursor/rules/read.md", "OTHER"}, {".claude/rules/plain.md", "PLAIN"},
		{".claude/rules/api.md", "---\npaths:\n  - \"src/api/**/*.ts\"\n  - lib/**\n---\nAPI"})
	text, warning := instructions(Home{root = "/nowhere"}, root)
	testing.expect(t, strings.contains(text, "for *.tsx: read .cursor/rules/react.mdc first (how components are written)\nread .cursor/rules/told.mdc where it fits (releases, @x)\n"), text)
	testing.expect(t, strings.contains(text, "for src/api/**/*.ts, lib/**: read .claude/rules/api.md first\n"), text)
	for whole in ([]string{"\nPILOT\n", "\nALWAYS\n", "\nPLAIN\n"}) {
		testing.expect(t, strings.contains(text, whole), text)
	}
	for line in ([]string{"REACT", "TOLD", "OTHER", "API", "alwaysApply"}) {
		testing.expect(t, !strings.contains(text, line), text)
	}
	testing.expect_value(t, warning, "")
	// From a folder below, the whole path.
	text, _ = instructions(Home{root = "/nowhere"}, strings.concatenate({root, "/a"}))
	testing.expect(t, strings.contains(text, fmt.tprintf("read %s/.cursor/rules/react.mdc first", root)), text)
	lay(root, {"CLAUDE.md", "MINE"})
	text, _ = instructions(Home{root = "/nowhere"}, root)
	testing.expect(t, strings.contains(text, "MINE") && !strings.contains(text, "PILOT"), text)
}

@(test)
rules_past_the_limit_are_left_out_and_named :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root := folder_for_rules()
	defer os.remove_all(root)
	lay(root, {".git/HEAD", "x"}, {"AGENTS.md", strings.repeat("a", 40 * 1024)}, {"in/AGENTS.md", strings.repeat("b", 30 * 1024)}, {"in/AGENTS.local.md", "small"})
	text, warning := instructions(Home{root = "/nowhere"}, strings.concatenate({root, "/in"}))
	testing.expect(t, strings.contains(text, "aaaa") && !strings.contains(text, "bbbb") && !strings.contains(text, "small"))
	testing.expect_value(t, warning, fmt.tprintf("the rules are over 64 KB, so these are left out: %s/in/AGENTS.md, %s/in/AGENTS.local.md", root, root))
}

@(private = "file")
CATALOG :: `{
  "relay": {"npm": "@ai-sdk/openai-compatible", "api": "https://${RELAY_HOST}/v1/", "models": {
    "maker/big": {"name": "Big", "limit": {"context": 5000}, "tool_call": true, "modalities": {"input": ["text"], "output": ["text"]}}}},
  "maker": {"name": "Maker", "npm": "@ai-sdk/anthropic", "api": "https://maker.test/v1", "models": {
    "big": {"name": "Big", "family": "claude-x", "limit": {"context": 9000, "output": 700}, "tool_call": true, "reasoning": true,
      "reasoning_options": [{"type": "toggle"}, {"type": "effort", "values": ["max", "none", "low", "new"]}],
      "modalities": {"input": ["text", "image"], "output": ["text"]}},
    "small": {"tool_call": true, "reasoning": false, "modalities": {"input": ["text"], "output": ["text"]}},
    "draws": {"tool_call": true, "modalities": {"input": ["text"], "output": ["image"]}}}},
  "cloud": {"npm": "@ai-sdk/strange", "models": {"huge": {}}}
}`

// A file that is cut off or no catalog is none, so the reading before stands.
@(test)
a_broken_catalog_is_none :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	whole := CATALOG
	_, ok := read_vendors(whole)
	testing.expect(t, ok)
	for cut in 1 ..< len(whole) {
		_, ok = read_vendors(whole[:cut])
		testing.expectf(t, !ok, "%q is taken", whole[:cut])
	}
	for wrong in ([]string{"", "[]", "nope", CATALOG + "}", `{"a": {"models": ]}}`}) {
		_, ok = read_vendors(wrong)
		testing.expectf(t, !ok, "%q is taken", wrong)
	}
}

@(test)
the_catalog_fills_what_the_config_leaves_out :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	sync.guard(&catalog_borrowed)
	{
		sync.guard(&catalog_lock)
		vendors, ok := read_vendors(CATALOG)
		assert(ok)
		in_order(vendors[:])
		catalog_read.vendors = vendors[:]
	}
	defer {
		sync.guard(&catalog_lock)
		catalog_read.vendors = nil
	}
	h := with(`{"general": {"default_model": {"effort": "max"}}}`, `{"api_keys": {"maker": {"key": "k"}, "relay": {"key": "r", "vars": {"RELAY_HOST": "https://relay.test/"}}, "cloud": {"key": "c"}}}`)
	p, problem := provider(h, "maker", "big")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, p.dialect, Dialect.Anthropic)
	testing.expect_value(t, p.endpoint, "https://maker.test/v1/messages")
	testing.expect_value(t, p.window, 9000)
	testing.expect_value(t, p.output, 700)
	testing.expect_value(t, p.images, Known.Yes)
	testing.expect_value(t, p.watch, Watch.Off)
	testing.expect_value(t, p.effort, "max")
	testing.expect_value(t, strings.join(ladder(p), " "), "off low max")

	testing.expect_value(t, fitting(p, "high"), "low")
	testing.expect_value(t, fitting(p, "off"), "off")

	p, problem = provider(h, "maker", "small")
	testing.expect_value(t, p.effort, "")
	testing.expect_value(t, len(ladder(p)), 0)

	// A blank of the address, and a model known by its maker's name ahead of it.
	p, problem = provider(h, "relay", "maker/big")
	testing.expect_value(t, p.endpoint, "https://relay.test/v1/chat/completions")
	testing.expect_value(t, p.images, Known.No)
	p, problem = provider(h, "relay", "other/big")
	testing.expect_value(t, p.window, 9000)
	_, problem = provider(with("{}"), "relay", "maker/big")
	testing.expect(t, strings.contains(problem, "RELAY_HOST"), problem)
	_, problem = provider(h, "cloud", "huge")
	testing.expect(t, strings.contains(problem, "strange"), problem)
	_, problem = provider(h, "typo", "big")
	testing.expect(t, strings.contains(problem, "no provider named typo"), problem)

	listed := strings.builder_make()
	for o in offers(h) {
		strings.write_string(&listed, strings.concatenate({o.provider, "/", o.model, " "}))
	}
	testing.expect_value(t, strings.to_string(listed), "maker/big maker/small relay/maker/big ")
	testing.expect_value(t, offers(h)[0].window, 9000)
	testing.expect_value(t, offers(h)[0].price, nil)

	h = with(`{"failover": {"chain": [{"provider": "maker", "model": "big"}, {"provider": "typo", "model": "x"}, {}], "on": ["refusal", "rain"], "first_token_seconds": 1.5}}`)
	f, warning := failover(h)
	testing.expect_value(t, len(f.chain), 1)
	testing.expect_value(t, f.on, bit_set[Trouble]{.Refusal})
	testing.expect_value(t, f.first_token, 1500 * time.Millisecond)
	testing.expect(t, strings.contains(warning, "typo") && strings.contains(warning, "chain[2]") && strings.contains(warning, "rain"), warning)
}

// Each key is in one place, and what is put away comes back whole.
@(test)
accounts_change_places :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, err := os.make_directory_temp("", "accounts-*", context.temp_allocator)
	testing.expect(t, err == nil)
	defer os.remove_all(root)
	h := Home{root = root}
	read :: proc(h: ^Home) -> string {
		data, _ := os.read_entire_file(path(h^, AUTH), context.temp_allocator)
		h.auth, _ = wire.parse(string(data))
		return string(data)
	}
	names :: proc(h: Home) -> string {
		list, _ := accounts_of(h, "x")
		return strings.join(list, " ")
	}
	// As the Lisp build writes one.
	testing.expect_value(t, save(h, AUTH, {{"api_keys", "x"}, `{"key":"a","vars":{"HOST":"one"}}`}), "")
	read(&h)
	testing.expect_value(t, save_account(h, "x", "work", "b", nil), "")
	read(&h)
	testing.expect_value(t, names(h), "work default")
	testing.expect_value(t, wire.str(h.auth, "api_keys", "x", "key"), "b")
	testing.expect_value(t, use_account(h, "x", "default"), "")
	text := read(&h)
	testing.expect_value(t, names(h), "default work")
	testing.expect(t, wire.str(h.auth, "api_keys", "x", "vars", "HOST") == "one" && strings.count(text, `"a"`) == 1, text)
	// A name that is taken has its key replaced.
	testing.expect_value(t, save_account(h, "x", "work", "c", nil), "")
	text = read(&h)
	testing.expect(t, names(h) == "work default" && !strings.contains(text, `"b"`), text)
	testing.expect_value(t, drop_account(h, "x", "work"), "")
	read(&h)
	testing.expect_value(t, names(h), "default")
	testing.expect(t, drop_account(h, "x", "work") != "" && use_account(h, "x", "work") != "")
	testing.expect_value(t, drop_account(h, "x", "default"), "")
	read(&h)
	testing.expect_value(t, names(h), "")
}

@(test)
settings_are_saved_in_their_owners_words :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nc-save-*", context.temp_allocator)
	defer os.remove_all(root)
	h := Home{root = root}
	file := path(h, CONFIG)
	_ = os.write_entire_file(file, "{ // mine\n  \"theme\": \"x\",\n}\n")
	testing.expect_value(t, choose_default(h, "maker", "big"), "")
	data, _ := os.read_entire_file(file, context.temp_allocator)
	testing.expect(t, strings.has_prefix(string(data), "{ // mine\n  \"theme\": \"x\",\n  \"general\""), string(data))
	info, _ := os.stat(file, context.temp_allocator)
	testing.expect_value(t, info.mode if ODIN_OS != .Windows else {.Read_User, .Write_User}, os.Permissions{.Read_User, .Write_User})
	_ = os.write_entire_file(file, "{ broken")
	testing.expect(t, choose_default(h, "maker", "big") != "")
}
