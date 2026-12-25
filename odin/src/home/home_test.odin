package home

import "../wire"
import "base:runtime"
import "core:os"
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
	text := instructions(Home{root = "/nowhere"}, inner)
	testing.expect(t, strings.index(text, "far") < strings.index(text, "near"), text)
	testing.expect(t, !strings.contains(text, "unread"), text)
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

@(test)
the_catalog_fills_what_the_config_leaves_out :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	sync.guard(&catalog_borrowed)
	{
		sync.guard(&catalog_lock)
		root, _ := wire.parse(CATALOG)
		vendors := make([dynamic]Vendor)
		for id in ([]string{"cloud", "maker", "relay"}) {
			append(&vendors, vendor_of(id, wire.at(root, id)))
		}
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
