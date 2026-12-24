package adopt

import "../wire"
import "core:strings"
import "core:testing"

KEY :: "FAKE-not-a-key-0123456789abcdef"

@(private = "file")
facts_of :: proc(file, text: string) -> (facts: Facts) {
	value: wire.Value
	if strings.has_suffix(file, ".env") {
		value = read_environment(text)
	} else {
		value, _ = wire.parse(text, true)
	}
	classify(&facts, value, "opencode", file)
	return
}

@(test)
keys_are_read_only_where_keys_are :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	// A coincidence of names, a command, a variable's name and a key in its place.
	facts := facts_of("settings.json", `{
		"limits": {"key": "` + KEY + `"},
		"providers": {
			"runs": {"apiKey": "!pass show some/key/of/mine"},
			"named": {"apiKey": "{env:SOME_KEY}", "baseUrl": "https://a.example.test/v1"},
			"held": {"api_key": "` + KEY + `", "options": {"baseURL": "https://b.example.test/v1"}}}}`)
	testing.expect_value(t, len(facts.reached), 2)
	testing.expect_value(t, facts.reached[0].id, "held")
	testing.expect_value(t, facts.reached[0].key, KEY)
	testing.expect_value(t, facts.reached[1].id, "named")
	testing.expect_value(t, facts.reached[1].key_env, "SOME_KEY")
	testing.expect_value(t, facts.reached[1].key, "")

	// An endpoint under a provider's name that is another's never gets that name.
	facts = facts_of("settings.json", `{"modelProviders": {"openai": [{"id": "m", "baseUrl": "https://api.relay.test/v1", "envKey": "RELAY_KEY"}]}}`)
	testing.expect_value(t, len(facts.reached), 1)
	testing.expect_value(t, facts.reached[0].id, "relay")
	testing.expect_value(t, facts.reached[0].claimed, "openai")

	// Nor does a relay's token, given beside its address.
	facts = facts_of(".env", "ANTHROPIC_AUTH_TOKEN=" + KEY + "\nANTHROPIC_BASE_URL=https://api.relay.test\nTELEGRAM_BOT_TOKEN=" + KEY)
	testing.expect_value(t, len(facts.reached), 1)
	testing.expect_value(t, facts.reached[0].id, "relay")
	testing.expect_value(t, facts.reached[0].base, "https://api.relay.test/v1")
	testing.expect_value(t, len(facts.bots), 1)

	// A key that is an entry's name is not shown as one.
	facts = facts_of("auth.json", `{"0123456789abcdef0123456789": {"token": "` + KEY + `", "url": "https://c.example.test/v1"}}`)
	testing.expect_value(t, len(facts.reached), 1)
	testing.expect(t, !strings.contains(facts.reached[0].at, "0123456789abcdef"), facts.reached[0].at)
	testing.expect(t, !strings.contains(facts.reached[0].id, "0123456789abcdef"), facts.reached[0].id)

	// A server's own variables are not keys of this home's.
	facts = facts_of("mcp.json", `{"mcpServers": {"db": {"command": "db", "env": {"OPENAI_API_KEY": "` + KEY + `"}}}}`)
	testing.expect_value(t, len(facts.reached), 0)
	testing.expect_value(t, len(facts.servers), 1)
}

@(test)
a_model_is_read_with_its_provider :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Case :: struct {
		text, provider, model: string,
	}
	for c in ([]Case {
		{`{"model": "anthropic/claude-x"}`, "anthropic", "claude-x"},
		{`{"model": "anthropic/claude-x", "provider": "openrouter"}`, "openrouter", "anthropic/claude-x"},
		{`{"model": {"default": "gpt", "provider": "custom:mine"}}`, "mine", "gpt"},
		{`{"model": "opus"}`, "", "opus"},
	}) {
		facts := facts_of("config.json", c.text)
		testing.expect_value(t, len(facts.picks), 1)
		testing.expect_value(t, facts.picks[0].provider, c.provider)
		testing.expect_value(t, facts.picks[0].model, c.model)
	}
}

@(test)
conversations_are_what_was_seen :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	source := Source{name = "codex", label = "Codex"}
	converse(&source, {"codex", "x"}, "../a b", "", "/w", "m", {
		{"user", "<environment_context>x</environment_context>", 1},
		{"user", "one", 2},
		{"user", "and two", 3},
		{"assistant", "first", 4},
		{"tool", "noise", 5},
		{"assistant", "second", 6},
		{"user", "unanswered", 7},
	})
	testing.expect_value(t, len(source.conversations), 1)
	talk := source.conversations[0]
	testing.expect_value(t, talk.id, "s-codex----a-b")
	testing.expect_value(t, talk.dropped, 1)
	testing.expect_value(t, len(talk.exchanges), 1)
	testing.expect_value(t, talk.exchanges[0].prompt, "one\n\nand two")
	testing.expect_value(t, talk.exchanges[0].answer, "first\n\nsecond")
	testing.expect_value(t, talk.exchanges[0].asked, "1970-01-01T00:00:02.000Z")
	testing.expect_value(t, talk.exchanges[0].answered, "1970-01-01T00:00:06.000Z")
	// What nobody answered is no conversation.
	converse(&source, {"codex", "x"}, "b", "", "/w", "m", {{"user", "hello?", 1}})
	testing.expect_value(t, len(source.conversations), 1)
}

@(test)
rules_go_in_a_section_of_their_own :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	mine :: "Mine.\n\n## Mine too — really\n\nStill mine.\n"
	one := with_section(sections(mine), {"## codex — AGENTS.md", "Small diffs."})
	two := with_section(sections(one), {"## ~/x — AGENTS.md", "Other."})
	testing.expect_value(t, two, mine + "\n## codex — AGENTS.md\n\nSmall diffs.\n\n## ~/x — AGENTS.md\n\nOther.\n")
	again := with_section(sections(two), {"## codex — AGENTS.md", "Smaller."})
	testing.expect_value(t, again, mine + "\n## codex — AGENTS.md\n\nSmaller.\n\n## ~/x — AGENTS.md\n\nOther.\n")
}

@(test)
repositories_are_named_in_four_ways :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Case :: struct {
		text, name, folder, ref: string,
	}
	for c in ([]Case {
		{"o/r", "github.com/o/r", "", ""},
		{"github:o/r/a/b#v1", "github.com/o/r", "a/b", "v1"},
		{"https://github.com/o/r/tree/main/a", "github.com/o/r", "a", "main"},
		{"https://git.example.test/o/r.git", "git.example.test/o/r", "", ""},
		{"file:///srv/o/r", "local/o/r", "", ""},
	}) {
		r, named, problem := repository_of(c.text)
		testing.expect(t, named && problem == "", problem)
		testing.expect_value(t, r.name, c.name)
		testing.expect_value(t, r.folder, c.folder)
		testing.expect_value(t, r.ref, c.ref)
	}
	// Nothing that git would take for an option, or that leaves the folder.
	for text in ([]string{"o/r#--upload-pack=x", "o/../r", "github:-o/r", "https://github.com/o", "o/r/../../x"}) {
		_, named, problem := repository_of(text)
		testing.expect(t, named && problem != "", text)
	}
}
