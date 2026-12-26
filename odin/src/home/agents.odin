package home

import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"

// The vendors whose plans are for their own program alone. That program does the
// turn, on the sign-in it has, and is talked with over the Agent Client Protocol.
// Nothing here sees that sign-in, and nothing says it is another program's.

Agent :: struct {
	id, name: string,
	// What talks the protocol.
	runs:     []string,
	// What its person signs in with, on a terminal.
	signs:    []string,
	page:     string,
	// The npm package it comes in; without one its page tells how to get it.
	package_: string,
	// The way of the protocol by which it takes the sign-in it has. Most need no word.
	vouches:  string,
	// What to know before using it here.
	mind:     string,
}

AGENTS := []Agent {
	{id = "antigravity", name = "Google Antigravity", runs = {"agy", "acp"}, signs = {"agy", "login"}, page = "https://antigravity.google/docs/ide/extensions"},
	{id = "auggie", name = "Auggie", runs = {"auggie", "--acp"}, signs = {"auggie", "auth", "login"}, page = "https://docs.augmentcode.com/cli", package_ = "@augmentcode/auggie"},
	{
		id = "claude-code", name = "Claude Code", runs = {"npx", "-y", "@agentclientprotocol/claude-agent-acp"}, signs = {"claude", "auth", "login"}, page = "https://code.claude.com/docs",
		package_ = "@anthropic-ai/claude-code",
		mind = "Anthropic does not permit a Claude plan's sign-in to be used through another program. Sign in with an API key of the Claude Console instead.",
	},
	{id = "cline", name = "Cline", runs = {"cline", "--acp"}, signs = {"cline", "auth"}, page = "https://docs.cline.bot", package_ = "cline"},
	{id = "codex", name = "Codex", runs = {"npx", "-y", "@agentclientprotocol/codex-acp"}, signs = {"codex", "login"}, page = "https://developers.openai.com/codex", package_ = "@openai/codex"},
	{id = "copilot", name = "GitHub Copilot CLI", runs = {"copilot", "--acp"}, signs = {"copilot", "login"}, page = "https://docs.github.com/copilot/concepts/agents/about-copilot-cli", package_ = "@github/copilot"},
	{id = "cursor", name = "Cursor", runs = {"cursor-agent", "acp"}, signs = {"cursor-agent", "login"}, page = "https://cursor.com/cli", vouches = "cursor_login"},
	{id = "devin", name = "Devin", runs = {"devin", "acp"}, signs = {"devin", "auth", "login"}, page = "https://docs.devin.ai/cli"},
	{id = "droid", name = "Factory Droid", runs = {"droid", "exec", "--output-format", "acp"}, signs = {"droid"}, page = "https://factory.ai/product/cli", package_ = "droid"},
	{id = "gemini-cli", name = "Gemini CLI", runs = {"gemini", "--acp"}, signs = {"gemini"}, page = "https://geminicli.com/docs", package_ = "@google/gemini-cli"},
	{id = "gitlab-duo", name = "GitLab Duo CLI", runs = {"duo", "acp"}, signs = {"glab", "auth", "login"}, page = "https://docs.gitlab.com/user/gitlab_duo_cli"},
	{id = "goose", name = "goose", runs = {"goose", "acp"}, signs = {"goose", "configure"}, page = "https://block.github.io/goose/"},
	{id = "grok", name = "Grok", runs = {"grok", "agent", "stdio"}, signs = {"grok", "login"}, page = "https://docs.grok.com/build/overview", package_ = "@xai-official/grok", vouches = "cached_token"},
	{id = "junie", name = "Junie", runs = {"junie", "--acp=true"}, signs = {"junie"}, page = "https://junie.jetbrains.com"},
	{id = "kimi", name = "Kimi Code", runs = {"kimi", "acp"}, signs = {"kimi", "login"}, page = "https://www.kimi.com/code", package_ = "@moonshot-ai/kimi-code"},
	{id = "kiro", name = "Kiro", runs = {"kiro-cli", "acp"}, signs = {"kiro-cli", "login"}, page = "https://kiro.dev/docs/cli/acp/"},
	{id = "mistral-vibe", name = "Mistral Vibe", runs = {"vibe-acp"}, signs = {"vibe", "--setup"}, page = "https://mistral.ai/products/vibe"},
	{id = "muse", name = "Muse Code", runs = {"muse", "acp"}, signs = {"muse", "login"}, page = "https://dev.meta.ai/docs/muse-code"},
	{id = "qwen-code", name = "Qwen Code", runs = {"qwen", "--acp"}, signs = {"qwen"}, page = "https://qwenlm.github.io/qwen-code-docs/", package_ = "@qwen-code/qwen-code"},
}

// AGENT_MODEL is whichever model the program itself is set to.
AGENT_MODEL :: "default"

@(private)
ACP :: "acp"

agent_named :: proc(id: string) -> ^Agent {
	for &a in AGENTS {
		if a.id == id {
			return &a
		}
	}
	return nil
}

// is_there says whether all it takes to run it is on this machine.
is_there :: proc(a: Agent) -> bool {
	return sys.has_program(a.runs[0]) && sys.has_program(a.signs[0])
}

// how_to_get is a sentence for whoever does not have it.
how_to_get :: proc(a: Agent) -> string {
	missing := a.signs[0] if sys.has_program(a.runs[0]) else a.runs[0]
	if missing == "npx" {
		return fmt.tprintf("%s runs through a program that `npx` starts, which is not on this machine. It comes with Node.js: https://nodejs.org", a.name)
	}
	if a.package_ == "" {
		return fmt.tprintf("%s runs through its own program, `%s`, which is not on this machine: %s", a.name, missing, a.page)
	}
	return fmt.tprintf("%s runs through its own program, `%s`, which is not on this machine. With Node.js there, get it with: npm install -g %s", a.name, missing, a.package_)
}

// command_of is what talks the protocol for a provider: what the config says, or
// what is known here.
@(private)
command_of :: proc(id: string, entry: wire.Value) -> []string {
	words := make([dynamic]string)
	for word in wire.array(entry, "command") {
		append(&words, strings.clone(wire.str(word)))
	}
	if a := agent_named(id); len(words) == 0 && a != nil {
		append(&words, ..a.runs)
	}
	return words[:]
}

// agent_offers says whether a provider is one of these, and there to be picked.
@(private)
agent_offers :: proc(home: Home, id: string) -> bool {
	entry := wire.at(home.config, "providers", id)
	if wire.str(entry, "sdk") == ACP {
		return true
	}
	a := agent_named(id)
	return a != nil && is_met(a^)
}

// is_met says whether it is there, and once opened a session here: one that is not
// signed in does not.
is_met :: proc(a: Agent) -> bool {
	// One file ahead of a look through every folder of PATH, which takes Windows long.
	return os.exists(listing_file(a.id)) && is_there(a)
}

// agent_vendor is an agent as a row of the catalog, with the models it named when
// it last ran.
@(private)
agent_vendor :: proc(a: Agent) -> (v: Vendor) {
	v = listed_vendor({id = a.id, name = a.name, npm = ACP, page = a.page})
	models := make([dynamic]Model)
	append(&models, Model{id = AGENT_MODEL, name = "as it is set", works = true})
	for m in v.models {
		if m.id != AGENT_MODEL {
			m := m
			m.works, m.bare = true, false
			append(&models, m)
		}
	}
	v.models = models[:]
	return
}

// learn_agent keeps the models an agent says it has: pairs of an id and a name.
learn_agent :: proc(id: string, models: [][2]string) {
	if agent_named(id) == nil {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"data":[`)
	for m in models {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", m[0])
		wire.str_member(&b, "name", m[1])
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	keep_list(id, strings.to_string(b))
}

// agent_log is where an agent's complaints go.
agent_log :: proc(id: string) -> string {
	return fmt.tprintf("%s/nodecode/agents/%s.log", cache_folder(), id)
}
