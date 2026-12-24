// adopt brings what other coding agents keep into a home: their keys and
// models, rules, memories, skills and conversations.
//
// The readers go by shape and not by agent: a key beside an endpoint, a
// SKILL.md, a table of messages. What an agent adds is a row of WORLDS. A plan
// says of every piece what would become of it, and nothing is written until it
// is applied; what this home holds already wins, unless it is told otherwise.
package adopt

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

// World is another agent's home, all paths from the person's own.
World :: struct {
	name, label: string,
	// Folders and files; a report names what is in them from the first.
	roots:       []string,
	// Any of these says that it is here.
	evidence:    []string,
	// The file that dates it; empty is the first of the evidence.
	used:        string,
	// Folders that hold nothing of the person's, beside those skipped in all.
	skip:        []string,
	// Where it records which models it ran, the last part maybe with a *.
	tally:       []string,
}

WORLDS := []World {
	{
		name = "hermes", label = "Hermes Agent", roots = {".hermes"}, evidence = {".hermes/config.yaml", ".hermes/state.db"},
		used = ".hermes/state.db", skip = {"hermes-agent", "audio_cache", "image_cache", "hooks", "profiles"}, tally = {".hermes/state.db"},
	},
	{
		name = "codex", label = "Codex", roots = {".codex"}, evidence = {".codex/config.toml", ".codex/auth.json"},
		used = ".codex/history.jsonl", skip = {"attachments", "handoffs", "archive", "decisions"}, tally = {".codex/state_*.sqlite"},
	},
	{
		name = "claude", label = "Claude Code", roots = {".claude", ".claude.json"}, evidence = {".claude.json", ".claude/settings.json"},
		// subagents holds what a session's helpers said, never a conversation.
		skip = {"shell-snapshots", "statsig", "ide", "file-history", "todos", "subagents"}, tally = {".claude/stats-cache.json"},
	},
	{
		name = "opencode", label = "OpenCode", roots = {".config/opencode", ".local/share/opencode"},
		evidence = {".config/opencode/opencode.json", ".config/opencode/opencode.jsonc", ".local/share/opencode/auth.json"},
		used = ".local/share/opencode/opencode.db", skip = {"repos"}, tally = {".local/share/opencode/opencode.db"},
	},
	{name = "cursor", label = "Cursor CLI", roots = {".cursor"}, evidence = {".cursor/cli-config.json", ".cursor/mcp.json"}, skip = {"ai-tracking", "interpreter-notebooks"}},
	{name = "gemini", label = "Gemini CLI", roots = {".gemini"}, evidence = {".gemini/settings.json"}, used = ".gemini/state.json", skip = {"antigravity"}},
	{name = "qwen", label = "Qwen Code", roots = {".qwen"}, evidence = {".qwen/settings.json"}},
	{name = "pi", label = "pi", roots = {".pi/agent"}, evidence = {".pi/agent/settings.json", ".pi/agent/auth.json"}},
	{name = "crush", label = "Crush", roots = {".crush", ".config/crush"}, evidence = {".crush/crush.db", ".config/crush/crush.json"}},
	{name = "cline", label = "Cline", roots = {".cline"}, evidence = {".cline/data", ".cline/cron"}, skip = {"locks"}},
	{
		name = "windsurf", label = "Windsurf", roots = {".codeium/windsurf"}, evidence = {".codeium/windsurf/memories"},
		skip = {"brain", "cascade", "code_tracker", "codemaps", "context_state", "database", "implicit", "windsurf", "windsurf.bak"},
	},
	{name = "kiro", label = "Kiro", roots = {".kiro"}, evidence = {".kiro/settings", ".kiro/agents"}, skip = {"powers"}},
	{name = "dotagents", label = "dotagents", roots = {".agents"}, evidence = {".agents/agents.md", ".agents/models.json"}, used = ".agents/models.json", skip = {".backups", "layouts"}},
	{name = "openclaw", label = "Openclaw", roots = {".openclaw"}, evidence = {".openclaw/openclaw.json", ".openclaw/workspace"}},
	{name = "commandcode", label = "Command Code", roots = {".commandcode"}, evidence = {".commandcode/auth.json", ".commandcode/config.json"}},
}

// Source is a home to read, and what was read of it.
@(private)
Source :: struct {
	world: ^World,
	// What its pieces are filed under: the world's name, or the path.
	name:  string,
	// What a report calls it.
	label: string,
	// Whole paths, the first the one a report's are from.
	roots: []string,
	// A repository's skills are its own; the rest of it is its makers'.
	repository: bool,
	using facts: Facts,
	// What did not read, a line each.
	notes: [dynamic]string,
}

@(private)
under :: proc(relative: string) -> string {
	return fmt.aprintf("%s/%s", os.get_env("HOME", context.temp_allocator), relative)
}

@(private)
world_named :: proc(name: string) -> ^World {
	for &world in WORLDS {
		if strings.equal_fold(world.name, name) {
			return &world
		}
	}
	return nil
}

@(private)
world_names :: proc() -> string {
	names := make([]string, len(WORLDS), context.temp_allocator)
	for world, i in WORLDS {
		names[i] = world.name
	}
	return strings.join(names, ", ")
}

// label_of is what a report calls the source of that name.
@(private)
label_of :: proc(name: string) -> string {
	world := world_named(name)
	return world.label if world != nil else shown(name)
}

@(private)
source_of :: proc(world: ^World) -> Source {
	roots := make([dynamic]string)
	for root in world.roots {
		if path := under(root); os.exists(path) {
			append(&roots, path)
		}
	}
	return {world = world, name = world.name, label = world.label, roots = roots[:]}
}

// found is every world on this machine, the last used first. No file is opened.
@(private)
found :: proc() -> []Source {
	Dated :: struct {
		source: Source,
		used:   time.Time,
	}
	all := make([dynamic]Dated, context.temp_allocator)
	for &world in WORLDS {
		here := false
		for path in world.evidence {
			here ||= os.exists(under(path))
		}
		if here {
			append(&all, Dated{source_of(&world), changed(under(world.used if world.used != "" else world.evidence[0]))})
		}
	}
	slice.stable_sort_by(all[:], proc(a, b: Dated) -> bool {return time.diff(b.used, a.used) > 0})
	sources := make([]Source, len(all))
	for one, i in all {
		sources[i] = one.source
	}
	return sources
}

@(private)
changed :: proc(path: string) -> time.Time {
	info, err := os.stat(path, context.temp_allocator)
	return info.modification_time if err == nil else {}
}

// shown is a path as the person writes it.
@(private)
shown :: proc(path: string) -> string {
	user := os.get_env("HOME", context.temp_allocator)
	if user != "" && strings.has_prefix(path, fmt.tprintf("%s/", user)) {
		return fmt.aprintf("~%s", path[len(user):])
	}
	return path
}
