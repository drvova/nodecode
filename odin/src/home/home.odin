// home finds the folder nodecode keeps its settings in, and reads them.
//
// The files are the Lisp build's own: config.jsonc, auth.json and AGENTS.md are
// shared, so a provider connected there works here. What this build writes
// lives apart, under odin/, and no Lisp file is ever written.
package home

import "../proc_run"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:time"

Home :: struct {
	root:   string,
	config: wire.Value,
	auth:   wire.Value,
}

Dialect :: enum {
	Openai_Completions,
	Anthropic,
}

// Everything a request needs to know about where it goes.
Provider :: struct {
	id, model: string,
	dialect:   Dialect,
	endpoint:  string,
	key:       string,
	proxy:     string,
	// The model's context in tokens; 0 when nothing says.
	window:    int,
	effort:    string,
	// The rungs the config declares for the model, weakest first; empty when it declares none.
	efforts:   []string,
	idle:      time.Duration,
	request_retries, stream_retries: int,
}

DEFAULT_IDLE_MS :: 120_000
DEFAULT_REQUEST_RETRIES :: 4
DEFAULT_STREAM_RETRIES :: 5

MAX_AUTH_BYTES :: 1024 * 1024

// open reads the home's settings. A file that is there and cannot be read or
// parsed is an error: falling back to defaults would hide the person's own keys.
open :: proc(profile := "") -> (home: Home, problem: string) {
	base := os.get_env("HOME", context.temp_allocator)
	if base == "" {
		return {}, "HOME is not set"
	}
	if profile != "" && (strings.contains_any(profile, "/\\") || profile[0] == '.') {
		return {}, fmt.aprintf("%s is not a profile name", profile)
	}
	home.root = fmt.aprintf("%s/.nodecode/profiles/%s", base, profile) if profile != "" else fmt.aprintf("%s/.nodecode", base)
	if profile != "" && !os.is_directory(home.root) {
		return {}, fmt.aprintf("no profile named %s in %s/.nodecode/profiles", profile, base)
	}
	if home.config, problem = read_settings(home, "config.jsonc", true); problem != "" {
		return
	}
	home.auth, problem = read_settings(home, "auth.json", false)
	return
}

// captures says whether a session's folder is copied for undo, which
// workspace.captures in the config turns off.
captures :: proc(home: Home) -> bool {
	wanted, said := wire.at(home.config, "workspace", "captures").(bool)
	return wanted || !said
}

path :: proc(home: Home, relative: string, allocator := context.allocator) -> string {
	return fmt.aprintf("%s/%s", home.root, relative, allocator = allocator)
}

@(private)
read_settings :: proc(home: Home, name: string, relaxed: bool) -> (value: wire.Value, problem: string) {
	file := path(home, name, context.temp_allocator)
	if !os.exists(file) {
		return nil, ""
	}
	data, err := os.read_entire_file(file, context.temp_allocator)
	if err != nil {
		return nil, fmt.aprintf("%s cannot be read: %v", file, err)
	}
	if !relaxed && len(data) > MAX_AUTH_BYTES {
		return nil, fmt.aprintf("%s is over 1 MiB", file)
	}
	if len(strings.trim_space(string(data))) == 0 {
		return nil, ""
	}
	ok: bool
	value, ok = wire.parse(string(data), relaxed)
	if !ok || wire.object(value) == nil {
		return nil, fmt.aprintf("%s is not a JSON object", file)
	}
	return value, ""
}

// provider resolves which model a turn runs on and how to reach it. The rules
// are docs/models.mdx's. Not yet ported: the models.dev catalog, so a provider
// that only the catalog knows needs `sdk` and `base_url` in the config.
provider :: proc(home: Home, id := "", model := "") -> (p: Provider, problem: string) {
	p.id = id if id != "" else first_set(env("NODECODE_PROVIDER"), wire.str(home.config, "general", "default_model", "provider"))
	p.model = model if model != "" else first_set(env("NODECODE_MODEL"), wire.str(home.config, "general", "default_model", "model"))
	p.effort = wire.str(home.config, "general", "default_model", "effort")
	if p.id == "" || p.model == "" {
		return {}, fmt.aprintf(
			"no model is set. Name one in %s/config.jsonc:\n  {{\"general\": {{\"default_model\": {{\"provider\": \"anthropic\", \"model\": \"MODEL\"}}}}}}",
			home.root,
		)
	}
	entry := wire.at(home.config, "providers", p.id)

	sdk := wire.str(entry, "sdk")
	for listed in wire.array(entry, "models") {
		if wire.str(listed, "id") != p.model {
			continue
		}
		sdk = first_set(wire.str(listed, "sdk"), sdk)
		p.window = max(0, wire.integer(listed, "context_window"))
		for option in wire.array(listed, "reasoning_options") {
			if wire.str(option, "type") == "effort" {
				rungs := make([dynamic]string)
				for rung in wire.array(option, "values") {
					append(&rungs, wire.str(rung))
				}
				p.efforts = rungs[:]
			}
		}
	}
	name := first_set(sdk, p.id)
	switch name {
	case "anthropic":
		p.dialect = .Anthropic
	case "openai-completions":
		p.dialect = .Openai_Completions
	case "openai-responses", "openai", "google":
		return {}, fmt.aprintf("providers.%s speaks %s, which the Odin port does not have yet: anthropic and openai-completions work", p.id, name)
	case:
		return {}, fmt.aprintf("providers.%s.sdk is %q: set it to anthropic or openai-completions", p.id, sdk)
	}

	p.endpoint = env("NODECODE_ENDPOINT")
	if p.endpoint == "" {
		base := strings.trim_right(wire.str(entry, "base_url"), "/")
		switch {
		case base != "":
			p.endpoint = fmt.aprintf("%s%s", base, "/messages" if p.dialect == .Anthropic else "/chat/completions")
		case p.id == "anthropic":
			p.endpoint = "https://api.anthropic.com/v1/messages"
		case p.id == "openai-completions":
			p.endpoint = "https://opencode.ai/zen/v1/chat/completions"
		case:
			return {}, fmt.aprintf("set providers.%s.base_url", p.id)
		}
	}
	if p.key, problem = credential(home, p); problem != "" {
		return
	}
	if asked := env("NODECODE_CONTEXT_TOKENS"); asked != "" {
		tokens, ok := strconv.parse_int(asked)
		if !ok || tokens <= 0 {
			return {}, fmt.aprintf("NODECODE_CONTEXT_TOKENS is %q, not a number of tokens", asked)
		}
		p.window = tokens
	}
	p.proxy = wire.str(entry, "proxy")
	p.idle = time.Duration(wire.integer(entry, "stream_idle_timeout_ms") or_else DEFAULT_IDLE_MS) * time.Millisecond
	p.request_retries = max(0, wire.integer(entry, "request_max_retries") or_else DEFAULT_REQUEST_RETRIES)
	p.stream_retries = max(0, wire.integer(entry, "stream_max_retries") or_else DEFAULT_STREAM_RETRIES)
	return p, ""
}

// credential takes the first key found, in the order docs/models.mdx lists.
@(private)
credential :: proc(home: Home, p: Provider) -> (key, problem: string) {
	configured := first_set(env("NODECODE_API_KEY"), wire.str(home.config, "providers", p.id, "api_key"))
	if strings.has_prefix(configured, "!") {
		r := proc_run.run({argv = {"sh", "-lc", configured[1:]}, timeout = 10 * time.Second, stdout_only = true})
		found := strings.trim_space(r.output)
		if r.ending != .Exited || r.exit_code != 0 || found == "" {
			// The command is not repeated: it may itself hold a secret.
			return "", fmt.aprintf("the command that prints %s's key failed (%v, exit %d)", p.id, r.ending, r.exit_code)
		}
		return found, ""
	}
	upper, _ := strings.replace_all(strings.to_upper(p.id, context.temp_allocator), "-", "_", context.temp_allocator)
	return first_set(
		configured,
		wire.str(home.auth, "api_keys", p.id, "key"),
		env(fmt.tprintf("%s_API_KEY", upper)),
		env("ANTHROPIC_API_KEY" if p.dialect == .Anthropic else "OPENAI_API_KEY"),
		env("ANTHROPIC_AUTH_TOKEN") if p.id == "anthropic" else "",
		"public",
	), ""
}

// instructions is the text of AGENTS.md files a session in `folder` runs
// under: the home's own first, then every project file from the farthest
// folder to the nearest, so the nearest has the last word.
instructions :: proc(home: Home, folder: string) -> string {
	b := strings.builder_make()
	own := path(home, "AGENTS.md", context.temp_allocator)
	add_file(&b, "operator-rules", {own})

	files := make([dynamic]string, context.temp_allocator)
	here := folder
	for _ in 0 ..< 64 {
		for name in ([]string{"AGENTS.md", "CLAUDE.md", ".cursorrules"}) {
			file := fmt.tprintf("%s/%s", "" if here == "/" else here, name)
			if os.is_file(file) {
				if file != own {
					inject_at(&files, 0, file)
				}
				break
			}
		}
		slash := strings.last_index_byte(here, '/')
		if here == "/" || slash < 0 {
			break
		}
		here = "/" if slash == 0 else here[:slash]
	}
	add_file(&b, "instructions", files[:])
	return strings.to_string(b)
}

@(private)
add_file :: proc(b: ^strings.Builder, block: string, files: []string) {
	opened := false
	for file in files {
		data, err := os.read_entire_file(file, context.temp_allocator)
		text := strings.trim_space(string(data))
		if err != nil || text == "" {
			continue
		}
		if !opened {
			fmt.sbprintfln(b, "<harness kind=\"%s\">", block)
			opened = true
		}
		fmt.sbprintfln(b, "From %s:\n%s", file, text)
	}
	if opened {
		strings.write_string(b, "</harness>\n")
	}
}

@(private)
env :: proc(name: string) -> string {
	return strings.trim_space(os.get_env(name, context.allocator))
}

@(private)
first_set :: proc(candidates: ..string) -> string {
	for candidate in candidates {
		if trimmed := strings.trim_space(candidate); trimmed != "" {
			return trimmed
		}
	}
	return ""
}
