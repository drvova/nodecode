// home finds the folder nodecode keeps its settings in, and reads them.
//
// The files are the Lisp build's own: config.jsonc, auth.json and AGENTS.md are
// shared, so a provider connected there works here. What this build keeps lives
// apart, under odin/. Two things a person asks for change a shared file, each
// only the members it is about: signing in, and choosing a model with /models.
package home

import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"

Home :: struct {
	root:   string,
	config: wire.Value,
	auth:   wire.Value,
}

Dialect :: enum {
	Openai_Completions,
	Openai_Responses,
	Anthropic,
	Google,
	// Amazon Bedrock's own.
	Converse,
	// xAI's own, over gRPC.
	Xai,
	// A vendor's own program, over the Agent Client Protocol.
	Acp,
}

// How closely a model's stream is watched for going in circles.
Watch :: enum {
	Exact,
	Off,
	Semantic,
}

// Everything a request needs to know about where it goes.
Provider :: struct {
	id, model: string,
	dialect:   Dialect,
	way:       Way,
	// The model's name in a request, where it is not model.
	named:     string,
	// Watsonx: what the work is for, and is said in each request.
	project:   string,
	// For google, the base: the model and the method are the request's to add.
	endpoint:  string,
	key:       string,
	proxy:     string,
	// The model's context in tokens; 0 when nothing says. output is the same of an answer.
	window, output: int,
	// The rung it runs at; empty is the model's own default.
	effort:    string,
	// The rungs the model is known to take, weakest first; empty when nothing says.
	efforts:   []string,
	reasons, images: Known,
	watch:     Watch,
	// Whether openai-responses is asked for a summary of the reasoning, and which.
	summary:   string,
	// Whether openai-responses goes over a WebSocket.
	websocket: bool,
	// Acp: what starts it.
	command:   []string,
	idle:      time.Duration,
	request_retries, stream_retries: int,
}

DEFAULT_IDLE_MS :: 120_000
DEFAULT_REQUEST_RETRIES :: 4
DEFAULT_STREAM_RETRIES :: 5

MAX_AUTH_BYTES :: 1024 * 1024

// open reads a home's settings. A file that is there and cannot be read or
// parsed is an error: falling back to defaults would hide the person's own keys.
open :: proc(root: string) -> (home: Home, problem: string) {
	home.root = root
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

// is_on says whether a setting that is a yes or a no is on.
is_on :: proc(home: Home, usual: bool, path: ..string) -> bool {
	return wire.at(home.config, ..path).(bool) or_else usual
}

path :: proc(home: Home, relative: string, allocator := context.allocator) -> string {
	return fmt.aprintf("%s/%s", home.root, relative, allocator = allocator)
}

// read_settings is one of the home's files; nil when it is not there. relaxed
// takes comments and trailing commas.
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
	if !ok || !wire.is_object(value) {
		return nil, fmt.aprintf("%s is not a JSON object", file)
	}
	return value, ""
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
