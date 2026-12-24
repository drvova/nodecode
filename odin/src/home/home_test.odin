package home

import "../wire"
import "core:os"
import "core:strings"
import "core:testing"

@(private = "file")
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
	_, problem = provider(with(`{"providers": {"x": {"sdk": "google"}}}`), "x", "m")
	testing.expect(t, strings.contains(problem, "does not have yet"), problem)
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
