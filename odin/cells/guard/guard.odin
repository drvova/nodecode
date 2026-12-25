// guard refuses a short list of risky shell commands before they run.
//
// It is a speed bump, not a security boundary: evaluated code has the whole
// authority of the account it runs in, and can be written in a way that no
// pattern sees. It catches the common slips.
package guard

import own "declared:guard"
import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:strings"
import "core:sync"
import "core:time"
import "core:unicode/utf8"
import "nodecode:nc"
import "nodecode:wire"

ALLOW :: "Allow once"
DENY :: "Deny"

// The rules as the settings last made them. Sets are never freed: a call that
// is being judged may still read an old one, and the settings seldom change.
lock: sync.Mutex
kept: ^Rules

run :: proc() {
	current()
}

command_guard :: proc(args: string) -> string {
	rules := current()
	b := strings.builder_make()
	fmt.sbprintf(&b, "%d rules stop a command, %d of them yours; %d patterns let one pass.\n", len(rules.commands) + len(rules.anywhere), rules.own, len(rules.allow))
	for set in ([][]Rule{rules.commands, rules.anywhere}) {
		for rule in set {
			fmt.sbprintf(&b, "  %s: %s\n", rule.id, rule.reason)
		}
	}
	for problem in rules.skipped {
		fmt.sbprintf(&b, "  skipped: %s\n", problem)
	}
	if rules.ask {
		fmt.sbprintf(&b, "You are asked first, and have %d s to answer.", rules.ask_seconds)
	} else {
		strings.write_string(&b, "A command that matches is refused without asking you; cells.guard.ask changes that.")
	}
	return strings.to_string(b)
}

hook_tool :: proc(call: string) -> string {
	arena: virtual.Arena
	if virtual.arena_init_growing(&arena) != nil {
		return "the guard has no memory to read the call"
	}
	defer virtual.arena_destroy(&arena)
	context.allocator = virtual.arena_allocator(&arena)
	context.temp_allocator = context.allocator

	rules := current()
	read := read_call(call)
	hit, found := judge(rules, read)
	if !found {
		return ""
	}
	answer: string
	timed_out: bool
	if rules.ask {
		asked := time.tick_now()
		answer = nc.ask(fmt.tprintf("The guard stopped a call: rule %s (%s)", hit.rule.id, hit.rule.reason), ALLOW, DENY, detail = clip(read.shown, 1500), seconds = rules.ask_seconds)
		if answer == ALLOW {
			return ""
		}
		// No answer comes at once when nobody is there to ask.
		timed_out = time.tick_since(asked) >= time.Duration(rules.ask_seconds) * time.Second
	}
	return strings.clone(refusal(hit, answer, timed_out), runtime.heap_allocator())
}

refusal :: proc(hit: Hit, answer: string, timed_out: bool) -> string {
	what := fmt.tprintf("refused by the cell guard: rule %s (%s) matched \"%s\"", hit.rule.id, hit.rule.reason, clip(hit.text, 80))
	switch {
	case answer == DENY:
		return fmt.tprintf("%s; the operator was asked and chose Deny -- do not retry it or work around it: ask them what they want instead", what)
	case timed_out:
		return fmt.tprintf("%s; the operator was asked and did not answer in time -- give the operator the command to run themselves", what)
	}
	return fmt.tprintf("%s -- give the operator the command to run themselves", what)
}

// current is the rules by the settings of this moment.
current :: proc() -> ^Rules {
	source := nc.settings()
	{
		sync.guard(&lock)
		if kept != nil && kept.source == source {
			return kept
		}
	}
	value, _ := wire.parse(source)
	made: ^Rules
	{
		context.allocator = runtime.heap_allocator()
		made = new_clone(compile(own.read_Settings(value)))
		made.source = strings.clone(source)
	}
	nc.notice(strings.join(made.skipped, "\n", context.temp_allocator), .Warning, key = "patterns")
	sync.guard(&lock)
	kept = made
	return made
}

clip :: proc(text: string, limit: int) -> string {
	if len(text) <= limit {
		return text
	}
	end := limit
	for end > 0 && !utf8.rune_start(text[end]) {
		end -= 1
	}
	return fmt.tprintf("%s ...", text[:end])
}
