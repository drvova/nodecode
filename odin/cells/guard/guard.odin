// Refuses risky shell commands before they run, or asks you before each.
//
// In its stricter modes it asks before every command, or every command and change.
// It is a speed bump, not a security boundary: evaluated code has the whole
// authority of the account it runs in, and can be written in a way that no
// pattern sees. It catches the common slips.
package guard

import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

ALLOW :: "Allow once"
DENY :: "Deny"

Settings :: struct {
	deny:        []Deny   `doc:"rules of your own. A gated one reads the commands a call runs, any other the whole call"`,
	allow:       []string `doc:"patterns whose matching text no rule refuses"`,
	mode:        Mode     `default:"risky" doc:"what is stopped: the risky list alone, or you are asked before every command too, or before every command and every file written"`,
	folders:     []string `doc:"folders of your own, in which the mode is risky"`,
	ask:         bool     `doc:"ask Allow once or Deny before refusing; refuse at once when nobody is there to answer"`,
	ask_seconds: int      `default:"120" doc:"how long a question waits for an answer"`,
}

Deny :: struct {
	id:      string `doc:"its name in a refusal"`,
	pattern: string `doc:"a regular expression, matched a line at a time, case ignored"`,
	reason:  string `doc:"what a refusal says of it"`,
	gated:   bool,
}

// The rules as the settings last made them. Sets are never freed: a call that
// is being judged may still read an old one, and the settings seldom change.
lock: sync.Mutex
kept: ^Rules

@(on = "start")
begin :: proc() {
	current()
}

// Shows the mode, the rules and what you allowed.
@(command = "guard")
show :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	rules := current()
	b := strings.builder_make(context.temp_allocator)
	write_mode(&b, rules)
	fmt.sbprintf(&b, "%d rules stop a command, %d of them yours; %d patterns let one pass.\n", len(rules.commands) + len(rules.anywhere), rules.own, len(rules.allow))
	for set in ([][]Rule{rules.commands, rules.anywhere}) {
		for rule in set {
			fmt.sbprintf(&b, "  %s: %s\n", rule.id, rule.reason)
		}
	}
	for problem in rules.skipped {
		fmt.sbprintf(&b, "  skipped: %s\n", problem)
	}
	if _, strict := strictly(rules); rules.ask || strict {
		fmt.sbprintf(&b, "You are asked first, and have %d s to answer.", rules.ask_seconds)
	} else {
		strings.write_string(&b, "A command that matches is refused without asking you; cells.guard.ask changes that.")
	}
	return strings.to_string(b)
}

@(on = "call")
judged :: proc(call: cell.Call) -> string {
	context.allocator = context.temp_allocator
	rules := current()
	read := read_call(call)
	hit, found := judge(rules, read)
	if here, strict := strictly(rules); strict {
		return ask_strictly(rules, read, here, hit, found)
	}
	if !found {
		return ""
	}
	answer: string
	timed_out: bool
	if rules.ask {
		asked := time.tick_now()
		answer = nc.ask(fmt.tprintf("The guard stopped a call: rule %s (%s)", hit.rule.id, hit.rule.reason), ALLOW, DENY, detail = cell.clip(read.shown, 1500, " ..."), seconds = rules.ask_seconds)
		if answer == ALLOW {
			return ""
		}
		// No answer comes at once when nobody is there to ask.
		timed_out = time.tick_since(asked) >= time.Duration(rules.ask_seconds) * time.Second
	}
	return refusal(hit, answer, timed_out)
}

refusal :: proc(hit: Hit, answer: string, timed_out: bool) -> string {
	what := fmt.tprintf("refused by the cell guard: rule %s (%s) matched \"%s\"", hit.rule.id, hit.rule.reason, cell.clip(hit.text, 80, " ..."))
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
	context.allocator = context.temp_allocator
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
		made = new_clone(compile(wire.read(Settings, value)))
		made.source = strings.clone(source)
	}
	nc.notice(strings.join(made.skipped, "\n"), .Warning, key = "patterns")
	sync.guard(&lock)
	kept = made
	return made
}
