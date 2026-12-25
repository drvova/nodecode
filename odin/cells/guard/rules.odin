package guard

import own "declared:guard"
import "core:fmt"
import "core:strings"
import "core:text/regex"
import "core:text/regex/virtual_machine"
import "core:unicode/utf8"

// A pattern reads one command, or one line of a call, at a time: ^ is where that
// begins, so an argument that spells a dangerous word is never where a rule looks.
// A wrapper that is known is stepped over (env sudo rm), and an assignment too.
START :: `^(?:` + WRAPPER + `|timeout\s+\S+\s+|\w+=\S+\s+)*`
WRAPPER :: `(?:sudo|doas|env|nohup|exec|command|nice|time)\s+`
DEVICE :: `/dev/(?:sd|nvme|disk|mmcblk|vd|xvd|hd)\w*`
// The root, a top-level folder, home, and the folder a session runs in or its
// parents: never the scratch folder beside it.
CRITICAL :: `(?:\$\{?HOME\}?/?\*?|~/?\*?|/(?:\*|\.\.?)?|` +
	`/(?:home|root|usr|etc|var|opt|srv|boot|data|tmp|lib|bin|sbin)(?:/\*|/\.\.?|/)?|` +
	`/home/[\w.@%-]+/?|\.\.?(?:/\.\.?)*(?:/\*)?|\*/?)`
GIT :: START + `git\b(?:\s+-[\w-]+(?:=\S+|\s+\S+)?)*\s+`

Built_In :: struct {
	id, reason, pattern: string,
	// What the command after it must match as well.
	next:                string,
}

@(rodata)
COMMAND_RULES := []Built_In {
	{id = "rm-critical", reason = "deletion of a critical path (the root, a top-level folder, home, or a parent directory)", pattern = START + `(?:rm|rmdir)\b(?:\s+-[\w-]+)*\s+` + CRITICAL + `(?:\s|$)`},
	{id = "privilege", reason = "privilege escalation", pattern = START + `(?:sudo|doas)\b`},
	{id = "world-writable", reason = "world-writable permissions", pattern = START + `(?:chmod|chown)\b.*\b777\b`},
	{id = "mkfs", reason = "filesystem creation", pattern = START + `mkfs(?:\.[\w-]+)?\b`},
	{id = "dd-to-device", reason = "dd onto a device node", pattern = START + `dd\b.*\bof=` + DEVICE},
	{id = "redirect-device", reason = "redirect onto a device node", pattern = `>\s*` + DEVICE},
	{id = "curl-pipe-shell", reason = "download piped straight into a shell", pattern = START + `(?:curl|wget)\b.*`, next = `^(?:` + WRAPPER + `)*(?:ba|z)?sh\b`},
	{id = "host-power", reason = "host power state", pattern = START + `(?:(?:shutdown|reboot|halt|poweroff)\b|systemctl\s+(?:poweroff|reboot|halt|shutdown)\b)`},
	{id = "git-reset-hard", reason = "discards uncommitted work", pattern = GIT + `reset\s+--?(?:[\w-]+\s+)*(?:hard|keep)\b`},
	{id = "git-clean", reason = "discards untracked files", pattern = GIT + `clean\s+-[\w-]*f[\w-]*\b`},
	{id = "git-push-force", reason = "force push", pattern = GIT + `push\b.*(?:--force\b|--force-with-lease\b|\s-f\b|\s+\+\S)`},
	{id = "git-discard", reason = "discards working-tree changes", pattern = GIT + `(?:checkout|restore)\b(?:\s+--)?\s+\.(?:\s|$)`},
}

// It reads the whole call: the separators that part commands are what it is made of.
@(rodata)
FORK_BOMB := Built_In {
	id      = "fork-bomb",
	reason  = "fork bomb",
	pattern = `:\(\)\s*\{.*\|.*&.*\}\s*;\s*:`,
}

Rule :: struct {
	id, reason:    string,
	pattern, next: regex.Regular_Expression,
	has_next:      bool,
}

Rules :: struct {
	// The settings they were made from.
	source:             string,
	// Those that read the commands a call runs, and those that read all of it.
	commands, anywhere: []Rule,
	allow:              []regex.Regular_Expression,
	// The operator's.
	own:                int,
	skipped:            []string,
	ask:                bool,
	ask_seconds:        int,
	mode:               Mode,
	// In these the mode is Risky.
	folders:            []string,
}

Hit :: struct {
	rule: Rule,
	text: string,
}

// compile makes the rules once. A pattern that cannot be read is skipped and
// named: one bad rule must not take the others down.
compile :: proc(s: own.Settings) -> (rules: Rules) {
	built_in :: proc(b: Built_In) -> Rule {
		rule := Rule{id = b.id, reason = b.reason, has_next = b.next != ""}
		err: regex.Error
		rule.pattern, err = expression(b.pattern)
		assert(err == nil, b.id)
		if rule.has_next {
			rule.next, err = expression(b.next)
			assert(err == nil, b.id)
		}
		return rule
	}
	commands, anywhere: [dynamic]Rule
	allow: [dynamic]regex.Regular_Expression
	skipped: [dynamic]string
	for b in COMMAND_RULES {
		append(&commands, built_in(b))
	}
	append(&anywhere, built_in(FORK_BOMB))
	for entry, i in s.deny {
		id := entry.id.? or_else fmt.tprintf("rule-%d", i + 1)
		pattern := entry.pattern.? or_else ""
		if pattern == "" {
			append(&skipped, fmt.aprintf("the rule %s has no pattern", id))
			continue
		}
		made, err := expression(pattern)
		if err != nil {
			append(&skipped, fmt.aprintf("the pattern of the rule %s cannot be read: %s: %v", id, pattern, err))
			continue
		}
		rule := Rule{id = strings.clone(id), reason = strings.clone(entry.reason.? or_else id), pattern = made}
		append(&commands if entry.gated else &anywhere, rule)
		rules.own += 1
	}
	for pattern in s.allow {
		made, err := expression(pattern)
		if err != nil || pattern == "" {
			append(&skipped, fmt.aprintf("the allow pattern %q cannot be read: %v", pattern, err))
			continue
		}
		append(&allow, made)
	}
	rules.commands, rules.anywhere, rules.allow, rules.skipped = commands[:], anywhere[:], allow[:], skipped[:]
	rules.ask, rules.ask_seconds = s.ask, clamp(s.ask_seconds, 5, 3600)
	rules.mode, _ = mode_named(s.mode)
	folders := make([]string, len(s.folders))
	for folder, i in s.folders {
		folders[i] = strings.clone(folder)
	}
	rules.folders = folders
	return
}

@(private)
expression :: proc(pattern: string) -> (regex.Regular_Expression, regex.Error) {
	// In a group, a # is itself and not the start of a comment.
	return regex.create(fmt.tprintf("(?:%s)", pattern), {.Case_Insensitive, .Unicode})
}

// judge finds the first rule, in the order of the table, that something in the
// call matches outside of what the operator allows.
judge :: proc(rules: ^Rules, call: Call) -> (hit: Hit, found: bool) {
	for rule in rules.commands {
		for command in call.commands {
			if hit, found = first_hit(rule, command, rules.allow); found {
				return
			}
		}
	}
	for rule in rules.anywhere {
		if hit, found = first_hit(rule, call.lines, rules.allow); found {
			return
		}
	}
	return
}

@(private)
first_hit :: proc(rule: Rule, lines: []string, allow: []regex.Regular_Expression) -> (hit: Hit, found: bool) {
	for line, i in lines {
		if rule.has_next {
			if i + 1 == len(lines) {
				break
			}
			if _, _, follows := match(rule.next, lines[i + 1], 0); !follows {
				continue
			}
		}
		at := 0
		for at <= len(line) {
			start, end := match(rule.pattern, line, at) or_break
			if !allowed(allow, line, start, end) {
				return {rule, line[start:end]}, true
			}
			at = after(line, start, end)
		}
	}
	return
}

// allowed says whether one match of an allow pattern covers all of the text. One
// that only stands beside it exempts nothing.
@(private)
allowed :: proc(allow: []regex.Regular_Expression, line: string, start, end: int) -> bool {
	for pattern in allow {
		at := 0
		for at <= start {
			from, to := match(pattern, line, at) or_break
			if from <= start && end <= to {
				return true
			}
			at = after(line, from, to)
		}
	}
	return false
}

@(private)
after :: proc(line: string, start, end: int) -> int {
	if end > start {
		return end
	}
	_, size := utf8.decode_rune(line[end:])
	return end + max(size, 1)
}

// match finds the first match at or after a place, without blanks at its end.
// regex's own iterator is not used: it goes on from where its last search gave
// up, which may be past the end of the match, and sees no word before that.
@(private)
match :: proc(pattern: regex.Regular_Expression, line: string, at: int) -> (start, end: int, found: bool) {
	context.allocator = context.temp_allocator
	vm := virtual_machine.create(pattern.program, line)
	vm.class_data = pattern.class_data
	vm.string_pointer = at
	if at > 0 {
		vm.current_rune, _ = utf8.decode_last_rune(line[:at])
	}
	saved, ok := virtual_machine.run(&vm, true)
	if !ok {
		return
	}
	start, end = saved[0], saved[1]
	return start, start + len(strings.trim_right_space(line[start:end])), true
}
