package check

import "core:fmt"
import "core:path/slashpath"
import "core:strings"
import "nodecode:cell"

// How a rule is typed after /check on and /check off.

FIRST :: `/check on "COMMAND" [PATTERN] runs a command after each round that wrote files the pattern fits, such as *.go; {files} in it stands for those files`

NOWHERE :: "rules belong to a session's folder, and there is none here"

// typed reads one, and finds the folder it is for. The rule is none when nothing is typed.
typed :: proc(text: string) -> (rule: Rule, folder, problem: string) {
	if text != "" {
		closed: bool
		if rule.check, rule.files, closed = unquoted(text); !closed || strings.trim_space(rule.check) == "" {
			return {}, "", `the command goes in quotes, such as "go vet" *.go`
		}
		if rule.files == "" {
			rule.files = "*"
		}
		if !is_pattern(rule.files) {
			return {}, "", fmt.tprintf("%s is no pattern of files, such as *.go", rule.files)
		}
	}
	about, there := cell.session()
	return rule, about.folder, "" if there else NOWHERE
}

// unquoted reads a command in quotes. In double ones \" is a quote, and every
// other backslash is the shell's.
unquoted :: proc(text: string) -> (command, rest: string, closed: bool) {
	mark := text[0]
	if mark != '"' && mark != '\'' {
		return
	}
	b := strings.builder_make(context.temp_allocator)
	for i := 1; i < len(text); i += 1 {
		if mark == '"' && strings.has_prefix(text[i:], `\"`) {
			i += 1
		} else if text[i] == mark {
			return strings.to_string(b), strings.trim_space(text[i + 1:]), true
		}
		strings.write_byte(&b, text[i])
	}
	return
}

is_pattern :: proc(text: string) -> bool {
	_, err := slashpath.match(text, "a")
	return err == nil && !strings.contains(text, " ")
}
