package check

import "core:fmt"
import "core:path/slashpath"
import "core:strings"
import "nodecode:cell"

// How a rule is typed after /check on and /check off.

FIRST :: `/check on "COMMAND"        runs it after each round that wrote files
/check on "COMMAND" *.go   only for files that fit
{files} in COMMAND stands for the files that were written`

NOWHERE :: "rules belong to a session's folder, and there is none here"

// typed reads one, and finds the folder it is for. The rule is none when nothing is typed.
typed :: proc(text: string) -> (rule: Rule, folder, problem: string) {
	if text != "" {
		closed: bool
		if rule.check, rule.files, closed = cell.unquoted(text); !closed || strings.trim_space(rule.check) == "" {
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

is_pattern :: proc(text: string) -> bool {
	_, err := slashpath.match(text, "a")
	return err == nil && !strings.contains(text, " ")
}
