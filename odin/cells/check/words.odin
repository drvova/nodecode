package check

import "core:path/slashpath"
import "core:strings"

// How what the person types after /check is read.

USAGE :: `/check on "COMMAND" [PATTERN] runs a command after each round that wrote files the pattern fits, such as *.go; {files} in it stands for those files. /check off ["COMMAND"], /check on, /check now`

word_of :: proc(text: string) -> (word, rest: string) {
	end := strings.index_any(text, " \t\r\n")
	if end < 0 {
		return text, ""
	}
	return text[:end], strings.trim_space(text[end:])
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
