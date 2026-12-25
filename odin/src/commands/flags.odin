package commands

import "core:fmt"
import "core:strings"

Flag :: enum {
	profile,
	last,
	ephemeral,
	line,
	version,
	help,
	model,
	effort,
	session,
	seconds,
	json,
	cursor,
	yes,
	print,
	check,
	while_used,
}

// Takes is what a flag takes behind it.
Takes :: enum {
	Nothing,
	Text,
	Profile,
	Model,
	Effort,
	Session,
}

FLAGS := [Flag]struct {
	name, short, value: string,
	takes:              Takes,
} {
	.profile    = {"--profile", "-p", "NAME", .Profile},
	.last       = {name = "--continue", short = "-c"},
	.ephemeral  = {name = "--ephemeral"},
	.line       = {name = "--line"},
	.version    = {name = "--version"},
	.help       = {name = "--help", short = "-h"},
	.model      = {"--model", "-m", "PROVIDER/MODEL", .Model},
	.effort     = {"--effort", "-e", "LEVEL", .Effort},
	.session    = {"--session", "", "ID", .Session},
	.seconds    = {"--seconds", "", "N", .Text},
	.json       = {name = "--json"},
	.cursor     = {"--cursor", "", "N", .Text},
	.yes        = {name = "--yes"},
	.print      = {name = "--print"},
	.check      = {name = "--check"},
	.while_used = {name = "--while-used"},
}

// LAUNCH are the flags that go ahead of a command, or without one.
LAUNCH := []Offered {
	{.profile, "use ~/.nodecode/profiles/NAME; default is ~/.nodecode. Without it, NODECODE_HOME or the active profile"},
	{.last, "go on with the session last used in this folder"},
	{.ephemeral, "keep the session in memory only"},
	{.line, "the shell line by line, as on a terminal that is TERM=dumb"},
	{.version, "print the version"},
	{.help, "print this"},
}

Given :: struct {
	flags: bit_set[Flag],
	value: [Flag]string,
}

flags_in :: proc(offered: []Offered) -> (flags: bit_set[Flag]) {
	for o in offered {
		flags += {o.flag}
	}
	return
}

// flag_named is the flag that a word is, long or short.
flag_named :: proc(word: string) -> (flag: Flag, known: bool) {
	for f, each in FLAGS {
		if word == f.name || word == f.short && word != "" {
			return each, true
		}
	}
	return
}

// flag_at takes the flag that args[i] is, with the word behind it that is its value.
// i is moved to the last word taken. known is false for a word that is no flag.
flag_at :: proc(given: ^Given, args: []string, i: ^int) -> (problem: string, known: bool) {
	word := args[i^]
	flag := flag_named(word) or_return
	if FLAGS[flag].takes != .Nothing {
		if i^ + 1 == len(args) || args[i^ + 1] == "" {
			return fmt.tprintf("%s needs a value", word), true
		}
		i^ += 1
		if flag == .profile && flag in given.flags {
			return fmt.tprintf("-p names a second profile, %s; a launch runs one", args[i^]), true
		}
		given.value[flag] = args[i^]
	}
	given.flags += {flag}
	return "", true
}

// misplaced says of a flag that does not go with a command, nil being the shell, where
// it does go.
misplaced :: proc(command: Maybe(Name), given: bit_set[Flag]) -> string {
	allowed := flags_in(LAUNCH)
	if name, there := command.?; there {
		allowed = flags_in(COMMANDS[name].word.flags) + {.profile, .help, .version}
	}
	for flag in given - allowed {
		places := make([dynamic]string, context.temp_allocator)
		if flag in flags_in(LAUNCH) {
			append(&places, "the shell")
		}
		for c, name in COMMANDS {
			if flag in flags_in(c.word.flags) && !(flag == .ephemeral && name == .serve) {
				append(&places, name_of(name))
			}
		}
		listed := places[0]
		if last := len(places) - 1; last > 0 {
			listed = fmt.tprintf("%s or %s", strings.join(places[:last], ", ", context.temp_allocator), places[last])
		}
		return fmt.tprintf("%s goes with %s", FLAGS[flag].name, listed)
	}
	return ""
}
