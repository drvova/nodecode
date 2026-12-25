package main

import "../commands"
import "../gateway"
import "core:fmt"
import "core:strings"

@(private)
USAGE_WIDTH :: 80

// usage is `help`, made of the commands' own texts.
@(private)
usage :: proc() -> string {
	context.allocator = context.temp_allocator
	b := strings.builder_make()
	strings.write_string(&b, `usage: nodecode-odin [-p NAME] [-c | --ephemeral] [--line] [COMMAND]

With no command, opens the shell, on the full screen; ? shows its keys. With a prompt
on standard input, runs that one turn, prints the answer and exits. The first of either
starts the organism all the others share, and it ends with the last of them.

`)
	for c, name in commands.COMMANDS {
		if c.word.about == "" {
			continue
		}
		usage_row(&b, 2, 18, joined(commands.name_of(name), c.word.takes), c.word.about)
		for o in c.word.flags {
			if o.about != "" {
				usage_row(&b, 4, 34, flag_label(o.flag), o.about)
			}
		}
	}
	strings.write_byte(&b, '\n')
	for o in commands.LAUNCH {
		usage_row(&b, 2, 23, flag_label(o.flag), o.about)
	}
	strings.write_string(&b, "\nIn the shell:\n")
	elsewhere := make([dynamic]string)
	for c, name in commands.COMMANDS {
		about := commands.slash_about(name)
		switch {
		case about == "" || c.unsaid:
		case SHELL[name] != nil || c.of == nil && gateway.takes(name):
			also := ""
			for other, each in commands.COMMANDS {
				if other.of == name && !other.unsaid && SHELL[each] == nil {
					also = fmt.tprintf("(also /%s)", commands.name_of(each))
				}
			}
			usage_row(&b, 2, 23, joined(joined(fmt.tprintf("/%s", commands.name_of(name)), c.takes), also), about)
		case c.of == nil:
			append(&elsewhere, fmt.tprintf("/%s", commands.name_of(name)))
		}
	}
	strings.write_string(&b, "and what cells, files and every kept command_NAME add, as /NAME. Ctrl-C stops a turn;\nat the prompt it leaves.\n")
	usage_row(&b, 0, 0, "", fmt.tprintf("The full screen also has %s, !COMMAND to run one here, and @ for files.", strings.join(elsewhere[:], ", ")))
	return strings.to_string(b)
}

@(private)
joined :: proc(a, b: string) -> string {
	return fmt.tprintf("%s %s", a, b) if b != "" else a
}

@(private)
flag_label :: proc(flag: commands.Flag) -> string {
	f := commands.FLAGS[flag]
	return joined(fmt.tprintf("%s, %s", f.short, f.name) if f.short != "" else f.name, f.value)
}

// usage_row is a label, and beside it what it is for, over as many lines as it takes.
@(private)
usage_row :: proc(b: ^strings.Builder, from, column: int, label, about: string) {
	for _ in 0 ..< from {
		strings.write_byte(b, ' ')
	}
	strings.write_string(b, label)
	at := from + len(label)
	first := true
	rest := about
	for word in strings.split_iterator(&rest, " ") {
		gap := 1
		if first && column > 0 {
			gap = max(column - at, 3)
		} else if first {
			gap = 0
		} else if at + 1 + len(word) > USAGE_WIDTH {
			strings.write_byte(b, '\n')
			at, gap = 0, column
		}
		for _ in 0 ..< gap {
			strings.write_byte(b, ' ')
		}
		strings.write_string(b, word)
		at += gap + len(word)
		first = false
	}
	strings.write_byte(b, '\n')
}
