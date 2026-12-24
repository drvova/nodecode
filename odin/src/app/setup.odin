package main

import "../client"
import "../home"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sys/posix"

// join_chat sets a channel up: it says what the chat asks of its person, takes
// the secrets, and leaves the rest to the organism.
@(private)
join_chat :: proc(root, name: string) -> ! {
	h, problem := home.open(root)
	if problem != "" {
		quit(1, "%s", problem)
	}
	link: ^client.Link
	if link, problem = client.open({home = h, version = VERSION}); problem != "" {
		quit(1, "%s", problem)
	}
	client.listen(link, nil, proc(data: rawptr, event: client.Event) {})
	form: wire.Value
	if form, problem = client.ask(link, "channel_form", "", {"name", name}); problem != "" {
		quit(1, "%s", problem)
	}
	if steps := wire.str(form, "text"); steps != "" {
		fmt.printfln("%s\n", plain(steps))
	}
	b := strings.builder_make()
	strings.write_string(&b, `"secrets":{`)
	for s in wire.array(form, "secrets") {
		key := wire.str(s, "key")
		secret := hidden_line(fmt.tprintf("%s, %s: ", key, wire.str(s, "about")))
		if secret == "" {
			quit(1, "nothing is set up without %s", key)
		}
		wire.str_member(&b, key, secret)
	}
	strings.write_byte(&b, '}')
	fmt.println("connecting ...")
	said: wire.Value
	said, problem = client.ask(link, "channel_setup", "", {"name", name}, raw = strings.to_string(b))
	if problem != "" {
		quit(1, "%s", problem)
	}
	fmt.println(plain(wire.str(said, "text")))
	leave(link, true)
}

// hidden_line reads a line that a terminal does not show.
@(private)
hidden_line :: proc(question: string) -> string {
	before: posix.termios
	hides := posix.tcgetattr(posix.STDIN_FILENO, &before) == .OK
	if hides {
		mode := before
		mode.c_lflag -= {.ECHO}
		posix.tcsetattr(posix.STDIN_FILENO, .TCSAFLUSH, &mode)
		fmt.print(question)
	}
	b := strings.builder_make()
	one: [1]byte
	for {
		n, _ := os.read(os.stdin, one[:])
		if n < 1 || one[0] == '\n' {
			break
		}
		strings.write_byte(&b, one[0])
	}
	if hides {
		posix.tcsetattr(posix.STDIN_FILENO, .TCSANOW, &before)
		fmt.println()
	}
	return strings.trim_space(strings.to_string(b))
}
