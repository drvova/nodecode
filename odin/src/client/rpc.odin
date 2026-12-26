package client

import "../gateway"
import "../messages"
import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"

// rpc carries a program's lines to the gateway and the gateway's lines back, as
// they are. It answers the exit code: 0 once stdin ends, 1 when the gateway goes.
rpc :: proc(options: Options, session, folder: string, cursor: int) -> int {
	link, problem := open(options)
	if problem != "" {
		fmt.eprintfln("nodecode: %s", problem)
		return 1
	}
	link.once = true
	link.on_line = proc(data: rawptr, line: string) {
		// The hand of this process that a program may close first.
		if !print_line(line) {
			os.exit(1)
		}
	}
	listen(link, nil, proc(data: rawptr, event: Event) {
		if event.kind == .Gone {
			fmt.eprintfln("nodecode: %s", event.text)
			os.exit(1)
		}
	})
	id := session
	if id == "" {
		made: wire.Value
		made, problem = ask(link, .create_session, "", {"cwd", folder})
		id = strings.clone(wire.str(made, "session_id"))
	} else {
		_, problem = ask(link, .get_state, id)
	}
	if problem != "" {
		fmt.eprintfln("nodecode: %s", problem)
		return 1
	}
	link.session = id
	follow(link, cursor)

	lines := sys.Lines{fd = sys.STDIN}
	for {
		free_all(context.temp_allocator)
		line, ok := sys.next_line(&lines)
		if !ok {
			break
		}
		if line = strings.trim_space(line); line == "" {
			continue
		}
		text, refused := completed(line, id)
		if refused != "" {
			print_line(gateway.refusal(refused))
		} else if !send(link, text) {
			break
		}
	}
	close(link)
	return 0
}

// completed gives a program's command the ids it left out.
@(private)
completed :: proc(line, session: string) -> (text, refused: string) {
	command, ok := wire.parse(line, false, context.temp_allocator)
	if !ok || !wire.is_object(command) {
		return "", "a command is one JSON object"
	}
	name := wire.str(command, "type")
	if name == "" {
		return "", "type must be a non-empty string"
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	// One that is not known goes on as it is, and the gateway says so.
	kind, known := messages.asked(name)
	if !known || kind != .set_session_subscriptions {
		if wire.str(command, "command_id") == "" {
			wire.str_member(&b, "command_id", new_command())
		}
		if wire.str(command, "session_id") == "" && wire.str(command, "request", "session_id") == "" && (!known || kind != .create_session && kind != .list_sessions) {
			wire.str_member(&b, "session_id", session)
		}
	}
	// A key given twice is the last one, so an empty one of the program's must not follow.
	object := wire.object(command)
	for key, value in object {
		if given, is_text := value.(string); is_text && given == "" && (key == "command_id" || key == "session_id") {
			continue
		}
		wire.member(&b, key)
		wire.encode(&b, value)
	}
	strings.write_string(&b, "}\n")
	return strings.to_string(b), ""
}

@(private)
print_lock: sync.Mutex

// print_line writes a whole line to stdout, whichever thread it comes from.
@(private)
print_line :: proc(line: string) -> bool {
	sync.guard(&print_lock)
	if strings.has_suffix(line, "\n") {
		return sys.write_all(sys.STDOUT, line)
	}
	return sys.write_all(sys.STDOUT, strings.concatenate({line, "\n"}, context.temp_allocator))
}
