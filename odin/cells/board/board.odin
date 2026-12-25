// board lets sessions read each other's posts. A session joins a board by its
// name, and what others post there reaches it with its next model request.
// Nothing runs while a session is idle but one thing: a post that names it as
// @ID starts its turn.
package board

import own "declared:board"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// Who /board post writes as. No session has such an id.
OPERATOR :: "operator"
// How many posts /board shows.
RECENT :: 10

tool_board :: proc(call: own.Board_Call) -> string {
	session := nc.session()
	switch call.action {
	case "join":
		return join(session, call.name.? or_else "")
	case "leave":
		return leave(session)
	}
	return post(session, session, call.text.? or_else "", hop_of(session))
}

command_board :: proc(args: string) -> string {
	session := nc.session()
	text := strings.trim_space(args)
	verb, _, rest := strings.partition(text, " ")
	switch verb {
	case "":
		return state(session)
	case "off":
		return leave(session)
	case "post":
		return post(session, OPERATOR, rest, 0)
	}
	return join(session, text)
}

hook_news :: proc(at: string) -> string {
	ready()
	return news(nc.session())
}

// ready reads what is kept, the first time anything is asked.
ready :: proc() {
	if !sync.atomic_load(&opened) {
		open(nc.data())
	}
}

join :: proc(session, wanted: string) -> string {
	ready()
	name := strings.to_lower(strings.trim_space(wanted), context.temp_allocator)
	if !is_name(name) {
		return fmt.tprintf("ERROR: %q is no name for a board: small letters, digits, . _ and -, at most %d, a letter or digit first", wanted, NAME_LENGTH)
	}
	if problem := enter(session, name, time.now()); problem != "" {
		return fmt.tprintf("ERROR: %s", problem)
	}
	return standing(name)
}

leave :: proc(session: string) -> string {
	ready()
	left, problem := quit(session, time.now())
	switch {
	case problem != "":
		return fmt.tprintf("ERROR: %s", problem)
	case left == "":
		return "this session is on no board"
	}
	return fmt.tprintf("left the board %s", left)
}

// post writes a post and starts the turns of those it names. hop is how many
// boards' wakes in a row led to the turn that posts.
post :: proc(session, author, text: string, hop: int) -> string {
	ready()
	settings := own.settings()
	said := plain(text)
	if n := strings.rune_count(said); n > settings.post_chars {
		return fmt.tprintf("ERROR: a post has at most %d characters (cells.board.post_chars), and this one %d: put the rest in a file and post its path", settings.post_chars, n)
	}
	name, readers, problem := put(session, author, said, time.now())
	if problem != "" {
		return fmt.tprintf("ERROR: %s", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "posted to %s: %d %s it with the next request", name, len(readers), "other reads" if len(readers) == 1 else "others read")
	for reader in readers {
		if reader != session && mentions(said, reader) {
			fmt.sbprintf(&b, "\n%s", wake(reader, name, author, hop + 1, settings.hops))
		}
	}
	return strings.to_string(b)
}

// The words of a wake that count it. hop_of reads them back from the log, where
// they outlast this process.
WAKE :: ", wake "

// wake starts an idle member's turn, and says what came of it.
wake :: proc(member, name, author: string, hop, most: int) -> string {
	about, there := wire.parse(nc.session_about(member), false, context.temp_allocator)
	switch {
	case !there:
		return fmt.tprintf("%s cannot be opened any more", member)
	case wire.at(about, "room").(bool) or_else false:
		return fmt.tprintf("%s answers in a chat room, and is not woken. It reads the post at its next turn", member)
	case is_working(about):
		return fmt.tprintf("%s is working, and reads it at its next round", member)
	case hop > most:
		return fmt.tprintf("%s is not woken: %d in a row is the most (cells.board.hops), until the operator speaks. It reads the post at its next turn", member, most)
	}
	_, problem := nc.session_prompt(member, fmt.tprintf("[board %s%s%d: %s named you in a post, which stands above. Answer on the board, and only if you have something to add.]", name, WAKE, hop, author))
	if problem != "" {
		return fmt.tprintf("%s is not woken: %s", member, problem)
	}
	return fmt.tprintf("woke %s", member)
}

is_working :: proc(about: wire.Value) -> bool {
	return (wire.at(about, "working").(bool) or_else false) || wire.integer(about, "waiting") > 0
}

// hop_of is how many wakes in a row led to the turn that runs in a session.
hop_of :: proc(session: string) -> int {
	about, _ := wire.parse(nc.session_about(session), false, context.temp_allocator)
	turn, _ := wire.parse(nc.turn_about(wire.str(about, "turn")), false, context.temp_allocator)
	return counted(wire.str(turn, "prompt")) if wire.str(turn, "cell") == "board" else 0
}

counted :: proc(prompt: string) -> int {
	_, _, rest := strings.partition(prompt, WAKE)
	number, _, _ := strings.partition(rest, ":")
	return strconv.parse_int(number, 10) or_else 0
}

// standing is a board as a member reads it: its file, and who is on it.
standing :: proc(name: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "board %s: %s\non it:", name, file_of(name))
	for id in members_of(name) {
		about, there := wire.parse(nc.session_about(id), false, context.temp_allocator)
		fmt.sbprintf(&b, "\n  %s", id)
		if title := wire.str(about, "title"); title != "" {
			fmt.sbprintf(&b, "  %s", title)
		}
		if !there {
			strings.write_string(&b, "  (gone)")
		} else if is_working(about) {
			strings.write_string(&b, "  (working)")
		}
	}
	return strings.to_string(b)
}

// state is what /board answers alone.
state :: proc(session: string) -> string {
	ready()
	b := strings.builder_make(context.temp_allocator)
	on := board_of(session)
	if on == "" {
		strings.write_string(&b, "this session is on no board. /board NAME joins one, or makes it")
	} else {
		fmt.sbprintf(&b, "%s\nlast posts:", standing(on))
		posts := recent(on, RECENT)
		if len(posts) == 0 {
			strings.write_string(&b, " none yet")
		}
		for p in posts {
			fmt.sbprintf(&b, "\n  %s", line_of(p))
		}
	}
	others := 0
	for name in names() {
		if name != on {
			fmt.sbprintf(&b, "%s%s", "\nother boards: " if others == 0 else ", ", name)
			others += 1
		}
	}
	return strings.to_string(b)
}
