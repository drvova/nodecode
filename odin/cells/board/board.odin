// board lets sessions read each other's posts. A session joins a board by its
// name, and what others post there reaches it with its next model request.
// Nothing runs while a session is idle but one thing: a post that names it as
// @ID starts its turn.
package board

import own "declared:board"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

// Who /board post writes as. No session has such an id.
OPERATOR :: "operator"
// How many posts /board shows.
RECENT :: 10

on_start :: proc() {
	open(nc.data())
}

on_news :: proc(at: cell.Moment) -> string {
	return news(nc.session())
}

board_join :: proc(call: own.Board_Join) -> cell.Answer {
	return join(nc.session(), call.name)
}

board_leave :: proc() -> cell.Answer {
	return leave(nc.session())
}

board_post :: proc(call: own.Board_Post) -> cell.Answer {
	session := nc.session()
	return post(session, session, call.text, hop_of(session))
}

command_board :: proc(args: string) -> cell.Answer {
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

join :: proc(session, wanted: string) -> cell.Answer {
	name := strings.to_lower(strings.trim_space(wanted), context.temp_allocator)
	if !is_name(name) {
		return cell.wrong("%q is no name for a board: small letters, digits, . _ and -, at most %d, a letter or digit first", wanted, NAME_LENGTH)
	}
	if problem := enter(session, name, time.now()); problem != "" {
		return cell.Problem{problem}
	}
	return standing(name)
}

leave :: proc(session: string) -> cell.Answer {
	left, problem := quit(session, time.now())
	switch {
	case problem != "":
		return cell.Problem{problem}
	case left == "":
		return "this session is on no board"
	}
	return fmt.tprintf("left the board %s", left)
}

// post writes a post and starts the turns of those it names. hop is how many
// boards' wakes in a row led to the turn that posts.
post :: proc(session, author, text: string, hop: int) -> cell.Answer {
	settings := own.settings()
	said := plain(text)
	if n := strings.rune_count(said); n > settings.post_chars {
		return cell.wrong("a post has at most %d characters (cells.board.post_chars), and this one %d: put the rest in a file and post its path", settings.post_chars, n)
	}
	name, readers, problem := put(session, author, said, time.now())
	if problem != "" {
		return cell.Problem{problem}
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
	about, there := cell.session(member)
	switch {
	case !there:
		return fmt.tprintf("%s cannot be opened any more", member)
	case about.room:
		return fmt.tprintf("%s answers in a chat room, and is not woken. It reads the post at its next turn", member)
	case cell.busy(about):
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

// hop_of is how many wakes in a row led to the turn that runs in a session.
hop_of :: proc(session: string) -> int {
	turn := cell.turn(cell.session(session).turn)
	return counted(turn.prompt) if turn.cell == "board" else 0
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
		about, there := cell.session(id)
		fmt.sbprintf(&b, "\n  %s", id)
		if about.title != "" {
			fmt.sbprintf(&b, "  %s", about.title)
		}
		if !there {
			strings.write_string(&b, "  (gone)")
		} else if cell.busy(about) {
			strings.write_string(&b, "  (working)")
		}
	}
	return strings.to_string(b)
}

// state is what /board answers alone.
state :: proc(session: string) -> string {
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
