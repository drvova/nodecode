package gateway

import "../../sdk/nc"
import "../history"
import "../http"
import "../organism"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"

// What the cells do with sessions: begin and fork them, prompt them, and hear
// how their turns ended.

// of_sessions answers a cell. What cannot be done is said in the answer, not as
// a failure: that would end the cell's run. The caller owns the text.
@(private)
of_sessions :: proc(g: ^Gateway, cell: string, verb: nc.Verb, arguments: []string) -> string {
	context.allocator = runtime.heap_allocator()
	#partial switch verb {
	case .Session_Begin:
		id, problem := begin_for(g, cell, arguments)
		return fmt.aprintf("%s\n%s", id, problem)
	case .Session_Prompt:
		turn, problem := prompt_for(g, cell, arguments)
		return fmt.aprintf("%s\n%s", turn, problem)
	case .Session_Stop:
		live, problem := find(g, arguments[0])
		if problem != "" {
			return ""
		}
		defer let_go(live)
		sync.guard(&live.lock)
		if live.running != "" {
			http.stop(&live.cancel)
		}
		return strings.clone(live.running)
	case .Session_Files:
		files, problem := files_json(g, arguments[0], arguments[1])
		return fmt.aprintf("%s\n%s", files, problem)
	}
	context.allocator = context.temp_allocator
	text: string
	#partial switch verb {
	case .Sessions:
		text = sessions_json(g, clamp(strconv.parse_int(arguments[0], 10) or_else 20, 1, 1000))
	case .Turn_About:
		text, _ = history.turn_text(g.log, arguments[0])
	case .Session_About:
		live, problem := find(g, arguments[0])
		if problem != "" {
			return ""
		}
		defer let_go(live)
		text = session_json(live)
	}
	return strings.clone(text, runtime.heap_allocator())
}

@(private)
files_json :: proc(g: ^Gateway, session, root: string) -> (text, problem: string) {
	context.allocator = context.temp_allocator
	live: ^Live
	if live, problem = find(g, session); problem != "" {
		return
	}
	defer let_go(live)
	// The files of a turn that just ended are written down behind its end.
	if !at_rest(live) {
		return "", BUSY
	}
	defer sync.unlock(&live.work)
	traces: map[string]history.Trace
	if traces, problem = history.traces(live.past, root); problem != "" {
		return
	}
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	for path, turns in traces {
		wire.member(&b, path)
		strings.write_byte(&b, '[')
		for turn, i in turns {
			strings.write_string(&b, ",{" if i > 0 else "{")
			wire.str_member(&b, "was", turn[0])
			wire.str_member(&b, "left", turn[1])
			strings.write_byte(&b, '}')
		}
		strings.write_byte(&b, ']')
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b), ""
}

@(private)
begin_for :: proc(g: ^Gateway, cell: string, arguments: []string) -> (id, problem: string) {
	title, folder, from, turn := arguments[0], arguments[1], arguments[2], arguments[3]
	target := history.Target{provider = arguments[4], model = arguments[5]}
	past: ^history.Session
	if from != "" {
		parent: ^Live
		if parent, problem = find(g, from); problem != "" {
			return
		}
		past, problem = history.branch(parent.past, turn = turn, id = history.new_session())
		let_go(parent)
		if problem != "" {
			return
		}
	}
	if folder != "" {
		folder = sys.slashes(sys.from_home(folder))
	} else if past == nil {
		folder = fmt.tprintf("%s/odin/data/%s", g.root, cell)
	} else {
		folder = past.folder
	}
	if !sys.is_absolute(folder) || !os.is_directory(folder) {
		return "", fmt.aprintf("there is no folder %s", folder)
	}
	if past == nil {
		past = history.begin(g.log, folder)
	}
	past.folder = strings.clone(folder)
	past.cell, past.apart = strings.clone(cell), arguments[6] != ""
	// This stores it, so that it outlasts the memory it is held in.
	if problem = history.name(past, history.line_of(title if title != "" else cell, history.TITLE_LENGTH)); problem != "" {
		return
	}
	if target.provider != "" || target.model != "" {
		if problem = history.select(past, target); problem != "" {
			return
		}
	}
	live: ^Live
	if live, problem = hold(g, past); problem != "" {
		return
	}
	defer let_go(live)
	return strings.clone(past.id), ""
}

@(private)
prompt_for :: proc(g: ^Gateway, cell: string, arguments: []string) -> (turn, problem: string) {
	if strings.trim_space(arguments[1]) == "" {
		return "", "the prompt is empty"
	}
	live: ^Live
	if live, problem = find(g, arguments[0]); problem != "" {
		return
	}
	defer let_go(live)
	turn = history.new_turn()
	running: string
	if arguments[2] != "" {
		sync.guard(&live.lock)
		running = strings.clone(live.running, context.temp_allocator)
	}
	seconds := strconv.parse_int(arguments[3], 10) or_else 0
	answer := enqueue(live, arguments[1], turn = turn, steer = running != "", expected = running, cell = cell, seconds = seconds)
	if answer.status == .rejected && running != "" {
		// The turn it was to cut into ended meanwhile.
		answer = enqueue(live, arguments[1], turn = turn, cell = cell, seconds = seconds)
	}
	if answer.status == .rejected {
		return "", strings.clone(answer.message)
	}
	return
}

@(private)
session_json :: proc(live: ^Live) -> string {
	past := live.past
	target := history.picked(past)
	head: string
	{
		// Never with live.lock held: a session tells of what it records with its own.
		sync.guard(&past.lock)
		head = strings.clone(past.head)
	}
	room := in_room(live.g, past.id)
	// Without live.lock too: an evaluation that tells of something has the seat's.
	written := organism.written(live.seat)
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "id", past.id)
	wire.str_member(&b, "folder", past.folder)
	wire.str_member(&b, "title", history.title(past))
	wire.str_member(&b, "parent", past.parent)
	wire.str_member(&b, "cell", past.cell)
	sync.guard(&live.lock)
	fmt.sbprintf(&b, `,"apart":%v,"room":%v,"working":%v,"waiting":%d`, past.apart || history.is_fork(past.id), room, live.working, len(live.queue))
	wire.str_member(&b, "turn", head)
	wire.raw_member(&b, "written", written)
	wire.str_member(&b, "provider", target.provider if target.provider != "" else live.base.provider)
	wire.str_member(&b, "model", target.model if target.model != "" else live.base.model)
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

@(private)
sessions_json :: proc(g: ^Gateway, limit: int) -> string {
	entries, _ := history.list(g.log, "", limit)
	b := strings.builder_make()
	strings.write_byte(&b, '[')
	for e in entries {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "id", e.id)
		wire.str_member(&b, "folder", e.folder)
		wire.str_member(&b, "title", e.title)
		wire.str_member(&b, "at", e.at)
		wire.str_member(&b, "cell", e.cell)
		fmt.sbprintf(&b, `,"turns":%s,"open":%v}}`, e.turns, e.open)
	}
	strings.write_byte(&b, ']')
	return strings.to_string(b)
}

// tell_cells has the cells hear that a turn ended, on the session's own thread
// and ahead of what waits in it. A process that is stopping tells nobody.
@(private)
tell_cells :: proc(live: ^Live, turn: string) {
	if !organism.hears(live.g.body) {
		return
	}
	if sync.atomic_load(&live.g.stopping) {
		return
	}
	context.allocator = context.temp_allocator
	text, problem := history.turn_text(live.g.log, turn)
	if problem != "" || text == "" {
		return
	}
	for warning in organism.turn_ended(live.seat, text) {
		on_notice(live, warning)
	}
}
