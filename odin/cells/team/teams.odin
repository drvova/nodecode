package team

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "nodecode:files"
import "nodecode:wire"

// Which teams there are, and what each of their sessions has spent. A team is in
// memory while the cell runs, and every change of it is written to the team.json
// of its folder. teams.json in the cell's own folder names the folders.

// How often a session that came to rest is prompted again.
AGAIN :: 3
// A session with a twentieth of a budget left, or less, counts as spent.
RESERVE :: 20
// How long, in seconds, a session may take to answer once the time is over or the
// task is solved.
GRACE :: 60
// How many calls in a row are refused before the turn is ended.
REFUSALS :: 5

Node :: struct {
	// The mark it is given its prompts with, and the session it is.
	name, session:         string,
	// What its ended turns have spent.
	spent:                 Spend,
	turns, again:          int,
	// The turns it was given that have not ended.
	open:                  [dynamic]string,
	// The turn that was last seen to make a call, and the last one that was counted.
	turn, last:            string,

	// Not kept: what the turn that runs has spent, how many of its calls were
	// refused, the prompts being given now, and turns that ended before whoever
	// gave them had their id.
	running:               Spend,
	refused, asking:       int,
	early:                 [dynamic]string,
}

Spend :: struct {
	input, output: int,
}

Team :: struct {
	dir:              string,
	// The session it was opened from, and the one that is told when it is done.
	origin, watcher:  string,
	scored, watching: bool,
	tokens, seconds:  int,
	// Unix time of its opening, or of a standing team's latest task.
	opened:           i64,
	nodes:            [dynamic]^Node,

	// Not kept: since when it is to end, whether its sessions were stopped for
	// that, and whether its best is being confirmed.
	closing:          i64,
	stopped, judged:  bool,
}

// Guards the rest. Nothing of nc is called while it is held: a call that is
// stopped never comes back from there.
lock: sync.Mutex
// Signalled when there may be something to do for a team.
changed: sync.Cond
// Read atomically without the lock.
opened: bool
folder: string
teams: [dynamic]^Team

load :: proc(data: string) {
	sync.guard(&lock)
	if opened {
		return
	}
	folder = strings.clone(data)
	list, _ := wire.parse(read(fmt.tprintf("%s/teams.json", folder)), false, context.temp_allocator)
	for each in wire.array(list) {
		dir := each.(string) or_else ""
		if t, there := read_team(dir); there {
			append(&teams, t)
		}
	}
	sync.atomic_store(&opened, true)
}

@(private = "file")
read_team :: proc(dir: string) -> (t: ^Team, ok: bool) {
	v := wire.parse(read(fmt.tprintf("%s/team.json", dir)), false, context.temp_allocator) or_return
	keep :: proc(v: wire.Value, key: string) -> string {
		return strings.clone(wire.str(v, key))
	}
	t = new(Team)
	t.dir, t.origin, t.watcher = strings.clone(dir), keep(v, "origin"), keep(v, "watcher")
	t.scored, t.watching = yes(v, "scored"), yes(v, "watching")
	t.tokens, t.seconds, t.opened = wire.integer(v, "tokens"), wire.integer(v, "seconds"), i64(wire.integer(v, "opened"))
	for each in wire.array(v, "nodes") {
		n := new(Node)
		n.name, n.session, n.turn, n.last = keep(each, "name"), keep(each, "session"), keep(each, "turn"), keep(each, "last")
		n.spent = {wire.integer(each, "input"), wire.integer(each, "output")}
		n.turns, n.again = wire.integer(each, "turns"), wire.integer(each, "again")
		for id in wire.array(each, "open") {
			append(&n.open, strings.clone(id.(string) or_else ""))
		}
		append(&t.nodes, n)
	}
	return t, true
}

yes :: proc(v: wire.Value, key: string) -> bool {
	return wire.at(v, key).(bool) or_else false
}

// keep writes a team to its folder. The caller holds the lock.
keep :: proc(t: ^Team) -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	wire.str_member(&b, "origin", t.origin)
	wire.str_member(&b, "watcher", t.watcher)
	fmt.sbprintf(&b, `,"scored":%v,"watching":%v,"tokens":%d,"seconds":%d,"opened":%d,"nodes":[`, t.scored, t.watching, t.tokens, t.seconds, t.opened)
	for n in t.nodes {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "name", n.name)
		wire.str_member(&b, "session", n.session)
		fmt.sbprintf(&b, `,"input":%d,"output":%d,"turns":%d,"again":%d`, n.spent.input, n.spent.output, n.turns, n.again)
		wire.str_member(&b, "turn", n.turn)
		wire.str_member(&b, "last", n.last)
		wire.member(&b, "open")
		strings.write_byte(&b, '[')
		for id in n.open {
			wire.comma(&b)
			wire.quote(&b, id)
		}
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}\n")
	return write_whole(fmt.tprintf("%s/team.json", t.dir), strings.to_string(b))
}

// enlist puts a team whose folder is ready among the others. Its sessions have
// names and are still to be begun. The caller gives up what it passes.
enlist :: proc(t: ^Team, nodes: int) -> (problem: string) {
	sync.guard(&lock)
	if team_at(t.dir) != nil {
		return fmt.tprintf("%s holds a team already", t.dir)
	}
	add_nodes(t, nodes)
	if problem = keep(t); problem != "" {
		return
	}
	append(&teams, t)
	return keep_list()
}

// strike takes a team out that never came to work.
strike :: proc(t: ^Team) {
	sync.guard(&lock)
	for each, i in teams {
		if each == t {
			ordered_remove(&teams, i)
			break
		}
	}
	keep_list()
}

@(private = "file")
keep_list :: proc() -> (problem: string) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '[')
	for t in teams {
		wire.comma(&b)
		wire.quote(&b, t.dir)
	}
	strings.write_byte(&b, ']')
	return write_whole(fmt.tprintf("%s/teams.json", folder), strings.to_string(b))
}

// add_nodes names new ones, counting on over all the teams of one session. The
// caller holds the lock.
add_nodes :: proc(t: ^Team, count: int) -> []^Node {
	taken := 0
	for other in teams {
		if other.origin == t.origin {
			taken += len(other.nodes)
		}
	}
	made := make([]^Node, count, context.temp_allocator)
	for &n, i in made {
		n = new(Node)
		n.name = fmt.aprintf("team-%s-node-%d", t.origin, taken + i)
		append(&t.nodes, n)
	}
	return made
}

// team_at finds the team of a folder. The caller holds the lock.
team_at :: proc(dir: string) -> ^Team {
	for t in teams {
		if t.dir == dir {
			return t
		}
	}
	return nil
}

// node_of finds the team that a session works in. The caller holds the lock.
node_of :: proc(session: string) -> (^Team, ^Node) {
	if session == "" {
		return nil, nil
	}
	for t in teams {
		for n in t.nodes {
			if n.session == session {
				return t, n
			}
		}
	}
	return nil, nil
}

is_node :: proc(session: string) -> bool {
	sync.guard(&lock)
	_, n := node_of(session)
	return n != nil
}

is_idle :: proc(n: ^Node) -> bool {
	return n.asking == 0 && len(n.open) == 0 && n.turn == ""
}

left :: proc(t: ^Team, n: ^Node, now: i64) -> (tokens, seconds: int) {
	tokens = t.tokens - n.spent.input - n.spent.output - n.running.input - n.running.output
	return tokens, t.seconds - int(now - t.opened)
}

is_spent :: proc(t: ^Team, n: ^Node, now: i64) -> bool {
	tokens, seconds := left(t, n, now)
	return tokens * RESERVE <= t.tokens || seconds * RESERVE <= t.seconds
}

// charge says why a session's next call must not run, or "". spend is what its
// turn has spent until now. end is whether the turn is to be stopped, because it
// goes on calling.
charge :: proc(session, turn: string, spend: Spend, now: i64) -> (why: string, end: bool) {
	sync.guard(&lock)
	t, n := node_of(session)
	if n == nil {
		return
	}
	if n.turn != turn && n.last != turn {
		delete(n.turn)
		n.turn, n.refused = strings.clone(turn), 0
		keep(t)
	}
	n.running = spend
	tokens, seconds := left(t, n, now)
	switch {
	case tokens <= 0:
		why = fmt.tprintf("the token budget of this node is spent, all %d of it", t.tokens)
	case seconds <= 0:
		why = fmt.tprintf("the time of this team is over, all %d s of it", t.seconds)
	case:
		return
	}
	n.refused += 1
	return fmt.tprintf("%s. No call runs any more: say where you stand and what you would try next, and end your turn", why), n.refused >= REFUSALS
}

// settle counts a turn that ended. ours is whether the cell gave it.
settle :: proc(session, turn: string, spend: Spend, ours: bool) {
	sync.guard(&lock)
	t, n := node_of(session)
	if n == nil || n.last == turn {
		return
	}
	n.spent.input += spend.input
	n.spent.output += spend.output
	n.turns += 1
	delete(n.last)
	n.last = strings.clone(turn)
	n.running, n.refused = {}, 0
	if n.turn != "" {
		delete(n.turn)
		n.turn = ""
	}
	if !take(&n.open, turn) && ours {
		append(&n.early, strings.clone(turn))
	}
	keep(t)
	sync.cond_broadcast(&changed)
}

// forget takes a turn out that never came to run.
forget :: proc(session, turn: string) {
	sync.guard(&lock)
	if t, n := node_of(session); n != nil && take(&n.open, turn) {
		keep(t)
	}
}

// given notes what came of a prompt that asking counted.
given :: proc(t: ^Team, n: ^Node, turn: string) {
	sync.guard(&lock)
	n.asking -= 1
	if turn != "" && !take(&n.early, turn) {
		append(&n.open, strings.clone(turn))
	}
	keep(t)
	sync.cond_broadcast(&changed)
}

@(private = "file")
take :: proc(from: ^[dynamic]string, id: string) -> bool {
	at, found := slice.linear_search(from[:], id)
	if found {
		delete(from[at])
		ordered_remove(from, at)
	}
	return found
}

// budget_line is what a session is told of its budget: as a turn begins, and once
// little is left in every round.
budget_line :: proc(session, at: string, now: i64) -> string {
	sync.guard(&lock)
	t, n := node_of(session)
	if n == nil {
		return ""
	}
	tokens, seconds := left(t, n, now)
	if at != "start" && tokens * 5 > t.tokens && seconds * 5 > t.seconds {
		return ""
	}
	return fmt.tprintf("Your budget: %d of %d tokens and %d of %d s left.%s", max(0, tokens), t.tokens, max(0, seconds), t.seconds, " It is nearly spent." if tokens * 10 <= t.tokens || seconds * 10 <= t.seconds else "")
}

Step :: enum {
	Wait,
	// Stop its sessions, whose time to answer is over.
	Stop,
	// Tell its best to who watches it.
	Done,
}

// tend decides what to do for a team now. The sessions in again are to be prompted
// to go on, and count as asked. The caller holds the lock.
tend :: proc(t: ^Team, solved: bool, now: i64) -> (step: Step, again: []^Node) {
	if t.judged {
		return
	}
	closing := solved || now >= t.opened + i64(t.seconds)
	if !closing {
		t.closing, t.stopped = 0, false
	}
	resting := true
	more := make([dynamic]^Node, context.temp_allocator)
	for n in t.nodes {
		if n.session == "" {
			continue
		}
		if !is_idle(n) {
			resting = false
		} else if t.watching && t.scored && !closing && n.again < AGAIN && !is_spent(t, n, now) {
			n.again += 1
			n.asking += 1
			append(&more, n)
		}
	}
	switch {
	case len(more) > 0:
		return .Wait, more[:]
	case resting:
		t.closing, t.stopped = 0, false
	case !closing:
		return
	case t.closing == 0:
		t.closing = now
		return
	case now - t.closing < GRACE:
		return
	case !t.stopped:
		t.closing, t.stopped = now, true
		return .Stop, nil
	case:
		// What is still open then was taken back, or its end was lost.
		for n in t.nodes {
			clear(&n.open)
			delete(n.turn)
			n.turn = ""
		}
		t.closing, t.stopped = 0, false
		keep(t)
	}
	if t.watching {
		t.judged = true
		return .Done, nil
	}
	return
}

// The whole of a small file, or "".
read :: proc(path: string) -> string {
	data, _ := os.read_entire_file(path, context.temp_allocator)
	return string(data)
}

write_whole :: proc(path, text: string) -> (problem: string) {
	beside := fmt.tprintf("%s.new", path)
	err := os.write_entire_file(beside, text, PRIVATE)
	if err == nil {
		err = files.replace(beside, path)
	}
	return fmt.tprintf("%s cannot be written: %v", path, err) if err != nil else ""
}
