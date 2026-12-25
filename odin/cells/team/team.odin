// team has several identical sessions work on one task at the same time, from one
// folder whose files are the whole protocol (team@N, arXiv 2609.21032). Nothing
// here passes a message on or gives a role. The cell makes the folder, begins the
// sessions, keeps each within its budget, prompts one that rests too early, and
// tells who opened the team what came of it.
package team

import own "declared:team"
import "core:fmt"
import "core:os"
import "core:path/slashpath"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

// How long, in seconds, one run of a scorer may take for an answer of the cell's.
VERIFY_SECONDS :: 3600

NO_NODE :: cell.Problem{"a node of a team cannot open, watch or stop one"}

// The teams whose best is to be told. Guarded by lock.
finishing: [dynamic]^Team
// Posted for each of them, and as the cell ends.
finished: sync.Sema
// The turns that ended while the cell did not run are counted.
caught_up: bool

on_start :: proc() {
	load(nc.data())
	thread.create_and_start(tell_results, context, self_cleanup = true)
}

// on_stop does not wait for the thread: a scorer may hold it, and is ended with
// what else the cell left running.
on_stop :: proc() {
	sync.sema_post(&finished)
}

on_call :: proc(call: cell.Call) -> string {
	session := nc.session()
	if !is_node(session) {
		return ""
	}
	turn := cell.session(session).turn
	why, end := charge(session, turn, spend_of(cell.turn(turn)), seconds_now())
	if end {
		nc.session_stop(session)
	}
	return why
}

on_news :: proc(at: cell.Moment) -> string {
	return budget_line(nc.session(), at, seconds_now())
}

on_turn :: proc(turn: cell.Turn) {
	settle(turn.session, turn.id, spend_of(turn), turn.cell == "team")
}

team_open :: proc(call: own.Team_Open) -> cell.Answer {
	session := nc.session()
	return NO_NODE if is_node(session) else open(session, call.task, call.score.? or_else "", call.dir.? or_else "")
}

team_best :: proc(call: own.Team_Best) -> cell.Answer {
	t := team_in(nc.session(), call.dir)
	return standing(t, best_line(t)) if t != nil else no_team(call.dir)
}

team_watch :: proc(call: own.Team_Watch) -> cell.Answer {
	session := nc.session()
	if is_node(session) {
		return NO_NODE
	}
	t := team_in(session, call.dir)
	if t == nil {
		return no_team(call.dir)
	}
	sync.guard(&lock)
	delete(t.watcher)
	t.watcher, t.watching = strings.clone(session), true
	keep(t)
	own.again(.mind)
	return "you are told in a turn of your own when it is done; end yours"
}

team_stop :: proc(call: own.Team_Stop) -> cell.Answer {
	session := nc.session()
	if is_node(session) {
		return NO_NODE
	}
	t := team_in(session, call.dir)
	return stop_team(t) if t != nil else no_team(call.dir)
}

no_team :: proc(dir: string) -> cell.Answer {
	return cell.wrong("there is no team in %q. Give the folder that open answered", dir)
}

command_team :: proc(args: string) -> cell.Answer {
	session := nc.session()
	if is_node(session) {
		return "a node of a team has none of its own"
	}
	task := strings.trim_space(args)
	t := team_in(session, standing_folder(session))
	switch {
	case task != "" && task != "stop":
		return seat(session, t, task)
	case t == nil && task == "stop":
		return "there is no standing team to stop"
	case task == "stop":
		return stop_team(t)
	}
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, "no standing team yet. /team TASK gives it one" if t == nil else standing(t, best_line(t)))
	sync.guard(&lock)
	shown := 0
	#reverse for other in teams {
		if other != t && other.origin == session && shown < 5 {
			fmt.sbprintf(&b, "\nopened by the agent%s: %s", ", at work" if other.watching else "", other.dir)
			shown += 1
		}
	}
	return strings.to_string(b)
}

// every_mind looks into the folders of the teams at work, and does what is due.
every_mind :: proc() {
	Prompt :: struct {
		team: ^Team,
		node: ^Node,
	}
	if !caught_up {
		catch_up()
		caught_up = true
	}
	prompts := make([dynamic]Prompt, context.temp_allocator)
	late := make([dynamic]^Team, context.temp_allocator)
	{
		sync.guard(&lock)
		for t in teams {
			step, again := tend(t, t.scored && t.watching && os.exists(fmt.tprintf("%s/SOLVED", t.dir)), seconds_now())
			for n in again {
				append(&prompts, Prompt{t, n})
			}
			switch step {
			case .Wait:
			case .Stop:
				append(&late, t)
			case .Done:
				append(&finishing, t)
				sync.sema_post(&finished)
			}
		}
	}
	for p in prompts {
		if cell.ending() {
			return
		}
		prompt(p.team, p.node, CONTINUE)
	}
	for t in late {
		stop_nodes(t)
	}
}

// tell_results is a thread of its own, since a scorer may take an hour and the
// teams are minded meanwhile.
tell_results :: proc() {
	context.allocator = context.temp_allocator
	for {
		free_all(context.temp_allocator)
		sync.sema_wait(&finished)
		if cell.ending() {
			return
		}
		t: ^Team
		{
			sync.guard(&lock)
			t = pop_front(&finishing)
		}
		said := standing(t, best_line(t))
		_, problem := nc.session_prompt(t.watcher, fmt.tprintf("[a team of yours is done]\n%s", said))
		if problem != "" {
			nc.notice(fmt.tprintf("the team in %s is done, and its session cannot be told: %s", t.dir, problem), .Warning)
		}
		sync.guard(&lock)
		t.watching, t.judged = false, false
		keep(t)
	}
}

// catch_up counts the turns that ended while the cell did not run, and has those
// that nodecode's end cut off go on.
catch_up :: proc() {
	Open :: struct {
		session, turn: string,
	}
	turns := make([dynamic]Open, context.temp_allocator)
	{
		sync.guard(&lock)
		for t in teams {
			for n in t.nodes {
				for id in n.open {
					append(&turns, Open{n.session, strings.clone(id, context.temp_allocator)})
				}
				if n.turn != "" {
					append(&turns, Open{n.session, strings.clone(n.turn, context.temp_allocator)})
				}
			}
		}
	}
	for each in turns {
		turn := cell.turn(each.turn)
		switch turn.stage {
		case .Waiting, .Running:
			// A session takes up its turn when it is opened, and this opens it.
			cell.session(each.session)
		case .Unknown, .Withdrawn:
			forget(each.session, each.turn)
		case .Completed, .Failed, .Cancelled:
			// Not as one of the cell's own: nobody waits for its id any more.
			settle(each.session, each.turn, spend_of(turn), false)
		}
	}
}

seconds_now :: proc() -> i64 {
	return time.to_unix_seconds(time.now())
}

// spend_of is what a turn has spent: what no cache held of its input, and its
// output, which has the reasoning in it.
spend_of :: proc(turn: cell.Turn) -> (s: Spend) {
	for round in turn.rounds {
		s.input += round.input + round.cache_write
		s.output += round.output
	}
	return
}

standing_folder :: proc(session: string) -> string {
	return fmt.tprintf("%s/%s/standing", folder, session)
}

folder_of :: proc(session, dir: string) -> string {
	if dir == "" || slashpath.is_abs(dir) || len(dir) > 1 && dir[1] == ':' {
		return slashpath.clean(dir, context.temp_allocator)
	}
	return slashpath.clean(fmt.tprintf("%s/%s", cell.session(session).folder, dir), context.temp_allocator)
}

team_in :: proc(session, dir: string) -> ^Team {
	path := folder_of(session, dir)
	sync.guard(&lock)
	return team_at(path)
}

// open is the tool's: a team of its own for a task, that the session is told of.
open :: proc(session, task, score, dir: string) -> cell.Answer {
	scorer := folder_of(session, score) if score != "" else ""
	if info, err := os.stat(scorer, context.temp_allocator); score != "" && (err != nil || info.type != .Regular) {
		return cell.wrong("score names the scorer, an executable file, and there is no %s", scorer)
	}
	place := folder_of(session, dir)
	if dir == "" {
		// The time names it, and a letter more when two are opened in a second.
		stamp := fmt.tprintf("%s/%s/%d", folder, session, seconds_now())
		place = stamp
		for c := 'a'; os.exists(place) && c <= 'z'; c += 1 {
			place = fmt.tprintf("%s%c", stamp, c)
		}
	}
	names, problem := begin(session, place, task, scorer, true)
	if problem != "" {
		return cell.Problem{problem}
	}
	s := own.settings()
	return fmt.tprintf("a team works in %s: %s, each with %d tokens and %d s from now%s. You are told in a turn of your own when it is done; end yours", place, names, s.budget_tokens, s.budget_seconds, "" if score != "" else ", without a scorer")
}

// seat gives a task to a session's standing team, which its first task makes. A
// session whose tokens are spent is not prompted again: a new one takes its place.
seat :: proc(session: string, standing: ^Team, task: string) -> string {
	names, problem: string
	if standing == nil {
		names, problem = begin(session, standing_folder(session), task, "", false)
	} else {
		names, problem = go_on(session, standing, task)
	}
	if problem != "" {
		return fmt.tprintf("the team did not take it: %s", problem)
	}
	return fmt.tprintf("the team took it: %s. /team says where they stand", names)
}

// begin makes a folder and starts a team there. names is who works in it.
begin :: proc(session, dir, task, score: string, watch: bool) -> (names, problem: string) {
	if problem = unfit(); problem != "" {
		return
	}
	if problem = lay_out(dir, task, score); problem != "" {
		return
	}
	s := own.settings()
	t := new(Team)
	t.dir, t.origin, t.watcher = strings.clone(dir), strings.clone(session), strings.clone(session)
	t.scored, t.watching = score != "", false
	t.tokens, t.seconds, t.opened = s.budget_tokens, s.budget_seconds, seconds_now()
	if problem = enlist(t, s.nodes); problem != "" {
		return
	}
	names, problem = start(t, t.nodes[:], task, s.nodes)
	if names == "" {
		strike(t)
		os.remove_all(dir)
		return
	}
	sync.guard(&lock)
	t.watching = watch
	keep(t)
	own.again(.mind)
	return partly(names, problem), ""
}

go_on :: proc(session: string, t: ^Team, task: string) -> (names, problem: string) {
	count := own.settings().nodes
	kept := make([dynamic]^Node, context.temp_allocator)
	fresh: []^Node
	{
		sync.guard(&lock)
		// The time is the task's, and the tokens are for good.
		t.opened, t.closing, t.stopped = seconds_now(), 0, false
		for n in t.nodes {
			if len(kept) < count && n.session != "" && !is_spent(t, n, t.opened) {
				n.asking += 1
				append(&kept, n)
			}
		}
		fresh = add_nodes(t, count - len(kept))
		if problem = keep(t); problem != "" {
			return
		}
	}
	all := make([dynamic]string, context.temp_allocator)
	for n in kept {
		if why := prompt(t, n, task); why != "" {
			problem = why
		} else {
			append(&all, n.name)
		}
	}
	if len(fresh) > 0 {
		more, why := start(t, fresh, task, count)
		if more != "" {
			append(&all, more)
		}
		if why != "" {
			problem = why
		}
	}
	own.again(.mind)
	if names = strings.join(all[:], ", ", context.temp_allocator); names != "" {
		return partly(names, problem), ""
	}
	return
}

// partly is who took a task, with why not all of them did.
partly :: proc(names, problem: string) -> string {
	return fmt.tprintf("%s (not all: %s)", names, problem) if problem != "" else names
}

// start begins the sessions of new nodes and gives them their first prompt. All of
// them are there before the first one works. Those that cannot be begun have no
// session, and no part in the team.
start :: proc(t: ^Team, nodes: []^Node, task: string, count: int) -> (names, problem: string) {
	about := cell.session(t.origin)
	begun := make([dynamic]^Node, context.temp_allocator)
	for n in nodes {
		id, why := nc.session_begin(n.name, t.dir, provider = about.provider, model = about.model, apart = true)
		if why != "" {
			problem = why
			continue
		}
		sync.guard(&lock)
		n.session = strings.clone(id)
		n.asking += 1
		keep(t)
		append(&begun, n)
	}
	first := first_prompt(task, count, t.scored, about.folder)
	all := make([dynamic]string, context.temp_allocator)
	for n in begun {
		if why := prompt(t, n, first); why != "" {
			problem = why
		} else {
			append(&all, n.name)
		}
	}
	return strings.join(all[:], ", ", context.temp_allocator), problem
}

// prompt gives a node a text, cutting into the turn it is in. The caller counted
// it in asking.
prompt :: proc(t: ^Team, n: ^Node, text: string) -> (problem: string) {
	turn: string
	turn, problem = nc.session_prompt(n.session, marked(n.name, text), steer = true)
	given(t, n, turn)
	return
}

stop_team :: proc(t: ^Team) -> string {
	{
		sync.guard(&lock)
		t.watching = false
		keep(t)
	}
	asked := stop_nodes(t)
	return fmt.tprintf("%d stopped; the folder stays\n%s", asked, standing(t, ""))
}

// stop_nodes ends what the sessions of a team do, and what waits in them. It
// waits a moment for that.
stop_nodes :: proc(t: ^Team) -> (asked: int) {
	sessions := make([dynamic]string, context.temp_allocator)
	{
		sync.guard(&lock)
		for n in t.nodes {
			if n.session != "" && !is_idle(n) {
				append(&sessions, n.session)
			}
		}
	}
	until := time.tick_add(time.tick_now(), 3 * time.Second)
	for session in sessions {
		did := false
		for time.tick_diff(time.tick_now(), until) > 0 && !cell.ending() {
			if !cell.busy(cell.session(session)) {
				break
			}
			did |= nc.session_stop(session) != ""
			cell.sleep(50 * time.Millisecond)
		}
		asked += 1 if did else 0
	}
	return
}

// best_line says what a team has: its best score, run through the scorer again,
// or the digest of one without a scorer.
best_line :: proc(t: ^Team) -> string {
	if !t.scored {
		return fmt.tprintf("best: none, as the team has no scorer. What it made is in its files.\n%s", digest(t.dir))
	}
	best, found := best_of(read(fmt.tprintf("%s/SCORES", t.dir)), verify, t.dir)
	if !found {
		return "best: none; ./verify confirmed no line of SCORES"
	}
	return fmt.tprintf("best: score %v%s by slot %s, %s, confirmed by ./verify%s", best.score, " (task met)" if best.met else "", best.slot, best.ref, fmt.tprintf(" (SCORES has %v)", best.claimed) if best.claimed != best.score else "")
}

verify :: proc(dir, ref: string) -> (score: f64, met, ok: bool) {
	// In the foreground it stays in the group that is killed when the cell stops.
	output, code := nc.sh_status(fmt.tprintf("timeout --foreground %d ./verify parent %s", VERIFY_SECONDS, cell.shell_word(ref)), dir)
	score, ok = verified(output)
	return score, code == 0, ok
}

// standing is how a team does, with best in the middle.
standing :: proc(t: ^Team, best: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "team %s: %s", t.dir, "SOLVED" if t.scored && os.exists(fmt.tprintf("%s/SOLVED", t.dir)) else "not solved" if t.scored else "no scorer")
	if best != "" {
		fmt.sbprintf(&b, "\n%s", best)
	}
	now := seconds_now()
	sync.guard(&lock)
	for n in t.nodes {
		if n.session == "" {
			continue
		}
		tokens, seconds := left(t, n, now)
		fmt.sbprintf(&b, "\n%s (%s)  %s  %d turn%s  spent %d in, %d out  left %d tokens, %d s", n.name, n.session, "idle" if is_idle(n) else "working", n.turns, "" if n.turns == 1 else "s", n.spent.input + n.running.input, n.spent.output + n.running.output, max(0, tokens), max(0, seconds))
	}
	return strings.to_string(b)
}
