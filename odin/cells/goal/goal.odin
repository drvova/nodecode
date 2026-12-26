// Keeps a session taking turns until a check passes, a command or a judge, or a number is better.
//
// A judge is a fork of the session at the turn that just ended. Tried several ways,
// forks work at it in git worktrees and the best one is kept.
//
// turn_ended only notes and wakes. Every check, fork and prompt is `take_steps`'s.
package goal

import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:git"
import "nodecode:nc"

Settings :: struct {
	turns:         int `default:"10" minimum:"1" doc:"the turns a goal may take when it is set without its own"`,
	check_seconds: int `default:"600" minimum:"1" doc:"how long a check's command may run before it is killed and counts as not met"`,
	judge_seconds: int `default:"600" minimum:"1" doc:"how long a judge or a picker may work; past it, it answers with what it has"`,
	judge_calls:   int `default:"40" minimum:"1" doc:"the tool calls a judge or a picker may make"`,
}

@(tool = "goal")
ABOUT :: "Keeps this session taking turns until a check passes. start sets its goal, in place of one it had. With check it is done when that command exits 0 in the session's folder; without, a judge decides, a fork of this session that changes nothing. The check runs as each turn ends, this one first. While it fails, the next turn starts by itself: its prompt begins with [goal] and carries what the check said, the cell's words and not the operator's. stop ends a goal that cannot be met without the operator: give the reason, and say in your answer what you need. status tells how it stands."

@(on = "start")
wake :: proc() {
	open(nc.data())
}

@(every = "30s")
take_steps :: proc() {
	all: []^Goal
	{
		sync.guard(&lock)
		all = slice.clone(goals[:], context.temp_allocator)
	}
	went_on := false
	for g in all {
		if cell.ending() {
			return
		}
		if g.again != {} && time.tick_diff(time.tick_now(), g.again) > 0 {
			cell.again(take_steps, time.Second)
			continue
		}
		switch step(g) {
		case .Idle:
		case .Went_On:
			went_on = true
		case .Later:
			cell.again(take_steps, time.Second)
		}
	}
	if went_on {
		cell.again(take_steps)
	} else {
		prune()
	}
}

// Sets this session's goal.
// condition: what must hold, in words
// check: a shell command that exits 0 once it holds
// turns (1..): the most turns it may take
// ways (1..8): over 1, that many forks try it at once, each in a git worktree of the folder, and the best one's changes are applied to the folder
// wrong: condition="it holds" -> a goal belongs to a session, and there is none here
// wrong: condition="it holds" ways=9 -> ways must be at most 8
@(tool = "goal start")
start :: proc(condition := "", check := "", turns: Maybe(int) = nil, ways := 1) -> cell.Answer {
	said, problem := begin(nc.session(), {strings.trim_space(condition), strings.trim_space(check), turns.? or_else 0, ways, .None})
	return cell.answer(fmt.tprintf("%s\n%s", said, "the attempts start when this turn ends" if ways > 1 else "the check runs when this turn ends"), problem)
}

// Tells how it stands.
// example: -> no goal on this session
@(tool = "goal status")
status :: proc() -> cell.Answer {
	session := nc.session()
	sync.guard(&lock)
	return standing(session)
}

// Ends a goal that cannot be met without the operator.
// reason: what the operator has to give
// wrong: a key -> this session has no goal running
@(tool = "goal stop")
stop :: proc(reason: string) -> cell.Answer {
	if strings.trim_space(reason) == "" {
		return cell.wrong("reason must not be empty")
	}
	g, problem := halt(nc.session(), strings.trim_space(reason))
	return cell.answer(fmt.tprintf("goal stopped: %s%s\nsay in your answer what you need from the operator", g.condition, "\nwhat this turn changed is put back as it ends" if g.aim != .None else ""), problem)
}

// Keeps working until a check passes: [turns N] [ways N] [check "COMMAND"] WHAT MUST HOLD, or measure "COMMAND" lower|higher [turns N] WHAT, or stop
//
// `stop` alone ends it, and is no command of its own: "stop the leak" is a goal.
//
// what: what must hold, and how that is found out
// example: -> no goal on this session
// wrong: stop -> this session has no goal running
// wrong: stop the leak -> a goal belongs to a session
// wrong: --check true -> options have no dashes here
// wrong: turns 0 it holds -> turns takes a whole number from 1
@(command = "goal")
goal :: proc(what := "") -> cell.Answer {
	session := nc.session()
	switch strings.to_lower(strings.trim_space(what), context.temp_allocator) {
	case "":
		sync.guard(&lock)
		g := newest(session)
		return fmt.tprintf("%s\n\n%s", standing(session), "/goal stop     ends it" if g != nil && g.end == .None else USAGE)
	case "stop", "off", "clear":
		g, problem := halt(session, "the operator stopped it")
		if problem != "" {
			return cell.Problem{problem}
		}
		if g.aim != .None {
			return fmt.tprintf("goal stopped: %s\n%s\na turn already running finishes, and what it changed is put back then", g.condition, g.detail)
		}
		return fmt.tprintf("goal stopped: %s\na turn already running finishes; stop it as you stop any turn%s", g.condition, "\nits attempts are stopped and their copies cleared away" if g.ways > 1 else "")
	}
	request, problem := parse_request(what)
	if problem != "" {
		return cell.Problem{problem}
	}
	said: string
	if said, problem = begin(session, request); problem != "" {
		return cell.Problem{problem}
	}
	if request.aim != .None {
		return said
	}
	return fmt.tprintf("%s\n%s", said, "the attempts start as soon as the session is idle" if request.ways > 1 else "its first turn starts as soon as the session is idle")
}

// turn_ended notes that a turn was cancelled, and what a try left, and has
// `take_steps` look.
@(on = "turn")
turn_ended :: proc(turn: cell.Turn) {
	note_end(turn.id)
	sync.guard(&lock)
	for g in goals {
		if is_done(g) {
			continue
		}
		if g.end == .None && g.session == turn.session && turn.stage == .Cancelled {
			g.cancelled = kept(g, turn.id)
			save(g)
		}
		if g.session == turn.session || g.judge.session == turn.session || g.end != .None {
			cell.again(take_steps)
		}
	}
}

// tell_of_end tells a session's model once how its goal ended.
@(on = "news")
tell_of_end :: proc(at: cell.Moment) -> string {
	if at != .Start || sync.atomic_load(&untold) == 0 {
		return ""
	}
	session := nc.session()
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	for g in goals {
		if g.session == session && is_news(g) {
			g.told = true
			save(g)
			fmt.sbprintf(&b, "%s[goal] %s\n%s", "\n" if strings.builder_len(b) > 0 else "", cell.clip(cell.one_line(g.condition), 200), ending(g))
		}
	}
	return strings.to_string(b)
}

// count_calls holds a judge to its number of calls.
@(on = "call")
count_calls :: proc(call: cell.Call) -> string {
	if sync.atomic_load(&judging) == 0 {
		return ""
	}
	session, most := nc.session(), cell.settings(Settings).judge_calls
	sync.guard(&lock)
	for g in goals {
		if g.end == .None && g.judge.session == session {
			g.judge.calls += 1
			if g.judge.calls > most {
				return fmt.tprintf("the %d calls a goal's check may make are spent: answer now with what you have seen", most)
			}
		}
	}
	return ""
}

// begin sets a session's goal, in place of one it had, and answers how it stands.
begin :: proc(session: string, r: Request) -> (said, problem: string) {
	r := r
	about, there := cell.session(session)
	if !there {
		return "", "a goal belongs to a session, and there is none here"
	}
	if about.apart {
		return "", "this session is a fork made for one task, and takes no goal"
	}
	if r.condition == "" {
		if r.check == "" {
			return "", "a goal needs words: what must hold"
		}
		r.condition = fmt.tprintf("`%s` exits 0", r.check)
	}
	if len(r.condition) > CONDITION {
		return "", fmt.tprintf("a goal is at most %d bytes and this one is %d: put the detail in a file and name it", CONDITION, len(r.condition))
	}
	if r.turns == 0 {
		r.turns = cell.settings(Settings).turns
	}
	r.ways = max(r.ways, 1)
	if r.aim != .None {
		r.turns = min(r.turns, MOST_TRIES)
	}
	top, prefix: string
	if r.ways > 1 || r.aim != .None {
		repository, why := git.find_repository(about.folder, cell.off())
		if why != "" {
			if why == git.NO_REPOSITORY {
				why = fmt.tprintf("%s is in no git repository", about.folder)
			}
			return "", fmt.tprintf("%s, and %s", "a try without a gain is put back with git" if r.aim != .None else "each way is tried in a git worktree of the session's folder", why)
		}
		top, prefix = repository.top, repository.prefix
	}
	// Set in the middle of a turn, that one counts already.
	in_turn := cell.turn(about.turn).stage == .Running
	sync.guard(&lock)
	if old := running(session); old != nil {
		if old.keeping {
			return "", BUSY
		}
		end(old, .Replaced, "a new goal replaced it")
	}
	g := new_goal()
	g.session, g.condition, g.check = kept(g, session), kept(g, r.condition), kept(g, r.check)
	g.aim = r.aim
	g.turns, g.ways, g.top, g.prefix = r.turns, r.ways, kept(g, top), kept(g, prefix)
	if g.aim != .None {
		// Its turns are those it gives.
	} else if in_turn {
		g.turn, g.given = kept(g, about.turn), time.tick_now()
	} else {
		g.base = kept(g, about.turn)
	}
	if problem = put(g); problem != "" {
		return
	}
	return strings.clone(standing(session), context.temp_allocator), ""
}

BUSY :: "the attempt its goal keeps is being applied to the folder at this moment; ask again"

// put adds a goal to the others. The caller holds the lock.
put :: proc(g: ^Goal) -> (problem: string) {
	g.at = time.to_unix_nanoseconds(time.now())
	if len(goals) > 0 {
		g.at = max(g.at, goals[len(goals) - 1].at + 1)
	}
	g.id = kept(g, fmt.tprintf("goal-%x", g.at))
	if problem = save(g); problem != "" {
		free_goal(g)
		return
	}
	append(&goals, g)
	cell.again(take_steps)
	return
}

halt :: proc(session, reason: string) -> (stopped: Goal, problem: string) {
	sync.guard(&lock)
	g := running(session)
	switch {
	case g == nil:
		return {}, "this session has no goal running"
	case g.keeping:
		return {}, BUSY
	}
	end(g, .Stopped, reason)
	// `take_steps` may forget the goal as soon as the lock is free.
	stopped.ways, stopped.aim, stopped.condition = g.ways, g.aim, strings.clone(g.condition, context.temp_allocator)
	stopped.detail = strings.clone(outcome(g), context.temp_allocator)
	return
}
