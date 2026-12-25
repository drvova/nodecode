// goal keeps a session taking turns until a check passes: a shell command, or a
// judge, which is a fork of the session at the turn that just ended. Tried
// several ways, forks work at it in git worktrees and the best one is kept.
//
// on_turn only notes and wakes. Every check, fork and prompt is `every_step`'s.
package goal

import own "declared:goal"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

on_start :: proc() {
	open(nc.data())
}

every_step :: proc() {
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
			own.again(.step, time.Second)
			continue
		}
		switch step(g) {
		case .Idle:
		case .Went_On:
			went_on = true
		case .Later:
			own.again(.step, time.Second)
		}
	}
	if went_on {
		own.again(.step)
	} else {
		prune()
	}
}

goal_start :: proc(call: own.Goal_Start) -> cell.Answer {
	said, problem := begin(nc.session(), {strings.trim_space(call.condition.? or_else ""), strings.trim_space(call.check.? or_else ""), call.turns.? or_else 0, call.ways, .None})
	return cell.answer(fmt.tprintf("%s\n%s", said, "the attempts start when this turn ends" if call.ways > 1 else "the check runs when this turn ends"), problem)
}

goal_status :: proc() -> cell.Answer {
	session := nc.session()
	sync.guard(&lock)
	return standing(session)
}

goal_stop :: proc(call: own.Goal_Stop) -> cell.Answer {
	g, problem := halt(nc.session(), strings.trim_space(call.reason))
	return cell.answer(fmt.tprintf("goal stopped: %s%s\nsay in your answer what you need from the operator", g.condition, "\nwhat this turn changed is put back as it ends" if g.aim != .None else ""), problem)
}

command_goal :: proc(args: string) -> cell.Answer {
	session := nc.session()
	switch strings.to_lower(strings.trim_space(args), context.temp_allocator) {
	case "":
		sync.guard(&lock)
		return fmt.tprintf("%s\n\n%s", standing(session), USAGE)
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
	request, problem := parse_request(args)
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

// on_turn notes that a turn was cancelled, and what a try left, and has
// `every_step` look.
on_turn :: proc(turn: cell.Turn) {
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
			own.again(.step)
		}
	}
}

// on_news tells a session's model once how its goal ended.
on_news :: proc(at: cell.Moment) -> string {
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

// on_call holds a judge to its number of calls.
on_call :: proc(call: cell.Call) -> string {
	if sync.atomic_load(&judging) == 0 {
		return ""
	}
	session, most := nc.session(), own.settings().judge_calls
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
		r.turns = own.settings().turns
	}
	r.ways = max(r.ways, 1)
	if r.aim != .None {
		r.turns = min(r.turns, MOST_TRIES)
	}
	top, prefix: string
	if r.ways > 1 || r.aim != .None {
		places, code := nc.sh_status("git rev-parse --show-toplevel --show-prefix 2>/dev/null", about.folder)
		if code != 0 {
			return "", fmt.tprintf("%s, and %s is in no git repository", "a try without a gain is put back with git" if r.aim != .None else "each way is tried in a git worktree of the session's folder", about.folder)
		}
		top, _, prefix = strings.partition(places, "\n")
		top, prefix = strings.trim_right(top, "\r"), strings.trim_right(prefix, "\r\n")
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
	own.again(.step)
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
	// `every_step` may forget the goal as soon as the lock is free.
	stopped.ways, stopped.aim, stopped.condition = g.ways, g.aim, strings.clone(g.condition, context.temp_allocator)
	stopped.detail = strings.clone(outcome(g), context.temp_allocator)
	return
}
