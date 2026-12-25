// goal keeps a session taking turns until a check passes: a shell command, or a
// judge, which is a fork of the session at the turn that just ended. Tried
// several ways, forks work at it in git worktrees and the best one is kept.
//
// hook_turn only notes and wakes. Every check, fork and prompt is `run`'s.
package goal

import own "declared:goal"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

stopping: bool

run :: proc() {
	context.allocator = context.temp_allocator
	open()
	for !sync.atomic_load(&stopping) {
		free_all(context.temp_allocator)
		went_on, waits := false, false
		all: []^Goal
		{
			sync.guard(&lock)
			all = make([]^Goal, len(goals))
			copy(all, goals[:])
		}
		for g in all {
			if sync.atomic_load(&stopping) {
				return
			}
			if g.again != {} && time.tick_diff(time.tick_now(), g.again) > 0 {
				waits = true
				continue
			}
			switch step(g) {
			case .Idle:
			case .Went_On:
				went_on = true
			case .Later:
				waits = true
			}
		}
		if went_on {
			continue
		}
		prune()
		sync.sema_wait_with_timeout(&wake, time.Second if waits else 30 * time.Second)
	}
}

stop :: proc() {
	// Without the lock: a thread that was stopped may hold it for ever.
	sync.atomic_store(&stopping, true)
	sync.sema_post(&wake)
}

tool_goal :: proc(call: own.Goal_Call) -> string {
	open()
	session := nc.session()
	switch call.action {
	case "start":
		check := strings.trim_space(call.check.? or_else "")
		said, problem := begin(session, {strings.trim_space(call.condition.? or_else ""), check, call.turns.? or_else 0, call.ways})
		if problem != "" {
			return fmt.tprintf("ERROR: %s", problem)
		}
		return fmt.tprintf("%s\n%s", said, "the attempts start when this turn ends" if call.ways > 1 else "the check runs when this turn ends")
	case "stop":
		reason := strings.trim_space(call.reason.? or_else "")
		if reason == "" {
			return "ERROR: say why in reason: what the operator has to give"
		}
		g, problem := halt(session, reason)
		if problem != "" {
			return fmt.tprintf("ERROR: %s", problem)
		}
		return fmt.tprintf("goal stopped: %s\nsay in your answer what you need from the operator", g.condition)
	}
	sync.guard(&lock)
	return standing(session)
}

command_goal :: proc(args: string) -> string {
	open()
	session := nc.session()
	switch strings.to_lower(strings.trim_space(args), context.temp_allocator) {
	case "":
		sync.guard(&lock)
		return fmt.tprintf("%s\n\n%s", standing(session), USAGE)
	case "stop", "off", "clear":
		g, problem := halt(session, "the operator stopped it")
		if problem != "" {
			return problem
		}
		return fmt.tprintf("goal stopped: %s\na turn already running finishes; stop it as you stop any turn%s", g.condition, "\nits attempts are stopped and their copies cleared away" if g.ways > 1 else "")
	}
	request, problem := parse_request(args)
	if problem != "" {
		return problem
	}
	said: string
	if said, problem = begin(session, request); problem != "" {
		return problem
	}
	return fmt.tprintf("%s\n%s", said, "the attempts start as soon as the session is idle" if request.ways > 1 else "its first turn starts as soon as the session is idle")
}

// hook_turn notes that a turn was cancelled, and has `run` look.
hook_turn :: proc(turn: string) -> string {
	open()
	t, _ := wire.parse(turn, false, context.temp_allocator)
	session := wire.str(t, "session")
	sync.guard(&lock)
	for g in goals {
		if g.end != .None && (g.ways == 1 || g.swept) {
			continue
		}
		if g.end == .None && g.session == session && wire.str(t, "stage") == "cancelled" {
			g.cancelled = kept(g, wire.str(t, "id"))
			save(g)
		}
		if g.session == session || g.judge.session == session || g.end != .None {
			sync.sema_post(&wake)
		}
	}
	return ""
}

// hook_news tells a session's model once how its goal ended.
hook_news :: proc(at: string) -> string {
	if at != "start" || sync.atomic_load(&untold) == 0 {
		return ""
	}
	session := nc.session()
	sync.guard(&lock)
	b := strings.builder_make(context.temp_allocator)
	for g in goals {
		if g.session == session && is_news(g) {
			g.told = true
			save(g)
			fmt.sbprintf(&b, "%s[goal] %s\n%s", "\n" if strings.builder_len(b) > 0 else "", clipped(one_line(g.condition), 200), ending(g))
		}
	}
	return strings.to_string(b)
}

// hook_tool holds a judge to its number of calls.
hook_tool :: proc(call: string) -> string {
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
	about, there := about_of(nc.session_about(session))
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
	top, prefix: string
	if r.ways > 1 {
		places, code := nc.sh_status("git rev-parse --show-toplevel --show-prefix 2>/dev/null", about.folder)
		if code != 0 {
			return "", fmt.tprintf("each way is tried in a git worktree of the session's folder, and %s is in no git repository", about.folder)
		}
		top, _, prefix = strings.partition(places, "\n")
		top, prefix = strings.trim_right(top, "\r"), strings.trim_right(prefix, "\r\n")
	}
	// Set in the middle of a turn, that one counts already.
	in_turn := turn_of(about.turn).stage == "running"
	sync.guard(&lock)
	if old := running(session); old != nil {
		if old.keeping {
			return "", BUSY
		}
		end(old, .Replaced, "a new goal replaced it")
	}
	g := new_goal()
	g.session, g.condition, g.check = kept(g, session), kept(g, r.condition), kept(g, r.check)
	g.turns, g.ways, g.top, g.prefix = r.turns, r.ways, kept(g, top), kept(g, prefix)
	if in_turn {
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
	sync.sema_post(&wake)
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
	// `run` may forget the goal as soon as the lock is free.
	stopped.ways, stopped.condition = g.ways, strings.clone(g.condition, context.temp_allocator)
	return
}
