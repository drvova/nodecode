package gateway

import "../../sdk/nc"
import "../engine"
import "../history"
import "../home"
import "../http"
import "../knowledge"
import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// nc.fork: copies of a session, a task each, that work at the same time while
// the call that made them waits. Each is a session of its own in the log, so a
// person can read it, and go on with it once it has answered.

@(private)
MOST_FORKS :: 4
@(private)
FORK_SECONDS :: 900
// Past its seconds a fork's calls are refused, so that it answers with what it
// has. One that still does not end is stopped after this.
@(private)
FORK_GRACE :: 60 * time.Second
// What a call's result can hold of the answers together.
@(private)
FORK_ROOM :: 24_000

@(private)
FORK_PROMPT :: `[fork %d of %d] You are a fork of this session, made at the eval call above, which is your parent's and is still waiting on you -- that is why its result reads interrupted. Do not run it again: a fork cannot fork. Your one task:

%s

%sMake no posts, messages or commits unless the task says to. Define only names of your own: they go when you end, and what is kept already you cannot change. Your answer goes back to that eval call, not to a person: lead with the result, then only the facts that back it.`

@(private)
FORK_OTHERS :: "Other forks are working on the other tasks at this moment, in the same folder: change nothing another task could touch. "

// What one that knows nothing of the conversation is told instead.
@(private)
FRESH_PROMPT :: `[fork %d of %d] You are a fork: another session began you for one task and waits for your answer. You have not seen its conversation. A fork cannot fork. Your one task:

%s

%sMake no posts, messages or commits unless the task says to. Define only names of your own: they go when you end, and what is kept already you cannot change. Your answer goes to that session, not to a person: lead with the result, then only the facts that back it.`

@(private)
ROLE :: `How you are to work, by the skill %s:

%s

%s`

// options_of takes the options off the end of what a fork is asked with. A cell
// built before there were any sends none.
@(private)
options_of :: proc(tasks: []string) -> (rest: []string, options: wire.Value, problem: string) {
	if len(tasks) == 0 || !strings.has_prefix(tasks[len(tasks) - 1], nc.FORK_OPTIONS) {
		return tasks, nil, ""
	}
	options, _ = wire.parse(tasks[len(tasks) - 1][len(nc.FORK_OPTIONS):], false, context.temp_allocator)
	if !wire.is_object(options) {
		return nil, nil, strings.clone("fork's options cannot be read")
	}
	return tasks[:len(tasks) - 1], options, ""
}

// role_of finds a role and what its forks run on: the session's model as it is,
// but for what the skill names.
@(private)
role_of :: proc(live: ^Live, name: string) -> (role: knowledge.Entry, target: history.Target, problem: string) {
	target = live.past.asked
	if role, problem = organism.role(live.seat, name); problem != "" || role.model == "" && role.effort == "" {
		return
	}
	if role.model != "" {
		target = {}
		target.provider, _, target.model = strings.partition(role.model, "/")
		if target.provider == "" || target.model == "" {
			return {}, {}, fmt.aprintf("the skill %s names the model %q, which has to be PROVIDER/MODEL", name, role.model)
		}
	}
	if role.effort != "" {
		target.effort = role.effort
	}
	full := wanted(live, target)
	h: home.Home
	if h, problem = home.open(live.g.root); problem == "" {
		p: home.Provider
		// Its key too: a fork that cannot dial would only fail.
		if p, problem = home.chosen(h, full.provider, full.model); problem == "" {
			problem = admit(&p, full.effort)
		}
	}
	if problem != "" {
		problem = fmt.aprintf("the skill %s asks for %s/%s, which cannot be used: %s", name, full.provider, full.model, problem)
	}
	return
}

@(private)
FORK_APART :: "You work in a copy of the folder, the git worktree %s: what you change there is brought back once all have ended. Ignored files are missing there. Do not commit. "

@(private)
fork :: proc(live: ^Live, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	context.allocator = runtime.heap_allocator()
	g := live.g
	seconds, _ := strconv.parse_int(arguments[0], 10)
	back, _ := strconv.parse_int(arguments[1], 10)
	tasks: []string
	options: wire.Value
	if tasks, options, problem = options_of(arguments[2:]); problem != "" {
		return
	}
	if len(tasks) == 0 || len(tasks) > MOST_FORKS {
		return "", fmt.aprintf("fork takes 1 to %d tasks, not %d", MOST_FORKS, len(tasks))
	}
	for task in tasks {
		if strings.trim_space(task) == "" {
			return "", "a task is empty"
		}
	}
	apart: Apart
	if wire.at(options, "apart").(bool) or_else false {
		if problem = start_apart(&apart, live, cancel); problem != "" {
			return "", fmt.aprintf("fork cannot work apart: %s. Leave out apart, and the forks share the folder", problem)
		}
	}
	defer end_apart(&apart)
	blank := wire.at(options, "fresh").(bool) or_else false
	target := live.past.asked
	role: knowledge.Entry
	if name := wire.str(options, "role"); name != "" {
		if role, target, problem = role_of(live, name); problem != "" {
			return
		}
		now, then := wanted(live, live.past.asked), wanted(live, target)
		// Another model has none of the conversation cached.
		blank |= now.provider != then.provider || now.model != then.model
	}
	if seconds <= 0 {
		seconds = FORK_SECONDS
		if h, home_problem := home.open(g.root); home_problem == "" {
			if said, there := wire.integer(h.config, "fork", "seconds"); there && said > 0 {
				seconds = said
			}
		}
	}
	// Shorter, and it could not even look around.
	seconds = max(seconds, 30)

	started, since := time.tick_now(), time.now()
	deadline := time.tick_add(started, time.Duration(seconds) * time.Second)
	children := make([dynamic]^Live, context.temp_allocator)
	for task, i in tasks {
		past: ^history.Session
		child: ^Live
		if past, problem = history.branch(live.past, back, blank = blank); problem != "" {
			break
		}
		at := ""
		if apart.on {
			if at, problem = put_apart(&apart, past.id, cancel); problem != "" {
				break
			}
		}
		if child, problem = hold(g, past, at); problem != "" {
			break
		}
		append(&children, child)
		child.conversation.deadline = deadline
		organism.fork(child.seat)
		history.name(past, fmt.tprintf("fork %d: %s", i + 1, history.line_of(task, 50)))
		others := fmt.tprintf(FORK_APART, at) if apart.on else FORK_OTHERS if len(tasks) > 1 else ""
		prompt := fmt.tprintf(FRESH_PROMPT, i + 1, len(tasks), task, others) if blank else fmt.tprintf(FORK_PROMPT, i + 1, len(tasks), task, others)
		if role.name != "" {
			prompt = fmt.tprintf(ROLE, role.name, role.body, prompt)
		}
		if answer := enqueue(child, prompt, target = target); answer.status == .rejected {
			problem = strings.clone(answer.message)
			break
		}
	}

	// Whether each ended after its time was up, with less than it was asked for.
	late: [MOST_FORKS]bool
	over: [MOST_FORKS]bool
	// What the row of each says it does.
	steps: [MOST_FORKS]string
	stopped := false
	defer for i in 0 ..< len(children) {
		show_row(g, {session = live.past.id, key = fmt.tprintf("fork %d", i + 1)})
	}
	for {
		done := 0
		for child, i in children {
			row := Standing{session = live.past.id, key = fmt.tprintf("fork %d", i + 1), opens = child.past.id, since = since}
			step: string
			{
				sync.guard(&child.lock)
				ended := !child.working && len(child.queue) == 0
				done += int(ended)
				switch {
				case over[i]:
					continue
				case ended:
					over[i], late[i] = true, time.tick_since(deadline) > 0
					row.since = {}
					step = "done" if child.ending == .Completed else "failed" if child.ending == .Failed else "stopped"
				case child.step != "" || steps[i] == "":
					step = child.step if child.step != "" else "thinking"
				}
				if step == "" || step == steps[i] {
					continue
				}
				steps[i] = strings.clone(step, context.temp_allocator)
			}
			row.text = fmt.tprintf("%d · %s · %s", i + 1, history.line_of(tasks[i], 40), steps[i])
			show_row(g, row)
		}
		if done == len(children) {
			break
		}
		if sync.atomic_load(&g.stopping) {
			// They stop with the rest. Nobody is left to hear of them.
			return "", "nodecode is stopping"
		}
		stopped |= sync.atomic_load(cancel) || problem != ""
		if stopped || time.tick_since(deadline) > FORK_GRACE {
			for child in children {
				// Each time round: one that was about to begin readies its cancel anew.
				organism.quit(child.seat)
				http.stop(&child.cancel)
			}
		}
		time.sleep(50 * time.Millisecond)
	}

	b := strings.builder_make()
	for child, i in children {
		if i > 0 {
			strings.write_string(&b, "\n\n")
		}
		write_answer(&b, child, i + 1, len(children), FORK_ROOM / len(children))
		organism.join(child.seat, child.past.folder)
		{
			sync.guard(&child.work)
			child.conversation.deadline, child.conversation.folder = {}, child.past.folder
		}
		if apart.on && !stopped {
			fmt.sbprintf(&b, "\n[%s]", bring_back(&apart, i, child.ending == .Completed && !late[i]))
		}
		let_go(child)
	}
	if problem != "" {
		return "", problem
	}
	return strings.to_string(b), ""
}

// write_answer is what a fork came to, and what it defined for itself.
@(private)
write_answer :: proc(b: ^strings.Builder, child: ^Live, number, count, room: int) {
	sync.guard(&child.work)
	fmt.sbprintf(b, "[fork %d of %d, session %s", number, count, child.past.id)
	switch child.ending {
	case .Completed:
	case .Failed:
		fmt.sbprintf(b, ", failed: %s", child.problem)
	case .Cancelled:
		strings.write_string(b, ", stopped before it ended")
	}
	strings.write_string(b, "]\n")
	said := ""
	#reverse for m, i in child.conversation.messages {
		if m.role == .User {
			break
		}
		if m.role == .Assistant && strings.trim_space(m.text) != "" {
			said = engine.answer_of(child.conversation.messages[:i + 1])
			break
		}
	}
	if len(said) > room {
		fmt.sbprintf(b, "%s\n[cut: %d more characters; nc.recall_search finds them]", strings.to_valid_utf8(said[:room], "", context.temp_allocator), len(said) - room)
	} else {
		strings.write_string(b, said if said != "" else "It said nothing.")
	}
	own, _ := organism.own_definitions(child.seat)
	for d, i in own {
		source := d.text[:min(len(d.text), room / 4)]
		fmt.sbprintf(b, "%s\n%s", "\n[it defined, for itself alone:]" if i == 0 else "", strings.trim_space(source))
	}
}
