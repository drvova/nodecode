package gateway

import "../engine"
import "../history"
import "../home"
import "../http"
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

@(private)
fork :: proc(live: ^Live, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	context.allocator = runtime.heap_allocator()
	g := live.g
	seconds, _ := strconv.parse_int(arguments[0], 10)
	back, _ := strconv.parse_int(arguments[1], 10)
	tasks := arguments[2:]
	if len(tasks) == 0 || len(tasks) > MOST_FORKS {
		return "", fmt.aprintf("fork takes 1 to %d tasks, not %d", MOST_FORKS, len(tasks))
	}
	for task in tasks {
		if strings.trim_space(task) == "" {
			return "", "a task is empty"
		}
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

	started := time.tick_now()
	deadline := time.tick_add(started, time.Duration(seconds) * time.Second)
	children := make([dynamic]^Live, context.temp_allocator)
	for task, i in tasks {
		past: ^history.Session
		child: ^Live
		if past, problem = history.branch(live.past, back); problem != "" {
			break
		}
		if child, problem = hold(g, past); problem != "" {
			break
		}
		append(&children, child)
		child.conversation.deadline = deadline
		organism.fork(child.seat)
		history.name(past, fmt.tprintf("fork %d: %s", i + 1, history.line_of(task, 50)))
		prompt := fmt.tprintf(FORK_PROMPT, i + 1, len(tasks), task, FORK_OTHERS if len(tasks) > 1 else "")
		if answer := enqueue(child, prompt, target = live.past.asked); answer.status == .rejected {
			problem = strings.clone(answer.message)
			break
		}
	}

	shown := -1
	stopped := false
	for {
		done := 0
		for child in children {
			sync.guard(&child.lock)
			done += int(!child.working && len(child.queue) == 0)
		}
		if done != shown {
			shown = done
			requested(g, live, "", .Row, {"fork", fmt.tprintf("%d of %d forks done", done, len(tasks)) if done < len(children) else "", ""}, cancel)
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
		organism.join(child.seat)
		{
			sync.guard(&child.work)
			child.conversation.deadline = {}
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
