package cron

import own "declared:cron"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "nodecode:nc"
import "nodecode:wire"

// What the model and the operator call.

tool_cron :: proc(call: own.Cron_Call) -> string {
	context.allocator = context.temp_allocator
	{
		sync.guard(&lock)
		if problem := open_book(); problem != "" {
			return refusal(problem)
		}
	}
	id := call.id.? or_else ""
	session := nc.session()
	now := now_of()
	if call.action == "next_wake" {
		return pick_next(session, call.schedule.? or_else "", call.note.? or_else "", now)
	}
	origin := root_session(session)
	switch call.action {
	case "add", "edit", "resume", "remove", "run":
		sync.guard(&lock)
		for job in book.jobs {
			if job.session != "" && job.session == origin {
				return refusal("a job's own session cannot add, edit, resume, run or remove jobs")
			}
		}
	}
	switch call.action {
	case "add":
		return add(call, origin)
	case "edit":
		return edit(call, id)
	case "run":
		return fire_now(id, call.note.? or_else "")
	}
	return act(call.action, id)
}

command_cron :: proc(args: string) -> string {
	context.allocator = context.temp_allocator
	return strings.trim_prefix(operated(args), REFUSED)
}

@(private)
operated :: proc(args: string) -> string {
	verb, _, rest := strings.partition(strings.trim_space(args), " ")
	id := strings.trim_space(rest)
	{
		sync.guard(&lock)
		if problem := open_book(); problem != "" {
			return problem
		}
	}
	switch verb {
	case "", "list":
		return act("list", "")
	case "show", "runs", "pause", "resume", "remove":
		return act(verb, id)
	case "run":
		return fire_now(id, "")
	case "add":
		schedule, bar, prompt := strings.partition(rest, "|")
		if bar == "" {
			return "it goes /cron add SCHEDULE | PROMPT, as in /cron add every day at 9am | sum up my inbox"
		}
		return add({schedule = schedule, prompt = prompt}, root_session(nc.session()))
	}
	return fmt.tprintf("/cron %s is not one of its choices: show, runs, run, pause, resume, remove, or add SCHEDULE | PROMPT", verb)
}

// What the model is told ahead of why something was not done.
@(private)
REFUSED :: "ERROR: "

@(private)
refusal :: proc(problem: string) -> string {
	return fmt.tprintf(REFUSED + "%s", problem)
}

// root_session is the session a fork works for: what a fork makes has to reach somebody
// who is still there.
root_session :: proc(session: string) -> string {
	id := session
	for _ in 0 ..< 10 {
		about, _ := wire.parse(nc.session_about(id))
		parent := wire.str(about, "parent")
		if parent == "" || !(wire.at(about, "apart").(bool) or_else false) {
			break
		}
		id = parent
	}
	return id
}

@(private)
expanded :: proc(folder: string) -> string {
	if folder != "~" && !strings.has_prefix(folder, "~/") {
		return folder
	}
	home, _ := os.user_home_dir(context.temp_allocator)
	return fmt.tprintf("%s%s", home, folder[1:])
}

// folder_for is where a job works: a folder that is there, from its session's.
@(private)
folder_for :: proc(said, from: string) -> (folder, problem: string) {
	folder = expanded(strings.trim_space(said))
	if folder == "" {
		return from, ""
	}
	if !os.is_absolute_path(folder) {
		folder = fmt.tprintf("%s/%s", from, folder)
	}
	when ODIN_OS == .Windows {
		folder, _ = strings.replace_all(folder, `\`, "/", context.temp_allocator)
	}
	return folder, "" if os.is_directory(folder) else fmt.tprintf("there is no folder %s", folder)
}

@(private)
add :: proc(call: own.Cron_Call, origin: string) -> string {
	now, prompt := now_of(), strings.trim_space(call.prompt.? or_else "")
	zone, zone_problem := zone_named(own.settings().timezone)
	if prompt == "" {
		return refusal("a job needs a prompt")
	}
	if call.model != nil && call.provider == nil {
		return refusal("a model goes with its provider: name both")
	}
	schedule, problem := parse_schedule(call.schedule.? or_else "", now, zone)
	if problem != "" {
		return refusal(problem)
	}
	about, _ := wire.parse(nc.session_about(origin))
	folder: string
	if folder, problem = folder_for(call.folder.? or_else "", wire.str(about, "folder")); problem != "" {
		return refusal(problem)
	}
	name := strings.trim_space(call.name.? or_else "")
	next, _ := next_fire(schedule, now, zone)

	sync.guard(&lock)
	if len(book.jobs) >= MOST_JOBS {
		return refusal(fmt.tprintf("there are %d jobs, the most there can be; remove one first", MOST_JOBS))
	}
	id := id_for(name if name != "" else prompt)
	append(&book.jobs, Job {
		id       = id,
		name     = first_line(name) if name != "" else id,
		prompt   = prompt,
		folder   = folder,
		schedule = schedule,
		next     = next,
		minutes  = call.minutes.? or_else 0,
		provider = call.provider.? or_else "",
		model    = call.model.? or_else "",
		check    = strings.trim_space(call.check.? or_else ""),
		made     = now,
		origin   = origin,
	})
	if problem = store(); problem != "" {
		return refusal(problem)
	}
	sync.sema_post(&news)
	return fmt.tprintf("job %s is added: %s, next %s. Its answers come to this session. It runs only while nodecode does%s%s", id, schedule.shown, at_text(next, now, zone), "; " if zone_problem != "" else "", zone_problem)
}

@(private)
edit :: proc(call: own.Cron_Call, id: string) -> string {
	now, zone := now_of(), zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	if problem == "" && is_wake(job) {
		problem = "the wake is the operator's, who sets it with /wake on"
	}
	// On its own until all of it is right.
	set := job^ if problem == "" else {}
	if schedule, given := call.schedule.?; given && problem == "" {
		if set.schedule, problem = parse_schedule(schedule, now, zone); problem == "" {
			set.next, _ = next_fire(set.schedule, now, zone)
			set.state = .Active if set.state == .Done else set.state
		}
	}
	if prompt, given := call.prompt.?; given && problem == "" {
		if set.prompt = strings.trim_space(prompt); set.prompt == "" {
			problem = "a job needs a prompt"
		}
	}
	if folder, given := call.folder.?; given && problem == "" {
		set.folder, problem = folder_for(folder, job.folder)
	}
	if _, given := call.model.?; (given || call.provider != nil) && problem == "" {
		problem = "a job keeps the model it was made with; add another for another model"
	}
	if problem != "" {
		return refusal(problem)
	}
	if name := strings.trim_space(call.name.? or_else ""); name != "" {
		set.name = first_line(name)
	}
	set.minutes = call.minutes.? or_else set.minutes
	set.check = strings.trim_space(call.check.? or_else set.check)
	job^ = set
	if problem = store(); problem != "" {
		return refusal(problem)
	}
	sync.sema_post(&news)
	return job_text(job_of(id), now, zone)
}

@(private)
fire_now :: proc(id, extra: string) -> string {
	{
		sync.guard(&lock)
		job, problem := job_named(id)
		if problem != "" {
			return refusal(problem)
		}
		if is_wake(job) {
			return refusal("the wake is the operator's, who wakes it with /wake now")
		}
	}
	session, turn, problem := begin_fire(id, now_of(), zone_now(), extra, .Asked)
	if problem != "" {
		return refusal(fmt.tprintf("%s is not fired: %s", id, problem))
	}
	return fmt.tprintf("%s is fired in %s, turn %s", id, session, turn)
}

// act does what takes a job alone.
@(private)
act :: proc(action, id: string) -> string {
	now := now_of()
	zone, zone_problem := zone_named(own.settings().timezone)
	sync.guard(&lock)
	if action == "list" {
		return strings.join({jobs_text(now, zone), zone_problem}, "\n" if zone_problem != "" else "")
	}
	job, problem := job_named(id)
	if problem != "" {
		return refusal(problem)
	}
	said: string
	switch action {
	case "show":
		return job_text(job, now, zone)
	case "runs":
		return runs_text(job, zone)
	case "pause":
		if job.state == .Done {
			return refusal(fmt.tprintf("%s fires no more as it is", id))
		}
		job.state = .Paused
		if is_wake(job) {
			job.wake.off_at = now
		}
		said = fmt.tprintf("%s is paused", id)
	case "resume":
		if is_wake(job) {
			return refusal("the wake is the operator's, who turns it on with /wake on")
		}
		next, found := next_fire(job.schedule, now, zone)
		if !found {
			return refusal(fmt.tprintf("%s has no fire left (%s); edit gives it another schedule", id, job.schedule.shown))
		}
		job.state, job.next, job.failures = .Active, next, 0
		said = fmt.tprintf("%s goes on, next %s", id, at_text(next, now, zone))
	case "remove":
		if is_wake(job) && job.fire.began != 0 {
			return refusal("a wake runs; /wake off stops it first")
		}
		said = fmt.tprintf("%s is removed", id)
		if job.session != "" {
			said = fmt.tprintf("%s; its session %s stays", said, job.session)
		}
		for each, i in book.jobs {
			if each.id == id {
				ordered_remove(&book.jobs, i)
				break
			}
		}
	}
	// Its id may be the book's own text, which ends with the store.
	said = strings.clone(said)
	if problem = store(); problem != "" {
		return refusal(problem)
	}
	sync.sema_post(&news)
	// What stood of it is over.
	nc.notice("", key = id)
	return said
}
