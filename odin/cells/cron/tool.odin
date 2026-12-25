package cron

import own "declared:cron"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:nc"

// What the model and the operator call.

@(private)
MEDDLES :: cell.Problem{"a job's own session cannot add, edit, resume, run or remove jobs"}

cron_add :: proc(call: own.Cron_Add) -> cell.Answer {
	origin := root_session(nc.session())
	return MEDDLES if is_of_a_job(origin) else add(call, origin)
}

cron_list :: proc() -> cell.Answer {
	return list()
}

cron_show :: proc(call: own.Cron_Show) -> cell.Answer {
	return show(call.id)
}

cron_runs :: proc(call: own.Cron_Runs) -> cell.Answer {
	return runs(call.id)
}

cron_edit :: proc(call: own.Cron_Edit) -> cell.Answer {
	return MEDDLES if is_of_a_job(root_session(nc.session())) else edit(call)
}

cron_pause :: proc(call: own.Cron_Pause) -> cell.Answer {
	return pause(call.id)
}

cron_resume :: proc(call: own.Cron_Resume) -> cell.Answer {
	return MEDDLES if is_of_a_job(root_session(nc.session())) else go_on(call.id)
}

cron_remove :: proc(call: own.Cron_Remove) -> cell.Answer {
	return MEDDLES if is_of_a_job(root_session(nc.session())) else remove(call.id)
}

cron_run :: proc(call: own.Cron_Run) -> cell.Answer {
	return MEDDLES if is_of_a_job(root_session(nc.session())) else fire_now(call.id, call.note.? or_else "")
}

cron_next_wake :: proc(call: own.Cron_Next_Wake) -> cell.Answer {
	return pick_next(nc.session(), call.schedule, call.note.? or_else "", now_of())
}

command_cron :: proc(args: string) -> cell.Answer {
	verb, _, rest := strings.partition(strings.trim_space(args), " ")
	id := strings.trim_space(rest)
	switch verb {
	case "", "list":
		return list()
	case "show":
		return show(id)
	case "runs":
		return runs(id)
	case "pause":
		return pause(id)
	case "resume":
		return go_on(id)
	case "remove":
		return remove(id)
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

@(private)
is_of_a_job :: proc(session: string) -> bool {
	sync.guard(&lock)
	for job in book.jobs {
		if job.session != "" && job.session == session {
			return true
		}
	}
	return false
}

// root_session is the session a fork works for: what a fork makes has to reach somebody
// who is still there.
root_session :: proc(session: string) -> string {
	id := session
	for _ in 0 ..< 10 {
		about := cell.session(id)
		if about.parent == "" || !about.apart {
			break
		}
		id = about.parent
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
add :: proc(call: own.Cron_Add, origin: string) -> cell.Answer {
	context.allocator = context.temp_allocator
	now, prompt := now_of(), strings.trim_space(call.prompt)
	zone, zone_problem := zone_named(own.settings().timezone)
	if prompt == "" {
		return cell.wrong("a job needs a prompt")
	}
	if call.model != nil && call.provider == nil {
		return cell.wrong("a model goes with its provider: name both")
	}
	schedule, problem := parse_schedule(call.schedule, now, zone)
	if problem != "" {
		return cell.Problem{problem}
	}
	folder: string
	if folder, problem = folder_for(call.folder.? or_else "", cell.session(origin).folder); problem != "" {
		return cell.Problem{problem}
	}
	name := strings.trim_space(call.name.? or_else "")
	next, _ := next_fire(schedule, now, zone)

	sync.guard(&lock)
	if problem = open_book(); problem != "" {
		return cell.Problem{problem}
	}
	if len(book.jobs) >= MOST_JOBS {
		return cell.wrong("there are %d jobs, the most there can be; remove one first", MOST_JOBS)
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
		return cell.Problem{problem}
	}
	own.again(.tick)
	return fmt.tprintf("job %s is added: %s, next %s. Its answers come to this session. It runs only while nodecode does%s%s", id, schedule.shown, at_text(next, now, zone), "; " if zone_problem != "" else "", zone_problem)
}

@(private)
edit :: proc(call: own.Cron_Edit) -> cell.Answer {
	now, zone := now_of(), zone_now()
	sync.guard(&lock)
	job, problem := job_named(call.id)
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
	if prompt, given := call.prompt.?; given {
		set.prompt = strings.trim_space(prompt)
	}
	if folder, given := call.folder.?; given && problem == "" {
		set.folder, problem = folder_for(folder, job.folder)
	}
	if problem != "" {
		return cell.Problem{problem}
	}
	if name := strings.trim_space(call.name.? or_else ""); name != "" {
		set.name = first_line(name)
	}
	set.minutes = call.minutes.? or_else set.minutes
	set.check = strings.trim_space(call.check.? or_else set.check)
	job^ = set
	if problem = store(); problem != "" {
		return cell.Problem{problem}
	}
	own.again(.tick)
	return job_text(job_of(call.id), now, zone)
}

@(private)
fire_now :: proc(id, extra: string) -> cell.Answer {
	{
		sync.guard(&lock)
		job, problem := job_named(id)
		if problem != "" {
			return cell.Problem{problem}
		}
		if is_wake(job) {
			return cell.wrong("the wake is the operator's, who wakes it with /wake now")
		}
	}
	session, turn, problem := begin_fire(id, now_of(), zone_now(), extra, .Asked)
	if problem != "" {
		return cell.wrong("%s is not fired: %s", id, problem)
	}
	return fmt.tprintf("%s is fired in %s, turn %s", id, session, turn)
}

@(private)
list :: proc() -> cell.Answer {
	zone, zone_problem := zone_named(own.settings().timezone)
	sync.guard(&lock)
	if problem := open_book(); problem != "" {
		return cell.Problem{problem}
	}
	return fmt.tprintf("%s%s%s", jobs_text(now_of(), zone), "\n" if zone_problem != "" else "", zone_problem)
}

@(private)
show :: proc(id: string) -> cell.Answer {
	zone := zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	return job_text(job, now_of(), zone) if problem == "" else cell.Answer(cell.Problem{problem})
}

@(private)
runs :: proc(id: string) -> cell.Answer {
	zone := zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	return runs_text(job, zone) if problem == "" else cell.Answer(cell.Problem{problem})
}

@(private)
pause :: proc(id: string) -> cell.Answer {
	sync.guard(&lock)
	job, problem := job_named(id)
	if problem != "" {
		return cell.Problem{problem}
	}
	if job.state == .Done {
		return cell.wrong("%s fires no more as it is", id)
	}
	job.state = .Paused
	if is_wake(job) {
		job.wake.off_at = now_of()
	}
	return changed(id, fmt.tprintf("%s is paused", id))
}

@(private)
go_on :: proc(id: string) -> cell.Answer {
	now, zone := now_of(), zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	if problem != "" {
		return cell.Problem{problem}
	}
	if is_wake(job) {
		return cell.wrong("the wake is the operator's, who turns it on with /wake on")
	}
	next, found := next_fire(job.schedule, now, zone)
	if !found {
		return cell.wrong("%s has no fire left (%s); edit gives it another schedule", id, job.schedule.shown)
	}
	job.state, job.next, job.failures = .Active, next, 0
	return changed(id, fmt.tprintf("%s goes on, next %s", id, at_text(next, now, zone)))
}

@(private)
remove :: proc(id: string) -> cell.Answer {
	sync.guard(&lock)
	job, problem := job_named(id)
	if problem != "" {
		return cell.Problem{problem}
	}
	if is_wake(job) && job.fire.began != 0 {
		return cell.wrong("a wake runs; /wake off stops it first")
	}
	said := fmt.tprintf("%s is removed", id)
	if job.session != "" {
		said = fmt.tprintf("%s; its session %s stays", said, job.session)
	}
	for each, i in book.jobs {
		if each.id == id {
			ordered_remove(&book.jobs, i)
			break
		}
	}
	return changed(id, said)
}

// changed keeps what was done to a job, and says it. The caller holds the lock.
@(private)
changed :: proc(id, said: string) -> cell.Answer {
	if problem := store(); problem != "" {
		return cell.Problem{problem}
	}
	own.again(.tick)
	// What stood of it is over.
	nc.notice("", key = id)
	return said
}
