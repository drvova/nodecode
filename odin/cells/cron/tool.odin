package cron

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:nc"

// What the model and the operator call.

// id: the job
// prompt: whole in itself: the job's session knows nothing of this one
// folder: where it works; this session's unless given
// check: a shell command run before each fire, at no cost: exit 0 fires with its output, 1 lets it pass
// minutes (1..1440): a fire's time limit
@(tool = "cron")
ABOUT :: "Schedules prompts. add takes schedule and prompt: \"30m\" or \"every 2h\" (recurring), \"in 45m\", " +
	"\"at 17:30\" or \"2026-09-10T09:00\" (once), \"every day at 9am\", \"weekdays at 9:30\", \"every mon,wed at 18:00\", " +
	"or five-field cron, in local time. Each job runs in a session of its own, and a fire's whole answer comes to this " +
	"session as its next prompt: never wait or poll for it, end your turn. Jobs run only while a nodecode process does. " +
	"nc.help(\"cron\") has the rest: checks, limits, wakes."

// Lists the jobs.
@(command = "cron")
overview :: proc() -> cell.Answer {
	return list()
}

// Adds a job: SCHEDULE | PROMPT, as in /cron add every day at 9am | sum up my inbox.
@(command = "cron add")
add_line :: proc(job: string) -> cell.Answer {
	schedule, bar, prompt := strings.partition(job, "|")
	if bar == "" {
		return "it goes /cron add SCHEDULE | PROMPT, as in /cron add every day at 9am | sum up my inbox"
	}
	return add(schedule = schedule, prompt = prompt)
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

// Adds a job.
// model: with its provider; the job keeps it for good
@(tool = "cron add")
add :: proc(schedule, prompt: string, name := "", folder := "", check := "", minutes: Maybe(int) = nil, provider := "", model := "") -> cell.Answer {
	context.allocator = context.temp_allocator
	origin := root_session(nc.session())
	now, text, title := now_of(), strings.trim_space(prompt), strings.trim_space(name)
	zone, zone_problem := zone_named(cell.settings(Settings).timezone)
	if text == "" {
		return cell.wrong("a job needs a prompt")
	}
	if model != "" && provider == "" {
		return cell.wrong("a model goes with its provider: name both")
	}
	times, problem := parse_schedule(schedule, now, zone)
	if problem != "" {
		return cell.Problem{problem}
	}
	place: string
	if place, problem = folder_for(folder, cell.session(origin).folder); problem != "" {
		return cell.Problem{problem}
	}
	next, _ := next_fire(times, now, zone)

	sync.guard(&lock)
	if problem = open_book(); problem != "" {
		return cell.Problem{problem}
	}
	if len(book.jobs) >= MOST_JOBS {
		return cell.wrong("there are %d jobs, the most there can be; remove one first", MOST_JOBS)
	}
	id := id_for(title if title != "" else text)
	append(&book.jobs, Job {
		id       = id,
		name     = first_line(title) if title != "" else id,
		prompt   = text,
		folder   = place,
		schedule = times,
		next     = next,
		minutes  = minutes.? or_else 0,
		provider = provider,
		model    = model,
		check    = strings.trim_space(check),
		made     = now,
		origin   = origin,
	})
	if problem = store(); problem != "" {
		return cell.Problem{problem}
	}
	cell.again(tick)
	return fmt.tprintf("job %s is added: %s, next %s. Its answers come to this session. It runs only while nodecode does%s%s", id, times.shown, at_text(next, now, zone), "; " if zone_problem != "" else "", zone_problem)
}

// Changes what is said of a job.
// folder: where it works from now on
// check: in place of the one it has; "" drops it
@(tool = "cron edit")
edit :: proc(id: string, schedule, prompt, name, folder, check: Maybe(string), minutes: Maybe(int)) -> cell.Answer {
	now, zone := now_of(), zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	if problem == "" && is_wake(job) {
		problem = "the wake is the operator's, who sets it with /wake on"
	}
	// On its own until all of it is right.
	set := job^ if problem == "" else {}
	if times, given := schedule.?; given && problem == "" {
		if set.schedule, problem = parse_schedule(times, now, zone); problem == "" {
			set.next, _ = next_fire(set.schedule, now, zone)
			set.state = .Active if set.state == .Done else set.state
		}
	}
	if text, given := prompt.?; given {
		set.prompt = strings.trim_space(text)
	}
	if place, given := folder.?; given && problem == "" {
		set.folder, problem = folder_for(place, job.folder)
	}
	if problem != "" {
		return cell.Problem{problem}
	}
	if text := strings.trim_space(name.? or_else ""); text != "" {
		set.name = first_line(text)
	}
	set.minutes = minutes.? or_else set.minutes
	set.check = strings.trim_space(check.? or_else set.check)
	job^ = set
	if problem = store(); problem != "" {
		return cell.Problem{problem}
	}
	cell.again(tick)
	return job_text(job_of(id), now, zone)
}

// Fires a job now, beside its schedule.
// note: what this fire is told besides
@(tool = "cron run", command = "cron run")
fire_now :: proc(id: string, note := "") -> cell.Answer {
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
	session, turn, problem := begin_fire(id, now_of(), zone_now(), note, .Asked)
	if problem != "" {
		return cell.wrong("%s is not fired: %s", id, problem)
	}
	return fmt.tprintf("%s is fired in %s, turn %s", id, session, turn)
}

// Lists the jobs.
@(tool = "cron list", command = "cron list")
list :: proc() -> cell.Answer {
	zone, zone_problem := zone_named(cell.settings(Settings).timezone)
	sync.guard(&lock)
	if problem := open_book(); problem != "" {
		return cell.Problem{problem}
	}
	return fmt.tprintf("%s%s%s", jobs_text(now_of(), zone), "\n" if zone_problem != "" else "", zone_problem)
}

// Shows a job whole.
@(tool = "cron show", command = "cron show")
show :: proc(id: string) -> cell.Answer {
	zone := zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	return job_text(job, now_of(), zone) if problem == "" else cell.Answer(cell.Problem{problem})
}

// Lists how a job's fires went.
@(tool = "cron runs", command = "cron runs")
runs :: proc(id: string) -> cell.Answer {
	zone := zone_now()
	sync.guard(&lock)
	job, problem := job_named(id)
	return runs_text(job, zone) if problem == "" else cell.Answer(cell.Problem{problem})
}

// Stops a job from firing until it is resumed.
@(tool = "cron pause", command = "cron pause")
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

// Has a paused job fire again.
@(tool = "cron resume", command = "cron resume")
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

// Drops a job.
@(tool = "cron remove", command = "cron remove")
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
	cell.again(tick)
	// What stood of it is over.
	nc.notice("", key = id)
	return said
}
