package cron

import own "declared:cron"
import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time/datetime"
import "nodecode:files"
import "nodecode:nc"

// What the cell keeps: jobs.json in its data folder, written whole before anything
// is done on the strength of it.

State :: enum {
	Active,
	Paused,
	// It fires no more: it was to come once, or no date is left.
	Done,
}

Result :: enum {
	Ok,
	// It answered that there is nothing to say.
	Silent,
	Failed,
	Cancelled,
	Missed,
	Overrun,
	// Its check found nothing to do.
	Quiet,
	Check_Failed,
	Not_Fired,
	// A wake that was passed over.
	Skipped,
}

Outcome :: struct {
	at:     i64,
	result: Result,
	line:   string,
	turn:   string,
}

// Fire is a turn under way. It is stored before the prompt is given, so that a
// crash between the two loses a fire and never makes two of one.
Fire :: struct {
	// 0 when there is none.
	began:   i64,
	// Empty until the prompt was taken.
	turn:    string,
	// It ran past its time and was stopped.
	stopped: bool,
}

Job :: struct {
	id, name, prompt, folder: string,
	schedule:                 Schedule,
	state:                    State,
	// When it is due, or 0.
	next:                     i64,
	// Of its own, or 0 for the setting's.
	minutes:                  int,
	provider, model, check:   string,
	made:                     i64,
	// The session that made it, which its answers go to.
	origin:                   string,
	// Its own, once it fired.
	session:                  string,
	// Where that stood before the last fire, and that fire's turn if it failed: the
	// next one goes on from before it.
	before, spoiled:          string,
	fires:                    int,
	// Failures since it last answered.
	failures:                 int,
	fire:                     Fire,
	// What is still to be sent to the origin.
	report:                   string,
	// The last ones, the newest at the end.
	outcomes:                 [dynamic]Outcome,
	wake:                     Wake,
}

Book :: struct {
	jobs: [dynamic]Job,
}

MOST_JOBS :: 250
MOST_OUTCOMES :: 30
// How much of an answer's first line is kept and shown.
LINE :: 160

// Guards what follows. It is never held while nodecode is asked for anything but
// a setting, the cell's folder, or a line on the screen.
lock: sync.Mutex
book: Book
// Holds the book's texts. Each time it is stored it is read anew into another, so
// that nothing of what went stays.
arena: ^virtual.Arena
loaded: bool
// The fires that the end of a process cut short are struck out.
settled: bool

// open_book reads what is stored, once, and anew after a write that failed. The
// caller holds the lock.
open_book :: proc() -> (problem: string) {
	if loaded {
		return ""
	}
	path := book_path()
	if !os.exists(path) {
		loaded, settled = true, true
		return ""
	}
	data, err := os.read_entire_file(path, context.temp_allocator)
	if err != nil {
		return fmt.tprintf("the jobs in %s cannot be read: %v", path, err)
	}
	if !take_book(data) {
		return fmt.tprintf("the jobs in %s are not JSON that reads; put it right, or move it away", path)
	}
	loaded = true
	if !settled {
		settled = true
		for &job in book.jobs {
			if job.fire.began != 0 && job.fire.turn == "" {
				job.fire = {}
				note(&job, now_of(), .Not_Fired, "nodecode ended as it fired; it is not fired again")
			}
		}
		store()
	}
	return ""
}

@(private)
book_path :: proc() -> string {
	return fmt.tprintf("%s/jobs.json", nc.data())
}

@(private)
take_book :: proc(text: []byte) -> bool {
	fresh := new(virtual.Arena, runtime.heap_allocator())
	read: Book
	if json.unmarshal(text, &read, allocator = virtual.arena_allocator(fresh)) != nil {
		virtual.arena_destroy(fresh)
		free(fresh, runtime.heap_allocator())
		return false
	}
	old := arena
	book, arena = read, fresh
	if old != nil {
		virtual.arena_destroy(old)
		free(old, runtime.heap_allocator())
	}
	return true
}

// store writes the book and takes it anew, which ends every pointer into it. When it
// cannot be written, what was changed since is undone. The caller holds the lock.
store :: proc() -> (problem: string) {
	path := book_path()
	text, err := json.marshal(book, {pretty = true, use_enum_names = true}, context.temp_allocator)
	if err != nil {
		return fmt.tprintf("the jobs cannot be written: %v", err)
	}
	passing := fmt.tprintf("%s.new", path)
	failed := os.write_entire_file(passing, text)
	if failed == nil {
		failed = files.replace(passing, path)
	}
	if failed != nil {
		book, loaded = {}, false
		open_book()
		return fmt.tprintf("%s cannot be written: %v", path, failed)
	}
	take_book(text)
	return ""
}

job_of :: proc(id: string) -> ^Job {
	for &job in book.jobs {
		if job.id == id {
			return &job
		}
	}
	return nil
}

// job_named is for who asks by an id. The caller holds the lock.
job_named :: proc(id: string) -> (job: ^Job, problem: string) {
	if problem = open_book(); problem != "" {
		return
	}
	if job = job_of(id); job != nil {
		return
	}
	if len(book.jobs) == 0 {
		return nil, "there are no jobs yet"
	}
	ids := make([]string, len(book.jobs), context.temp_allocator)
	for each, i in book.jobs {
		ids[i] = each.id
	}
	return nil, fmt.tprintf("there is no job %q; there are %s", id, strings.join(ids, ", ", context.temp_allocator))
}

is_wake :: proc(job: ^Job) -> bool {
	return job.wake.longest != 0
}

// id_for makes an id of a name: small letters, digits and dashes, and none that is taken.
id_for :: proc(name: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for c in strings.to_lower(name, context.temp_allocator) {
		if strings.builder_len(b) == 32 {
			break
		}
		if c >= 'a' && c <= 'z' || c >= '0' && c <= '9' {
			strings.write_rune(&b, c)
		} else if text := strings.to_string(b); text != "" && text[len(text) - 1] != '-' {
			strings.write_byte(&b, '-')
		}
	}
	base := strings.trim_right(strings.to_string(b), "-")
	if base == "" {
		base = "job"
	}
	id := base
	for n := 2; job_of(id) != nil; n += 1 {
		id = fmt.tprintf("%s-%d", base, n)
	}
	return id
}

note :: proc(job: ^Job, at: i64, result: Result, line := "", turn := "") {
	if len(job.outcomes) >= MOST_OUTCOMES {
		ordered_remove(&job.outcomes, 0)
	}
	append(&job.outcomes, Outcome{at, result, first_line(line), turn})
}

last_of :: proc(job: ^Job) -> Outcome {
	return job.outcomes[len(job.outcomes) - 1] if len(job.outcomes) > 0 else {}
}

first_line :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	line = strings.trim_space(line)
	if strings.rune_count(line) <= LINE {
		return line
	}
	return fmt.tprintf("%s…", strings.cut(line, 0, LINE))
}

limit_of :: proc(job: ^Job) -> i64 {
	return i64(job.minutes if job.minutes > 0 else own.settings().timeout_minutes) * MINUTE
}

// What is told of them.

@(private)
NAMES := [Result]string {
	.Ok           = "ok",
	.Silent       = "silent",
	.Failed       = "failed",
	.Cancelled    = "cancelled",
	.Missed       = "missed",
	.Overrun      = "overrun",
	.Quiet        = "quiet",
	.Check_Failed = "check failed",
	.Not_Fired    = "not fired",
	.Skipped      = "skipped",
}

@(private)
STATES := [State]string {
	.Active = "active",
	.Paused = "paused",
	.Done   = "done",
}

outcome_text :: proc(o: Outcome, zone: ^datetime.TZ_Region) -> string {
	if o.at == 0 {
		return "never fired"
	}
	return fmt.tprintf("%s %s%s%s", NAMES[o.result], local_text(o.at, zone), ": " if o.line != "" else "", o.line)
}

next_text :: proc(job: ^Job, now: i64, zone: ^datetime.TZ_Region) -> string {
	switch {
	case job.fire.began != 0:
		return fmt.tprintf("firing since %s", local_text(job.fire.began, zone))
	case job.state != .Active:
		return STATES[job.state]
	}
	return fmt.tprintf("next %s", at_text(job.next, now, zone))
}

// jobs_text lists them, the next to fire first and those that do not at the end.
jobs_text :: proc(now: i64, zone: ^datetime.TZ_Region) -> string {
	if len(book.jobs) == 0 {
		return "no jobs; ask for one, as in \"every weekday at 9am, sum up my inbox\""
	}
	order := make([]^Job, len(book.jobs), context.temp_allocator)
	for &job, i in book.jobs {
		order[i] = &job
	}
	slice.stable_sort_by(order, proc(a, b: ^Job) -> bool {
		if (a.state == .Active) != (b.state == .Active) {
			return a.state == .Active
		}
		return a.state == .Active && a.next < b.next
	})
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%d job%s", len(order), "" if len(order) == 1 else "s")
	for job in order {
		fmt.sbprintf(&b, "\n%s · %s · %s · last %s", job.id, job.schedule.shown, next_text(job, now, zone), outcome_text(last_of(job), zone))
	}
	return strings.to_string(b)
}

job_text :: proc(job: ^Job, now: i64, zone: ^datetime.TZ_Region) -> string {
	b := strings.builder_make(context.temp_allocator)
	fact :: proc(b: ^strings.Builder, name, text: string) {
		if text != "" {
			fmt.sbprintf(b, "\n  %s: %s", name, text)
		}
	}
	fmt.sbprintf(&b, "job %s", job.id)
	fact(&b, "name", job.name if job.name != job.id else "")
	fact(&b, "schedule", job.schedule.shown)
	fact(&b, "state", next_text(job, now, zone))
	fact(&b, "last", outcome_text(last_of(job), zone))
	fact(&b, "fires", fmt.tprintf("%d%s", job.fires, fmt.tprintf(", %d failed in a row", job.failures) if job.failures > 1 else ""))
	fact(&b, "folder", job.folder)
	fact(&b, "session", job.session if job.session != "" else "begins with the first fire")
	fact(&b, "made in", job.origin)
	fact(&b, "model", strings.trim(fmt.tprintf("%s/%s", job.provider, job.model), "/"))
	fact(&b, "time limit", duration_text(limit_of(job)))
	fact(&b, "check", job.check)
	fact(&b, "waits to be sent", first_line(job.report))
	fact(&b, "prompt", job.prompt)
	return strings.to_string(b)
}

runs_text :: proc(job: ^Job, zone: ^datetime.TZ_Region) -> string {
	if len(job.outcomes) == 0 {
		return fmt.tprintf("%s has not fired yet", job.id)
	}
	b := strings.builder_make(context.temp_allocator)
	#reverse for o in job.outcomes {
		fmt.sbprintf(&b, "%s%s%s%s", "\n" if strings.builder_len(b) > 0 else "", outcome_text(o, zone), " · turn " if o.turn != "" else "", o.turn)
	}
	return strings.to_string(b)
}
