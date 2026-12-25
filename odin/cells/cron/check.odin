package cron

import own "declared:cron"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:nc"

// A job's check is a shell command that says whether a fire is worth a turn. Each runs on
// a thread of its own, so that a slow one holds up no other job.

// What it may print. It goes to a file, so that nothing it leaves behind can hold a
// pipe's end.
MOST_OUTPUT :: 16 << 20
// How much of that its fire is told of.
MOST_PRINTED :: 4000

Check :: struct {
	job, command, folder: string,
	// Where it prints to.
	output:               string,
	limit:                time.Duration,
	thread:               ^thread.Thread,
	// Set under the lock, last.
	done:                 bool,
	code:                 int,
	// Why there is no code.
	problem:              string,
}

// Guarded by the lock.
checks: [dynamic]^Check

@(private)
checking :: proc(id: string) -> bool {
	for check in checks {
		if check.job == id {
			return true
		}
	}
	return false
}

@(private)
start_check :: proc(job: ^Job) {
	context.allocator = runtime.heap_allocator()
	check := new(Check)
	check.job, check.command, check.folder = strings.clone(job.id), strings.clone(job.check), strings.clone(job.folder)
	check.output = fmt.aprintf("%s/check-%s.txt", nc.data(), job.id)
	check.limit = time.Duration(own.settings().check_timeout_seconds) * time.Second
	if len(checks) == 0 {
		// Its first allocator may be of an evaluation long over.
		delete(checks)
		checks = make([dynamic]^Check)
	}
	append(&checks, check)
	check.thread = thread.create_and_start_with_data(check, proc(data: rawptr) {
		check := (^Check)(data)
		perform(check)
		{
			sync.guard(&lock)
			check.done = true
		}
		sync.sema_post(&news)
	})
}

@(private)
settle_checks :: proc(now: i64) {
	for !sync.atomic_load(&ended) {
		check: ^Check
		{
			sync.guard(&lock)
			for each, i in checks {
				if each.done {
					check = each
					unordered_remove(&checks, i)
					break
				}
			}
		}
		if check == nil {
			return
		}
		printed := printed_by(check)
		settle_check(check, printed, now)
		thread.destroy(check.thread)
		for text in ([]string{check.job, check.command, check.folder, check.output}) {
			delete(text, runtime.heap_allocator())
		}
		free(check, runtime.heap_allocator())
	}
}

@(private)
settle_check :: proc(check: ^Check, printed: string, now: i64) {
	zone := zone_now()
	say: Say
	{
		sync.guard(&lock)
		job := job_of(check.job)
		// One that was removed, paused or given another check meanwhile takes nothing from it.
		if job == nil || job.state == .Paused || job.check != check.command {
			return
		}
		switch {
		case check.problem == "" && check.code == 0:
		case check.problem == "" && check.code == 1:
			// Checks that failed are over; fires that did are not until one answers.
			if last_of(job).result == .Check_Failed {
				job.failures = 0
				say = {key = check.job}
			}
			note(job, now, .Quiet, "the check found nothing to do")
			store()
		case:
			reason := fmt.tprintf("the check %s%s%s", check.problem if check.problem != "" else fmt.tprintf("ended with %d", check.code), ": " if printed != "" else "", first_line(printed))
			note(job, now, .Check_Failed, reason)
			say = failed(job, now, zone, reason, "checks")
			store()
		}
	}
	if check.problem != "" || check.code != 0 {
		tell(say)
		return
	}
	extra := fmt.tprintf("[the check `%s` ended with 0 and printed nothing]", check.command)
	if printed != "" {
		cut := len(printed) > MOST_PRINTED
		extra = fmt.tprintf("[the check `%s` ended with 0; it printed:]\n%s%s", check.command, strings.to_valid_utf8(printed[:min(len(printed), MOST_PRINTED)], "", context.temp_allocator), fmt.tprintf("\n[cut at %d characters]", MOST_PRINTED) if cut else "")
	}
	begin_fire(check.job, now, zone, extra, .Checked)
}

// overdue is why a check that runs is to be ended.
@(private)
overdue :: proc(check: ^Check, began: time.Tick) -> string {
	info, err := os.stat(check.output, context.temp_allocator)
	switch {
	case sync.atomic_load(&ended):
		return "was cut off as the cell was turned off"
	case time.tick_since(began) > check.limit:
		return "took longer than check_timeout_seconds"
	case err == nil && info.size > MOST_OUTPUT:
		return "printed too much"
	}
	return ""
}

@(private)
printed_by :: proc(check: ^Check) -> string {
	file, err := os.open(check.output)
	if err != nil {
		return ""
	}
	defer os.remove(check.output)
	defer os.close(file)
	text := make([]byte, MOST_PRINTED + 1, context.temp_allocator)
	n, _ := os.read_full(file, text)
	return strings.trim_space(string(text[:max(n, 0)]))
}
