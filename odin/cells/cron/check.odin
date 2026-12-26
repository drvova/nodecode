package cron

import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:programs"

// A job's check is a shell command that says whether a fire is worth a turn. Each runs on
// a thread of its own, so that a slow one holds up no other job.

// What it may print.
MOST_OUTPUT :: 16 << 20
// How much of that its fire is told of.
MOST_PRINTED :: 4000

Check :: struct {
	job, command, folder: string,
	limit:                time.Duration,
	thread:               ^thread.Thread,
	// Set under the lock, last.
	done:                 bool,
	ran:                  programs.Result,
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
	check.limit = time.Duration(cell.settings(Settings).check_timeout_seconds) * time.Second
	if len(checks) == 0 {
		// Its first allocator may be of an evaluation long over.
		delete(checks)
		checks = make([dynamic]^Check)
	}
	append(&checks, check)
	check.thread = thread.create_and_start_with_data(check, proc(data: rawptr) {
		check := (^Check)(data)
		context.allocator = runtime.heap_allocator()
		perform(check)
		free_all(context.temp_allocator)
		{
			sync.guard(&lock)
			check.done = true
		}
		cell.again(tick)
	})
}

@(private)
settle_checks :: proc(now: i64) {
	for !cell.ending() {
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
		settle_check(check, now)
		thread.destroy(check.thread)
		for text in ([]string{check.job, check.command, check.folder, check.ran.output}) {
			delete(text, runtime.heap_allocator())
		}
		free(check, runtime.heap_allocator())
	}
}

@(private)
settle_check :: proc(check: ^Check, now: i64) {
	printed, code, problem := strings.trim_space(check.ran.output), check.ran.exit_code, cut_off(check.ran.ending)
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
		case problem == "" && code == 0:
		case problem == "" && code == 1:
			// Checks that failed are over; fires that did are not until one answers.
			if last_of(job).result == .Check_Failed {
				job.failures = 0
				say = {key = check.job}
			}
			note(job, now, .Quiet, "the check found nothing to do")
			store()
		case:
			reason := fmt.tprintf("the check %s%s%s", problem if problem != "" else fmt.tprintf("ended with %d", code), ": " if printed != "" else "", first_line(printed))
			note(job, now, .Check_Failed, reason)
			say = failed(job, now, zone, reason, "checks")
			store()
		}
	}
	if problem != "" || code != 0 {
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

// cut_off is why a check did not end by itself, behind "the check".
@(private)
cut_off :: proc(ending: programs.Ending) -> string {
	switch ending {
	case .Exited:
	case .Not_Started:
		return "could not be started"
	case .Timed_Out:
		return "took longer than check_timeout_seconds"
	case .Cancelled:
		return "was cut off as the cell was turned off"
	case .Output_Limit:
		return "printed too much"
	}
	return ""
}

// perform runs a check through sh, all of which ends when its time is up or the cell
// is turned off.
@(private)
perform :: proc(check: ^Check) {
	check.ran = programs.run({argv = {"sh", "-c", check.command}, directory = check.folder, timeout = check.limit, cancel = cell.off(), limit = MOST_OUTPUT})
}
