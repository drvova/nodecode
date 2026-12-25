// cyber_security reads a feed of recent advisories and says which of them this
// machine, or a site's folder on it, still needs the patch for.
//
// The feed is data. It is fetched, and an unattended job writes it from the
// news, so it decides which advisories there are and what a version means, and
// never which program runs: see runnable.
package cyber_security

import own "declared:cyber-security"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:programs"
import "nodecode:sys"

// A command is answered within 30 seconds, and a tool within 10 minutes.
COMMAND_TIME :: 24 * time.Second
TOOL_TIME :: 5 * time.Minute

// every_refresh reads the feed once its hours are over. The setting is
// looked at each minute, so that a change of it counts before they are.
every_refresh :: proc() {
	@(static) read: time.Tick
	context.allocator = context.temp_allocator
	if read != {} && time.tick_since(read) < time.Duration(own.settings().refresh_hours) * time.Hour {
		return
	}
	refresh()
	read = time.tick_now()
}

// on_stop waits for the programs of the checks, which end by themselves then.
on_stop :: proc() {
	for sync.atomic_load(&in_flight) > 0 {
		time.sleep(5 * time.Millisecond)
	}
}

refresh :: proc() {
	url := own.settings().feed_url
	r := nc.http(url, seconds = 15)
	take(&latest, url, r.status, r.body, r.failure, time.now())
}

security_report :: proc(call: own.Security_Report) -> cell.Answer {
	context.allocator = context.temp_allocator
	return checked(call.dir.? or_else "", call.host.? or_else "", TOOL_TIME)
}

security_show :: proc(call: own.Security_Show) -> cell.Answer {
	context.allocator = context.temp_allocator
	return show(current(&latest), call.id, here(call.dir.? or_else "", call.host.? or_else "", 0))
}

security_list :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	return list(current(&latest))
}

command_security :: proc(args: string) -> cell.Answer {
	context.allocator = context.temp_allocator
	words := strings.fields(args)
	if len(words) == 0 {
		return fmt.tprintf("%s\n%s", list(current(&latest)), USAGE)
	}
	switch words[0] {
	case "check":
		dir, host, problem := places(words[1:])
		return fmt.tprintf("%s\n%s", problem, USAGE) if problem != "" else checked(dir, host, COMMAND_TIME)
	case "show":
		return show(current(&latest), words[1] if len(words) > 1 else "", here("", "", 0))
	case "refresh":
		refresh()
		return current(&latest).status
	}
	return fmt.tprintf("%s is not one of its choices\n%s", words[0], USAGE)
}

USAGE :: `/security show ID           one advisory: the fix, the stopgap, the signs
/security check [DIR] [HOST]  this machine, and a site: its folder, its public name
/security refresh           read the feed again`

// places tells a folder from a host name, in any order.
places :: proc(words: []string) -> (dir, host, problem: string) {
	for word in words {
		switch {
		case strings.contains_any(word, `/\`) && dir == "":
			dir = word
		case strings.contains(word, ".") && !strings.contains_any(word, `/\`) && host == "":
			host = word
		case:
			return "", "", fmt.tprintf("%s is neither a folder like /var/www/site nor a host like example.com, or it is one too many", word)
		}
	}
	return
}

// here is this machine as the checks see it.
here :: proc(dir, host: string, limit: time.Duration) -> Machine {
	return {dir = whole_path(dir), host = host, shipped = shipped_commands(), run = run_program, windows = ODIN_OS == .Windows, deadline = time.tick_add(time.tick_now(), limit)}
}

checked :: proc(dir, host: string, limit: time.Duration) -> string {
	m := here(dir, host, limit)
	if problem := folder_problem(m.dir); problem != "" {
		return fmt.tprintf("nothing was checked: %s", problem)
	}
	return report(current(&latest), &m)
}

in_flight: int

PROGRAM_TIME :: 20 * time.Second
OUTPUT_LIMIT :: 1_000_000

Job :: struct {
	argv:      []string,
	directory: string,
	limit:     time.Duration,
	ran:       programs.Result,
	done:      bool,
}

// run_program runs words with no shell of ours, from a folder that holds nothing:
// Python looks for modules where it stands, and that may be a stranger's project.
// The words run on a thread of the cell's own, as the caller's may be stopped at
// any moment, and nobody would then end what it had started.
run_program :: proc(argv: []string, limit: time.Duration) -> Ran {
	program, found := sys.program_of(argv[0])
	switch {
	case !found:
		return {missing = true}
	case strings.has_suffix(program, ".cmd") || strings.has_suffix(program, ".bat"):
		// It needs cmd, which reads its words by rules of its own.
		return {problem = "it is a script here, which is not run"}
	}
	// The thread's own record is to outlive this call, as the job is.
	caller, heap := context.allocator, runtime.heap_allocator()
	context.allocator = heap
	job := new(Job)
	job.argv = make([]string, len(argv), heap)
	for word, i in argv {
		job.argv[i] = strings.clone(word if i > 0 else program, heap)
	}
	job.directory = strings.clone(nc.data(), heap)
	job.limit = min(limit, PROGRAM_TIME)
	sync.atomic_add(&in_flight, 1)
	if cell.ending() || !sys.apart(job, proc(job: ^Job) {
			job.ran = programs.run({argv = job.argv, directory = job.directory, timeout = job.limit, cancel = cell.off(), errors = true, limit = OUTPUT_LIMIT}, runtime.heap_allocator())
			sync.atomic_store(&job.done, true)
			sync.atomic_sub(&in_flight, 1)
		}) {
		sync.atomic_sub(&in_flight, 1)
		return {problem = "it could not be started"}
	}
	for !sync.atomic_load(&job.done) {
		time.sleep(2 * time.Millisecond)
	}
	ran := Ran {
		output  = strings.clone(job.ran.output, caller),
		errors  = strings.clone(job.ran.errors, caller),
		code    = job.ran.exit_code,
		problem = programs.trouble(job.ran),
		missing = job.ran.exit_code == 127 && job.ran.ending == .Exited,
	}
	for word in job.argv {
		delete(word, heap)
	}
	delete(job.argv, heap)
	delete(job.directory, heap)
	delete(job.ran.output)
	delete(job.ran.errors)
	free(job, heap)
	return ran
}
