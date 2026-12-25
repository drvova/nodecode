package cyber_security

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

Lookup :: enum {
	Missing,
	Found,
	Script,
}

// program_path looks along the PATH alone. Windows itself would look first in the
// folder nodecode stands in, which may be a stranger's project.
program_path :: proc(name: string) -> (path: string, how: Lookup) {
	list := os.get_env("PATH", context.temp_allocator)
	for entry in strings.split_iterator(&list, ";") {
		folder := strings.trim(entry, `"`)
		if !os.is_absolute_path(folder) {
			continue
		}
		path = fmt.tprintf(`%s\%s.exe`, folder, name)
		if os.exists(path) && !os.is_directory(path) {
			return path, .Found
		}
		// A script needs cmd, which reads its words by rules of its own.
		for suffix in ([]string{"cmd", "bat"}) {
			if os.exists(fmt.tprintf(`%s\%s.%s`, folder, name, suffix)) {
				return "", .Script
			}
		}
	}
	return "", .Missing
}

// perform runs a job's words. Only single programs come here: what needs a shell
// is not run on Windows, so there is no group of processes to end.
perform :: proc(job: ^Job) {
	out_read, out_write, out_err := os.pipe()
	if out_err != nil {
		job.problem = "it could not be started"
		return
	}
	defer os.close(out_read)
	err_read, err_write, err_err := os.pipe()
	if err_err != nil {
		os.close(out_write)
		job.problem = "it could not be started"
		return
	}
	defer os.close(err_read)
	process, problem := os.process_start({command = job.argv, working_dir = job.directory, stdout = out_write, stderr = err_write})
	os.close(out_write)
	os.close(err_write)
	if problem != nil {
		job.problem = "it could not be started"
		return
	}

	// drain takes what there is, and says whether there was any.
	drain :: proc(from: ^os.File, to: ^[dynamic]byte) -> (any: bool) {
		for {
			there, _ := os.pipe_has_data(from)
			if !there {
				return
			}
			chunk: [16384]byte
			n, err := os.read(from, chunk[:])
			if n <= 0 || err != nil {
				return
			}
			append(to, ..chunk[:n])
			any = true
			if len(to) > OUTPUT_LIMIT {
				return
			}
		}
	}
	began := time.tick_now()
	for {
		state, waited := os.process_wait(process, 0)
		exited := waited == nil
		some := drain(out_read, &job.output)
		some |= drain(err_read, &job.errors)
		if exited {
			job.code = state.exit_code
			return
		}
		switch {
		case waited != .Timeout:
			job.problem = "it was lost"
			return
		case sync.atomic_load(&ended):
			job.problem = "the cell was turned off"
		case time.tick_since(began) > job.limit:
			job.problem = "it took too long"
		case len(job.output) + len(job.errors) > OUTPUT_LIMIT:
			job.problem = "it printed too much"
		}
		if job.problem != "" {
			_ = os.process_kill(process)
			_, _ = os.process_wait(process, 2 * time.Second)
			return
		}
		if !some {
			time.sleep(5 * time.Millisecond)
		}
	}
}
