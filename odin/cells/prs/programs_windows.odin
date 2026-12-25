package prs

import "core:fmt"
import "core:os"
import "core:strings"
import win "core:sys/windows"
import "core:time"

foreign import kernel32 "system:Kernel32.lib"
@(default_calling_convention = "system")
foreign kernel32 {
	CreateJobObjectW :: proc(attributes: rawptr, name: win.LPCWSTR) -> win.HANDLE ---
	AssignProcessToJobObject :: proc(job, process: win.HANDLE) -> win.BOOL ---
	TerminateJobObject :: proc(job: win.HANDLE, code: win.UINT) -> win.BOOL ---
}

// program_path looks along the PATH alone: Windows itself would look first in the
// folder nodecode stands in, which may be a stranger's project. sh is the one that
// Git for Windows brings.
program_path :: proc(name: string) -> (path: string, found: bool) {
	list := os.get_env("PATH", context.temp_allocator)
	for entry in strings.split_iterator(&list, ";") {
		folder, _ := strings.replace_all(strings.trim(entry, `"`), `\`, "/", context.temp_allocator)
		if !os.is_absolute_path(folder) {
			continue
		}
		folder = strings.trim_right(folder, "/")
		if name != "sh" {
			if path = fmt.tprintf("%s/%s.exe", folder, name); os.is_file(path) {
				return path, true
			}
			continue
		}
		if !os.is_file(fmt.tprintf("%s/git.exe", folder)) {
			continue
		}
		for root := folder; root != ""; root = root[:max(0, strings.last_index_byte(root, '/'))] {
			// This one puts the tools beside it on its path.
			if path = fmt.tprintf("%s/bin/sh.exe", root); os.is_file(path) && os.is_file(fmt.tprintf("%s/usr/bin/sh.exe", root)) {
				return path, true
			}
		}
	}
	return "", false
}

// perform runs a job with all it starts in a job object, which ends whole when its
// time is up or the cell is turned off.
perform :: proc(job: ^Job) {
	from, to, err := os.pipe()
	if err != nil {
		job.problem = "it could not be started"
		return
	}
	defer os.close(from)
	process, unstarted := os.process_start({command = job.argv, working_dir = job.directory, env = job.environment, stdout = to, stderr = to})
	os.close(to)
	if unstarted != nil {
		job.problem = "it could not be started"
		return
	}
	group := CreateJobObjectW(nil, nil)
	defer win.CloseHandle(group)
	AssignProcessToJobObject(group, win.HANDLE(process.handle))

	drain :: proc(from: ^os.File, job: ^Job) -> (any: bool) {
		for len(job.output) <= OUTPUT_LIMIT {
			chunk: [16384]byte
			if there, _ := os.pipe_has_data(from); !there {
				return
			}
			n, wrong := os.read(from, chunk[:])
			if n <= 0 || wrong != nil {
				return
			}
			append(&job.output, ..chunk[:n])
			any = true
		}
		return
	}
	began := time.tick_now()
	for {
		// Looked at first, so that what it said last is still read.
		state, waited := os.process_wait(process, 0)
		some := drain(from, job)
		if waited == nil {
			job.code = state.exit_code
			// What it left behind is not to outlive it.
			TerminateJobObject(group, 1)
			return
		}
		if job.problem = overdue(job, began); job.problem != "" {
			TerminateJobObject(group, 1)
			_, _ = os.process_wait(process, 2 * time.Second)
			return
		}
		if !some {
			time.sleep(5 * time.Millisecond)
		}
	}
}
