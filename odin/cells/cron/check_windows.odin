package cron

import "core:fmt"
import "core:os"
import "core:strings"
import win "core:sys/windows"
import "core:time"
import "nodecode:nc"

foreign import kernel32 "system:Kernel32.lib"
@(private, default_calling_convention = "system")
foreign kernel32 {
	CreateJobObjectW :: proc(attributes: rawptr, name: win.LPCWSTR) -> win.HANDLE ---
	AssignProcessToJobObject :: proc(job, process: win.HANDLE) -> win.BOOL ---
	TerminateJobObject :: proc(job: win.HANDLE, code: win.UINT) -> win.BOOL ---
}

// perform runs a check through the sh of Git, in a job of its own, which ends whole when
// its time is up or the cell is turned off.
perform :: proc(check: ^Check) {
	// nodecode's own shell knows where it is.
	root, code := nc.sh_status("cygpath -m /")
	script := strings.concatenate({strings.trim_suffix(check.output, ".txt"), ".sh"}, context.temp_allocator)
	if code != 0 || os.write_entire_file(script, check.command) != nil {
		check.problem = "could not be started"
		return
	}
	defer os.remove(script)
	wide :: proc(path: string) -> win.wstring {
		native, _ := strings.replace_all(path, "/", `\`, context.temp_allocator)
		return win.utf8_to_wstring(native, context.temp_allocator)
	}
	inherits := win.SECURITY_ATTRIBUTES {
		nLength        = size_of(win.SECURITY_ATTRIBUTES),
		bInheritHandle = true,
	}
	shared := win.DWORD(win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE)
	output := win.CreateFileW(wide(check.output), win.GENERIC_WRITE, shared, &inherits, win.CREATE_ALWAYS, win.FILE_ATTRIBUTE_NORMAL, nil)
	if output == win.INVALID_HANDLE_VALUE {
		check.problem = "could not be started"
		return
	}
	defer win.CloseHandle(output)
	input := win.CreateFileW(win.L("NUL"), win.GENERIC_READ, shared, &inherits, win.OPEN_EXISTING, win.FILE_ATTRIBUTE_NORMAL, nil)
	defer win.CloseHandle(input)

	sh := fmt.tprintf("%s/bin/sh.exe", strings.trim_right(strings.trim_space(root), "/"))
	start := win.STARTUPINFOW {
		cb         = size_of(win.STARTUPINFOW),
		dwFlags    = win.STARTF_USESTDHANDLES,
		hStdInput  = input,
		hStdOutput = output,
		hStdError  = output,
	}
	made: win.PROCESS_INFORMATION
	// Neither path can hold a quote.
	line := win.utf8_to_wstring(fmt.tprintf(`"%s" "%s"`, sh, script), context.temp_allocator)
	if !win.CreateProcessW(wide(sh), line, nil, nil, true, win.CREATE_SUSPENDED | win.CREATE_NO_WINDOW | win.CREATE_NEW_PROCESS_GROUP, nil, wide(check.folder), &start, &made) {
		check.problem = "could not be started; is its folder there?"
		return
	}
	job := CreateJobObjectW(nil, nil)
	AssignProcessToJobObject(job, made.hProcess)
	win.ResumeThread(made.hThread)
	win.CloseHandle(made.hThread)
	defer win.CloseHandle(made.hProcess)
	defer win.CloseHandle(job)
	began := time.tick_now()
	for win.WaitForSingleObject(made.hProcess, 10) != win.WAIT_OBJECT_0 {
		if check.problem = overdue(check, began); check.problem != "" {
			TerminateJobObject(job, 137)
			win.WaitForSingleObject(made.hProcess, 2000)
			return
		}
	}
	status: win.DWORD
	win.GetExitCodeProcess(made.hProcess, &status)
	check.code = int(status)
}
