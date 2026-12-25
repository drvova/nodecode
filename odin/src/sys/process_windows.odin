package sys

import "core:fmt"
import "core:os"
import "core:strings"
import win "core:sys/windows"

Process :: struct {
	handle: win.HANDLE,
	// Holds the process and what it starts, once it was asked for.
	job:    win.HANDLE,
}

Start :: enum {
	// It gets a job of its own, by which all it starts can be ended.
	In_A_Job,
	// It shows no window, and no Ctrl-C of this terminal reaches it.
	Apart,
	// It ends when this process does, which what it starts does not.
	With_Us,
}

foreign import kernel32 "system:Kernel32.lib"
@(private, default_calling_convention = "system")
foreign kernel32 {
	CreateJobObjectW :: proc(attributes: rawptr, name: win.LPCWSTR) -> win.HANDLE ---
	AssignProcessToJobObject :: proc(job, process: win.HANDLE) -> win.BOOL ---
	SetInformationJobObject :: proc(job: win.HANDLE, class: win.DWORD, info: rawptr, size: win.DWORD) -> win.BOOL ---
	TerminateJobObject :: proc(job: win.HANDLE, code: win.UINT) -> win.BOOL ---
}

@(private)
HANDLE_LIST :: 0x00020002

// start runs a program with three descriptors as its standard ones, and none
// else of this process's. The environment's changes are as programs's.
start :: proc(argv: []string, directory: string, standard: [3]FD, how: bit_set[Start] = {}, environment: []string = nil) -> (process: Process, problem: string) {
	program, found := program_of(argv[0])
	if !found {
		return {}, fmt.aprintf("%s cannot be run: there is no such program", argv[0])
	}
	line := strings.builder_make(context.temp_allocator)
	script := is_script(program)
	if script {
		// Only the shell runs it. With /s it takes off the outer quotes, and those alone.
		strings.write_string(&line, `cmd.exe /d /s /c "`)
	}
	for word, i in argv {
		// It fills in a %NAME% within quotes too, and reads a quote its own way.
		if script && i > 0 && strings.contains_any(word, "\"%\r\n") {
			return {}, fmt.aprintf("%s cannot be run: it is a script, which cannot be given %q", argv[0], word)
		}
		if i > 0 {
			strings.write_byte(&line, ' ')
		}
		write_word(&line, (native(program) if script else program) if i == 0 else word)
	}
	if script {
		strings.write_byte(&line, '"')
		program = fmt.tprintf("%s/System32/cmd.exe", slashes(os.get_env("SystemRoot", context.temp_allocator)))
	}

	info: win.STARTUPINFOEXW
	info.StartupInfo.cb = size_of(info)
	info.StartupInfo.dwFlags = win.STARTF_USESTDHANDLES
	handed: [3]win.HANDLE
	listed: [3]win.HANDLE
	n := 0
	outer: for fd, i in standard {
		handed[i], _ = handle_of(fd)
		if handed[i] == nil || handed[i] == win.INVALID_HANDLE_VALUE {
			continue
		}
		for other in listed[:n] {
			if other == handed[i] {
				continue outer
			}
		}
		listed[n] = handed[i]
		n += 1
		// Only those in the list go to the new process, whatever another thread starts meanwhile.
		win.SetHandleInformation(handed[i], win.HANDLE_FLAG_INHERIT, win.HANDLE_FLAG_INHERIT)
	}
	defer for fd in standard {
		if fd != STDIN && fd != STDOUT && fd != STDERR {
			keep(fd)
		}
	}
	info.StartupInfo.hStdInput, info.StartupInfo.hStdOutput, info.StartupInfo.hStdError = handed[0], handed[1], handed[2]
	size: win.SIZE_T
	win.InitializeProcThreadAttributeList(nil, 1, 0, &size)
	info.lpAttributeList = auto_cast raw_data(make([]u8, size, context.temp_allocator))
	win.InitializeProcThreadAttributeList(info.lpAttributeList, 1, 0, &size)
	defer win.DeleteProcThreadAttributeList(info.lpAttributeList)
	if n > 0 {
		win.UpdateProcThreadAttribute(info.lpAttributeList, 0, HANDLE_LIST, &listed[0], uint(n) * size_of(win.HANDLE), nil, nil)
	}

	flags := win.DWORD(win.EXTENDED_STARTUPINFO_PRESENT | win.CREATE_UNICODE_ENVIRONMENT)
	if how & {.In_A_Job, .With_Us} != {} {
		flags |= win.CREATE_SUSPENDED
	}
	if .Apart in how {
		flags |= win.CREATE_NO_WINDOW | win.CREATE_NEW_PROCESS_GROUP
	}
	made: win.PROCESS_INFORMATION
	folder := wide(native(directory)) if directory != "" else nil
	block := changed(environment) if len(environment) > 0 else nil
	command := wide(strings.to_string(line))
	started := bool(win.CreateProcessW(wide(native(program)), command, nil, nil, true, flags, block, folder, &info.StartupInfo, &made))
	if !started {
		return {}, fmt.aprintf("%s cannot be run: %s", argv[0], failure())
	}
	process.handle = made.hProcess
	if how & {.In_A_Job, .With_Us} != {} {
		process.job = CreateJobObjectW(nil, nil)
		if .With_Us in how {
			EXTENDED_LIMITS, SILENT_BREAKAWAY, KILL_ON_CLOSE :: 9, 0x1000, 0x2000
			Limits :: struct {
				times:    [2]i64,
				flags:    win.DWORD,
				sets:     [2]uint,
				active:   win.DWORD,
				affinity: uint,
				classes:  [2]win.DWORD,
				io:       [6]u64,
				memory:   [4]uint,
			}
			#assert(size_of(Limits) == 144)
			limits := Limits{flags = SILENT_BREAKAWAY | KILL_ON_CLOSE}
			SetInformationJobObject(process.job, EXTENDED_LIMITS, &limits, size_of(limits))
		}
		AssignProcessToJobObject(process.job, process.handle)
		win.ResumeThread(made.hThread)
	}
	win.CloseHandle(made.hThread)
	return
}

// changed is this process's environment with some of it another.
@(private)
changed :: proc(changes: []string) -> rawptr {
	name_of :: proc(entry: string) -> string {
		// The names of a drive's own folders begin with the sign.
		at := strings.index_byte(entry[min(1, len(entry)):], '=')
		return entry if at < 0 else entry[:at + 1]
	}
	all, _ := os.environ(context.temp_allocator)
	block := make([dynamic]u16, context.temp_allocator)
	outer: for entry in all {
		for change in changes {
			if strings.equal_fold(name_of(entry), name_of(change)) {
				continue outer
			}
		}
		append(&block, ..win.utf8_to_utf16(entry, context.temp_allocator))
		append(&block, 0)
	}
	for change in changes {
		if strings.contains_rune(change, '=') {
			append(&block, ..win.utf8_to_utf16(change, context.temp_allocator))
			append(&block, 0)
		}
	}
	append(&block, 0)
	return raw_data(block)
}

// end_job ends a process started in a job, and all that it started.
end_job :: proc(process: Process, code: int) {
	TerminateJobObject(process.job, win.UINT(code))
}

let_go :: proc(process: Process) {
	win.CloseHandle(process.handle)
	if process.job != nil {
		win.CloseHandle(process.job)
	}
}

// write_word quotes a word as the C library of the program that is started
// takes a line apart: a backslash is one unless a quote follows.
@(private)
write_word :: proc(b: ^strings.Builder, word: string) {
	strings.write_byte(b, '"')
	slashes := 0
	for i in 0 ..< len(word) {
		switch word[i] {
		case '\\':
			slashes += 1
			continue
		case '"':
			for _ in 0 ..< 2 * slashes + 1 {
				strings.write_byte(b, '\\')
			}
		case:
			for _ in 0 ..< slashes {
				strings.write_byte(b, '\\')
			}
		}
		slashes = 0
		strings.write_byte(b, word[i])
	}
	for _ in 0 ..< 2 * slashes {
		strings.write_byte(b, '\\')
	}
	strings.write_byte(b, '"')
}

@(private)
is_script :: proc(path: string) -> bool {
	return strings.has_suffix(path, ".cmd") || strings.has_suffix(path, ".bat")
}

// has_program says whether a program can be run by its name.
has_program :: proc(name: string) -> bool {
	_, found := program_of(name)
	return found
}

// program_of finds a program by its name, and never in what the path has relative to
// where this process stands: that may be a stranger's project. The shell and its tools are Git's,
// and tar is the system's own: Git's takes C: for another machine.
program_of :: proc(name: string) -> (path: string, found: bool) {
	if strings.contains_any(name, "/\\") {
		return with_suffix(name)
	}
	if name == "tar" {
		return with_suffix(fmt.tprintf("%s/System32/tar", slashes(os.get_env("SystemRoot", context.temp_allocator))))
	}
	if name != "sh" {
		if path, found = on_path(name); found {
			return
		}
	}
	root := git_root() or_return
	if name == "sh" {
		// This one puts the tools beside it on the path.
		if path, found = with_suffix(fmt.tprintf("%s/bin/sh", root)); found {
			return
		}
	}
	return with_suffix(fmt.tprintf("%s/usr/bin/%s", root, name))
}

@(private)
with_suffix :: proc(path: string) -> (whole: string, found: bool) {
	if os.is_file(path) {
		return path, true
	}
	whole = fmt.tprintf("%s.exe", path)
	return whole, os.is_file(whole)
}

@(private)
on_path :: proc(name: string) -> (path: string, found: bool) {
	folders := os.get_env("PATH", context.temp_allocator)
	for entry in strings.split_iterator(&folders, ";") {
		folder := strings.trim(entry, `"`)
		if !is_absolute(slashes(folder)) {
			continue
		}
		whole := fmt.tprintf("%s/%s", strings.trim_right(slashes(folder), "/"), name)
		// npm puts one for another shell beside its script, under the bare name.
		for suffix in ([]string{".exe", ".cmd", ".bat"}) {
			if path = strings.concatenate({whole, suffix}, context.temp_allocator); os.is_file(path) {
				return path, true
			}
		}
		if (strings.has_suffix(name, ".exe") || is_script(name)) && os.is_file(whole) {
			return whole, true
		}
	}
	return "", false
}

// git_root is where Git for Windows is installed.
@(private)
git_root :: proc() -> (root: string, found: bool) {
	if git, there := on_path("git"); there {
		root = git
		for {
			at := strings.last_index_byte(root, '/')
			if at < 0 {
				break
			}
			root = root[:at]
			if os.is_file(fmt.tprintf("%s/usr/bin/sh.exe", root)) {
				return root, true
			}
		}
	}
	for pair in ([][2]string{{"ProgramFiles", "Git"}, {"LOCALAPPDATA", "Programs/Git"}}) {
		root = fmt.tprintf("%s/%s", slashes(os.get_env(pair[0], context.temp_allocator)), pair[1])
		if os.is_file(fmt.tprintf("%s/usr/bin/sh.exe", root)) {
			return root, true
		}
	}
	return "", false
}

is_running :: proc(pid: int) -> bool {
	process := win.OpenProcess(win.SYNCHRONIZE, false, win.DWORD(pid))
	if process == nil {
		// One of another account's is there too.
		return win.GetLastError() == win.ERROR_ACCESS_DENIED
	}
	defer win.CloseHandle(process)
	return win.WaitForSingleObject(process, 0) == win.WAIT_TIMEOUT
}
