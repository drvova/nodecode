package mcp

import "core:fmt"
import "core:os"
import "core:strings"
import win "core:sys/windows"
import "nodecode:sys"

INHERITED := []string{"PATH", "HOME", "LANG", "TEMP", "TMP", "TZ", "NO_COLOR"}
// Without these most programs of Windows do not start, or do not find their own.
NEEDED := []string {
	"SystemRoot", "SystemDrive", "windir", "ComSpec", "PATHEXT", "PROCESSOR_ARCHITECTURE", "NUMBER_OF_PROCESSORS", "OS",
	"USERPROFILE", "USERNAME", "HOMEDRIVE", "HOMEPATH", "APPDATA", "LOCALAPPDATA", "ProgramData", "ProgramFiles", "ProgramFiles(x86)",
}

// Child is a server's program, in a job that holds all it starts and ends with
// nodecode. Its errors go to a file, and its input and output are pipes.
Child :: struct {
	process, job, input, output: win.HANDLE,
	reaped:                      bool,
	// What it ended with.
	code:                        int,
}

@(private = "file")
program_of :: proc(name, folders: string) -> string {
	with_suffix :: proc(path: string) -> string {
		// npx and its like are scripts there, beside one for another shell.
		for suffix in ([]string{".exe", ".cmd", ".bat", ".com"}) {
			if strings.equal_fold(os.ext(path), suffix) && os.is_file(path) {
				return path
			}
			if whole := fmt.tprintf("%s%s", path, suffix); os.is_file(whole) {
				return whole
			}
		}
		return ""
	}
	if strings.contains_any(name, "/\\") {
		return with_suffix(sys.native(name))
	}
	rest := folders
	for part in strings.split_iterator(&rest, ";") {
		if part == "" {
			continue
		}
		if found := with_suffix(sys.native(fmt.tprintf("%s\\%s", strings.trim_right(part, "/\\"), name))); found != "" {
			return found
		}
	}
	return ""
}

// line_for is how a program is started with its words. A script goes
// through the system's shell, which reads some signs whatever the quotes.
@(private = "file")
line_for :: proc(program: string, words: []string) -> (runs, line: string, problem: Maybe(string)) {
	b := strings.builder_make(context.temp_allocator)
	runs = program
	is_script := strings.equal_fold(os.ext(program), ".cmd") || strings.equal_fold(os.ext(program), ".bat")
	if is_script {
		for word in words {
			if strings.contains_any(word, "\"%\r\n") || strings.has_suffix(word, "\\") {
				return "", "", fmt.tprintf("%s is a script, which cannot be given the argument %q", program, word)
			}
		}
		runs = fmt.tprintf("%s\\System32\\cmd.exe", os.get_env("SystemRoot", context.temp_allocator))
		strings.write_string(&b, `cmd.exe /d /v:off /s /c "`)
	}
	sys.write_word(&b, program)
	for word in words {
		strings.write_byte(&b, ' ')
		sys.write_word(&b, word)
	}
	if is_script {
		strings.write_byte(&b, '"')
	}
	return runs, strings.to_string(b), nil
}

child_start :: proc(argv, environment: []string, log: string, dir := "") -> (c: Child, problem: Maybe(string)) {
	folders := ""
	block := make([dynamic]u16, context.temp_allocator)
	for each in environment {
		if name, _, value := strings.partition(each, "="); strings.equal_fold(name, "PATH") {
			folders = value
		}
		append(&block, ..win.utf8_to_utf16(each, context.temp_allocator))
		append(&block, 0)
	}
	append(&block, 0)
	program := program_of(fmt.tprintf("%s/%s", dir, argv[0]) if dir != "" && strings.contains_any(argv[0], "/\\") && !os.is_absolute_path(argv[0]) else argv[0], folders)
	if program == "" {
		return {}, fmt.tprintf("there is no program %s", argv[0])
	}
	runs, line := line_for(program, argv[1:]) or_return

	errors := win.CreateFileW(sys.wide(sys.native(log)), win.FILE_APPEND_DATA | win.SYNCHRONIZE, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, win.OPEN_ALWAYS, win.FILE_ATTRIBUTE_NORMAL, nil)
	if errors == win.INVALID_HANDLE_VALUE {
		return {}, fmt.tprintf("%s cannot be written: %s", log, sys.failure())
	}
	defer win.CloseHandle(errors)
	its_input, its_output: win.HANDLE
	if !win.CreatePipe(&its_input, &c.input, nil, 0) {
		return {}, "there is no pipe for it"
	}
	defer win.CloseHandle(its_input)
	if !win.CreatePipe(&c.output, &its_output, nil, 0) {
		win.CloseHandle(c.input)
		return {}, "there is no pipe for it"
	}
	defer win.CloseHandle(its_output)

	// Only these three go to it, whatever another thread starts meanwhile.
	handed := [3]win.HANDLE{its_input, its_output, errors}
	for handle in handed {
		win.SetHandleInformation(handle, win.HANDLE_FLAG_INHERIT, win.HANDLE_FLAG_INHERIT)
	}
	info: win.STARTUPINFOEXW
	info.StartupInfo.cb = size_of(info)
	info.StartupInfo.dwFlags = win.STARTF_USESTDHANDLES
	info.StartupInfo.hStdInput, info.StartupInfo.hStdOutput, info.StartupInfo.hStdError = its_input, its_output, errors
	HANDLE_LIST :: 0x00020002
	size: win.SIZE_T
	win.InitializeProcThreadAttributeList(nil, 1, 0, &size)
	info.lpAttributeList = auto_cast raw_data(make([]u8, size, context.temp_allocator))
	win.InitializeProcThreadAttributeList(info.lpAttributeList, 1, 0, &size)
	defer win.DeleteProcThreadAttributeList(info.lpAttributeList)
	win.UpdateProcThreadAttribute(info.lpAttributeList, 0, HANDLE_LIST, &handed[0], size_of(handed), nil, nil)

	flags := win.DWORD(win.EXTENDED_STARTUPINFO_PRESENT | win.CREATE_UNICODE_ENVIRONMENT | win.CREATE_SUSPENDED | win.CREATE_NO_WINDOW | win.CREATE_NEW_PROCESS_GROUP)
	made: win.PROCESS_INFORMATION
	if !win.CreateProcessW(sys.wide(runs), sys.wide(line), nil, nil, true, flags, raw_data(block), sys.wide(sys.native(dir)) if dir != "" else nil, &info.StartupInfo, &made) {
		problem = fmt.tprintf("%s cannot be started: %s", argv[0], sys.failure())
		win.CloseHandle(c.input)
		win.CloseHandle(c.output)
		return {}, problem
	}
	c.process, c.job = made.hProcess, sys.CreateJobObjectW(nil, nil)
	EXTENDED_LIMITS, KILL_ON_CLOSE :: 9, 0x2000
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
	limits := Limits{flags = KILL_ON_CLOSE}
	sys.SetInformationJobObject(c.job, EXTENDED_LIMITS, &limits, size_of(limits))
	sys.AssignProcessToJobObject(c.job, c.process)
	win.ResumeThread(made.hThread)
	win.CloseHandle(made.hThread)
	return
}

// child_read waits for what a program writes.
child_read :: proc(c: ^Child, into: []byte) -> (n: int, open: bool) {
	got: win.DWORD
	if !win.ReadFile(c.output, raw_data(into), win.DWORD(len(into)), &got, nil) {
		return 0, false
	}
	return int(got), true
}

// child_write is false when the program takes nothing more. One that is given
// up is ended, which ends this too.
child_write :: proc(c: ^Child, text: string, _: ^bool) -> bool {
	rest := transmute([]byte)text
	for len(rest) > 0 {
		n: win.DWORD
		if !win.WriteFile(c.input, raw_data(rest), win.DWORD(min(len(rest), 1 << 20)), &n, nil) {
			return false
		}
		rest = rest[n:]
	}
	return true
}

// child_hush ends a program's input, by which it knows to go.
child_hush :: proc(c: ^Child) {
	win.CloseHandle(c.input)
}

// child_end ends a program and all it started. There is no signal that asks.
child_end :: proc(c: ^Child, forced: bool) {
	if forced {
		sys.TerminateJobObject(c.job, 1)
	}
}

// child_exited says whether a program has ended, and then ends what it left behind.
child_exited :: proc(c: ^Child) -> bool {
	if !c.reaped && win.WaitForSingleObject(c.process, 0) == win.WAIT_OBJECT_0 {
		code: win.DWORD
		win.GetExitCodeProcess(c.process, &code)
		c.reaped, c.code = true, int(code)
		sys.TerminateJobObject(c.job, 1)
	}
	return c.reaped
}

child_let_go :: proc(c: ^Child) {
	win.CloseHandle(c.output)
	win.CloseHandle(c.process)
	win.CloseHandle(c.job)
}

// page_opener is the command that shows a page.
page_opener :: sys.browser
