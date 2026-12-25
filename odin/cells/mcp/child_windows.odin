package mcp

import "core:fmt"
import "core:os"
import "core:strings"
import win "core:sys/windows"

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

foreign import kernel32 "system:Kernel32.lib"
@(private = "file", default_calling_convention = "system")
foreign kernel32 {
	CreateJobObjectW :: proc(attributes: rawptr, name: win.LPCWSTR) -> win.HANDLE ---
	AssignProcessToJobObject :: proc(job, process: win.HANDLE) -> win.BOOL ---
	SetInformationJobObject :: proc(job: win.HANDLE, class: win.DWORD, info: rawptr, size: win.DWORD) -> win.BOOL ---
	TerminateJobObject :: proc(job: win.HANDLE, code: win.UINT) -> win.BOOL ---
}

@(private = "file")
wide :: proc(text: string) -> win.LPCWSTR {
	return win.utf8_to_wstring(text, context.temp_allocator)
}

@(private = "file")
native :: proc(path: string) -> string {
	turned, _ := strings.replace_all(path, "/", "\\", context.temp_allocator)
	return turned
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
		return with_suffix(native(name))
	}
	rest := folders
	for part in strings.split_iterator(&rest, ";") {
		if part == "" {
			continue
		}
		if found := with_suffix(native(fmt.tprintf("%s\\%s", strings.trim_right(part, "/\\"), name))); found != "" {
			return found
		}
	}
	return ""
}

// write_word quotes a word as the C library of the program that is started
// takes a line apart: a backslash is one unless a quote follows.
@(private = "file")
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
	write_word(&b, program)
	for word in words {
		strings.write_byte(&b, ' ')
		write_word(&b, word)
	}
	if is_script {
		strings.write_byte(&b, '"')
	}
	return runs, strings.to_string(b), nil
}

@(private = "file")
failure :: proc() -> string {
	return fmt.tprintf("%v", win.System_Error(win.GetLastError()))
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

	errors := win.CreateFileW(wide(native(log)), win.FILE_APPEND_DATA | win.SYNCHRONIZE, win.FILE_SHARE_READ | win.FILE_SHARE_WRITE | win.FILE_SHARE_DELETE, nil, win.OPEN_ALWAYS, win.FILE_ATTRIBUTE_NORMAL, nil)
	if errors == win.INVALID_HANDLE_VALUE {
		return {}, fmt.tprintf("%s cannot be written: %s", log, failure())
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
	if !win.CreateProcessW(wide(runs), wide(line), nil, nil, true, flags, raw_data(block), wide(native(dir)) if dir != "" else nil, &info.StartupInfo, &made) {
		problem = fmt.tprintf("%s cannot be started: %s", argv[0], failure())
		win.CloseHandle(c.input)
		win.CloseHandle(c.output)
		return {}, problem
	}
	c.process, c.job = made.hProcess, CreateJobObjectW(nil, nil)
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
	SetInformationJobObject(c.job, EXTENDED_LIMITS, &limits, size_of(limits))
	AssignProcessToJobObject(c.job, c.process)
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
		TerminateJobObject(c.job, 1)
	}
}

// child_exited says whether a program has ended, and then ends what it left behind.
child_exited :: proc(c: ^Child) -> bool {
	if !c.reaped && win.WaitForSingleObject(c.process, 0) == win.WAIT_OBJECT_0 {
		code: win.DWORD
		win.GetExitCodeProcess(c.process, &code)
		c.reaped, c.code = true, int(code)
		TerminateJobObject(c.job, 1)
	}
	return c.reaped
}

child_let_go :: proc(c: ^Child) {
	win.CloseHandle(c.output)
	win.CloseHandle(c.process)
	win.CloseHandle(c.job)
}

// show_page hands an address to a browser.
show_page :: proc(url: string) -> bool {
	words := []string{"rundll32", "url.dll,FileProtocolHandler", url}
	if own := os.get_env("BROWSER", context.temp_allocator); own != "" {
		words = []string{own, url}
	}
	program := program_of(words[0], os.get_env("PATH", context.temp_allocator))
	if program == "" {
		return false
	}
	runs, line, problem := line_for(program, words[1:])
	if problem != nil {
		return false
	}
	info := win.STARTUPINFOW{cb = size_of(win.STARTUPINFOW)}
	made: win.PROCESS_INFORMATION
	if !win.CreateProcessW(wide(runs), wide(line), nil, nil, false, win.CREATE_NO_WINDOW | win.CREATE_NEW_PROCESS_GROUP, nil, nil, &info, &made) {
		return false
	}
	win.CloseHandle(made.hThread)
	win.CloseHandle(made.hProcess)
	return true
}
