package organism

import "../proc_run"
import "../sys"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"
import win "core:sys/windows"
import "core:time"

LIBRARY :: ".dll"

@(private)
Thread :: win.HANDLE

foreign import kernel32 "system:Kernel32.lib"
@(private, default_calling_convention = "system")
foreign kernel32 {
	SetThreadStackGuarantee :: proc(size: ^win.ULONG) -> win.BOOL ---
	SetErrorMode :: proc(mode: win.UINT) -> win.UINT ---
}

@(private)
CONTEXT_CONTROL :: 0x00400001 when ODIN_ARCH == .arm64 else 0x00100001

@(private)
guard_install :: proc() {
	@(static)
	once: sync.Once
	sync.once_do(&once, proc() {
		win.AddVectoredExceptionHandler(1, on_fault)
	})
}

// thread_start runs `body` with e on a guarded thread. false when the system
// has no thread to give.
@(private)
thread_start :: proc(e: ^Eval, body: proc "c" (e: rawptr) -> rawptr) -> bool {
	Start :: struct {
		body: proc "c" (e: rawptr) -> rawptr,
		e:    ^Eval,
	}
	start := new(Start, runtime.heap_allocator())
	start^ = {body, e}
	// The system touches each page of a frame that is larger than one, so what
	// is below the stack needs no guard of ours.
	e.thread = win.CreateThread(nil, STACK_SIZE, proc "system" (p: rawptr) -> win.DWORD {
			context = runtime.default_context()
			start := (^Start)(p)
			body, e := start.body, start.e
			free(start, runtime.heap_allocator())
			body(e)
			return 0
		}, start, win.STACK_SIZE_PARAM_IS_A_RESERVATION, nil)
	if e.thread == nil {
		free(start, runtime.heap_allocator())
		return false
	}
	return true
}

// guard_thread keeps some of the calling thread's stack for the handler,
// without which running out of it could not be reported.
@(private)
guard_thread :: proc(e: ^Eval) {
	running_here = e
	size := win.ULONG(SPARE_STACK)
	SetThreadStackGuarantee(&size)
}

// unguard_thread has nothing to give back: what is kept is of the thread's own stack.
@(private)
unguard_thread :: proc() {}

// on_fault sees each exception before whoever expects it, so it takes only the
// codes nobody raises on purpose, on the threads that are not nodecode's own.
@(private)
on_fault :: proc "system" (info: ^win.EXCEPTION_POINTERS) -> win.LONG {
	HEAP_CORRUPTION :: 0xc0000374
	record := info.ExceptionRecord
	fault: Fault
	at := uintptr(record.ExceptionAddress)
	switch record.ExceptionCode {
	case win.EXCEPTION_ACCESS_VIOLATION, win.EXCEPTION_IN_PAGE_ERROR:
		fault = .Memory
		if record.NumberParameters > 1 {
			at = uintptr(record.ExceptionInformation[1])
		}
	case win.EXCEPTION_DATATYPE_MISALIGNMENT, win.EXCEPTION_STACK_OVERFLOW:
		fault = .Memory
	// The last is how Odin's own checks end a program here.
	case win.EXCEPTION_BREAKPOINT, win.EXCEPTION_ILLEGAL_INSTRUCTION, win.EXCEPTION_PRIV_INSTRUCTION, win.EXCEPTION_ARRAY_BOUNDS_EXCEEDED:
		fault = .Trap
	case win.EXCEPTION_INT_DIVIDE_BY_ZERO, win.EXCEPTION_INT_OVERFLOW, win.EXCEPTION_FLT_DIVIDE_BY_ZERO:
		fault = .Division
	case HEAP_CORRUPTION:
		fault = .Abort
	case:
		return win.EXCEPTION_CONTINUE_SEARCH
	}
	if e := running_here; e != nil {
		e.fault, e.fault_address = fault, at
		park(e, .Faulted)
	}
	// A thread the evaluated code started itself.
	if in_module(uintptr(record.ExceptionAddress)) {
		sys.write_all(sys.STDERR, "\nnodecode: a thread started by evaluated code crashed and was parked\n")
		sleep_forever()
	}
	return win.EXCEPTION_CONTINUE_SEARCH
}

// poke stops a thread that runs a module's own code: its next instruction is
// then one of ours, which parks it. In a call out of the module it may hold a
// lock, so it is let run on, and the caller pokes again.
@(private)
poke :: proc(e: ^Eval) {
	if win.SuspendThread(e.thread) == max(win.DWORD) {
		return
	}
	defer win.ResumeThread(e.thread)
	Aligned :: struct #align (16) {
		using at: win.CONTEXT,
	}
	where_: Aligned
	where_.ContextFlags = CONTEXT_CONTROL
	if !win.GetThreadContext(e.thread, &where_.at) {
		return
	}
	when ODIN_ARCH == .amd64 {
		if in_module(uintptr(where_.Rip)) {
			// As a call leaves the stack: 8 off a multiple of 16, below the red zone.
			where_.Rsp = (where_.Rsp - 256) &~ 15 - 8
			where_.Rip = win.DWORD64(uintptr(rawptr(on_stop)))
			win.SetThreadContext(e.thread, &where_.at)
		}
	}
}

@(private)
on_stop :: proc "system" () {
	if e := running_here; e != nil {
		park(e, .Stopped)
	}
	sleep_forever()
}

@(private)
thread_join :: proc(e: ^Eval) {
	win.WaitForSingleObject(e.thread, win.INFINITE)
	win.CloseHandle(e.thread)
}

@(private)
sleep_forever :: proc "contextless" () -> ! {
	for {
		win.Sleep(win.INFINITE)
	}
}

// mapped is where a library's own code lies.
@(private)
mapped :: proc(path: string, library: rawptr) -> (span: Range, found: bool) {
	module := uintptr(win.GetModuleHandleW(win.utf8_to_wstring(sys.native(path), context.temp_allocator)))
	if module == 0 {
		return
	}
	// The file's headers are mapped at its start: where the main one is, how
	// many sections, and how long what comes before them is.
	header := module + uintptr((^u32)(module + 0x3c)^)
	sections := int((^u16)(header + 6)^)
	first := header + 24 + uintptr((^u16)(header + 20)^)
	EXECUTABLE :: 0x20000000
	for i in 0 ..< sections {
		section := first + uintptr(i) * 40
		if (^u32)(section + 36)^ & EXECUTABLE != 0 {
			low := module + uintptr((^u32)(section + 12)^)
			return {low, low + uintptr((^u32)(section + 8)^)}, true
		}
	}
	return
}

// What this program is run with to only load a library, and end.
@(private)
TRIAL :: "--trial-load"

// trial_child runs before main, so that each program with this package in it
// can be its own trial, a test's as well.
@(private, init)
trial_child :: proc "contextless" () {
	context = runtime.default_context()
	if len(os.args) != 3 || os.args[1] != TRIAL {
		return
	}
	SEM_FAILCRITICALERRORS, SEM_NOGPFAULTERRORBOX :: 1, 2
	SetErrorMode(SEM_FAILCRITICALERRORS | SEM_NOGPFAULTERRORBOX)
	if win.LoadLibraryW(win.utf8_to_wstring(sys.native(os.args[2]))) == nil {
		INIT_FAILED :: 1114
		if win.GetLastError() == INIT_FAILED {
			// The loader takes a crash of an initializer for its answer.
			sys.exit(2)
		}
		sys.write_all(sys.STDOUT, sys.failure())
		sys.exit(1)
	}
	sys.exit(0)
}

// trial loads a library in another process first. Loading runs the package's
// variable initializers, and a crash there would happen with the loader's lock
// held, after which this process could never load anything.
@(private)
trial :: proc(path: string) -> (problem: string) {
	program, err := os.get_executable_path(context.temp_allocator)
	if err != nil {
		return "the module could not be tried: this program's own file was not found"
	}
	r := proc_run.run({argv = {program, TRIAL, path}, timeout = TRIAL_SECONDS * time.Second}, context.temp_allocator)
	how: string
	switch {
	case r.ending == .Timed_Out:
		how = "a package variable's initializer ran too long"
	case r.ending != .Exited:
		return "no process for the trial load"
	case r.exit_code == 0:
		return ""
	case r.exit_code == 1:
		how = "it could not be loaded"
	case:
		how = "a package variable's initializer crashed"
	}
	return fmt.aprintf("%s: %s", how, strings.trim_space(r.output))
}

// clear_modules removes the libraries of processes that have ended. A library
// cannot be removed here while it is loaded, and it is for a process's life.
@(private)
clear_modules :: proc(cache: string) {
	entries, _ := os.read_all_directory_by_path(cache, context.temp_allocator)
	for entry in entries {
		name := strings.trim_prefix(entry.name, "module-")
		pid, _ := strconv.parse_int(name[:max(strings.index_byte(name, '-'), 0)], 10)
		if name != entry.name && !sys.is_running(pid) {
			os.remove(entry.fullpath)
		}
	}
}
