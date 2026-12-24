package organism

import "base:intrinsics"
import "base:runtime"
import "core:c"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:strconv"
import "core:sync"
import "core:sys/posix"
import "core:time"

// The guard keeps a fault in evaluated code from taking nodecode with it.
//
// Evaluated code runs on a thread of its own. When it panics, reads through a
// bad pointer or is stopped, that thread is parked for good, never unwound and
// never reused: nothing it holds can be released safely, and a sleeping thread
// costs only its stack. The evaluation's state then says how it ended.
//
// What this cannot undo is a write through a bad pointer that landed in memory
// nodecode uses. A fault is therefore reported with advice to restart.

State :: enum u32 {
	Running,
	Returned,
	Failed,
	Faulted,
	Stopped,
}

@(private, thread_local)
running_here: ^Eval

// Where loaded modules lie in memory. A handler may read it at any moment, so
// an entry is written whole before the count that covers it.
@(private)
Range :: struct {
	low, high: uintptr,
}
@(private)
ranges: [4096]Range
@(private)
range_count: int

@(private)
SIGNAL_STACK :: 64 * 1024

@(private)
STOP_SIGNAL :: posix.Signal(posix.SIGUSR2)

@(private)
guard_once: sync.Once

@(private)
guard_install :: proc() {
	sync.once_do(&guard_once, proc() {
		fault: posix.sigaction_t
		fault.sa_sigaction = on_fault
		fault.sa_flags = {.SIGINFO, .ONSTACK}
		for signal in ([]posix.Signal{.SIGSEGV, .SIGBUS, .SIGILL, .SIGFPE, .SIGTRAP, .SIGABRT}) {
			posix.sigaction(signal, &fault, nil)
		}
		stop: posix.sigaction_t
		stop.sa_sigaction = on_stop
		stop.sa_flags = {.SIGINFO, .ONSTACK, .RESTART}
		posix.sigaction(STOP_SIGNAL, &stop, nil)
	})
}

// Evaluated code gets the main thread's usual stack, and below it a region
// nothing can write. The system's guard is one page, and a procedure whose
// frame is larger steps over that into whatever is mapped next, commonly
// another thread's stack. The region is only reserved, so it costs no memory.
@(private)
STACK_SIZE :: 8 * 1024 * 1024
@(private)
STACK_GUARD :: 64 * 1024 * 1024

// thread_start runs `body` with e on a guarded thread. false when the system
// has no thread to give.
@(private)
thread_start :: proc(e: ^Eval, body: proc "c" (e: rawptr) -> rawptr) -> bool {
	attributes: posix.pthread_attr_t
	posix.pthread_attr_init(&attributes)
	defer posix.pthread_attr_destroy(&attributes)
	posix.pthread_attr_setstacksize(&attributes, STACK_SIZE)
	posix.pthread_attr_setguardsize(&attributes, STACK_GUARD)
	return posix.pthread_create(&e.thread, &attributes, body, e) == nil
}

// guard_thread gives the calling thread a stack for handlers, without which
// running out of stack could not be reported.
@(private)
guard_thread :: proc(e: ^Eval) {
	stack := posix.stack_t{ss_sp = raw_data(make([]byte, SIGNAL_STACK, runtime.heap_allocator())), ss_size = SIGNAL_STACK}
	posix.sigaltstack(&stack, nil)
	running_here = e
}

@(private)
on_fault :: proc "c" (signal: posix.Signal, info: ^posix.siginfo_t, ucontext: rawptr) {
	if e := running_here; e != nil {
		e.signal = signal
		e.fault_address = uintptr(info.si_addr)
		park(e, .Faulted)
	}
	// A thread the evaluated code started itself.
	if in_module(program_counter(ucontext)) {
		message := "\nnodecode: a thread started by evaluated code crashed and was parked\n"
		posix.write(posix.STDERR_FILENO, raw_data(message), len(message))
		sleep_forever()
	}
	// nodecode's own fault: put the default back and let it happen again.
	posix.signal(signal, auto_cast posix.SIG_DFL)
}

@(private)
on_stop :: proc "c" (signal: posix.Signal, info: ^posix.siginfo_t, ucontext: rawptr) {
	e := running_here
	// Only while the module's own code runs. Inside libc or the host a lock may
	// be held, malloc's among them; the sender tries again shortly.
	if e != nil && sync.atomic_load(&e.cancel) && in_module(program_counter(ucontext)) {
		park(e, .Stopped)
	}
}

@(private)
park :: proc "contextless" (e: ^Eval, state: State) -> ! {
	finish(e, state)
	sleep_forever()
}

// finish publishes how an evaluation ended. Only the first ending counts.
@(private)
finish :: proc "contextless" (e: ^Eval, state: State) {
	if _, first := sync.atomic_compare_exchange_strong(&e.state, sync.Futex(State.Running), sync.Futex(state)); first {
		sync.futex_broadcast(&e.state)
	}
}

@(private)
sleep_forever :: proc "contextless" () -> ! {
	for {
		posix.pause()
	}
}

// wait returns the state after at most `duration`.
@(private)
wait :: proc(e: ^Eval, duration: time.Duration) -> State {
	deadline := time.tick_add(time.tick_now(), duration)
	for {
		state := State(sync.atomic_load(&e.state))
		left := time.tick_diff(time.tick_now(), deadline)
		if state != .Running || left <= 0 {
			return state
		}
		sync.futex_wait_with_timeout(&e.state, u32(State.Running), left)
	}
}

@(private)
in_module :: proc "contextless" (pc: uintptr) -> bool {
	for i in 0 ..< sync.atomic_load(&range_count) {
		if ranges[i].low <= pc && pc < ranges[i].high {
			return true
		}
	}
	return false
}

// program_counter reads where a thread was when a signal reached it. The
// offsets are the kernel's ABI for each platform. 0 where it is not known,
// which leaves a busy loop there unstoppable but breaks nothing.
@(private)
program_counter :: proc "contextless" (ucontext: rawptr) -> uintptr {
	when ODIN_OS == .Linux && ODIN_ARCH == .amd64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 168))
	} else when ODIN_OS == .Linux && ODIN_ARCH == .arm64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 440))
	} else {
		return 0
	}
}

// note_range records where the library at `path` was mapped.
@(private)
note_range :: proc(path: string) {
	when ODIN_OS == .Linux {
		maps, err := os.read_entire_file("/proc/self/maps", context.temp_allocator)
		if err != nil {
			return
		}
		span := Range{max(uintptr), 0}
		rest := string(maps)
		for line in strings.split_lines_iterator(&rest) {
			if !strings.has_suffix(line, path) {
				continue
			}
			bounds, _, _ := strings.partition(line, " ")
			low, _, high := strings.partition(bounds, "-")
			from, _ := strconv.parse_u64(low, 16)
			to, _ := strconv.parse_u64(high, 16)
			span.low = min(span.low, uintptr(from))
			span.high = max(span.high, uintptr(to))
		}
		at := range_count
		if span.high > 0 && at < len(ranges) {
			ranges[at] = span
			sync.atomic_store(&range_count, at + 1)
		}
	}
}

// trial loads a library in a forked child first. Loading runs the package's
// variable initializers, and a crash there would happen with the dynamic
// loader's lock held, after which this process could never load anything.
@(private)
trial :: proc(path: string) -> (problem: string) {
	sync.guard(&loader)
	library := strings.clone_to_cstring(path, context.temp_allocator)
	pipe: [2]posix.FD
	if posix.pipe(&pipe) != .OK {
		return "no pipe for the trial load"
	}
	pid := posix.fork()
	if pid == 0 {
		for signal in ([]posix.Signal{.SIGSEGV, .SIGBUS, .SIGILL, .SIGFPE, .SIGTRAP, .SIGABRT, .SIGINT}) {
			posix.signal(signal, auto_cast posix.SIG_DFL)
		}
		posix.dup2(pipe[1], posix.STDERR_FILENO)
		posix.dup2(pipe[1], posix.STDOUT_FILENO)
		posix.close(pipe[0])
		posix.alarm(TRIAL_SECONDS)
		// A crash here is an answer, not something to keep a dump of.
		posix.setrlimit(.CORE, &posix.rlimit{})
		if posix.dlopen(library, {.NOW}) == nil {
			reason := posix.dlerror()
			posix.write(posix.STDERR_FILENO, ([^]byte)(reason), len(reason))
			posix._exit(1)
		}
		posix._exit(0)
	}
	posix.close(pipe[1])
	defer posix.close(pipe[0])
	if pid < 0 {
		return "no process for the trial load"
	}
	said := strings.builder_make(context.temp_allocator)
	chunk: [4096]byte
	for {
		n := posix.read(pipe[0], &chunk[0], len(chunk))
		if n <= 0 {
			break
		}
		if strings.builder_len(said) < len(chunk) {
			strings.write_bytes(&said, chunk[:n])
		}
	}
	status: c.int
	for posix.waitpid(pid, &status, {}) != pid {
		if posix.errno() != .EINTR {
			return "the trial load's result was lost"
		}
	}
	if posix.WIFEXITED(status) && posix.WEXITSTATUS(status) == 0 {
		return ""
	}
	how := "it could not be loaded"
	if posix.WIFSIGNALED(status) {
		how = "a package variable's initializer ran too long" if posix.WTERMSIG(status) == .SIGALRM else "a package variable's initializer crashed"
	}
	return fmt.aprintf("%s: %s", how, strings.trim_space(strings.to_string(said)))
}

@(private)
TRIAL_SECONDS :: 10
