package organism

import "base:intrinsics"
import "base:runtime"
import "core:c"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:sys/posix"

LIBRARY :: ".so"

@(private)
Thread :: posix.pthread_t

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
	stack := posix.stack_t{ss_sp = raw_data(make([]byte, SPARE_STACK, runtime.heap_allocator())), ss_size = SPARE_STACK}
	posix.sigaltstack(&stack, nil)
	running_here = e
}

// unguard_thread gives that stack back. A handler that comes later runs on the
// thread's own.
@(private)
unguard_thread :: proc() {
	none, spare: posix.stack_t
	none.ss_flags = {.DISABLE}
	if posix.sigaltstack(&none, &spare) == .OK {
		free(spare.ss_sp, runtime.heap_allocator())
	}
}

@(private)
on_fault :: proc "c" (signal: posix.Signal, info: ^posix.siginfo_t, ucontext: rawptr) {
	if e := running_here; e != nil {
		#partial switch signal {
		case .SIGSEGV, .SIGBUS:
			e.fault = .Memory
		case .SIGILL, .SIGTRAP:
			e.fault = .Trap
		case .SIGFPE:
			e.fault = .Division
		case .SIGABRT:
			e.fault = .Abort
		case:
			e.fault = .Other
		}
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

// poke has a thread look whether it is to stop. It may not be joined yet: then
// its id is still its own, even if it has ended.
@(private)
poke :: proc(e: ^Eval) {
	posix.pthread_kill(e.thread, STOP_SIGNAL)
}

@(private)
thread_join :: proc(e: ^Eval) {
	posix.pthread_join(e.thread)
}

@(private)
sleep_forever :: proc "contextless" () -> ! {
	for {
		posix.pause()
	}
}

// program_counter reads where a thread was when a signal reached it. The
// offsets are the kernel's ABI for each processor. 0 where it is not known,
// which leaves a busy loop there unstoppable but breaks nothing.
@(private)
program_counter :: proc "contextless" (ucontext: rawptr) -> uintptr {
	when ODIN_ARCH == .amd64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 168))
	} else when ODIN_ARCH == .arm64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 440))
	} else {
		return 0
	}
}

// mapped is where the library at `path` lies in memory.
@(private)
mapped :: proc(path: string, library: rawptr) -> (span: Range, found: bool) {
	maps, err := os.read_entire_file("/proc/self/maps", context.temp_allocator)
	if err != nil {
		return
	}
	span = {max(uintptr), 0}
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
	return span, span.high > 0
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
