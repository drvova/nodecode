package organism

import "core:sync"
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

// Fault is what evaluated code did that ended it.
Fault :: enum {
	None,
	Memory,
	// A failed check of the language's, or an instruction that is none.
	Trap,
	Division,
	Abort,
	Other,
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

// What a thread whose own stack ran out reports that on.
@(private)
SPARE_STACK :: 64 * 1024

// Evaluated code gets the main thread's usual stack, and below it a region
// nothing can write. The system's guard is one page, and a procedure whose
// frame is larger steps over that into whatever is mapped next, commonly
// another thread's stack. The region is only reserved, so it costs no memory.
@(private)
STACK_SIZE :: 8 * 1024 * 1024
@(private)
STACK_GUARD :: 64 * 1024 * 1024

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

// note_range has in_module know where a library was mapped. The caller holds
// the loader's lock.
@(private)
note_range :: proc(path: string, library: rawptr) {
	span, found := mapped(path, library)
	at := range_count
	if found && at < len(ranges) {
		ranges[at] = span
		sync.atomic_store(&range_count, at + 1)
	}
}

@(private)
TRIAL_SECONDS :: 10
