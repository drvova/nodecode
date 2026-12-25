package proc_run

import "core:sync"
import win "core:sys/windows"
import "core:thread"

@(private = "file")
wanted: bool
@(private = "file")
changed: sync.Sema
@(private = "file")
keeper: ^thread.Thread

// stay_awake keeps the machine from falling asleep by idleness. The state is
// the thread's that asked for it, so one thread does all the asking and lasts.
stay_awake :: proc() {
	if keeper == nil {
		keeper = thread.create_and_start(proc() {
			for {
				sync.sema_wait(&changed)
				ask_awake(sync.atomic_load(&wanted))
			}
		})
	}
	sync.atomic_store(&wanted, true)
	sync.sema_post(&changed)
}

let_sleep :: proc() {
	if keeper != nil {
		sync.atomic_store(&wanted, false)
		sync.sema_post(&changed)
	}
}

// ask_awake is the state as it was before.
@(private)
ask_awake :: proc(on: bool) -> win.EXECUTION_STATE {
	return win.SetThreadExecutionState({.Continuous, .System_Required} if on else {.Continuous})
}
