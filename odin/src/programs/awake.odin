package programs

import "core:time"

// The machine is to stay awake while there is work. What there is and when is
// told step by step; what the system is asked is in awake_linux.odin and
// awake_windows.odin.

// How long there must be work, or none, before anything is done about it.
@(private)
STEADY :: 5 * time.Second

Awake :: struct {
	held, busy: bool,
	since:      time.Tick,
}

Awake_Due :: enum u8 {
	Nothing,
	Take,
	Give,
}

// awake_due is what to do now. It says each once.
awake_due :: proc(a: ^Awake, busy: bool, now: time.Tick) -> Awake_Due {
	if busy != a.busy {
		a.busy, a.since = busy, now
	}
	if a.busy == a.held || time.tick_diff(a.since, now) < STEADY {
		return .Nothing
	}
	a.held = a.busy
	return .Take if a.held else .Give
}
