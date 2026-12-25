package sys

import "base:runtime"
import "core:sync"
import "core:thread"

// apart runs body on a thread of its own that nobody joins. The body starts
// only once core:thread's start is done with the thread: that touches it after
// letting it run, when a short one that frees itself may be gone.
apart :: proc(data: $T, body: proc(data: T)) {
	Start :: struct {
		data:  T,
		body:  proc(data: T),
		begun: sync.Futex,
	}
	s := new(Start, runtime.heap_allocator())
	s.data, s.body = data, body
	thread.create_and_start_with_poly_data(s, proc(s: ^Start) {
		for sync.atomic_load(&s.begun) == 0 {
			sync.futex_wait(&s.begun, 0)
		}
		data, body := s.data, s.body
		free(s, runtime.heap_allocator())
		body(data)
	}, runtime.default_context(), .Normal, true)
	// Nothing of s is read past this: a wake only names its address.
	sync.atomic_store(&s.begun, 1)
	sync.futex_signal(&s.begun)
}
