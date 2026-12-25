package sys

import "base:runtime"
import "core:sync"
import "core:thread"

// apart runs body on a thread of its own that nobody joins, in the context given
// or a fresh one. false when the system has no thread to give; body is not run.
//
// It is for every such thread, in place of core:thread's self_cleanup alone. On
// Linux that touches the thread's record after letting it run, when a short one
// that frees itself may be gone: here body starts only once that is over. And
// the record is made with the caller's allocator, which is often one that is
// emptied long before the thread ends: here it is the heap.
//
// The cells have this file as nodecode:sys, so it needs none of the others.
apart :: proc(data: $T, body: proc(data: T), within: Maybe(runtime.Context) = nil) -> bool {
	Start :: struct {
		data:  T,
		body:  proc(data: T),
		begun: sync.Futex,
	}
	context.allocator = runtime.heap_allocator()
	s := new(Start)
	s.data, s.body = data, body
	if thread.create_and_start_with_poly_data(s, proc(s: ^Start) {
		for sync.atomic_load(&s.begun) == 0 {
			sync.futex_wait(&s.begun, 0)
		}
		data, body := s.data, s.body
		free(s, runtime.heap_allocator())
		body(data)
		// core:thread leaves this to whoever gives it a context.
		if context.temp_allocator.procedure == runtime.default_temp_allocator_proc {
			runtime.default_temp_allocator_destroy(auto_cast context.temp_allocator.data)
		}
	}, within, .Normal, true) == nil {
		free(s)
		return false
	}
	// Nothing of s is read past this: a wake only names its address.
	sync.atomic_store(&s.begun, 1)
	sync.futex_signal(&s.begun)
	return true
}
