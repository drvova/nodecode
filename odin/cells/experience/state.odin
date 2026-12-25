package experience

import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "nodecode:files"

// What is kept between starts. Its texts are the heap's, and every procedure
// here is for who holds the lock.
State :: struct {
	origins: [dynamic]Origin,
	told:    int,
	dropped: [dynamic]Dropped,
}

// Origin is a session that is looked back on.
Origin :: struct {
	session, title:    string,
	// "on" or "off" when the operator said so for this session.
	switched:          string,
	// The operator's last turn that ended, and the one last looked back on.
	newest, turn:      string,
	// The reflection under way, and its turn; empty when there is none.
	child, child_turn: string,
	// The recap that waits for the session's next turn, and the last there was.
	recap, last:       string,
	// How the reflection ended, once it has.
	stage, answer:     string `json:"-"`,
	// When it is stopped, as Unix time. After a restart that is at once.
	late:              i64 `json:"-"`,
	tries:             int `json:"-"`,
	// Its fork is being made.
	claimed:           bool `json:"-"`,
}

Dropped :: struct {
	why:   string,
	count: int,
}

MOST_ORIGINS :: 200

state: State
state_path: string

read_state :: proc(folder: string) {
	context.allocator = runtime.heap_allocator()
	state_path = fmt.aprintf("%s/state.json", folder)
	if data, err := os.read_entire_file(state_path, context.temp_allocator); err == nil {
		if json.unmarshal(data, &state) != nil {
			state = {}
		}
	}
}

// save replaces the file whole. What cannot be saved is lost with the process
// and costs a recap, so it stops nothing.
save :: proc() {
	if state_path == "" {
		return
	}
	data, err := json.marshal(state, allocator = context.temp_allocator)
	if err != nil {
		return
	}
	fresh := fmt.tprintf("%s.new", state_path)
	if os.write_entire_file(fresh, data) == nil {
		files.replace(fresh, state_path)
	}
}

// known is the session's entry. The pointer holds until another is added.
known :: proc(session: string, add := false) -> ^Origin {
	for &o in state.origins {
		if o.session == session {
			return &o
		}
	}
	if !add {
		return nil
	}
	if len(state.origins) >= MOST_ORIGINS {
		for o, i in state.origins {
			if o.child == "" && !o.claimed && o.switched == "" {
				delete_origin(o)
				ordered_remove(&state.origins, i)
				break
			}
		}
	}
	if state.origins == nil {
		state.origins = make([dynamic]Origin, runtime.heap_allocator())
	}
	append(&state.origins, Origin{session = strings.clone(session, runtime.heap_allocator())})
	return &state.origins[len(state.origins) - 1]
}

// reflected_in is the entry whose reflection the session is.
reflected_in :: proc(child: string) -> ^Origin {
	if child == "" {
		return nil
	}
	for &o in state.origins {
		if o.child == child {
			return &o
		}
	}
	return nil
}

keep :: proc(text: ^string, now: string) {
	kept := strings.clone(now, runtime.heap_allocator())
	delete(text^, runtime.heap_allocator())
	text^ = kept
}

// copied is an entry that outlasts the lock.
copied :: proc(o: Origin) -> Origin {
	o := o
	for text in ([]^string{&o.session, &o.title, &o.switched, &o.newest, &o.turn, &o.child, &o.child_turn, &o.recap, &o.last, &o.stage, &o.answer}) {
		text^ = strings.clone(text^, context.temp_allocator)
	}
	return o
}

delete_origin :: proc(o: Origin) {
	for text in ([]string{o.session, o.title, o.switched, o.newest, o.turn, o.child, o.child_turn, o.recap, o.last, o.stage, o.answer}) {
		delete(text, runtime.heap_allocator())
	}
}

count_dropped :: proc(why: string) {
	for &each in state.dropped {
		if each.why == why {
			each.count += 1
			return
		}
	}
	if state.dropped == nil {
		state.dropped = make([dynamic]Dropped, runtime.heap_allocator())
	}
	append(&state.dropped, Dropped{strings.clone(why, runtime.heap_allocator()), 1})
}

// put_job takes a turn on the list, in place of an older one of its session.
put_job :: proc(job: Job) {
	drop_job(job.session)
	if jobs == nil {
		jobs = make([dynamic]Job, runtime.heap_allocator())
	}
	job := job
	for text in ([]^string{&job.session, &job.turn}) {
		text^ = strings.clone(text^, runtime.heap_allocator())
	}
	append(&jobs, job)
}

drop_job :: proc(session: string) {
	for job, i in jobs {
		if job.session == session {
			delete_job(job)
			ordered_remove(&jobs, i)
			return
		}
	}
}

delete_job :: proc(job: Job) {
	for text in ([]string{job.session, job.turn}) {
		delete(text, runtime.heap_allocator())
	}
}
