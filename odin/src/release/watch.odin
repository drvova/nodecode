package release

import "../home"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"

// How long after its start an organism first looks for a release.
@(private)
FIRST_LOOK :: 30 * time.Second
// How often the config is read for a channel or a host that changed.
@(private)
GLANCE :: 60 * time.Second

// Watch looks for releases while an organism runs, as the config has it.
Watch :: struct {
	root: string,
	data: rawptr,
	// Tells whoever is attached now.
	tell: proc(data: rawptr, text: string, warning: bool),

	// Guards the rest.
	lock: sync.Mutex,
	// What was found and still holds, for who attaches later. Empty for nothing.
	said: string,
}

// start has w looked after for as long as the process lasts. A source build is
// not: a channel's newest is another program, and often an older one.
start :: proc(w: ^Watch) {
	if _, ok := installed(); !ok {
		return
	}
	context.allocator = runtime.heap_allocator()
	thread.create_and_start_with_poly_data(w, proc(w: ^Watch) {
		seen: string
		due := time.tick_add(time.tick_now(), FIRST_LOOK)
		time.sleep(FIRST_LOOK)
		for {
			minutes, target := glance(w, seen, time.tick_since(due) >= 0)
			if target != "" {
				delete(seen)
				seen = target
				due = time.tick_add(time.tick_now(), time.Duration(minutes) * time.Minute)
			}
			free_all(context.temp_allocator)
			time.sleep(GLANCE)
		}
	}, runtime.default_context(), .Normal, true)
}

// glance looks at the channel when it is time to, or when the settings are not
// those of the last look. target is what it looked at; empty when it did not.
@(private)
glance :: proc(w: ^Watch, seen: string, due: bool) -> (minutes: int, target: string) {
	arena: runtime.Arena
	defer runtime.arena_destroy(&arena)
	heap := context.allocator
	context.allocator = runtime.arena_allocator(&arena)
	i, ok := installed()
	if !ok {
		return
	}
	s: Settings
	h, problem := home.open(w.root)
	if problem == "" {
		s, problem = settings_of(h, i)
	}
	if problem == "" {
		// With what an update by hand changes, so that what was said of it does not stay.
		now := fmt.tprintf("%v %s %s %s %s", s.mode, s.channel, s.host, current(i.root), held(i))
		if !due && now == seen {
			return
		}
		minutes, target = s.minutes, strings.clone(now, heap)
	}
	said: string
	if problem == "" && s.mode != .Off {
		said, problem = look(i, s)
	}
	settle(w, problem if problem != "" else said, problem != "")
	return
}

// look does what the mode has it do about the channel's newest release, and
// says what a person should know. It never goes back to an older one.
@(private)
look :: proc(i: Install, s: Settings) -> (said, problem: string) {
	latest: Build
	if latest, problem = newest(s); problem != "" {
		return
	}
	now := strings.clone(current(i.root))
	if latest.label == now {
		return
	}
	if at := held(i); at != "" {
		return fmt.aprintf("%s is out; this install is held at %s, and `nodecode-odin update` lifts that", latest.label, at), ""
	}
	if stands, known := build_in(fmt.tprintf("%s/%s", i.root, now)); known && latest.made < stands.made {
		return fmt.aprintf("%s, the newest of %s, is older than %s, the installed one, which stays", latest.label, s.channel, now), ""
	}
	if s.mode == .Ask {
		return fmt.aprintf("%s is out; `nodecode-odin update` installs it", latest.label), ""
	}
	if problem = take(i, s.host, latest.label); problem != "" {
		return
	}
	return fmt.aprintf("%s is installed; %s", latest.label, WHO), ""
}

// settle keeps what was found, and tells it once.
@(private)
settle :: proc(w: ^Watch, said: string, warning: bool) {
	{
		sync.guard(&w.lock)
		if said == w.said {
			return
		}
		delete(w.said, runtime.heap_allocator())
		w.said = strings.clone(said, runtime.heap_allocator())
	}
	if said != "" {
		w.tell(w.data, said, warning)
	}
}

// standing is what was found and still holds.
standing :: proc(w: ^Watch) -> string {
	sync.guard(&w.lock)
	return strings.clone(w.said, context.temp_allocator)
}

// overtaken says whether an install's `current`, which this process was started
// by, leads to another release now.
overtaken :: proc() -> bool {
	i, ok := installed()
	return ok && current(i.root) != i.build.label
}
