package goal

import own "declared:goal"
import "core:encoding/json"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:files"

// A goal is a file of its own, ID.json in the cell's folder, written whole at
// each step. Where it stands is read from it and from the session's log, so a
// restart loses nothing.
//
// `every_step` alone takes the steps, and frees a goal. The other threads only add
// one, end one, and note what they heard, all under `lock`. So it reads
// without it what only it writes and what is set once.

Goal :: struct {
	id, session, condition, check: string,
	// When it was set, in Unix nanoseconds.
	at:                            i64,
	turns, ways:                   int,
	// The turn the session stood at. What came after it counts.
	base:                          string,
	checks:                        [dynamic]Check,
	// The last turn it was given, or the one it was set in.
	turn:                          string,
	// A turn of the session's that was cancelled. An undo may have hidden it.
	cancelled:                     string,
	// The judge at work, or the picker of one tried several ways.
	judge:                         Judge,
	end:                           End,
	detail:                        string,
	// The session's model has heard of the end.
	told:                          bool,

	// Of one tried several ways: the repository, the session's folder in it, and
	// the commit the attempts start from.
	top, prefix, commit:           string,
	attempts:                      [dynamic]Attempt,
	// The letters the picker is shown, as it sees them.
	order:                         string,
	// The kept one's changes reached the folder.
	applied:                       bool,
	// It is being applied, and cannot be stopped now.
	keeping:                       bool `json:"-"`,
	// Its copies are cleared away.
	swept:                         bool,

	// Of one that is a number, whose command `check` is: where it began, the best
	// so far, and how much is noise.
	aim:                           Aim,
	started:                       bool,
	start, best, noise:            f64,
	tries:                         [dynamic]Try,
	before, after:                 string,
	// What the last try changed could not be put back, and is in the folder.
	stuck:                         bool,
	// The line that stands for it.
	row:                           string `json:"-"`,

	// Of an attempt's own goal: whose it is, its copy of the folder, and the folder.
	parent, letter:                string,
	copied, original:              string,
	of:                            int,

	// How often in a row a step could not be taken, and when it may be again.
	failures:                      int `json:"-"`,
	// When a turn was last given, to the session or a judge.
	given:                         time.Tick `json:"-"`,
	again:                         time.Tick `json:"-"`,
	memory:                        virtual.Arena `json:"-"`,
}

Check :: struct {
	turn:   string,
	met:    bool,
	detail: string,
}

Judge :: struct {
	session: string,
	// Its own turn, and the turn it judges.
	turn, of: string,
	// Unix seconds.
	began:   i64,
	late:    bool,
	calls:   int `json:"-"`,
}

Attempt :: struct {
	letter, goal, session, root: string,
}

End :: enum {
	None,
	Met,
	Spent,
	Cancelled,
	Failed,
	Stopped,
	Replaced,
}

// How many ended goals are kept, for /goal to tell of the last.
KEPT :: 50

lock: sync.Mutex
goals: [dynamic]^Goal
folder: string
// How many judges are at work, and how many ends no model has heard of: the
// on_call and on_news look here first, since they run at every call and round.
judging, untold: int

// open reads what is kept.
open :: proc(at: string) {
	folder = strings.clone(at)
	files, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
	for file in files {
		if !strings.has_suffix(file.name, ".json") {
			continue
		}
		data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, file.name), context.temp_allocator)
		if err != nil {
			continue
		}
		g := new_goal()
		context.allocator = virtual.arena_allocator(&g.memory)
		if json.unmarshal(data, g) != nil || g.id == "" || g.session == "" {
			free_goal(g)
			continue
		}
		append(&goals, g)
	}
	slice.sort_by(goals[:], proc(a, b: ^Goal) -> bool {return a.at < b.at})
	count()
}

new_goal :: proc() -> ^Goal {
	g := new(Goal)
	_ = virtual.arena_init_growing(&g.memory, 64 * 1024)
	allocator := virtual.arena_allocator(&g.memory)
	g.checks.allocator, g.attempts.allocator, g.tries.allocator = allocator, allocator, allocator
	return g
}

free_goal :: proc(g: ^Goal) {
	virtual.arena_destroy(&g.memory)
	free(g)
}

// kept copies a text into the goal's own memory. The caller holds the lock.
kept :: proc(g: ^Goal, text: string) -> string {
	return strings.clone(text, virtual.arena_allocator(&g.memory))
}

// save writes a goal to its file. The caller holds the lock.
save :: proc(g: ^Goal) -> (problem: string) {
	count()
	data, refused := json.marshal(g^, {use_enum_names = true}, context.temp_allocator)
	if refused != nil {
		return fmt.tprintf("the goal cannot be written: %v", refused)
	}
	path := path_of(g.id)
	err := os.write_entire_file(fmt.tprintf("%s.new", path), data)
	if err == nil {
		err = files.replace(fmt.tprintf("%s.new", path), path)
	}
	return fmt.tprintf("%s cannot be written: %v", path, err) if err != nil else ""
}

count :: proc() {
	judges, news := 0, 0
	for g in goals {
		judges += int(g.end == .None && g.judge.session != "")
		news += int(is_news(g))
	}
	sync.atomic_store(&judging, judges)
	sync.atomic_store(&untold, news)
}

// is_news says whether the session's model is still to hear of the end. Who
// stopped a goal, or set another, knows.
is_news :: proc(g: ^Goal) -> bool {
	return !g.told && g.parent == "" && g.end != .None && g.end != .Stopped && g.end != .Replaced
}

// is_done says whether nothing is left to be done for a goal.
is_done :: proc(g: ^Goal) -> bool {
	return g.end != .None && (g.ways == 1 || g.swept) && g.before == ""
}

path_of :: proc(id: string) -> string {
	return fmt.tprintf("%s/%s.json", folder, id)
}

// copies is where a goal keeps its attempts' worktrees.
copies :: proc(g: ^Goal) -> string {
	return fmt.tprintf("%s/%s", folder, g.id)
}

// newest is a session's last goal, running or ended. The caller holds the lock.
newest :: proc(session: string) -> ^Goal {
	#reverse for g in goals {
		if g.session == session {
			return g
		}
	}
	return nil
}

running :: proc(session: string) -> ^Goal {
	g := newest(session)
	return g if g != nil && g.end == .None else nil
}

by_id :: proc(id: string) -> ^Goal {
	for g in goals {
		if g.id == id {
			return g
		}
	}
	return nil
}

// end ends a goal, once. The caller holds the lock.
end :: proc(g: ^Goal, how: End, detail: string) -> (ended_now: bool) {
	if g.end != .None {
		return false
	}
	g.end, g.detail = how, kept(g, detail)
	save(g)
	own.again(.step)
	return true
}

// prune forgets the oldest of the goals that are over and done with.
prune :: proc() {
	sync.guard(&lock)
	over := 0
	for i := len(goals) - 1; i >= 0; i -= 1 {
		g := goals[i]
		if !is_done(g) {
			continue
		}
		if g.parent != "" {
			if whole := by_id(g.parent); whole != nil && !whole.swept {
				continue
			}
		} else if over += 1; over <= KEPT {
			continue
		}
		os.remove(path_of(g.id))
		if g.aim != .None {
			os.remove_all(copies(g))
		}
		ordered_remove(&goals, i)
		free_goal(g)
	}
	count()
}
