// Runs your checks after each round of calls that wrote files, and tells the model what is newly wrong.
//
// The checks are commands that a person wrote down, each for the files it is for.
// The files come from nodecode, which knows what the session's code wrote. What a
// turn has seen so far is touched by its session's thread alone. No lock is held
// while a command runs, or anything else is asked of nodecode: a turn that is
// stopped ends the thread there.
package check

import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

// How long all commands may hold up a round: nodecode gives up on it at 30 s.
BUDGET :: 26 * time.Second
// A rule that took longer is not run ahead of a turn that may write nothing.
QUICK :: 5 * time.Second
// What is tried again at a turn's end has so long.
LATE_SECONDS :: 600

Settings :: struct {
	rules:   []Rule `doc:"what to run after which files. They run programs, so only this config and /check on have them, never a repository"`,
	seconds: int    `default:"20" minimum:"1" maximum:"25" doc:"how long a command may hold up a turn; past it, it runs once more as the turn has ended"`,
	lines:   int    `default:"20" minimum:"1" doc:"how many of the new problems the model reads"`,
}

// Turn is what the checks said in the turn that runs in a session.
Turn :: struct {
	session, folder: string,
	// The last write it knows of.
	at:              int,
	rules:           [dynamic]Standing,
	memory:          virtual.Arena,
}

// Standing is one rule in a turn.
Standing :: struct {
	rule:    Rule,
	known:   Known,
	// It ran, so that what is not known is new; one that is given the files only
	// for those.
	ran:     bool,
	files:   [dynamic]string,
	// It ran past its time, on these files.
	late:    bool,
	pending: [dynamic]string,
}

// Last is what a rule's last run in a folder said.
Last :: struct {
	took:  time.Duration,
	text:  string,
	quick: bool,
}

turns: map[string]^Turn
lasts: map[string]Last
// Turns that ended with a rule that was late.
ended: [dynamic]^Turn

@(on = "start")
begin :: proc() {
	open(nc.data())
}

@(on = "news")
told_now :: proc(at: cell.Moment) -> string {
	about, there := cell.session()
	if !there || about.apart {
		return ""
	}
	in_force := rules_for(about.folder)
	if in_force.off || len(in_force.rules) == 0 {
		return ""
	}
	began = time.tick_now()
	t: ^Turn
	{
		sync.guard(&lock)
		t = turns[about.id]
		if t == nil || at == .Start {
			forget(t)
			t = new_turn(about)
			turns[t.session] = t
		}
	}
	written := make([dynamic]string, context.temp_allocator)
	for w in about.written {
		if path, ok := inside(about.folder, w.path); ok && w.at > t.at && os.exists(w.path) {
			append(&written, path)
		}
	}
	if len(about.written) > 0 {
		t.at = about.written[len(about.written) - 1].at
	}
	b := strings.builder_make(context.temp_allocator)
	for r, i in in_force.rules {
		if in_force.broken[i] {
			continue
		}
		s := standing(t, r)
		if at == .Start {
			if !strings.contains(r.check, FILES) && last_of(t.folder, r).quick {
				ahead := r
				ahead.format = ""
				learn(t, s, nil, check(t.folder, ahead, nil))
			}
			continue
		}
		paths := matching(r, written[:])
		if len(paths) == 0 {
			continue
		}
		if s.late {
			later(t, s, paths)
			continue
		}
		made := check(t.folder, r, paths)
		if len(made.rewritten) > 0 {
			fmt.sbprintf(&b, "format rewrote %s\n", strings.join(made.rewritten, ", ", context.temp_allocator))
		}
		if made.end == .Late {
			later(t, s, paths)
			continue
		}
		told, new := newly(t, s, paths, made)
		if len(told) > 0 {
			fmt.sbprintf(&b, "check (%s) after your edits, new:%s\n" if new else "after your edit, check (%s) says:%s\n", r.check, listed(told, cell.settings(Settings).lines))
		}
		learn(t, s, paths, made)
	}
	return strings.to_string(b)
}

@(on = "turn")
turn_ended :: proc(turn: cell.Turn) {
	sync.guard(&lock)
	t := turns[turn.session]
	if t == nil {
		return
	}
	delete_key(&turns, turn.session)
	for s in t.rules {
		if s.late && turn.stage != .Cancelled {
			append(&ended, t)
			cell.again(late)
			return
		}
	}
	forget(t)
}

// late runs once more what did not end in its time, and tells the person,
// for the model's turn is over.
@(every = "1h")
late :: proc() {
	for !cell.ending() {
		t: ^Turn
		{
			sync.guard(&lock)
			if len(ended) == 0 {
				return
			}
			t = ended[0]
			ordered_remove(&ended, 0)
		}
		for &s in t.rules {
			if !s.late {
				continue
			}
			paths := make([dynamic]string, context.temp_allocator)
			for path in s.pending {
				if os.exists(fmt.tprintf("%s/%s", t.folder, path)) {
					append(&paths, path)
				}
			}
			made := run(s.rule, t.folder, paths[:], proc() -> int {return LATE_SECONDS})
			note_last(t.folder, s.rule, made, QUICK)
			switch made.end {
			case .Passed:
			case .Missing:
				break_rule(t.folder, s.rule, made.said)
			case .Late:
				nc.notice(fmt.tprintf("check (%s) was stopped after %d s", s.rule.check, LATE_SECONDS), .Warning)
			case .Failed:
				if told, new := newly(t, &s, paths[:], made); len(told) > 0 {
					nc.notice(fmt.tprintf("check (%s), as the turn had ended, %s:%s", s.rule.check, "new" if new else "says", listed(told, cell.settings(Settings).lines)), .Warning)
				}
			}
		}
		forget(t)
	}
}

// Has the rules run in this folder, or gives it one of its own.
// command: in quotes, and behind it the files it is for, such as *.go; {files} in it stands for those that were written
// wrong: go vet *.go -> the command goes in quotes
// wrong: "go vet" *.go *.c -> *.go *.c is no pattern of files
@(command = "check on")
turn_on :: proc(command := "") -> cell.Answer {
	rule, folder, problem := typed(command)
	if problem != "" {
		return cell.Problem{problem}
	}
	sync.guard(&lock)
	f := kept_folder(folder)
	f.off = false
	clear(&f.broken)
	said := fmt.tprintf("the rules run in %s", f.folder)
	if rule.check != "" {
		known := false
		for r in f.rules {
			known ||= r.check == rule.check && r.files == rule.files
		}
		if !known {
			append(&f.rules, Rule{strings.clone(rule.files), strings.clone(rule.check), ""})
		}
		said = fmt.tprintf("in %s, after files that match %s: %s\n/check off \"COMMAND\" takes it away", f.folder, rule.files, rule.check)
	}
	return cell.answer(said, save())
}

// Has no rule run in this folder, or takes one of its own away.
// command: in quotes
// wrong: go vet -> the command goes in quotes
@(command = "check off")
turn_off :: proc(command := "") -> cell.Answer {
	rule, folder, problem := typed(command)
	if problem != "" {
		return cell.Problem{problem}
	}
	sync.guard(&lock)
	f := kept_folder(folder)
	if rule.check == "" {
		f.off = true
		return cell.answer(fmt.tprintf("no check runs in %s until /check on", f.folder), save())
	}
	found := false
	#reverse for r, i in f.rules {
		if r.check == rule.check {
			ordered_remove(&f.rules, i)
			found = true
		}
	}
	if !found {
		return cell.wrong("%s has no such rule of its own", f.folder)
	}
	return cell.answer(fmt.tprintf("taken away in %s: %s", f.folder, rule.check), save())
}

// Runs every rule now, on the files of the turn that runs or the last.
// wrong: -> rules belong to a session's folder
@(command = "check now")
at_once :: proc() -> cell.Answer {
	about, there := cell.session()
	if !there {
		return cell.Problem{NOWHERE}
	}
	in_force := rules_for(about.folder)
	if len(in_force.rules) == 0 {
		return shown()
	}
	written := make([dynamic]string, context.temp_allocator)
	for w in about.written {
		if path, ok := inside(about.folder, w.path); ok && os.exists(w.path) {
			append(&written, path)
		}
	}
	began = time.tick_now()
	b := strings.builder_make(context.temp_allocator)
	for r in in_force.rules {
		paths := matching(r, written[:])
		if len(paths) == 0 && strings.contains(r.check, FILES) {
			fmt.sbprintf(&b, "%s\n  not run: the last turn wrote no such file\n", name_of(r))
			continue
		}
		check(about.folder, r, paths)
		fmt.sbprintf(&b, "%s\n  %s\n", name_of(r), last_of(about.folder, r).text)
	}
	return strings.trim_space(strings.to_string(b))
}

// Shows what is run after the files the agent writes.
// wrong: -> rules belong to a session's folder
@(command = "check")
shown :: proc() -> cell.Answer {
	about, there := cell.session()
	if !there {
		return cell.Problem{NOWHERE}
	}
	in_force := rules_for(about.folder)
	if len(in_force.rules) == 0 {
		return fmt.tprintf("no check for %s\n\n%s", about.folder, FIRST)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s\n", "off in this folder; /check on turns them on" if in_force.off else "this session was made for one task, and runs none" if about.apart else "run after each round of calls that wrote such files")
	for r, i in in_force.rules {
		fmt.sbprintf(&b, "%s%s\n", name_of(r), fmt.tprintf(", after %s", r.format) if r.format != "" else "")
		last := last_of(about.folder, r)
		if in_force.broken[i] {
			strings.write_string(&b, "  off: it could not be started; /check on tries it again\n")
		} else {
			fmt.sbprintf(&b, "  %s\n", last.text if last.text != "" else "not run yet")
		}
	}
	return strings.trim_space(strings.to_string(b))
}

// When the round began, on this thread.
@(thread_local)
began: time.Tick

time_left :: proc() -> int {
	return min(cell.settings(Settings).seconds, int((BUDGET - time.tick_since(began)) / time.Second))
}

// check runs a rule in the time there is, and keeps what it said.
check :: proc(folder: string, r: Rule, paths: []string) -> Run {
	started := time.tick_now()
	made := run(r, folder, paths, time_left)
	note_last(folder, r, made, time.tick_since(started))
	if made.end == .Missing {
		break_rule(folder, r, made.said)
	}
	return made
}

key_of :: proc(folder: string, r: Rule) -> string {
	return fmt.tprintf("%s\n%s", folder, name_of(r))
}

last_of :: proc(folder: string, r: Rule) -> (last: Last) {
	sync.guard(&lock)
	last = lasts[key_of(folder, r)]
	last.text = strings.clone(last.text, context.temp_allocator)
	return
}

note_last :: proc(folder: string, r: Rule, made: Run, took: time.Duration) {
	text: string
	switch made.end {
	case .Passed:
		text = "passed"
	case .Failed:
		text = fmt.tprintf("failed:%s", listed(problems(made.said), cell.settings(Settings).lines))
	case .Late:
		text = "stopped, as its time was over"
	case .Missing:
		text = "could not be started"
	}
	sync.guard(&lock)
	key := key_of(folder, r)
	if old, there := lasts[key]; there {
		delete(old.text)
	} else {
		key = strings.clone(key)
	}
	lasts[key] = {took, strings.clone(text), made.end < .Late && took < QUICK}
}

// break_rule has a rule that cannot be started left alone, and says so once.
break_rule :: proc(folder: string, r: Rule, said: string) {
	{
		sync.guard(&lock)
		f := kept_folder(folder)
		name := name_of(r)
		if slice.contains(f.broken[:], name) {
			return
		}
		append(&f.broken, strings.clone(name))
		save()
	}
	nc.notice(fmt.tprintf("check (%s) cannot be started, and is off in %s until /check on: %s", r.check, folder, cell.clip(cell.one_line(said), LINE)), .Warning)
}

new_turn :: proc(about: cell.Session) -> ^Turn {
	t := new(Turn)
	_ = virtual.arena_init_growing(&t.memory, 64 * 1024)
	context.allocator = virtual.arena_allocator(&t.memory)
	t.session, t.folder = strings.clone(about.id), strings.clone(about.folder)
	t.rules.allocator = context.allocator
	return t
}

forget :: proc(t: ^Turn) {
	if t != nil {
		virtual.arena_destroy(&t.memory)
		free(t)
	}
}

standing :: proc(t: ^Turn, r: Rule) -> ^Standing {
	for &s in t.rules {
		if s.rule == r {
			return &s
		}
	}
	context.allocator = virtual.arena_allocator(&t.memory)
	append(&t.rules, Standing{rule = {strings.clone(r.files), strings.clone(r.check), strings.clone(r.format)}})
	return &t.rules[len(t.rules) - 1]
}

later :: proc(t: ^Turn, s: ^Standing, paths: []string) {
	s.late = true
	context.allocator = virtual.arena_allocator(&t.memory)
	for path in paths {
		if !slice.contains(s.pending[:], path) {
			append(&s.pending, strings.clone(path))
		}
	}
}

// newly is what a run found that was not there before, and whether that can be
// told: a rule's first run has nothing to compare with.
newly :: proc(t: ^Turn, s: ^Standing, paths: []string, made: Run) -> (told: []string, new: bool) {
	if made.end != .Failed {
		return
	}
	new = s.ran
	if strings.contains(s.rule.check, FILES) {
		for path in paths {
			new &&= slice.contains(s.files[:], path)
		}
	}
	return fresh(problems(made.said), s.known), new
}

// learn has the turn know what a run found. One that is given files says nothing
// of the others, so what was known of those stays.
learn :: proc(t: ^Turn, s: ^Standing, paths: []string, made: Run) {
	if made.end > .Failed {
		return
	}
	context.allocator = virtual.arena_allocator(&t.memory)
	s.ran = true
	some := strings.contains(s.rule.check, FILES)
	if !some {
		clear(&s.known)
	}
	if made.end == .Failed {
		for key, times in counted(problems(made.said)) {
			if key not_in s.known {
				s.known[strings.clone(key)] = times
			} else {
				s.known[key] = max(s.known[key], times)
			}
		}
	}
	for path in paths {
		if some && !slice.contains(s.files[:], path) {
			append(&s.files, strings.clone(path))
		}
	}
}
