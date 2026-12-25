package goal

import "core:fmt"
import "core:math/rand"
import "core:os"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:nc"

// One goal tried several ways, the best kept. The goal itself never works: once
// its session is idle it forks the attempts, each in a git worktree of a commit
// made of the folder as it stood, and waits for the goals of theirs to end.

// How much of an attempt's diff the picker reads.
CHANGES :: 6000

DIFF :: "git diff --cached --no-ext-diff --no-textconv --no-color --src-prefix=a/ --dst-prefix=b/"

try_ways :: proc(g: ^Goal) -> Step {
	if len(g.attempts) < g.ways {
		about, there := cell.session(g.session)
		if !there || cell.busy(about) {
			return .Idle
		}
		if g.commit == "" {
			commit, code, _ := shell(snapshot_script(g), g.top, true)
			if commit = strings.trim_space(commit); code != 0 {
				finish(g, .Failed, fmt.tprintf("the folder could not be copied for the attempts: %s", cell.clip(cell.one_line(commit), 300)))
				return .Went_On
			}
			sync.guard(&lock)
			g.commit = kept(g, commit)
			save(g)
		}
		if problem := spawn(g, about); problem != "" {
			return later(g, fmt.tprintf("the attempts could not start: %s", problem))
		}
		return .Went_On
	}
	met := make([dynamic]Attempt, context.temp_allocator)
	line: string
	{
		sync.guard(&lock)
		for a in g.attempts {
			#partial switch goal_of(a).end {
			case .None:
				return .Idle
			case .Met:
				append(&met, a)
			}
		}
		line = strings.clone(attempts_line(g), context.temp_allocator)
	}
	switch {
	case g.order != "":
		return hear_picker(g)
	case len(met) == 0:
		finish(g, .Spent, fmt.tprintf("no attempt met it. Attempts: %s", line))
		return .Went_On
	case len(met) == 1:
		return keep(g, met[0], fmt.tprintf("attempt %s was the one to meet it", met[0].letter))
	}
	order := make([]string, len(met), context.temp_allocator)
	for a, i in met {
		order[i] = a.letter
	}
	rand.shuffle(order)
	{
		sync.guard(&lock)
		if g.end != .None {
			return .Went_On
		}
		g.order = kept(g, strings.concatenate(order, context.temp_allocator))
		save(g)
	}
	return ask_picker(g)
}

// excluded leaves out nodecode's own folder, of the session's folder and of the
// repository's top: no copy carries it and no patch writes it.
excluded :: proc(g: ^Goal) -> string {
	return fmt.tprintf("-- . ':(top,exclude,literal).nodecode' %s", cell.shell_word(fmt.tprintf(":(top,exclude,literal)%s.nodecode", g.prefix)))
}

// snapshot_script prints the commit of the folder as it stands: tracked files as
// they are and untracked ones, what git ignores left out. It has an index of its
// own, so the person's index, files and branches stay as they are. What a commit
// it is `since` has counts as tracked, whatever is ignored by now.
snapshot_script :: proc(g: ^Goal, since := "", index := "index") -> string {
	return fmt.tprintf(
		`mkdir -p %s || exit
GIT_INDEX_FILE=%s
GIT_AUTHOR_NAME=nodecode GIT_AUTHOR_EMAIL=goal@nodecode.invalid GIT_COMMITTER_NAME=nodecode GIT_COMMITTER_EMAIL=goal@nodecode.invalid
export GIT_INDEX_FILE GIT_AUTHOR_NAME GIT_AUTHOR_EMAIL GIT_COMMITTER_NAME GIT_COMMITTER_EMAIL
rm -f "$GIT_INDEX_FILE"
parent=
if git rev-parse -q --verify HEAD >/dev/null; then parent='-p HEAD'; git read-tree HEAD || exit; fi
%sgit add -A %s || exit
tree=$(git write-tree) || exit
rm -f "$GIT_INDEX_FILE"
git commit-tree "$tree" $parent -m %s
`,
		cell.shell_word(copies(g)),
		cell.shell_word(fmt.tprintf("%s/%s", copies(g), index)),
		fmt.tprintf("git read-tree %s || exit\n", since) if since != "" else "",
		excluded(g),
		cell.shell_word(fmt.tprintf("%s: the folder its attempts start from", g.id)),
	)
}

// spawn starts the attempts that are not there yet.
spawn :: proc(g: ^Goal, origin: cell.Session) -> (problem: string) {
	for i in len(g.attempts) ..< g.ways {
		letter := fmt.tprintf("%c", 'A' + rune(i))
		root := fmt.tprintf("%s/%c", copies(g), 'a' + rune(i))
		if os.exists(root) {
			// Begun, and the process ended.
			remove_copy(g, root)
		}
		if said, code, _ := shell(fmt.tprintf("git worktree add --detach %s %s", cell.shell_word(root), g.commit), g.top, true); code != 0 {
			return fmt.tprintf("attempt %s's copy could not be made: %s", letter, cell.clip(cell.one_line(said), 300))
		}
		at := strings.trim_right(fmt.tprintf("%s/%s", root, g.prefix), "/")
		if !os.is_directory(at) {
			// git keeps no empty folder.
			os.make_directory_all(at)
		}
		session, refused := nc.session_begin(fmt.tprintf("Goal attempt %s: %s", letter, cell.one_line(g.condition)), folder = at, from = g.session, turn = origin.turn, apart = true)
		if refused != "" {
			return refused
		}
		sync.guard(&lock)
		if g.end != .None {
			// The copy goes with the rest: sweep clears the whole folder.
			return
		}
		own := new_goal()
		own.session, own.condition, own.check = kept(own, session), kept(own, g.condition), kept(own, g.check)
		own.turns, own.ways, own.base = g.turns, 1, kept(own, origin.turn)
		own.parent, own.letter, own.of, own.copied, own.original = kept(own, g.id), kept(own, letter), g.ways, kept(own, at), kept(own, origin.folder)
		if problem = put(own); problem != "" {
			return
		}
		append(&g.attempts, Attempt{kept(g, letter), kept(g, own.id), kept(g, session), kept(g, root)})
		g.failures, g.again = 0, {}
		save(g)
	}
	return
}

// changes is a command that prints an attempt's changes against the commit it
// started from, committed or not.
changes :: proc(g: ^Goal, options: string) -> string {
	return fmt.tprintf("git add -A %s && %s %s %s %s", excluded(g), DIFF, options, g.commit, excluded(g))
}

ask_picker :: proc(g: ^Goal) -> Step {
	b := strings.builder_make(context.temp_allocator)
	for i in 0 ..< len(g.order) {
		a := attempt_of(g, g.order[i:i + 1])
		stat, _, _ := shell(changes(g, "--stat"), a.root, true)
		diff, _, _ := shell(fmt.tprintf("{{ %s; }} | head -c %d", changes(g, ""), CHANGES + 1), a.root, true)
		fmt.sbprintf(&b, "\n\n=== Attempt %s ===\nIts folder: %s\nIts check (%s) said: %s\nIts last answer:\n%s\nIts changes, against the folder it started from:\n%s\n%s", a.letter, strings.trim_right(fmt.tprintf("%s/%s", a.root, g.prefix), "/"), check_name(g), cell.clip(last_detail(a), 600), cell.clip(last_answer(a), 2000), strings.trim_space(stat), cell.clip(diff, CHANGES, "\n... cut here; the rest is in its folder"))
	}
	return consult(g, fmt.tprintf("Goal pick: %s", cell.one_line(g.condition)), "", fmt.tprintf(PICK, len(g.order), g.condition, strings.to_string(b)))
}

attempt_of :: proc(g: ^Goal, letter: string) -> Attempt {
	for a in g.attempts {
		if a.letter == letter {
			return a
		}
	}
	return {}
}

// goal_of is an attempt's own goal, one that failed when its file is gone. The
// caller holds the lock.
goal_of :: proc(a: Attempt) -> ^Goal {
	@(static) gone := Goal{end = .Failed}
	own := by_id(a.goal)
	return own if own != nil else &gone
}

last_check :: proc(a: Attempt) -> (last: Check) {
	sync.guard(&lock)
	if own := goal_of(a); len(own.checks) > 0 {
		last = own.checks[len(own.checks) - 1]
	}
	return
}

last_detail :: proc(a: Attempt) -> string {
	last := last_check(a)
	return last.detail if last.detail != "" else "nothing"
}

last_answer :: proc(a: Attempt) -> string {
	answer := cell.turn(last_check(a).turn).answer
	return answer if answer != "" else "none"
}

hear_picker :: proc(g: ^Goal) -> Step {
	if g.judge.session == "" {
		return ask_picker(g)
	}
	stay := fmt.tprintf("The attempts that met keep their copies, in %s.", copies(g))
	state, said := answer_of(g)
	switch state {
	case "completed":
		letter, why := picked(said, g.order)
		if letter == "" {
			finish(g, .Failed, fmt.tprintf("%s\n%s", why, stay))
			return .Went_On
		}
		return keep(g, attempt_of(g, letter), fmt.tprintf("the picker kept attempt %s of %s: %s", letter, letters(g.order), why))
	case "failed":
		finish(g, .Failed, fmt.tprintf("the picker's turn %s\n%s", said, stay))
		return .Went_On
	case "lost":
		return again(g, "the picker's turn did not begin", ask_picker)
	}
	return .Idle
}

// keep applies an attempt's changes to the folder and ends the goal: met when
// they reach it, and failed when they do not and stay in the copy.
keep :: proc(g: ^Goal, a: Attempt, why: string) -> Step {
	{
		sync.guard(&lock)
		if g.end != .None {
			return .Went_On
		}
		g.keeping = true
	}
	applied, what := apply(g, a)
	line: string
	{
		sync.guard(&lock)
		g.applied = applied
		line = strings.clone(attempts_line(g), context.temp_allocator)
	}
	finish(g, .Met if applied else .Failed, fmt.tprintf("%s\n%s\nAttempts: %s\nIts answer: %s", why, what, line, cell.clip(last_answer(a), 1500)))
	return .Went_On
}

// apply puts an attempt's changes into the folder as one patch, whole or not at
// all. The person's index is left as it is.
apply :: proc(g: ^Goal, a: Attempt) -> (applied: bool, what: string) {
	patch := fmt.tprintf("%s/%s.patch", copies(g), strings.to_lower(a.letter, context.temp_allocator))
	if said, code, _ := shell(fmt.tprintf("{{ %s; }} >%s", changes(g, "--binary"), cell.shell_word(patch)), a.root, true); code != 0 {
		return false, fmt.tprintf("Its changes could not be read (%s); they stay in %s.", cell.clip(cell.one_line(said), 300), a.root)
	}
	if size, err := os.stat(patch, context.temp_allocator); err == nil && size.size == 0 {
		return true, "It changed no file."
	}
	// The second is for a process that ended between the patch and the goal's end:
	// the folder has the changes already.
	said, code, _ := shell(fmt.tprintf("git apply --whitespace=nowarn %[0]s || git apply --reverse --check %[0]s 2>/dev/null", cell.shell_word(patch)), g.top, true)
	if code != 0 {
		return false, fmt.tprintf("Its changes do not apply to the folder as it now stands (%s); they stay in %s, and as the patch %s.", cell.clip(cell.one_line(said), 300), a.root, patch)
	}
	sum, _, _ := shell(changes(g, "--shortstat"), a.root, true)
	return true, fmt.tprintf("Its changes are applied to %s: %s.", strings.trim_right(fmt.tprintf("%s/%s", g.top, g.prefix), "/"), strings.trim_space(sum))
}

// quiet stops what runs in a session, and says whether anything does.
quiet :: proc(session: string) -> bool {
	if session == "" {
		return true
	}
	about, there := cell.session(session)
	if !there || !cell.busy(about) {
		return true
	}
	nc.session_stop(session)
	return false
}

// sweep clears away the attempts of a goal that ended: their goals end, their
// turns stop, and each copy goes once nothing runs in it. The copies of those
// that met stay when no attempt's changes reached the folder.
sweep :: proc(g: ^Goal) -> Step {
	busy := !quiet(g.judge.session)
	stays := make([]bool, len(g.attempts), context.temp_allocator)
	for a, i in g.attempts {
		judge: string
		{
			sync.guard(&lock)
			own := goal_of(a)
			end(own, .Stopped, "the goal it tried ended")
			judge = own.judge.session
			stays[i] = own.end == .Met && !g.applied
		}
		calm := quiet(judge)
		busy |= !(quiet(a.session) && calm)
	}
	if busy {
		return .Later
	}
	any_stays := false
	for a, i in g.attempts {
		any_stays |= stays[i]
		if !stays[i] {
			remove_copy(g, a.root)
		}
	}
	if !any_stays {
		os.remove_all(copies(g))
	}
	shell("git worktree prune", g.top, true)
	sync.guard(&lock)
	g.swept = true
	save(g)
	return .Idle
}

// remove_copy takes a worktree out of its repository and off the disk.
remove_copy :: proc(g: ^Goal, root: string) {
	shell(fmt.tprintf("git worktree remove --force %s", cell.shell_word(root)), g.top, true)
	if os.exists(root) {
		os.remove_all(root)
		shell("git worktree prune", g.top, true)
	}
}
