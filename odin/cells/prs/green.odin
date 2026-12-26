package prs

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:files"
import "nodecode:git"
import "nodecode:nc"
import "nodecode:sys"
import "nodecode:wire"

// /prs green waits for the checks of a pull request and has the session's model
// fix what fails, until they pass. Waiting is the cell's own work, on its one
// thread, and costs no model. The model commits; the cell pushes, never by force.

ROUNDS :: 5
// How long after a push checks may take to begin, and to end.
NONE_BEGAN :: 2 * time.Minute
TOO_LONG :: 60 * time.Minute
// How long the rest is waited for once one failed.
FOR_THE_REST :: 5 * time.Minute
// How many jobs' logs are shown, and how much of each.
LOGS, LOG_LINES :: 3, 60

Green :: struct {
	// The session that asked, its folder, and the branch there.
	session, folder, branch: string,
	// The pull request's repository, where its checks run, and its name.
	repo, key:               string,
	// The commit that is on the remote.
	sha:                     string,
	state:                   State,
	round:                   int,
	// Since the push, since the first failure after it, and when to look again.
	since, failed_at, due:   time.Tick,
	has_failed:              bool,
	// How many checks the commit before had: right after a push some are missing.
	expected:                int,
	// The turn that works on what fails, that by its names, and how each log ended.
	turn, failing, endings:  string,
	// How often in a row GitHub or git did not answer.
	troubles:                int,
	// It is over, and the cell's thread takes it away.
	off:                     bool,
}

State :: enum {
	// The person was asked whether to begin.
	Asked,
	Checks,
	Working,
	// The cell was turned off, or nodecode was, while it ran.
	Stopped,
}

// Guarded by lock, as are state and off. What else a Green has is for the cell's
// thread, but for its session, folder and key, which never change.
greens: [dynamic]^Green
// Questions that threads of their own wait on.
questions: int

green_of :: proc(session, folder: string) -> (key: string, state: State, found: bool) {
	sync.guard(&lock)
	for g in greens {
		if !g.off && (g.session == session || g.folder == folder && g.state != .Stopped) {
			return strings.clone(g.key), g.state, true
		}
	}
	return
}

// put_off ends what a session has.
put_off :: proc(session: string) -> (key: string) {
	{
		sync.guard(&lock)
		for g in greens {
			if !g.off && g.session == session {
				g.off = true
				key = strings.clone(g.key)
			}
		}
	}
	if key != "" {
		nc.row("green", "", session)
		save_greens()
		cell.again(look_at_checks)
	}
	return
}

// Has the checks no more watched for this session.
// example: -> no checks are watched for this session
@(command = "prs green off")
green_off :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	if key := put_off(nc.session()); key != "" {
		return fmt.tprintf("the checks of %s are not watched any more", key)
	}
	return "no checks are watched for this session"
}

// Has your own pull request fixed until its checks pass, and pushes.
// which: N, or owner/name#N; without it that of the branch that is checked out
// wrong: five -> five is no issue or pull request
// wrong: -> this folder has no remote "origin"
@(command = "prs green")
green :: proc(which := "") -> cell.Answer {
	context.allocator = context.temp_allocator
	repo, n, ok := target(which)
	if which != "" && !ok {
		return cell.wrong(NO_TARGET, which)
	}
	about := cell.session()
	if key, watched, found := green_of(about.id, about.folder); found && watched != .Stopped {
		return fmt.tprintf("the checks of %s are watched here already; /prs green off ends that", key)
	}
	said, problem := begin(about, repo, n)
	return told(said, problem)
}

// begin refuses what could do harm, and has the person asked.
@(private = "file")
begin :: proc(about: cell.Session, given: string, number: int) -> (said: string, problem: Problem) {
	folder := about.folder
	origin := here("") or_return
	branch := branch_of(folder) or_return
	r := git.Repository{top = folder, cancel = cell.off()}
	if changed, unread := git.read_states(r); unread != "" {
		return "", unread
	} else if len(changed) > 0 {
		return "", "there are changes here that are not committed; commit them or put them aside first"
	}
	whole := asked(fmt.tprintf("/repos/%s", origin)) or_return
	if wire.str(whole.value, "default_branch") == branch {
		return "", fmt.tprintf("%s is the default branch of %s, and nothing is pushed there", branch, origin)
	}
	head := git.commit_of(r, "HEAD")
	switch on_remote := remote_head(folder, branch) or_return; on_remote {
	case "":
		return "", fmt.tprintf("the branch %s is not on origin; push it first", branch)
	case head:
	case:
		return "", fmt.tprintf("%s is at another commit on origin than here; push or pull first", branch)
	}
	repo := given if given != "" else origin
	n := number
	if n == 0 {
		pull := pull_of_branch(repo, branch) or_return
		n = pull.number
	} else {
		pull := (asked(fmt.tprintf("/repos/%s/pulls/%d", repo, n)) or_return).value
		if state := wire.str(pull, "state"); state != "open" {
			return "", fmt.tprintf("%s is %s, not open", key_of(repo, n), cell.clean(state))
		}
		if head_ref(pull) != branch || !strings.equal_fold(wire.str(pull, "head", "repo", "full_name"), origin) {
			return "", fmt.tprintf("the branch of %s is %s, which is not checked out here", key_of(repo, n), cell.clean(wire.str(pull, "head", "label")))
		}
	}
	key := key_of(repo, n)
	if checks := checks_of(repo, head) or_return; len(checks) > 0 && verdict(checks) == .Passed {
		return fmt.tprintf("the checks of %s are green", key), nil
	}

	put_off(about.id)
	g := new(Green, runtime.heap_allocator())
	g^ = {session = cell.kept(about.id), folder = cell.kept(folder), branch = cell.kept(branch), repo = cell.kept(repo), key = cell.kept(key), sha = cell.kept(head)}
	{
		sync.guard(&lock)
		greens.allocator = runtime.heap_allocator()
		append(&greens, g)
	}
	sync.atomic_add(&questions, 1)
	// A command cannot wait for an answer: what brings it waits for the command.
	if !sys.apart(g, proc(g: ^Green) {
		context.allocator = context.temp_allocator
		GO :: "Go on"
		// Made ahead: words made among the choices would take their place.
		detail := fmt.tprintf("/prs green for %s, in %s", g.key, g.folder)
		answer := nc.ask(fmt.tprintf("It will commit to %s and push to origin, at most %d times. Go on?", cell.clean(g.branch), ROUNDS), GO, "Not now", detail = detail, seconds = 300)
		{
			sync.guard(&lock)
			g.since, g.due = time.tick_now(), time.tick_now()
			g.state = .Checks
			g.off ||= answer != GO
		}
		save_greens()
		cell.again(look_at_checks)
		sync.atomic_sub(&questions, 1)
	}) {
		sync.atomic_sub(&questions, 1)
		put_off(about.id)
		return "", "the system has no thread to ask on"
	}
	return fmt.tprintf("the checks of %s are watched once you agree", key), nil
}

// remote_head is where a branch is on origin, or empty when it is not there.
remote_head :: proc(folder, branch: string) -> (sha: string, problem: Problem) {
	said := as_person(folder, "ls-remote", "origin", fmt.tprintf("refs/heads/%s", branch)) or_return
	for line in strings.split_lines_iterator(&said) {
		// What a transport has to say comes with it.
		if first, _, ref := strings.partition(line, "\t"); ref != "" && is_sha(first) {
			return first, nil
		}
	}
	return "", nil
}

@(every = "5s")
look_at_checks :: proc() {
	context.allocator = context.temp_allocator
	all := make([dynamic]^Green)
	{
		sync.guard(&lock)
		#reverse for g, i in greens {
			switch {
			case g.off && g.state == .Asked:
				// Its question stands yet, and that thread has it.
			case g.off:
				ordered_remove(&greens, i)
				for text in ([]string{g.session, g.folder, g.branch, g.repo, g.key, g.sha, g.turn, g.failing, g.endings}) {
					cell.drop(text)
				}
				free(g, runtime.heap_allocator())
			case g.state == .Checks || g.state == .Working:
				append(&all, g)
			}
		}
	}
	for g in all {
		if !cell.ending() && time.tick_since(g.due) >= 0 {
			step(g)
		}
	}
}

set :: proc(into: ^string, text: string) {
	cell.drop(into^)
	into^ = cell.kept(text)
}

later :: proc(g: ^Green, after: time.Duration) {
	g.due = time.tick_add(time.tick_now(), after)
}

is_off :: proc(g: ^Green) -> bool {
	sync.guard(&lock)
	return g.off
}

// over ends one with a word to the person, unless they ended it.
over :: proc(g: ^Green, format: string, args: ..any) {
	if is_off(g) {
		return
	}
	put_off(g.session)
	nc.notice(hidden(cell.clean(fmt.tprintf("%s: %s", g.key, fmt.tprintf(format, ..args)))))
}

show_row :: proc(g: ^Green, text: string) {
	if !is_off(g) {
		nc.row("green", cell.clean(fmt.tprintf("checks · %s", text)), g.session)
	}
}

step :: proc(g: ^Green) {
	if g.state == .Working {
		t, there := cell.turn(g.turn)
		#partial switch t.stage {
		case .Completed:
			push(g)
		case .Cancelled, .Withdrawn:
			over(g, "you stopped the turn; still failing: %s", g.failing)
		case .Failed:
			over(g, "the turn failed; still failing: %s", g.failing)
		case:
			if !there {
				over(g, "its turn is gone; still failing: %s", g.failing)
			}
			later(g, 5 * time.Second)
		}
		return
	}

	waited := time.tick_since(g.since)
	later(g, 30 * time.Second if waited < 10 * time.Minute else time.Minute)
	on_remote, problem := remote_head(g.folder, g.branch)
	if problem == nil && on_remote != g.sha {
		over(g, "somebody else pushed to %s, so its checks are not watched any more", g.branch)
		return
	}
	checks: []Check
	if problem == nil {
		checks, problem = checks_of(g.repo, g.sha)
	}
	if problem != nil {
		if g.troubles += 1; g.troubles == 5 {
			over(g, "its checks are not watched any more: %s", problem)
		}
		return
	}
	g.troubles = 0
	done := 0
	failed := make([dynamic]string)
	for c in checks {
		done += 1 if c.done else 0
		if c.failed {
			append(&failed, c.name)
		}
	}
	if len(failed) > 0 && !g.has_failed {
		g.has_failed, g.failed_at = true, time.tick_now()
	}
	names := line_of(strings.join(failed[:], ", "), 200)
	show_row(g, fmt.tprintf("%d of %d done%s · %s", done, len(checks), fmt.tprintf(", failed: %s", line_of(names, 60)) if len(failed) > 0 else "", lasted(waited)))

	switch standing(g^, checks, time.tick_now()) {
	case .Wait:
	case .Passed:
		over(g, "checks are green%s", fmt.tprintf(" after %d round%s", g.round, "" if g.round == 1 else "s") if g.round > 0 else "")
	case .None:
		over(g, "no checks ran for %s", short(g.sha))
	case .Too_Long:
		over(g, "its checks still run after %.0f minutes, and are not watched any more", time.duration_minutes(TOO_LONG))
	case .Lost:
		over(g, "%s, which is not the code's doing; run it again on GitHub", lost_in(checks))
	case .Failed:
		if g.round == ROUNDS {
			over(g, "still failing after %d rounds: %s", ROUNDS, names)
			return
		}
		g.expected = len(checks)
		set(&g.failing, names)
		have_fixed(g, checks)
	}
}

lasted :: proc(length: time.Duration) -> string {
	if length < time.Minute {
		return fmt.tprintf("%ds", int(time.duration_seconds(length)))
	}
	return fmt.tprintf("%dm", int(time.duration_minutes(length)))
}

Verdict :: enum {
	Wait,
	Passed,
	// Something failed, and the rest is done or was waited for.
	Failed,
	// What did not pass was cancelled, or had nothing to run on.
	Lost,
	None,
	Too_Long,
}

// verdict is what checks come to, whatever the time.
verdict :: proc(checks: []Check) -> Verdict {
	failed, lost := false, false
	for c in checks {
		if !c.done {
			return .Wait
		}
		failed ||= c.failed
		lost ||= c.lost
	}
	return .Failed if failed else .Lost if lost else .Passed
}

// standing is what is to be done now about the checks of the commit.
standing :: proc(g: Green, checks: []Check, now: time.Tick) -> Verdict {
	waited := time.tick_diff(g.since, now)
	if len(checks) == 0 {
		return .None if waited >= NONE_BEGAN else .Wait
	}
	found := verdict(checks)
	switch {
	case found == .Wait && g.has_failed && time.tick_diff(g.failed_at, now) >= FOR_THE_REST:
		return .Failed
	case found == .Wait && waited >= TOO_LONG:
		return .Too_Long
	case found != .Wait && len(checks) < g.expected && waited < NONE_BEGAN:
		// Not all of them began yet.
		return .Wait
	}
	return found
}

lost_in :: proc(checks: []Check) -> string {
	b := strings.builder_make()
	for c in checks {
		if c.lost {
			fmt.sbprintf(&b, "%s%s: %s", ", " if strings.builder_len(b) > 0 else "", c.name, strings.trim_space(c.conclusion))
		}
	}
	return line_of(strings.to_string(b), 300)
}

// have_fixed gives the session one prompt with all that failed.
have_fixed :: proc(g: ^Green, checks: []Check) {
	logs, endings := strings.builder_make(), strings.builder_make()
	unread := make([dynamic]string)
	shown := 0
	for c in checks {
		if !c.failed {
			continue
		}
		log := ""
		if c.job != 0 && shown < LOGS {
			log = log_of(g.repo, c.job)
		}
		if log == "" {
			append(&unread, c.name)
			continue
		}
		shown += 1
		fmt.sbprintf(&logs, "%s=== %s, the end of its log\n%s", "\n\n" if shown > 1 else "", c.name, log)
		// Times and line numbers differ from run to run.
		letters := strings.builder_make()
		for r in log {
			if r < '0' || r > '9' {
				strings.write_rune(&letters, r)
			}
		}
		ending := cell.quoted(fmt.tprintf("%s\n%s", c.name, strings.to_string(letters)))
		if strings.contains(g.endings, ending) {
			over(g, "%s fails as it did before the last fix; still failing: %s", c.name, g.failing)
			return
		}
		fmt.sbprintf(&endings, "%s\n", ending)
	}
	set(&g.endings, strings.to_string(endings))
	b := strings.builder_make()
	fmt.sbprintf(&b, "[prs: checks fail on %s, round %d of %d]\n\nFailed at %s: %s. Find the cause and make the smallest fix of it. Switch off or loosen no test and no check. Then commit it on the branch %s. Do not push: that is done once you are finished.", g.key, g.round + 1, ROUNDS, short(g.sha), cell.clean(g.failing), g.branch)
	if len(unread) > 0 {
		fmt.sbprintf(&b, " There is no log here of: %s.", line_of(cell.clean(strings.join(unread[:], ", ")), 300))
	}
	if shown > 0 {
		fmt.sbprintf(&b, "\n\n%s", cell.fenced(strings.to_string(logs), OTHERS))
	}
	if is_off(g) {
		return
	}
	turn, problem := nc.session_prompt(g.session, hidden(strings.to_string(b)))
	if problem != "" {
		over(g, "the model could not be asked: %s", problem)
		return
	}
	g.round += 1
	set(&g.turn, turn)
	show_row(g, fmt.tprintf("round %d of %d · fixing %s", g.round, ROUNDS, line_of(g.failing, 60)))
	become_state(g, .Working)
	later(g, 0)
}

become_state :: proc(g: ^Green, state: State) {
	sync.guard(&lock)
	g.state = state
}

// log_of is how the log of a job ends, or empty when it cannot be had. GitHub
// answers with another host's address, to which nc.http does not take the token.
log_of :: proc(repo: string, job: int) -> string {
	r := nc.http(fmt.tprintf("%s/repos/%s/actions/jobs/%d/logs", strings.trim_right(cell.settings(Settings).api, "/"), repo, job), headers = headers_now(), seconds = 30)
	if r.status != 200 {
		return ""
	}
	return end_of_log(r.body)
}

// end_of_log is the last lines that say something, up to the last error: after it
// a runner only cleans up.
end_of_log :: proc(log: string) -> string {
	lines := make([dynamic]string)
	last_error := 0
	rest := log
	for each in strings.split_lines_iterator(&rest) {
		line := each
		if stamp, _, said := strings.partition(line, " "); len(stamp) >= 20 && len(stamp) <= 30 && stamp[10] == 'T' && strings.has_suffix(strings.trim_suffix(stamp, "\r"), "Z") {
			line = said
		}
		line = strings.trim_right_space(unescaped(line))
		if line == "" {
			continue
		}
		append(&lines, cell.clip(line, 400, "…"))
		if strings.has_prefix(line, "##[error]") {
			last_error = len(lines)
		}
	}
	upto := lines[:last_error if last_error > 0 else len(lines)]
	return strings.join(upto[max(len(upto) - LOG_LINES, 0):], "\n")
}

// unescaped is a line without its escape sequences.
unescaped :: proc(line: string) -> string {
	if strings.index_byte(line, 0x1b) < 0 {
		return line
	}
	b := strings.builder_make()
	for i := 0; i < len(line); i += 1 {
		if line[i] != 0x1b {
			strings.write_byte(&b, line[i])
			continue
		}
		if i + 1 < len(line) && line[i + 1] == '[' {
			for i += 2; i < len(line) && (line[i] < 0x40 || line[i] > 0x7e); i += 1 {}
		} else {
			i += 1
		}
	}
	return strings.to_string(b)
}

// push takes what the turn committed to origin.
push :: proc(g: ^Green) {
	branch, problem := branch_of(g.folder)
	if problem != nil || branch != g.branch {
		over(g, "%s is not checked out any more; still failing: %s", g.branch, g.failing)
		return
	}
	head := git.commit_of({top = g.folder, cancel = cell.off()}, "HEAD")
	if head == g.sha {
		over(g, "nothing was committed for it; still failing: %s", g.failing)
		return
	}
	on_remote: string
	on_remote, problem = remote_head(g.folder, g.branch)
	if problem == nil && on_remote != g.sha {
		over(g, "somebody else pushed to %s, so what was committed here is not pushed", g.branch)
		return
	}
	if is_off(g) {
		return
	}
	if problem == nil {
		_, problem = as_person(g.folder, "push", "--quiet", "origin", fmt.tprintf("HEAD:refs/heads/%s", g.branch))
	}
	if problem != nil {
		over(g, "what was committed is not pushed: %s", problem)
		return
	}
	set(&g.sha, head)
	g.since, g.has_failed = time.tick_now(), false
	become_state(g, .Checks)
	show_row(g, "pushed")
	later(g, 0)
}

// Kept over a restart is only which sessions had one, so that they are told.

@(private = "file")
greens_file :: proc() -> string {
	return fmt.tprintf("%s/green.json", nc.data())
}

save_greens :: proc() {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	{
		sync.guard(&lock)
		for g in greens {
			if !g.off && g.state != .Asked {
				wire.str_member(&b, g.session, g.key)
			}
		}
	}
	strings.write_byte(&b, '}')
	// Without it a restart ends one without a word.
	files.write(greens_file(), strings.to_string(b))
}

load_greens :: proc() {
	data, err := os.read_entire_file(greens_file(), context.temp_allocator)
	if err != nil {
		return
	}
	read, _ := wire.parse(string(data))
	for session in wire.object(read) {
		g := new(Green, runtime.heap_allocator())
		g^ = {session = cell.kept(session), key = cell.kept(wire.str(read, session)), state = .Stopped}
		{
			sync.guard(&lock)
			greens.allocator = runtime.heap_allocator()
			append(&greens, g)
		}
		nc.row("green", cell.clean(fmt.tprintf("checks of %s · stopped by a restart; /prs green goes on, /prs green off takes this away", g.key)), g.session)
	}
}
