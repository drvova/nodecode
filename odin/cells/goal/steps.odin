package goal

import own "declared:goal"
import "core:fmt"
import "core:io"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// The steps of a goal, each taken by `run` and by nobody else.

Step :: enum {
	// It waits for a turn to end, or is over.
	Idle,
	// It may owe another at once.
	Went_On,
	// To be tried again by itself.
	Later,
}

// How often in a row a step is tried before the goal is given up.
TRIES :: 5
// How long past its time a judge may take to answer, in seconds.
GRACE :: 60
// How soon after it is given a turn is in the log, where it is only once it begins.
BEGINS :: 10 * time.Second

step :: proc(g: ^Goal) -> Step {
	switch {
	case g.end != .None:
		return sweep(g) if g.ways > 1 && !g.swept else .Idle
	case g.ways > 1:
		return try_ways(g)
	case g.judge.session != "":
		return hear_judge(g)
	}
	given := turn_of(g.turn)
	if g.turn != "" && !checked(g, g.turn) && under_way(g, given, g.session) {
		return .Idle
	}
	about, there := about_of(nc.session_about(g.session))
	if !there || !about.idle {
		return .Idle
	}
	heard: string
	{
		sync.guard(&lock)
		heard = g.cancelled
	}
	// The newest end counts, whether or not an undo has hidden the turn.
	shown, cancelled := turn_of(about.turn), turn_of(heard)
	if cancelled.stage != "cancelled" && given.stage == "cancelled" {
		cancelled = given
	}
	if cancelled.stage == "cancelled" && cancelled.ended >= shown.ended && !checked(g, cancelled.id) || given.stage == "withdrawn" {
		finish(g, .Cancelled, "its turn was cancelled")
		return .Went_On
	}
	if about.turn == "" || about.turn == g.base || checked(g, about.turn) {
		if g.turn != "" && !checked(g, g.turn) && given.stage != "completed" {
			if given.stage == "failed" {
				finish(g, .Failed, fmt.tprintf("its turn failed: %s", given.reason))
				return .Went_On
			}
			// It went with the process before it began.
			return again(g, "its turn did not begin", work)
		}
		return work(g)
	}
	switch shown.stage {
	case "failed":
		finish(g, .Failed, fmt.tprintf("its turn failed%s%s", ": " if shown.reason != "" else "", shown.reason))
		return .Went_On
	case "completed":
		if g.check == "" {
			return consult(g, fmt.tprintf("Goal check %d: %s", len(g.checks) + 1, one_line(g.condition)), about.turn, fmt.tprintf(JUDGE, g.condition))
		}
		met, detail := run_check(g, about.folder)
		conclude(g, about.turn, met, detail)
		return .Went_On
	}
	return .Idle
}

Turn :: struct {
	id, stage, answer, reason, ended: string,
}

turn_of :: proc(id: string) -> (t: Turn) {
	if id == "" {
		return
	}
	said := nc.turn_about(id)
	if said == "" {
		return
	}
	v, _ := wire.parse(said, false, context.temp_allocator)
	return {id, wire.str(v, "stage"), wire.str(v, "answer"), wire.str(v, "reason"), wire.str(v, "ended")}
}

// under_way says whether a turn that was given is still to end. Its session is
// looked at only after that.
under_way :: proc(g: ^Goal, turn: Turn, session: string) -> bool {
	switch turn.stage {
	case "running", "waiting":
		if g.given == {} {
			// A process before this one was at it. Opening the session takes it up,
			// and a judge has its time anew.
			nc.session_about(session)
			g.given, g.judge.began = time.tick_now(), time.to_unix_seconds(time.now())
		}
		return true
	case "":
		return g.given != {} && time.tick_since(g.given) < BEGINS
	}
	return false
}

checked :: proc(g: ^Goal, turn: string) -> bool {
	for c in g.checks {
		if c.turn == turn {
			return true
		}
	}
	return false
}

// later has a step tried again, and gives the goal up when it never succeeds.
later :: proc(g: ^Goal, problem: string) -> Step {
	g.failures += 1
	if g.failures >= TRIES {
		finish(g, .Failed, problem)
		return .Went_On
	}
	g.again = time.tick_add(time.tick_now(), 2 * time.Second)
	return .Later
}

// again takes a step once more that was taken and came to nothing.
again :: proc(g: ^Goal, problem: string, take: proc(g: ^Goal) -> Step) -> Step {
	failures := g.failures + 1
	if failures >= TRIES {
		finish(g, .Failed, problem)
		return .Went_On
	}
	taken := take(g)
	g.failures = max(g.failures, failures)
	return taken
}

// work gives the session the goal's next turn.
work :: proc(g: ^Goal) -> Step {
	if len(g.checks) >= g.turns {
		finish(g, .Spent, "no turn is left")
		return .Went_On
	}
	turn, problem := nc.session_prompt(g.session, next_prompt(g) if len(g.checks) > 0 else first_prompt(g))
	if problem != "" {
		return later(g, fmt.tprintf("turn %d could not start: %s", len(g.checks) + 1, problem))
	}
	sync.guard(&lock)
	g.turn, g.given = kept(g, turn), time.tick_now()
	g.failures, g.again = 0, {}
	save(g)
	return .Idle
}

// conclude keeps what a check said of a turn, and ends the goal when it is met
// or no turn is left.
conclude :: proc(g: ^Goal, turn: string, met: bool, said: string) {
	detail := clipped(said, DETAIL)
	{
		sync.guard(&lock)
		if g.end != .None {
			return
		}
		append(&g.checks, Check{kept(g, turn), met, kept(g, detail)})
		g.judge = {}
		g.failures, g.again = 0, {}
		save(g)
	}
	if met {
		finish(g, .Met, detail)
	} else if len(g.checks) >= g.turns {
		finish(g, .Spent, detail)
	}
}

// finish ends a goal and says so, but for an attempt's.
finish :: proc(g: ^Goal, how: End, detail: string) {
	said: string
	{
		sync.guard(&lock)
		g.keeping = false
		if !end(g, how, detail) || g.parent != "" {
			return
		}
		said = strings.clone(ending(g), context.temp_allocator)
	}
	nc.notice(fmt.tprintf("[goal] %s\n%s", clipped(one_line(g.condition), 200), said))
}

run_check :: proc(g: ^Goal, at: string) -> (met: bool, detail: string) {
	said, code, late := shell(fmt.tprintf("%s\n", g.check), at)
	how := fmt.tprintf("exited %d", code)
	if late {
		how = fmt.tprintf("ran past %d s and was killed", own.settings().check_seconds)
	}
	said = tail(strings.trim_space(said), DETAIL - 100)
	return code == 0 && !late, fmt.tprintf("%s%s%s", how, "\n" if said != "" else "", said)
}

// consult puts a question to a fork of the session: a new one at a turn, or the
// one that is there and never got it.
consult :: proc(g: ^Goal, title, of, prompt: string) -> Step {
	if g.judge.session == "" {
		id, problem := nc.session_begin(title, from = g.session, turn = of, apart = true)
		if problem != "" {
			return later(g, fmt.tprintf("the check could not be asked: %s", problem))
		}
		sync.guard(&lock)
		if g.end != .None {
			return .Went_On
		}
		g.judge = {session = kept(g, id), of = kept(g, of)}
		save(g)
	}
	turn, problem := nc.session_prompt(g.judge.session, prompt, seconds = own.settings().judge_seconds)
	if problem != "" {
		return later(g, fmt.tprintf("the check could not be asked: %s", problem))
	}
	sync.guard(&lock)
	g.judge.turn, g.judge.began = kept(g, turn), time.to_unix_seconds(time.now())
	g.given = time.tick_now()
	save(g)
	return .Idle
}

// answer_of is what the goal's judge or picker came to: completed and its
// answer, or failed and why it has none; "" while it works, and "lost" when it
// was never asked.
answer_of :: proc(g: ^Goal) -> (state, said: string) {
	if g.judge.turn == "" {
		return "lost", ""
	}
	turn := turn_of(g.judge.turn)
	switch turn.stage {
	case "completed":
		return "completed", turn.answer
	case "failed":
		return "failed", fmt.tprintf("failed: %s", turn.reason)
	case "cancelled":
		return "failed", "ran past its time and was stopped" if g.judge.late else "was cancelled"
	}
	if under_way(g, turn, g.judge.session) {
		if time.to_unix_seconds(time.now()) > g.judge.began + i64(own.settings().judge_seconds + GRACE) {
			g.judge.late = true
			nc.session_stop(g.judge.session)
		}
	} else if about, there := about_of(nc.session_about(g.judge.session)); there && about.idle && turn_of(g.judge.turn).stage == "" {
		return "lost", ""
	}
	return "", ""
}

hear_judge :: proc(g: ^Goal) -> Step {
	state, said := answer_of(g)
	switch state {
	case "completed":
		met, detail := verdict(said)
		conclude(g, g.judge.of, met, detail)
		return .Went_On
	case "failed":
		finish(g, .Failed, fmt.tprintf("the judge's turn %s", said))
		return .Went_On
	case "lost":
		return again(g, "the judge's turn did not begin", proc(g: ^Goal) -> Step {
			return consult(g, "", "", fmt.tprintf(JUDGE, g.condition))
		})
	}
	return .Idle
}

// shell runs a command in a folder and answers the end of what it printed,
// output and errors as they came, or its output alone. Past check_seconds all
// that it started is killed.
//
// The command writes to a file: nc.sh takes no more than a megabyte, and ends
// `run` over it. The shell is the leader of a group of its own, which nodecode
// kills when the cell is turned off.
shell :: proc(command, at: string, output_alone := false) -> (said: string, code: int, late: bool) {
	out, errors, mark := fmt.tprintf("%s/out", folder), fmt.tprintf("%s/errors", folder), fmt.tprintf("%s/late", folder)
	for path in ([]string{out, errors, mark}) {
		os.remove(path)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "me=$$\n( i=0; while [ $i -lt %d ]; do sleep 1; i=$((i+1)); done; : >%s; kill -s KILL -- -$me; kill -s KILL $me ) </dev/null >/dev/null 2>&1 &\nwatch=$!\n", own.settings().check_seconds, quoted(mark))
	fmt.sbprintf(&b, "sh -c %s </dev/null >%s 2>%s\ncode=$?\nkill $watch 2>/dev/null\nexit $code\n", quoted(command), quoted(out), quoted(errors) if output_alone else "&1")
	_, code = nc.sh_status(strings.to_string(b), at)
	late = os.exists(mark)
	if code != 0 && output_alone {
		if said = end_of(errors); strings.trim_space(said) != "" {
			return
		}
	}
	return end_of(out), code, late
}

// end_of is a file's last part, at most what any use of it takes.
end_of :: proc(path: string) -> string {
	f, err := os.open(path)
	if err != nil {
		return ""
	}
	defer os.close(f)
	size, _ := os.file_size(f)
	most := i64(16 * 1024)
	if size > most {
		os.seek(f, size - most, io.Seek_From.Start)
	}
	data := make([]byte, int(min(size, most)), context.temp_allocator)
	got := 0
	for got < len(data) {
		n, why := os.read(f, data[got:])
		if n <= 0 || why != nil {
			break
		}
		got += n
	}
	return strings.to_valid_utf8(string(data[:got]), "?", context.temp_allocator)
}

// quoted is a text as one word of the shell's.
quoted :: proc(text: string) -> string {
	inside, _ := strings.replace_all(text, "'", `'\''`, context.temp_allocator)
	return fmt.tprintf("'%s'", inside)
}
