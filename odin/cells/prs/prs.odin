// prs watches GitHub repositories. Each new head of somebody else's pull request
// gets one turn in a session of its own, which reads it and posts one review, a
// comment with a rank. A session like that can call this cell and nothing else:
// what it reads was written by strangers, and nobody looks on.
package prs

import own "declared:prs"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:nc"
import "nodecode:wire"

// Every procedure that nodecode calls allocates in its temporary allocator, and
// all below it do as they are told: what is kept is copied with kept().

// Guards what is kept: the listings, what is known of heads, the admissions and
// the preparation. It is held to copy, never across a call of nc or a program.
lock: sync.Mutex
ended: bool
// Somebody wants GitHub asked now.
poked: bool

run :: proc() {
	context.allocator = context.temp_allocator
	if problem := load_admissions(); problem != nil {
		// Without them a head could be given a second turn.
		nc.notice(fmt.tprintf("nothing is watched: %s", problem), .Error, key = "watch")
		return
	}
	next: time.Tick
	for !sync.atomic_load(&ended) {
		free_all(context.temp_allocator)
		if sync.atomic_exchange(&poked, false) || time.tick_diff(next, time.tick_now()) >= 0 {
			poll()
			next = time.tick_add(time.tick_now(), time.Duration(own.settings().poll_seconds) * time.Second)
		}
		end_overdue()
		time.sleep(200 * time.Millisecond)
	}
}

// stop ends the turns that rank too: without the cell nothing holds their
// sessions to judging.
stop :: proc() {
	sync.atomic_store(&ended, true)
	@(static) halted: bool
	thread.create_and_start(proc() {
		context.allocator = context.temp_allocator
		for session in ranking_sessions() {
			nc.session_stop(session)
		}
		sync.atomic_store(&halted, true)
	}, context, self_cleanup = true)
	for _ in 0 ..< 80 {
		if sync.atomic_load(&halted) && !sync.atomic_load(&preparing) {
			return
		}
		time.sleep(50 * time.Millisecond)
	}
}

kept :: proc(text: string) -> string {
	return strings.clone(text, runtime.heap_allocator())
}

drop :: proc(text: string) {
	delete(text, runtime.heap_allocator())
}

// begun_by is the cell that began a session, or the one its fork is of; empty for
// an operator's.
begun_by :: proc(session: string) -> string {
	at := session
	for at != "" {
		about, _ := wire.parse(nc.session_about(at))
		if cell := wire.str(about, "cell"); cell != "" {
			return cell
		}
		if apart, _ := wire.at(about, "apart").(bool); !apart {
			return ""
		}
		at = wire.str(about, "parent")
	}
	return ""
}

// hook_tool keeps a pull request's own session to judging: its text may talk the
// model into anything, and this is where that ends.
hook_tool :: proc(call: string) -> string {
	context.allocator = context.temp_allocator
	if begun_by(nc.session()) != "prs" {
		return ""
	}
	said, _ := wire.parse(call)
	arguments, _ := wire.parse(wire.str(said, "arguments"))
	return unjudging(wire.str(said, "tool"), wire.str(arguments, "action"))
}

// unjudging is why a call has no place in a pull request's session.
unjudging :: proc(tool, action: string) -> string {
	if tool == "prs" {
		switch action {
		case "show", "queue", "rank":
			return ""
		}
	}
	return "a pull request's session only judges: it may call prs with show, queue or rank, and nothing else"
}

// hook_turn hears that a rank turn ended, so that another may begin.
hook_turn :: proc(turn: string) -> string {
	context.allocator = context.temp_allocator
	about, _ := wire.parse(turn)
	if wire.str(about, "cell") == "prs" {
		settle(wire.str(about, "session"))
	}
	return ""
}

tool_prs :: proc(call: own.Prs_Call) -> string {
	context.allocator = context.temp_allocator
	said, problem := answered(call)
	return hidden(fmt.tprintf("ERROR: %s", problem) if problem != nil else said)
}

answered :: proc(call: own.Prs_Call) -> (said: string, problem: Problem) {
	session := nc.session()
	by := begun_by(session)
	repo := call.repo.? or_else ""
	n := call.number.? or_else 0
	if by == "prs" {
		// It judges the one it is for: what a stranger wrote there must not reach
		// what the token reads or writes elsewhere.
		mine, found := admission_of(session)
		if !found {
			return "", "this session is no pull request's any more"
		}
		if repo != "" && repo != mine.repo || n != 0 && n != mine.n {
			return "", fmt.tprintf("this session is for %s alone", mine.key)
		}
		repo, n = mine.repo, mine.n
		if call.action == "rank" {
			return rank(repo, n, call, mine.sha)
		}
	}
	if repo == "" && call.action == "queue" {
		return queue(own.settings().repos)
	}
	if repo == "" {
		repo = only_repo() or_return
	}
	if !is_repo(repo) {
		return "", fmt.tprintf("a repository is owner/name, not %q", repo)
	}
	if call.action == "queue" {
		return queue({repo})
	}
	if n == 0 {
		return "", fmt.tprintf("%s needs the number of a pull request", call.action)
	}
	switch call.action {
	case "show":
		dossier := show(repo, n, TOOL_DIFF) or_return
		return fenced(dossier), nil
	case "rank":
		return rank(repo, n, call)
	}
	if by != "" {
		return "", fmt.tprintf("prep runs a stranger's code, so it is the operator's: this session was begun by the cell %s, and nobody looks on", by)
	}
	return prepared(repo, n)
}

// only_repo is the one that is watched, for who names none.
only_repo :: proc() -> (repo: string, problem: Problem) {
	repos := own.settings().repos
	if len(repos) == 1 {
		return repos[0], nil
	}
	return "", fmt.tprintf("name the repository, owner/name%s", fmt.tprintf(": watched are %s", strings.join(repos, ", ")) if len(repos) > 0 else "")
}

is_repo :: proc(repo: string) -> bool {
	owner, slash, name := strings.partition(repo, "/")
	for part in ([]string{owner, name}) {
		if part == "" || part == "." || part == ".." {
			return false
		}
		for c in part {
			switch c {
			case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '_', '.', '-':
			case:
				return false
			}
		}
	}
	return slash != ""
}

key_of :: proc(repo: string, n: int) -> string {
	return fmt.tprintf("%s#%d", repo, n)
}

// hidden is a text without the token, whoever brought it in.
hidden :: proc(text: string) -> string {
	token := own.settings().token.? or_else ""
	if token == "" {
		return text
	}
	clean, _ := strings.replace_all(text, token, "[redacted]")
	return clean
}

command_prs :: proc(args: string) -> string {
	context.allocator = context.temp_allocator
	words := strings.fields(args)
	verb := words[0] if len(words) > 0 else ""
	switch verb {
	case "":
		return state()
	case "poll":
		if len(own.settings().repos) == 0 {
			return UNWATCHED
		}
		sync.atomic_store(&poked, true)
		return "GitHub is being asked; /prs then shows what there is"
	case "prep":
		if len(words) == 1 {
			return hidden(last_preparation())
		}
		n, is_number := strconv.parse_int(strings.trim_prefix(words[1], "#"), 10)
		repo := words[2] if len(words) > 2 else ""
		problem: Problem
		if repo == "" {
			repo, problem = only_repo()
		}
		switch {
		case !is_number || n < 1 || len(words) > 3:
			return "/prs prep N [owner/name]"
		case problem != nil:
			return problem.?
		case !is_repo(repo):
			return fmt.tprintf("a repository is owner/name, not %q", repo)
		}
		if problem = prepare(repo, n, tell = true); problem != nil {
			return problem.?
		}
		return fmt.tprintf("%s is being rebased and checked; a notice says when, and /prs prep how it went", key_of(repo, n))
	}
	return "/prs shows what the watch saw last\n/prs poll asks GitHub now\n/prs prep N [owner/name] rebases one in a scratch clone and runs the checks there\n/prs prep shows how that went"
}

UNWATCHED :: "no repository is watched: name one in cells.prs.repos of config.jsonc"

// state is what the watch saw last. It asks nobody.
state :: proc() -> string {
	repos := own.settings().repos
	if len(repos) == 0 {
		return UNWATCHED
	}
	b := strings.builder_make()
	sync.guard(&lock)
	for repo, i in repos {
		seen := listings[repo]
		fmt.sbprintf(&b, "%s%s: ", "\n" if i > 0 else "", repo)
		if !seen.listed {
			fmt.sbprintf(&b, "nothing listed yet%s", ", its last poll failed" if seen.problem != "" else "")
			continue
		}
		fmt.sbprintf(&b, "%d open%s", len(seen.pulls), ", as of the last poll that did not fail" if seen.problem != "" else "")
		for pull in seen.pulls {
			key := key_of(repo, pull.number)
			mark := marks[key].mark
			standing := "unranked"
			switch {
			case pull.draft:
				standing = "draft"
			case admissions[key].open:
				standing = fmt.tprintf("being ranked in %s", admissions[key].session)
			case mark.sha == pull.head:
				standing = mark.rank
			case mark.sha != "":
				standing = fmt.tprintf("%s, pushed since", mark.rank)
			}
			fmt.sbprintf(&b, "\n#%d  %s  @%s  %s", pull.number, standing, pull.author, line_of(pull.title, 70))
		}
	}
	return strings.to_string(b)
}

// line_of is a text as one line of at most so many bytes.
line_of :: proc(text: string, most: int) -> string {
	line := strings.join(strings.fields(text), " ")
	return line if len(line) <= most else fmt.tprintf("%s…", cut(line, most))
}

// cut is the head of a text, whole characters.
cut :: proc(text: string, most: int) -> string {
	if len(text) <= most {
		return text
	}
	at := most
	for at > 0 && text[at] & 0xc0 == 0x80 {
		at -= 1
	}
	return text[:at]
}
