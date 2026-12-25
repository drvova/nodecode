// prs watches GitHub repositories. Each new head of somebody else's pull request
// gets one turn in a session of its own, which reads it and posts one review, a
// comment with a rank. A session like that can call this cell and nothing else:
// what it reads was written by strangers, and nobody looks on.
package prs

import own "declared:prs"
import "base:runtime"
import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// Every procedure that nodecode calls allocates in its temporary allocator, and
// all below it do as they are told: what is kept is copied with kept().

// Guards what is kept: the listings, what is known of heads, the admissions and
// the preparation. It is held to copy, never across a call of nc or a program.
lock: sync.Mutex
// Whether the admissions could be read. Without them a head could be given a
// second turn, so nothing is watched. It is for the cell's own thread.
watching: bool

on_start :: proc() {
	context.allocator = context.temp_allocator
	load_greens()
	problem := load_admissions()
	if watching = problem == nil; !watching {
		nc.notice(fmt.tprintf("nothing is watched: %s", problem), .Error, key = "watch")
	}
}

every_poll :: proc() {
	context.allocator = context.temp_allocator
	if watching {
		poll()
	}
}

every_end_overdue :: proc() {
	context.allocator = context.temp_allocator
	if watching {
		end_overdue()
	}
}

// on_stop ends the turns that rank too: without the cell nothing holds their
// sessions to judging.
on_stop :: proc() {
	@(static) halted: bool
	thread.create_and_start(proc() {
		context.allocator = context.temp_allocator
		for session in ranking_sessions() {
			nc.session_stop(session)
		}
		sync.atomic_store(&halted, true)
	}, context, self_cleanup = true)
	for _ in 0 ..< 80 {
		if sync.atomic_load(&halted) && !sync.atomic_load(&preparing) && sync.atomic_load(&questions) == 0 {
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
	for at := session; at != ""; {
		about := cell.session(at)
		if about.cell != "" || !about.apart {
			return about.cell
		}
		at = about.parent
	}
	return ""
}

// on_call keeps a pull request's own session to judging: its text may talk the
// model into anything, and this is where that ends.
on_call :: proc(call: cell.Call) -> string {
	context.allocator = context.temp_allocator
	if begun_by(nc.session()) != "prs" {
		return ""
	}
	arguments, _ := wire.parse(call.arguments)
	return unjudging(call.tool, wire.str(arguments, "action"))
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

// on_turn hears that a rank turn ended, so that another may begin.
on_turn :: proc(turn: cell.Turn) {
	context.allocator = context.temp_allocator
	if turn.cell == "prs" {
		settle(turn.session)
		own.again(.green)
	}
}

prs_queue :: proc(call: own.Prs_Queue) -> cell.Answer {
	context.allocator = context.temp_allocator
	repo, _, _, problem := placed(call.repo.? or_else "", 0)
	if repo != "" {
		repo, problem = named(repo)
	}
	said: string
	if problem == nil {
		said, problem = queue({repo} if repo != "" else own.settings().repos)
	}
	return told(said, problem)
}

prs_show :: proc(call: own.Prs_Show) -> cell.Answer {
	context.allocator = context.temp_allocator
	repo, n, _, problem := meant(call.repo.? or_else "", call.number.? or_else 0)
	said: string
	what := JUDGED
	switch file := call.file.? or_else ""; {
	case problem != nil:
	case file != "":
		said, problem = one_file(repo, n, file)
	case begun_by(nc.session()) == "prs":
		said, problem = show(repo, n, TOOL_DIFF)
	case:
		if slice.contains(own.settings().repos, repo) {
			// Its rank and what overlaps it are known there.
			said, problem = show(repo, n, TOOL_DIFF)
			if problem == nil {
				break
			}
		}
		what = OTHERS
		text, is_pull, wrong := about(repo, n, {body = 4_000, comments = 6_000, diff = 18_000})
		if problem == nil || wrong == nil && !is_pull {
			said, problem = text, wrong
		}
	}
	return told(fenced(clean(said), what), problem)
}

prs_rank :: proc(call: own.Prs_Rank) -> cell.Answer {
	context.allocator = context.temp_allocator
	repo, n, head, problem := meant(call.repo.? or_else "", call.number.? or_else 0, certain)
	said: string
	if problem == nil {
		said, problem = rank(repo, n, call, head)
	}
	return told(said, problem)
}

prs_prep :: proc(call: own.Prs_Prep) -> cell.Answer {
	context.allocator = context.temp_allocator
	if by := begun_by(nc.session()); by != "" {
		return cell.wrong("prep runs a stranger's code, so it is the operator's: this session was begun by the cell %s, and nobody looks on", by)
	}
	repo, problem := certain(call.repo.? or_else "")
	said: string
	if problem == nil {
		said, problem = prepared(repo, call.number)
	}
	return told(said, problem)
}

told :: proc(said: string, problem: Problem) -> cell.Answer {
	return cell.answer(hidden(said), hidden(problem.? or_else ""))
}

// placed is what a call names, or in a pull request's own session that one, and
// the head it was given there. Such a session judges the one it is for: what a
// stranger wrote there must not reach what the token reads or writes elsewhere.
placed :: proc(repo: string, n: int) -> (its_repo: string, its_n: int, head: string, problem: Problem) {
	session := nc.session()
	if begun_by(session) != "prs" {
		return repo, n, "", nil
	}
	mine, found := admission_of(session)
	if !found {
		return "", 0, "", "this session is no pull request's any more"
	}
	if repo != "" && repo != mine.repo || n != 0 && n != mine.n {
		return "", 0, "", fmt.tprintf("this session is for %s alone", mine.key)
	}
	return mine.repo, mine.n, mine.sha, nil
}

// meant is the pull request that a call is about.
meant :: proc(given: string, number: int, name := named) -> (repo: string, n: int, head: string, problem: Problem) {
	repo, n, head = placed(given, number) or_return
	repo = name(repo) or_return
	if n == 0 {
		problem = "it needs the number of a pull request"
	}
	return
}

// named is a repository as it was given, or that of the session's folder, or the
// one that is watched.
named :: proc(given: string) -> (repo: string, problem: Problem) {
	if repo = given; repo == "" {
		repo = folder_repo(cell.session().folder)
	}
	if repo == "" {
		repo = only_repo() or_return
	}
	if !is_repo(repo) {
		return "", fmt.tprintf("a repository is owner/name, not %q", repo)
	}
	return
}

// certain is `named` for what writes or runs a stranger's code: it does not guess
// between the folder's repository and one that is watched.
certain :: proc(given: string) -> (repo: string, problem: Problem) {
	repos := own.settings().repos
	if given == "" && len(repos) > 0 {
		its := folder_repo(cell.session().folder)
		if its != "" && (len(repos) > 1 || !strings.equal_fold(repos[0], its)) {
			return "", fmt.tprintf("name the repository, owner/name: %s is this folder's, and watched are %s", its, strings.join(repos, ", "))
		}
	}
	return named(given)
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

command_prs :: proc(args: string) -> cell.Answer {
	context.allocator = context.temp_allocator
	words := strings.fields(args)
	verb := words[0] if len(words) > 0 else ""
	if _, _, is_number := target(verb); is_number && len(words) == 1 {
		return told_of(verb)
	}
	switch verb {
	case "":
		return state()
	case "take":
		return taken(words[1:])
	case "green":
		return greening(words[1:])
	case "answer":
		return answering(words[1] if len(words) > 1 else "")
	case "poll":
		if len(own.settings().repos) == 0 {
			return UNWATCHED
		}
		own.again(.poll)
		return "GitHub is being asked; /prs then shows what there is"
	case "prep":
		if len(words) == 1 {
			return hidden(last_preparation())
		}
		n, is_number := strconv.parse_int(strings.trim_prefix(words[1], "#"), 10)
		if !is_number || n < 1 || len(words) > 3 {
			return "/prs prep N [owner/name]"
		}
		repo, problem := certain(words[2] if len(words) > 2 else "")
		if problem == nil {
			problem = prepare(repo, n, tell = true)
		}
		if problem != nil {
			return cell.Problem{problem.?}
		}
		return fmt.tprintf("%s is being rebased and checked; a notice says when, and /prs prep how it went", key_of(repo, n))
	}
	return "/prs N shows issue or pull request N of this folder's repository, OWNER/REPO#N that of another\n/prs take N [words] gives it to the model to work on\n/prs answer [N] gives it the open review comments on your own pull request\n/prs green [N] has it fix what the checks say until they pass, and pushes; /prs green off ends that\n/prs shows what the watch saw last\n/prs poll asks GitHub now\n/prs prep N [owner/name] rebases one in a scratch clone and runs the checks there\n/prs prep shows how that went"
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
	return cell.clip(cell.one_line(text), most, "…")
}
