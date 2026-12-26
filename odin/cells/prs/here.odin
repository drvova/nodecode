package prs

import "core:fmt"
import "core:net"
import "core:strconv"
import "core:strings"
import "nodecode:cell"
import "nodecode:git"
import "nodecode:nc"
import "nodecode:wire"

// The repository that a session's folder is a clone of, and the pull request of
// the branch that is checked out there.

// folder_repo is owner/name of the folder's remote `origin`, or empty.
folder_repo :: proc(folder: string) -> string {
	if folder == "" {
		return ""
	}
	s := cell.settings(Settings)
	return repo_of(git.line_from({top = folder, cancel = cell.off()}, "config", "--get", "remote.origin.url"), s.api, s.clones_from)
}

// repo_of reads a remote's address. Only one on the host whose API is asked
// counts, for a number there means nothing on another.
repo_of :: proc(url, api, clones_from: string) -> string {
	named :: proc(path: string) -> string {
		repo := strings.trim_suffix(strings.trim(path, "/"), ".git")
		return repo if is_repo(repo) else ""
	}
	from := strings.trim_right(clones_from, "/")
	if from != "" && strings.has_prefix(url, fmt.tprintf("%s/", from)) {
		return named(url[len(from):])
	}
	host, path: string
	if _, scheme, rest := strings.partition(url, "://"); scheme != "" {
		host, _, path = strings.partition(rest, "/")
	} else {
		// git@github.com:owner/name.git
		host, _, path = strings.partition(url, ":")
	}
	host = plain_host(host)
	of_api := plain_host(host_of(api))
	if of_api == "api.github.com" {
		if host != "github.com" && host != "www.github.com" && host != "ssh.github.com" {
			return ""
		}
	} else if host == "" || host != of_api && host != plain_host(host_of(clones_from)) {
		return ""
	}
	return named(path)
}

host_of :: proc(url: string) -> string {
	_, _, rest := strings.partition(url, "://")
	host, _, _ := strings.partition(rest, "/")
	return host
}

// plain_host is a host without who signs in and the port.
plain_host :: proc(text: string) -> string {
	host := text[strings.last_index_byte(text, '@') + 1:]
	host, _, _ = strings.partition(host, ":")
	return strings.to_lower(host)
}

NO_REMOTE :: "this folder has no remote \"origin\" on GitHub; name the repository, owner/name#N"

NO_TARGET :: "%s is no issue or pull request: it is N, or owner/name#N"

// target reads N, #N or owner/name#N.
target :: proc(word: string) -> (repo: string, n: int, ok: bool) {
	number := word
	if at := strings.index_byte(word, '#'); at >= 0 {
		repo, number = word[:at], word[at + 1:]
		if repo != "" && !is_repo(repo) {
			return
		}
	}
	for c in number {
		if c < '0' || c > '9' {
			return
		}
	}
	n, ok = strconv.parse_int(number, 10)
	return repo, n, ok && n > 0
}

// here fills in the repository of the folder where none was given.
here :: proc(given: string) -> (repo: string, problem: Problem) {
	if given != "" {
		return given, nil
	}
	if repo = folder_repo(cell.session().folder); repo == "" {
		return "", NO_REMOTE
	}
	return
}

// branch_of is what is checked out in a folder.
branch_of :: proc(folder: string) -> (branch: string, problem: Problem) {
	branch = git.branch_of({top = folder, cancel = cell.off()})
	return branch, "no branch is checked out here" if branch == "" else nil
}

// pull_of_branch is the open pull request of a branch of a repository.
pull_of_branch :: proc(repo, branch: string) -> (pull: Pull, problem: Problem) {
	owner, _, _ := strings.partition(repo, "/")
	a := asked(fmt.tprintf("/repos/%s/pulls?state=open&head=%s:%s", repo, owner, net.percent_encode(branch))) or_return
	pulls := pulls_of(wire.array(a.value))
	if len(pulls) == 0 {
		return {}, fmt.tprintf("no pull request of the branch %s is open in %s; name its number", branch, repo)
	}
	return pulls[0], nil
}

told_of :: proc(given: string, n: int) -> cell.Answer {
	repo, problem := here(given)
	text: string
	if problem == nil {
		text, _, problem = about(repo, n, {body = 16_000, comments = 40_000})
	}
	return told(cell.clean(text), problem)
}

// Gives an issue or a pull request to the model to work on.
// which: N, or owner/name#N
// note: what else to tell it
// wrong: 5 only the parser -> this folder has no remote "origin"
// wrong: five -> five is no issue or pull request
@(command = "prs take")
take :: proc(which: string, note := "") -> cell.Answer {
	context.allocator = context.temp_allocator
	repo, n, ok := target(which)
	if !ok {
		return cell.wrong(NO_TARGET, which)
	}
	text: string
	is_pull: bool
	problem: Problem
	if repo, problem = here(repo); problem == nil {
		text, is_pull, problem = about(repo, n, {body = 16_000, comments = 40_000})
	}
	if problem != nil {
		return told("", problem)
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "[prs: work on %s %s]\n\nRead it below, look at the code it is about, and do what is right for it.%s", "pull request" if is_pull else "issue", key_of(repo, n), " Its difference is not here: the tool prs has it, with show." if is_pull else "")
	if note != "" {
		fmt.sbprintf(&b, " %s", note)
	}
	fmt.sbprintf(&b, "\n\n%s", cell.fenced(hidden(cell.clean(text)), OTHERS))
	nc.submit(strings.to_string(b))
	return fmt.tprintf("%s is with the model", key_of(repo, n))
}

// Gives the model the open review comments on your own pull request.
// which: N, or owner/name#N; without it that of the branch that is checked out
// wrong: five -> five is no issue or pull request
// wrong: 5 -> this folder has no remote "origin"
@(command = "prs answer")
answer :: proc(which := "") -> cell.Answer {
	context.allocator = context.temp_allocator
	prompt, said, problem := to_answer(which)
	if problem != nil || said != "" {
		return told(said, problem)
	}
	nc.submit(hidden(prompt))
	return "the comments are with the model; it posts nothing, and shows its answers here"
}

@(private = "file")
to_answer :: proc(word: string) -> (prompt, said: string, problem: Problem) {
	folder := cell.session().folder
	repo, n, ok := target(word)
	if word != "" && !ok {
		return "", "", fmt.tprintf(NO_TARGET, word)
	}
	repo = here(repo) or_return
	branch, _ := branch_of(folder)
	if n == 0 {
		if branch == "" {
			return "", "", "no branch is checked out here; name the pull request's number"
		}
		pull := pull_of_branch(repo, branch) or_return
		n = pull.number
	}
	a := asked(fmt.tprintf("/repos/%s/pulls/%d", repo, n)) or_return
	pull, me := pull_of(a.value), login() or_return
	key := key_of(repo, n)
	if pull.author != me {
		return "", "", fmt.tprintf("%s is @%s's and not yours; /prs take %s gives it to the model", key, pull.author, word)
	}
	open, count, left_out := unanswered(repo, n, me) or_return
	if count == 0 {
		return "", fmt.tprintf("nothing on %s waits for an answer of yours", key), nil
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "[prs: answer %d review comment%s on %s]\n\nThey are on my own pull request %q. Check each against the code. Where it is right, change the code. To each of the rest draft a short answer that says why not. Post nothing: show the drafts here at the end, each with its file and line.", count, "" if count == 1 else "s", key, line_of(cell.clean(pull.title), 100))
	if name := head_ref(a.value); branch != name {
		fmt.sbprintf(&b, " Its branch is %s, and here %s is checked out: say so before you change anything.", cell.clean(name), branch if branch != "" else "no branch")
	}
	if left_out != "" {
		fmt.sbprintf(&b, " %s", left_out)
	}
	fmt.sbprintf(&b, "\n\n%s", cell.fenced(open, OTHERS))
	return strings.to_string(b), "", nil
}
