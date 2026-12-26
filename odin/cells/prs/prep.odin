package prs

import "core:encoding/base64"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:programs"
import "nodecode:sys"

// A pull request is prepared on a thread of its own, one at a time: its checks
// may run longer than a command or a tool may take.

GIT_LIMIT :: 5 * time.Minute

// Whether one is being prepared. It is set and cleared under the lock.
preparing: bool
Preparation :: struct {
	repo:   string,
	n:      int,
	report: string,
	// Whoever asked did not wait for the end.
	tell, owed: bool,
}
preparation: Preparation

// prepare begins, or joins one that runs for the same pull request.
prepare :: proc(repo: string, n: int, tell := false) -> (problem: Problem) {
	sync.guard(&lock)
	p := &preparation
	if preparing {
		if p.repo == repo && p.n == n {
			p.tell ||= tell
			return nil
		}
		return fmt.tprintf("%s is being prepared; one at a time", key_of(p.repo, p.n))
	}
	if cell.ending() {
		return "the cell is being turned off"
	}
	drop(p.repo)
	drop(p.report)
	preparation = {repo = kept(repo), n = n, tell = tell}
	sync.atomic_store(&preparing, true)
	if !sys.apart(p, proc(p: ^Preparation) {
		context.allocator = context.temp_allocator
		report, problem := prep(p.repo, p.n)
		if problem != nil {
			report = fmt.tprintf("%s is not prepared: %s", key_of(p.repo, p.n), problem)
		}
		report = hidden(report)
		tell: bool
		{
			sync.guard(&lock)
			p.report = kept(report)
			tell = p.tell && !cell.ending()
		}
		if tell {
			nc.notice(fmt.tprintf("%s\n/prs prep shows the whole of it", line_of(report, 300)))
		}
		sync.atomic_store(&preparing, false)
	}, context) {
		sync.atomic_store(&preparing, false)
		return "the system has no thread to prepare it on"
	}
	return nil
}

last_preparation :: proc() -> string {
	sync.guard(&lock)
	p := preparation
	switch {
	case p.report != "":
		return strings.clone(p.report)
	case p.repo == "":
		return "nothing was prepared yet: /prs prep N [owner/name]"
	}
	return fmt.tprintf("%s is being rebased and checked", key_of(p.repo, p.n))
}

// prepared waits for the report, within what a tool may take.
prepared :: proc(repo: string, n: int) -> (report: string, problem: Problem) {
	{
		sync.guard(&lock)
		p := &preparation
		if p.owed && p.report != "" && p.repo == repo && p.n == n {
			p.owed = false
			return strings.clone(p.report), nil
		}
	}
	prepare(repo, n) or_return
	for _ in 0 ..< 9 * 60 * 10 {
		if !sync.atomic_load(&preparing) {
			sync.guard(&lock)
			return strings.clone(preparation.report), nil
		}
		time.sleep(100 * time.Millisecond)
	}
	sync.guard(&lock)
	preparation.owed = true
	return fmt.tprintf("%s is still being checked. Call prep again in a while for how it went", key_of(repo, n)), nil
}

// prep checks a pull request out in the repository's scratch clone, rebases it
// onto its base and runs the checks there.
prep :: proc(repo: string, n: int) -> (report: string, problem: Problem) {
	s := cell.settings(Settings)
	key := key_of(repo, n)
	pull := pull_at(repo, n) or_return
	dir := fmt.tprintf("%s/clones/%s", nc.data(), repo)
	ensure_clone(repo, dir) or_return
	base := fmt.tprintf("origin/%s", pull.base)
	in_clone(dir, "fetch", "--quiet", "origin", fmt.tprintf("+refs/heads/%s:refs/remotes/%s", pull.base, base), fmt.tprintf("+refs/pull/%d/head:refs/prs/%d", n, n)) or_return
	in_clone(dir, "checkout", "--quiet", "--force", "--detach", fmt.tprintf("refs/prs/%d", n)) or_return
	if _, stopped := in_clone(dir, "-c", "user.name=nodecode-prs", "-c", "user.email=prs@nodecode.invalid", "-c", "commit.gpgsign=false", "rebase", "--quiet", base); stopped != nil {
		conflicts, _ := in_clone(dir, "diff", "--name-only", "--diff-filter=U")
		in_clone(dir, "rebase", "--abort")
		if conflicts = strings.trim_space(conflicts); conflicts == "" {
			return "", stopped
		}
		conflicts, _ = strings.replace_all(conflicts, "\n", ", ")
		return fmt.tprintf("%s does not rebase onto %s: conflicts in %s; %s is at the PR's own head", key, pull.base, conflicts, dir), nil
	}
	in_clone(dir, "branch", "--force", fmt.tprintf("pr-%d", n), "HEAD") or_return
	changed := in_clone(dir, "diff", "--stat", base, "HEAD") or_return
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s rebased onto %s in %s, branch pr-%d\n%s\n", key, pull.base, dir, n, strings.trim_space(changed))
	if len(s.checks) == 0 {
		strings.write_string(&b, "checks: none configured (cells.prs.checks)")
		return strings.to_string(b), nil
	}
	strings.write_string(&b, "checks:")
	for command in s.checks {
		fmt.sbprintf(&b, "\n  %s", checked(dir, command, time.Duration(s.check_minutes) * time.Minute))
	}
	return strings.to_string(b), nil
}

ensure_clone :: proc(repo, dir: string) -> (problem: Problem) {
	if os.is_directory(fmt.tprintf("%s/.git", dir)) {
		// What one that was killed left behind. Only one runs at a time.
		os.remove(fmt.tprintf("%s/.git/index.lock", dir))
		if os.is_directory(fmt.tprintf("%s/.git/rebase-merge", dir)) || os.is_directory(fmt.tprintf("%s/.git/rebase-apply", dir)) {
			in_clone(dir, "rebase", "--abort")
		}
		return nil
	}
	if err := os.make_directory_all(dir); err != nil && !os.is_directory(dir) {
		return fmt.tprintf("%s cannot be made: %v", dir, err)
	}
	in_clone(dir, "init", "--quiet") or_return
	in_clone(dir, "config", "remote.origin.url", fmt.tprintf("%s/%s.git", strings.trim_right(cell.settings(Settings).clones_from, "/"), repo)) or_return
	// Nothing here pushes, and the clone could not if something did.
	in_clone(dir, "config", "remote.origin.pushurl", "prs-never-pushes") or_return
	return nil
}

// in_clone runs git in a scratch clone, where the token signs in.
in_clone :: proc(dir: string, words: ..string) -> (output: string, problem: Problem) {
	return git_in(environment(for_git = true), dir, ..words)
}

// as_person runs git as somebody would in a shell there, with their own ways to
// sign in. It never asks.
as_person :: proc(dir: string, words: ..string) -> (output: string, problem: Problem) {
	return git_in({"GIT_TERMINAL_PROMPT=0", "LC_ALL=C"}, dir, ..words)
}

@(private = "file")
git_in :: proc(environment: []string, dir: string, words: ..string) -> (output: string, problem: Problem) {
	path, found := sys.program_of("git")
	if !found {
		return "", "git is not installed"
	}
	argv := make([dynamic]string)
	append(&argv, path)
	append(&argv, ..words)
	r := programs.run({argv = argv[:], directory = dir, environment = environment, timeout = GIT_LIMIT, cancel = cell.off(), whole = true})
	if why := programs.trouble(r); why != "" || r.exit_code != 0 {
		return r.output, fmt.tprintf("git %s: %s: %s", strings.join(words, " "), why if why != "" else fmt.tprintf("exit %d", r.exit_code), strings.trim_space(cell.clip(r.output, 2000, "")))
	}
	return r.output, nil
}

// checked runs one check, and answers a line that it passed, or that it failed
// and how its output ended.
checked :: proc(dir, command: string, limit: time.Duration) -> string {
	path, found := sys.program_of("sh")
	if !found {
		return fmt.tprintf("FAIL  %s (there is no sh to run it; install Git, which brings one)", command)
	}
	began := time.tick_now()
	r := programs.run({argv = {path, "-c", command}, directory = dir, environment = environment(), timeout = limit, cancel = cell.off(), whole = true})
	took := fmt.tprintf("%.0f s", time.duration_seconds(time.tick_since(began)))
	why := programs.trouble(r)
	if why == "" && r.exit_code == 0 {
		return fmt.tprintf("pass  %s (%s)", command, took)
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "FAIL  %s (%s, %s)", command, why if why != "" else fmt.tprintf("exit %d", r.exit_code), took)
	lines := strings.split_lines(strings.trim_space(r.output))
	for line in lines[max(0, len(lines) - 20):] {
		fmt.sbprintf(&b, "\n      %s", cell.clip(strings.trim_right(line, "\r"), 500, ""))
	}
	return strings.to_string(b)
}

// environment takes the token from this process's, which a stranger's code is not
// to find. git gets it as a header that no command line shows, for the one host.
environment :: proc(for_git := false) -> []string {
	s := cell.settings(Settings)
	token := s.token
	all, _ := os.environ(context.allocator)
	changes := make([dynamic]string)
	for each in all {
		if token != "" && strings.contains(each, token) {
			append(&changes, each[:strings.index_byte(each, '=')])
		}
	}
	if !for_git {
		return changes[:]
	}
	append(&changes, "GIT_TERMINAL_PROMPT=0", "LC_ALL=C")
	host := strings.trim_right(s.clones_from, "/")
	if token != "" && strings.has_prefix(host, "http") {
		login := fmt.tprintf("x-access-token:%s", token)
		append(&changes, "GIT_CONFIG_COUNT=1", fmt.tprintf("GIT_CONFIG_KEY_0=http.%s/.extraheader", host), fmt.tprintf("GIT_CONFIG_VALUE_0=AUTHORIZATION: basic %s", base64.encode(transmute([]byte)login)))
	}
	return changes[:]
}
