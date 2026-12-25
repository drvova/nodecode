package prs

import "core:fmt"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// An issue or a pull request as a text, for a person or for the model.

MOST_COMMENTS :: 100

// head_ref is the name of a pull request's branch.
head_ref :: proc(pull: wire.Value) -> string {
	return wire.str(pull, "head", "ref")
}

// asked reads one path, without a token too where the repository is public, and
// says what the usual refusals mean.
asked :: proc(path: string) -> (a: Answer, problem: Problem) {
	if a, problem = api("GET", path); problem != nil {
		problem = meaning(a, problem.?)
	}
	return
}

meaning :: proc(a: Answer, said: string) -> string {
	switch {
	case a.status == 401 || a.status == 404:
		return "not found, or your token may not see it"
	case (a.status == 403 || a.status == 429) && a.limited_until != "":
		return fmt.tprintf("GitHub takes no more requests until %s", a.limited_until)
	}
	return said
}

// limited_until is when a spent limit is over, or empty.
limited_until :: proc(r: nc.Response) -> string {
	if r.status != 403 && r.status != 429 {
		return ""
	}
	at: i64
	if after, is_number := strconv.parse_i64(nc.header(r, "retry-after"), 10); is_number {
		at = time.to_unix_seconds(time.now()) + after
	} else if nc.header(r, "x-ratelimit-remaining") == "0" {
		at, _ = strconv.parse_i64(nc.header(r, "x-ratelimit-reset"), 10)
	}
	if at == 0 {
		return ""
	}
	hour, minute, _ := time.clock_from_time(time.unix(at, 0))
	return fmt.tprintf("%02d:%02d UTC", hour, minute)
}

// Room is how many bytes each part may take. A diff is asked for only if it has some.
Room :: struct {
	body, comments, diff: int,
}

Comment :: struct {
	at, text: string,
}

// about tells of an issue or a pull request what one would read on its page.
about :: proc(repo: string, n: int, room: Room) -> (text: string, is_pull: bool, problem: Problem) {
	path := fmt.tprintf("/repos/%s/issues/%d", repo, n)
	issue := (asked(path) or_return).value
	is_pull = wire.at(issue, "pull_request") != nil
	head := pull_of(issue)
	all := make([dynamic]Comment)
	total := wire.integer(issue, "comments")
	// This list goes from the oldest on, so the newest are on its last two pages.
	last := (total + MOST_COMMENTS - 1) / MOST_COMMENTS
	for page in max(last - 1, 1) ..= last {
		a := asked(fmt.tprintf("%s/comments?per_page=%d&page=%d", path, MOST_COMMENTS, page)) or_return
		for each in wire.array(a.value) {
			append(&all, Comment{wire.str(each, "created_at"), fmt.tprintf("%s, %s ago:\n%s", who(each), age(wire.str(each, "created_at")), wire.str(each, "body"))})
		}
	}

	b := strings.builder_make()
	fmt.sbprintf(&b, "%s %s: %s\n", "pull request" if is_pull else "issue", key_of(repo, n), line_of(head.title, 300))
	state := head.state
	if is_pull {
		pull := (asked(fmt.tprintf("/repos/%s/pulls/%d", repo, n)) or_return).value
		p := pull_of(pull)
		if wire.at(pull, "merged").(bool) or_else false {
			state = "merged"
		} else if p.draft {
			state = "draft"
		}
		checks: string
		if found, wrong := checks_of(repo, p.head); wrong != nil {
			checks = fmt.tprintf("not known (%s)", wrong)
		} else {
			checks = summed(found)
		}
		fmt.sbprintf(&b, "%s, by %s, opened %s ago\nbranch %s onto %s at %s; +%d -%d\nchecks: %s\n", state, who(pull), age(p.created), p.label, p.base, short(p.head), p.added, p.removed, checks)
		total += wire.integer(pull, "review_comments")
		on_lines := asked(fmt.tprintf("/repos/%s/pulls/%d/comments?sort=created&direction=desc&per_page=%d", repo, n, MOST_COMMENTS)) or_return
		for each in wire.array(on_lines.value) {
			append(&all, Comment{wire.str(each, "created_at"), fmt.tprintf("%s, %s ago, on %s:\n%s", who(each), age(wire.str(each, "created_at")), place_of(each), wire.str(each, "body"))})
		}
		reviews := asked(fmt.tprintf("/repos/%s/pulls/%d/reviews?per_page=%d", repo, n, MOST_COMMENTS)) or_return
		for each in wire.array(reviews.value) {
			if said := strings.trim_space(wire.str(each, "body")); said != "" {
				total += 1
				append(&all, Comment{wire.str(each, "submitted_at"), fmt.tprintf("%s, %s ago, a review (%s):\n%s", who(each), age(wire.str(each, "submitted_at")), verdict_of(wire.str(each, "state")), said)})
			}
		}
	} else {
		fmt.sbprintf(&b, "%s, by %s, opened %s ago\n", state, who(issue), age(head.created))
	}
	fmt.sbprintf(&b, "labels: %s\n", strings.join(head.labels, ", ") if len(head.labels) > 0 else "none")
	body := strings.trim_space(head.body)
	fmt.sbprintf(&b, "\n%s\n", part(body, room.body) if body != "" else "(no text)")
	if len(all) > 0 {
		fmt.sbprintf(&b, "\n--- comments, the newest first ---\n%s\n", newest(all[:], total, room.comments))
	}
	if is_pull && room.diff > 0 {
		files := files_of(repo, n) or_return
		fmt.sbprintf(&b, "\n--- diff ---%s", diff_of(files, room.diff))
	}
	return strings.trim_right(strings.to_string(b), "\n"), is_pull, nil
}

// newest is as many comments as there is room for, and what was left out.
newest :: proc(all: []Comment, total, room: int) -> string {
	slice.stable_sort_by(all, proc(a, b: Comment) -> bool {return a.at > b.at})
	b := strings.builder_make()
	shown := 0
	for each in all[:min(len(all), MOST_COMMENTS)] {
		// A long one is cut, so that it does not hide those before it.
		text := part(strings.trim_space(each.text), room / 4)
		if strings.builder_len(b) + len(text) > room {
			break
		}
		fmt.sbprintf(&b, "%s%s", "\n\n" if shown > 0 else "", text)
		shown += 1
	}
	if left := total - shown; left > 0 {
		fmt.sbprintf(&b, "\n\n[%d older comment%s left out]", left, " is" if left == 1 else "s are")
	}
	return strings.to_string(b)
}

part :: proc(text: string, most: int) -> string {
	shown := cell.clip(text, most, "")
	return fmt.tprintf("%s\n[%d bytes are left out]", shown, len(text) - len(shown)) if len(shown) < len(text) else text
}

// who names an author, and says which are programs.
who :: proc(v: wire.Value) -> string {
	login := wire.str(v, "user", "login")
	is_bot := wire.str(v, "user", "type") == "Bot" || strings.has_suffix(login, "[bot]")
	return fmt.tprintf("@%s%s", login if login != "" else "ghost", " (a bot)" if is_bot else "")
}

place_of :: proc(v: wire.Value) -> string {
	for key in ([]string{"line", "original_line"}) {
		if line, found := wire.integer(v, key); found {
			return fmt.tprintf("%s:%d%s", wire.str(v, "path"), line, "" if key == "line" else ", since changed")
		}
	}
	return wire.str(v, "path")
}

verdict_of :: proc(state: string) -> string {
	switch state {
	case "APPROVED":
		return "approves"
	case "CHANGES_REQUESTED":
		return "asks for changes"
	}
	return "comments"
}

diff_of :: proc(files: []File, most: int) -> string {
	b := strings.builder_make()
	left := make([dynamic]string)
	for file in files {
		text := patch_of(file)
		if strings.builder_len(b) + len(text) <= most {
			strings.write_string(&b, text)
		} else {
			append(&left, file.name)
		}
	}
	if len(left) > 0 {
		fmt.sbprintf(&b, "\n[left out for their size, and to be had one at a time as `file`: %s]", part(strings.join(left[:], ", "), 2000))
	}
	return strings.to_string(b)
}

patch_of :: proc(file: File) -> string {
	return fmt.tprintf("\n=== %s (%s +%d -%d)\n%s", file.name, file.status, file.added, file.removed, file.patch if file.patch != "" else "(no patch: binary, or too large for the API)")
}

// one_file is the difference of one file of a pull request.
one_file :: proc(repo: string, n: int, name: string) -> (text: string, problem: Problem) {
	files := files_of(repo, n) or_return
	for file in files {
		if file.name == name {
			return part(patch_of(file), 29_000), nil
		}
	}
	return "", fmt.tprintf("%s changes no file %q; it changes:\n%s", key_of(repo, n), name, part(names_in(files), 2000))
}

// unanswered are the remarks on a person's own pull request that nobody marked as
// resolved and that came after their own last word in the same place.
unanswered :: proc(repo: string, n: int, me: string) -> (text: string, count: int, left_out: string, problem: Problem) {
	owner, _, name := strings.partition(repo, "/")
	QUERY :: `query($owner:String!,$name:String!,$n:Int!){repository(owner:$owner,name:$name){pullRequest(number:$n){reviews(last:50){nodes{author{login __typename} body state createdAt}} comments(last:50){nodes{author{login} createdAt}} reviewThreads(last:100){totalCount nodes{isResolved path line originalLine comments(last:50){nodes{author{login __typename} body createdAt diffHunk}}}}}}}`
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "query", QUERY)
	fmt.sbprintf(&b, `,"variables":{{"owner":%s,"name":%s,"n":%d}}}}`, cell.quoted(owner), cell.quoted(name), n)
	a, wrong := api("POST", graphql(), strings.to_string(b))
	if wrong != nil {
		return "", 0, "", meaning(a, wrong.?)
	}
	pull := wire.at(a.value, "data", "repository", "pullRequest")
	if !wire.is_object(pull) {
		said := wire.array(a.value, "errors")
		return "", 0, "", fmt.tprintf("GitHub did not say what was reviewed: %s", wire.str(said[0], "message") if len(said) > 0 else "it gave no reason")
	}
	found := remarks(pull, me)
	if count = len(found); count == 0 {
		return
	}
	threads := wire.integer(pull, "reviewThreads", "totalCount")
	if threads > MOST_COMMENTS {
		left_out = fmt.tprintf("Of %d threads only the last %d were looked at.", threads, MOST_COMMENTS)
	}
	return newest(found, count, 60_000), min(count, MOST_COMMENTS), left_out, nil
}

// remarks reads the answer of that query. A thread that is over or that ends with
// the person's own word has none.
remarks :: proc(pull: wire.Value, me: string) -> []Comment {
	by :: proc(v: wire.Value) -> string {
		login := wire.str(v, "author", "login")
		return fmt.tprintf("@%s%s", login if login != "" else "ghost", " (a bot)" if wire.str(v, "author", "__typename") == "Bot" else "")
	}
	all := make([dynamic]Comment)
	mine := ""
	for thread in wire.array(pull, "reviewThreads", "nodes") {
		comments := wire.array(thread, "comments", "nodes")
		since := 0
		for each, i in comments {
			if wire.str(each, "author", "login") == me {
				since = i + 1
				mine = max(mine, wire.str(each, "createdAt"))
			}
		}
		if (wire.at(thread, "isResolved").(bool) or_else false) || since == len(comments) {
			continue
		}
		b := strings.builder_make()
		line, now := wire.integer(thread, "line")
		if !now {
			line = wire.integer(thread, "originalLine")
		}
		fmt.sbprintf(&b, "on %s:%d%s\n", wire.str(thread, "path"), line, "" if now else ", since changed")
		hunk := strings.split_lines(wire.str(comments[0], "diffHunk"))
		for each in hunk[max(len(hunk) - 6, 0):] {
			fmt.sbprintf(&b, "    %s\n", each)
		}
		for each in comments[since:] {
			fmt.sbprintf(&b, "%s: %s\n", by(each), strings.trim_space(wire.str(each, "body")))
		}
		append(&all, Comment{wire.str(comments[len(comments) - 1], "createdAt"), strings.to_string(b)})
	}
	for each in wire.array(pull, "comments", "nodes") {
		if wire.str(each, "author", "login") == me {
			mine = max(mine, wire.str(each, "createdAt"))
		}
	}
	for review in wire.array(pull, "reviews", "nodes") {
		body, at := strings.trim_space(wire.str(review, "body")), wire.str(review, "createdAt")
		if body != "" && at > mine && wire.str(review, "author", "login") != me {
			append(&all, Comment{at, fmt.tprintf("on the whole (%s)\n%s: %s", verdict_of(wire.str(review, "state")), by(review), body)})
		}
	}
	return all[:]
}

// clean is others' text without what steers a terminal or hides in one.
clean :: proc(text: string) -> string {
	b := strings.builder_make()
	for r in strings.to_valid_utf8(text, "?") {
		switch r {
		case '\n', '\t':
		case 0 ..< 0x20, 0x7f ..< 0xa0, 0x200b ..= 0x200f, 0x2028 ..= 0x202e, 0x2060 ..= 0x206f, 0xfeff, 0xe0000 ..= 0xe007f:
			continue
		}
		strings.write_rune(&b, r)
	}
	return strings.to_string(b)
}

Check :: struct {
	name, conclusion: string,
	// Of the job that ran it, whose log can be had. 0 for a check of another kind.
	job:              int,
	done, failed:     bool,
	// It ended for a reason that is not the code's.
	lost:             bool,
}

// checks_of are the check runs and the statuses of a commit.
checks_of :: proc(repo, sha: string) -> (checks: []Check, problem: Problem) {
	all := make([dynamic]Check)
	for next := fmt.tprintf("/repos/%s/commits/%s/check-runs?per_page=100", repo, sha); next != ""; {
		a := asked(next) or_return
		for run in wire.array(a.value, "check_runs") {
			c := Check{name = wire.str(run, "name"), conclusion = wire.str(run, "conclusion"), done = wire.str(run, "status") == "completed"}
			if wire.str(run, "app", "slug") == "github-actions" {
				c.job = wire.integer(run, "id")
			}
			switch c.conclusion {
			case "failure", "timed_out":
				c.failed = true
			case "cancelled", "action_required", "startup_failure", "stale":
				c.lost = true
			}
			append(&all, c)
		}
		next = a.next
	}
	a := asked(fmt.tprintf("/repos/%s/commits/%s/status?per_page=100", repo, sha)) or_return
	for each in wire.array(a.value, "statuses") {
		state := wire.str(each, "state")
		append(&all, Check{name = wire.str(each, "context"), conclusion = state, done = state != "pending", failed = state == "failure", lost = state == "error"})
	}
	return all[:], nil
}

// summed is how checks went, in a line that names what did not pass.
summed :: proc(checks: []Check) -> string {
	if len(checks) == 0 {
		return "none"
	}
	passed, pending := 0, 0
	bad := make([dynamic]string)
	for c in checks {
		switch {
		case !c.done:
			pending += 1
		case c.failed || c.lost:
			append(&bad, c.name)
		case:
			passed += 1
		}
	}
	return fmt.tprintf("%d passed, %d failed%s, %d pending", passed, len(bad), fmt.tprintf(" (%s)", strings.join(bad[:], ", ")) if len(bad) > 0 else "", pending)
}
