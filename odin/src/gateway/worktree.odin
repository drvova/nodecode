package gateway

import "../history"
import "../sys"
import "../git"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"

// /worktree: the session goes on as a fork of it in a git worktree, a folder
// and a branch of its own, and what it leaves stays as it is.

// worktrees_of is where nodecode makes them, for every repository.
@(private)
worktrees_of :: proc(g: ^Gateway) -> string {
	return fmt.tprintf("%s/odin/worktrees", g.root)
}

@(private)
worktree :: proc(live: ^Live, args: string) -> Answer {
	context.allocator = context.temp_allocator
	verb, _, name := strings.partition(args, " ")
	switch {
	case args == "list":
		return answered(worktrees_text(live))
	case verb == "remove":
		return answered(remove_worktree(live, strings.trim_space(name)))
	}
	if !at_rest(live) {
		return answered(BUSY)
	}
	defer sync.unlock(&live.work)
	said, session, problem := go_apart(live, args)
	return answered(problem if problem != "" else said, session)
}

// go_apart makes the worktree and the session in it. The caller holds the
// session's work.
@(private)
go_apart :: proc(live: ^Live, named: string) -> (said, session, problem: string) {
	g := live.g
	r: git.Repository
	if r, problem = git.repository(live.past.folder); problem != "" {
		return
	}
	// In a bisect nothing is half done, and there it is of use.
	if doing := git.under_way(r); doing != "" && doing != "bisect" {
		return "", "", fmt.tprintf("a %s is under way here: finish it or call it off first", doing)
	}
	title := history.title(live.past)
	branch := named if named != "" else fmt.tprintf("nodecode/%s", git.slug_of(title))
	if problem = git.unfit_branch(r, branch); problem != "" {
		return
	}
	tree: string
	if tree, problem = git.files_now(r); problem != "" {
		return
	}
	brought: []string
	if brought, problem = git.changed(r, r.head, tree); problem != "" {
		return
	}
	name := git.folder_named(fmt.tprintf("%s-%s", repository_name(r), strings.trim_prefix(branch, "nodecode/")))
	path := git.free_folder(worktrees_of(g), name)
	if problem = git.put_worktree(r, path, branch, tree); problem != "" {
		return "", "", fmt.tprintf("no worktree was made: %s", problem)
	}
	folder := strings.trim_right(fmt.tprintf("%s/%s", path, r.prefix), "/")
	if session, problem = session_in(live, folder, branch, title); problem != "" {
		git.undo_worktree(r, path, branch)
		return "", "", problem
	}

	b := strings.builder_make()
	fmt.sbprintf(&b, "in %s on %s", from_own_home(path), branch)
	if len(brought) > 0 {
		fmt.sbprintf(&b, ", with %d uncommitted file%s", len(brought), "" if len(brought) == 1 else "s")
	}
	if left := git.ignored(r); len(left) > 0 {
		fmt.sbprintf(&b, ". Ignored files such as %s stayed behind", strings.join(left[:min(len(left), 2)], " and "))
	}
	if git.has_submodules(r) {
		strings.write_string(&b, ". Its submodules are empty: git submodule update --init fills them")
	}
	return strings.to_string(b), session, ""
}

// session_in forks a session into another folder. One with nothing in it yet
// begins anew there.
@(private)
session_in :: proc(live: ^Live, folder, branch, title: string) -> (id, problem: string) {
	context.allocator = runtime.heap_allocator()
	past: ^history.Session
	if live.past.head == "" {
		past = history.begin(live.g.log, folder)
		past.pick = live.past.pick
		past.unwritten = past.pick != {}
	} else {
		if past, problem = history.fork(live.past); problem != "" {
			return
		}
		past.folder = strings.clone(folder)
		// These store it, so that it is in the list before its first prompt.
		if problem = history.name(past, title); problem != "" {
			return
		}
		if problem = history.leave_word(past, fmt.tprintf("From here on this session works in %s, a git worktree on the branch %s. Paths in %s that were named before are now there; that folder belongs to another session, so leave it alone. Ignored files are not here.", folder, branch, live.past.folder)); problem != "" {
			return
		}
	}
	next: ^Live
	if next, problem = hold(live.g, past); problem != "" {
		return
	}
	defer let_go(next)
	return strings.clone(past.id, context.temp_allocator), ""
}

@(private)
repository_name :: proc(r: git.Repository) -> string {
	first := r.worktrees[0].path if len(r.worktrees) > 0 else r.top
	return strings.trim_suffix(first[strings.last_index_byte(first, '/') + 1:], ".git")
}

@(private)
from_own_home :: proc(path: string) -> string {
	home := sys.own_home()
	return fmt.tprintf("~%s", path[len(home):]) if home != "" && strings.has_prefix(path, fmt.tprintf("%s/", home)) else path
}

// own_worktrees is those nodecode made for the repository a session is in.
@(private)
own_worktrees :: proc(live: ^Live) -> (r: git.Repository, own: []git.Worktree, problem: string) {
	if r, problem = git.repository(live.past.folder); problem != "" {
		return
	}
	found := make([dynamic]git.Worktree)
	root, _ := sys.real_path(worktrees_of(live.g))
	for each in r.worktrees {
		if root != "" && strings.has_prefix(each.path, fmt.tprintf("%s/", root)) && !strings.has_prefix(each.path, fmt.tprintf("%s/forks/", root)) {
			append(&found, each)
		}
	}
	return r, found[:], ""
}

@(private)
folder_name :: proc(w: git.Worktree) -> string {
	return w.path[strings.last_index_byte(w.path, '/') + 1:]
}

@(private)
worktrees_text :: proc(live: ^Live) -> string {
	r, own, problem := own_worktrees(live)
	if problem != "" {
		return problem
	}
	if len(own) == 0 {
		return "no worktree was made here; /worktree BRANCH makes one and goes on in it"
	}
	b := strings.builder_make()
	for w, i in own {
		fmt.sbprintf(&b, "%s%s  %s  ", "\n" if i > 0 else "", folder_name(w), w.branch if w.branch != "" else "on no branch")
		if count, why := git.unsaved(w.path); why != "" {
			strings.write_string(&b, why)
		} else {
			fmt.sbprintf(&b, "%d not committed" if count > 0 else "all committed", ..([]any{count})[:int(count > 0)])
		}
		if count, _ := git.ahead(r, w); count > 0 {
			fmt.sbprintf(&b, ", %d commit%s ahead", count, "" if count == 1 else "s")
		}
	}
	return strings.to_string(b)
}

@(private)
remove_worktree :: proc(live: ^Live, name: string) -> string {
	r, own, problem := own_worktrees(live)
	if problem != "" {
		return problem
	}
	if name == "" {
		return "/worktree remove takes the name of one that /worktree list shows"
	}
	for w in own {
		if folder_name(w) != name && w.branch != name {
			continue
		}
		if works_in(live.g, w.path) {
			return fmt.tprintf("a session is open in %s: leave it and let its turn end first", folder_name(w))
		}
		if count, why := git.unsaved(w.path); why != "" {
			return why
		} else if count > 0 {
			return fmt.tprintf("%s has %d file%s that %s not committed: commit them there, or take them back", folder_name(w), count, "" if count == 1 else "s", "is" if count == 1 else "are")
		}
		kept, why := git.take_away(r, w)
		switch {
		case why != "":
			return why
		case w.branch == "":
			return fmt.tprintf("%s is gone", folder_name(w))
		case kept > 0:
			return fmt.tprintf("%s is gone. Its branch %s stays, with %d commit%s that %s nowhere else", folder_name(w), w.branch, kept, "" if kept == 1 else "s", "is" if kept == 1 else "are")
		}
		return fmt.tprintf("%s and its branch %s are gone", folder_name(w), w.branch)
	}
	return fmt.tprintf("nodecode made no worktree %s here; /worktree list shows them", name)
}

// works_in says whether a session in a folder is looked at or does something.
@(private)
works_in :: proc(g: ^Gateway, path: string) -> bool {
	there := make([dynamic]^Live)
	{
		sync.guard(&g.lock)
		for _, live in g.sessions {
			folder, ok := sys.real_path(live.past.folder)
			if ok && (folder == path || strings.has_prefix(folder, fmt.tprintf("%s/", path))) {
				live.users += 1
				append(&there, live)
			}
		}
	}
	found := false
	for live in there {
		busy := !quiet(live)
		{
			sync.guard(&live.lock)
			found |= busy || len(live.followers) > 0 || len(live.queue) > 0
		}
		sync.guard(&g.lock)
		live.users -= 1
	}
	return found
}
