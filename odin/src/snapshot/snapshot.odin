// snapshot keeps what a session's folder held before and after each turn, so
// that undo can put files back. The copies are trees in a git repository of
// nodecode's own; the folder's own repository, if any, is never touched.
package snapshot

import "../programs"
import "../sys"
import "../git"
import "base:runtime"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// A walk past either bound is not begun: it would copy a disk onto the home's.
MAX_PATHS :: 200_000
MAX_BYTES :: 2 * 1024 * 1024 * 1024

@(private)
GIT_TIMEOUT :: 60 * time.Second
@(private)
LISTING_LIMIT :: 16 * 1024 * 1024

// Bytes as they are on disk, whatever the folder's own .gitattributes say.
// This file outranks every other.
@(private)
ATTRIBUTES :: "* -text -eol -ident -filter -working-tree-encoding\n"

Folder :: struct {
	path, dir: string,
	// Set by another thread to give up on git.
	cancel:    ^bool,
	// When to give up on it at the latest, if set.
	until:     time.Tick,
}

// open readies the copies of a folder. A folder that is no one project, such as
// a home or /tmp, has none, and problem says so.
open :: proc(home_root, path: string, cancel: ^bool) -> (f: Folder, problem: string) {
	whole := real(path)
	if whole == "" {
		return {}, fmt.aprintf("%s is not there", path)
	}
	if !is_project(whole) {
		return {}, fmt.aprintf("%s is not one project's folder", whole)
	}
	digest := hash.hash_string(.SHA256, whole, context.temp_allocator)
	f = {path = whole, cancel = cancel}
	f.dir = fmt.aprintf("%s/odin/snapshots/%s", home_root, string(hex.encode(digest[:16], context.temp_allocator)))
	if os.exists(fmt.tprintf("%s/info/attributes", f.dir)) {
		return f, ""
	}
	if err := sys.make_folders(f.dir, {.Read_User, .Write_User, .Execute_User}); err != nil {
		return {}, fmt.aprintf("%s cannot be made: %v", f.dir, err)
	}
	if said, ok := ran(f, {}, "init", "-q"); !ok {
		return {}, fmt.aprintf("git init failed: %s", said)
	}
	sys.make_folders(fmt.tprintf("%s/info", f.dir))
	if err := os.write_entire_file(fmt.tprintf("%s/info/attributes", f.dir), ATTRIBUTES); err != nil {
		return {}, fmt.aprintf("%s cannot be written: %v", f.dir, err)
	}
	return f, ""
}

@(private)
real :: proc(path: string) -> string {
	whole, _ := sys.real_path(path)
	return strings.clone(whole)
}

@(private)
is_project :: proc(whole: string) -> bool {
	for shared in sys.shared_folders() {
		if shared != "" && whole == real(shared) {
			return false
		}
	}
	// Nor nodecode's own folder, whose log must not be rolled back by an undo it
	// records, nor any folder that holds it.
	home := real(sys.own_home())
	own := fmt.tprintf("%s/.nodecode", home)
	if _, trees, inside := strings.partition(whole, "/odin/worktrees/"); trees != "" && inside != "" && within(whole, own) {
		// A person's repository, which stands there at their word.
		return true
	}
	return !within(own, whole) && !within(whole, own)
}

// within says whether path is folder or inside it.
@(private)
within :: proc(path, folder: string) -> bool {
	return path == folder || strings.has_prefix(path, folder) && (folder[len(folder) - 1] == '/' || path[len(folder)] == '/')
}

@(private)
Call :: struct {
	index: string,
	input: string,
	// Merged with stdout when false, so a failure can be quoted.
	parsed: bool,
}

// ran is what git answers, on the folder's copies alone: no setting of the person's, the
// machine's or the calling environment's takes part.
@(private)
ran :: proc(f: Folder, call: Call, args: ..string) -> (output: string, ok: bool) {
	r := run_git(f, call, ..args)
	return r.output, r.ending == .Exited && r.exit_code == 0
}

@(private)
run_git :: proc(f: Folder, call: Call, args: ..string) -> programs.Result {
	argv := make([dynamic]string, context.temp_allocator)
	index := fmt.tprintf("GIT_INDEX_FILE=%s/%s", f.dir, call.index if call.index != "" else "index")
	environment := []string {
		"GIT_OBJECT_DIRECTORY", "GIT_ALTERNATE_OBJECT_DIRECTORIES", "GIT_NAMESPACE", "GIT_CONFIG_PARAMETERS", "GIT_CONFIG_COUNT",
		"GIT_CONFIG_NOSYSTEM=1", "GIT_CONFIG_GLOBAL=/dev/null", "GIT_TERMINAL_PROMPT=0", "LC_ALL=C", index,
	}
	append(&argv, "git", "-c", "core.fsmonitor=", "-c", "advice.addEmbeddedRepo=false", fmt.tprintf("--git-dir=%s", f.dir), fmt.tprintf("--work-tree=%s", f.path))
	append(&argv, ..args)
	timeout := GIT_TIMEOUT
	if f.until != {} {
		// None at all would be without an end.
		timeout = clamp(time.tick_diff(time.tick_now(), f.until), time.Millisecond, GIT_TIMEOUT)
	}
	return programs.run({argv = argv[:], environment = environment, directory = f.path, timeout = timeout, cancel = f.cancel, stdout_only = call.parsed, input = call.input, limit = LISTING_LIMIT})
}

// held waits for the folder's turn: its sessions share one index, so that a new
// session's first walk reads only what changed. The lock goes with its process.
@(private)
held :: proc(f: Folder) -> (lock: Lock, problem: string) {
	started := time.tick_now()
	for !claimed(f.dir) {
		if stopped(f) || time.tick_since(started) > GIT_TIMEOUT {
			return {}, "another session is still copying the folder"
		}
		time.sleep(10 * time.Millisecond)
	}
	if lock.file, problem = file_lock(f, started); problem != "" {
		unclaim(f.dir)
		return
	}
	return {f.dir, lock.file}, ""
}

@(private)
Lock :: struct {
	dir:  string,
	file: sys.FD,
}

@(private)
release :: proc(lock: Lock) {
	sys.close(lock.file)
	unclaim(lock.dir)
}

// The folders this process has locked. A file's lock belongs to the process,
// so it keeps other processes out and not this one's other sessions.
@(private)
mine: [dynamic]string
@(private)
mine_lock: sync.Mutex

@(private)
claimed :: proc(dir: string) -> bool {
	sync.guard(&mine_lock)
	if slice.contains(mine[:], dir) {
		return false
	}
	context.allocator = runtime.heap_allocator()
	append(&mine, dir)
	return true
}

@(private)
unclaim :: proc(dir: string) {
	sync.guard(&mine_lock)
	at, _ := slice.linear_search(mine[:], dir)
	unordered_remove(&mine, at)
}

@(private)
stopped :: proc(f: Folder) -> bool {
	return f.cancel != nil && sync.atomic_load(f.cancel)
}

@(private)
file_lock :: proc(f: Folder, started: time.Tick) -> (lock: sys.FD, problem: string) {
	lock = sys.open_lock(fmt.tprintf("%s/nodecode.lock", f.dir))
	if lock == sys.NONE {
		return sys.NONE, fmt.aprintf("%s cannot be locked: %s", f.dir, sys.failure())
	}
	for {
		if _, ok := sys.lock(lock); ok {
			// Whoever left git's own lock is gone.
			os.remove(fmt.tprintf("%s/index.lock", f.dir))
			return lock, ""
		}
		if stopped(f) || time.tick_since(started) > GIT_TIMEOUT {
			sys.close(lock)
			return sys.NONE, "another session is still copying the folder"
		}
		time.sleep(10 * time.Millisecond)
	}
}

// capture copies the folder as it is now and names the copy so that it stays.
// Files that .gitignore leaves out are not in it.
capture :: proc(f: Folder, name: string) -> (tree, problem: string) {
	lock: Lock
	if lock, problem = held(f); problem != "" {
		return
	}
	defer release(lock)
	if tree, problem = staged(f); problem != "" {
		return
	}
	if said, ok := ran(f, {}, "update-ref", fmt.tprintf("refs/nodecode/%s", name), tree); !ok {
		return "", fmt.aprintf("git update-ref failed: %s", said)
	}
	return tree, ""
}

@(private)
staged :: proc(f: Folder) -> (tree, problem: string) {
	listing := run_git(f, {parsed = true}, "ls-files", "-z", "--others", "--modified", "--exclude-standard")
	if listing.ending == .Output_Limit {
		return "", fmt.aprintf("%s has too many files to copy", f.path)
	}
	if listing.ending != .Exited || listing.exit_code != 0 {
		return "", fmt.aprintf("git cannot list %s (%v, exit %d)", f.path, listing.ending, listing.exit_code)
	}
	paths, bytes := 0, i64(0)
	rest := listing.output
	for path in strings.split_iterator(&rest, "\x00") {
		if path == "" {
			continue
		}
		paths += 1
		if info, err := os.lstat(fmt.tprintf("%s/%s", f.path, path), context.temp_allocator); err == nil {
			bytes += info.size
		}
		if paths > MAX_PATHS || bytes > MAX_BYTES {
			return "", fmt.aprintf("%s has too much to copy: over %d files or %d GB", f.path, MAX_PATHS, MAX_BYTES >> 30)
		}
	}
	if paths > 0 {
		// Exit 1 is a path that could not be read, with the others staged.
		r := run_git(f, {}, "add", "-A", "--ignore-errors")
		if r.ending != .Exited || r.exit_code > 1 {
			return "", fmt.aprintf("git cannot copy %s (%v): %s", f.path, r.ending, strings.trim_space(r.output))
		}
	}
	said, ok := ran(f, {}, "write-tree")
	if !ok {
		return "", fmt.aprintf("git write-tree failed: %s", said)
	}
	return strings.trim_space(said), ""
}

// changes is which files two copies have otherwise. A status is A for one that
// only the second has, D for one that only the first has.
changes :: proc(f: Folder, from, to: string) -> (found: []git.Difference, problem: string) {
	said, ok := ran(f, {parsed = true}, "diff-tree", "-r", "-z", "--raw", "--no-abbrev", "--no-renames", from, to)
	if !ok {
		return nil, "git cannot compare the copies"
	}
	out := make([dynamic]git.Difference)
	rest := said
	for d in git.read_raw(&rest) {
		// A repository inside the folder is its own keeper; only its commit is noted here.
		if !d.module {
			append(&out, d)
		}
	}
	return out[:], ""
}

// TOO_LARGE is the size from which git takes a file for a binary one.
@(private)
TOO_LARGE :: "core.bigFileThreshold=1m"

// differences is what became of some files between two copies, each with so many
// lines at most. One that is no text, or over 1 MB, has none.
differences :: proc(f: Folder, from, to: string, paths: []string, lines, columns: int) -> (found: []git.Difference, problem: string) {
	args := make([dynamic]string, context.temp_allocator)
	append(&args, "-c", TOO_LARGE, "--literal-pathspecs", "diff-tree", "-r", "-p", "-U2", "--no-renames")
	append(&args, ..git.PATCH)
	append(&args, from, to, "--")
	append(&args, ..paths)
	r := run_git(f, {parsed = true}, ..args[:])
	if r.ending != .Output_Limit && (r.ending != .Exited || r.exit_code != 0) {
		return nil, "git cannot compare the copies"
	}
	return git.read_patches(r.output, lines, columns, cut = r.ending == .Output_Limit), ""
}

// revert turns what changed between two copies back, file by file. A file that
// is no longer as `from` has it was changed by someone since, and is left alone.
revert :: proc(f: Folder, from, to: string) -> (restored, left_alone: []string, problem: string) {
	if from == to {
		return
	}
	lock: Lock
	if lock, problem = held(f); problem != "" {
		return
	}
	defer release(lock)
	now: string
	if now, problem = staged(f); problem != "" {
		return
	}
	wanted, drift, missing: []git.Difference
	if wanted, problem = changes(f, from, to); problem != "" {
		return
	}
	if drift, problem = changes(f, from, now); problem != "" {
		return
	}
	if missing, problem = changes(f, now, to); problem != "" {
		return
	}
	drifted := make(map[string]bool, context.temp_allocator)
	for change in drift {
		drifted[change.path] = true
	}
	unlike := make(map[string]bool, context.temp_allocator)
	for change in missing {
		unlike[change.path] = true
	}

	done, theirs := make([dynamic]string), make([dynamic]string)
	writes := make([dynamic]git.Difference, context.temp_allocator)
	for change in wanted {
		switch {
		case change.path not_in unlike:
			// Already as it should be.
		case touched(drifted, change.path):
			append(&theirs, change.path)
		case change.status == 'D':
			if err := os.remove(fmt.tprintf("%s/%s", f.path, change.path)); err != nil {
				append(&theirs, change.path)
			} else {
				append(&done, change.path)
			}
		case:
			append(&writes, change)
		}
	}
	// After the removals: a file may come back where a folder has just emptied.
	list := strings.builder_make(context.temp_allocator)
	for change in writes {
		target := fmt.tprintf("%s/%s", f.path, change.path)
		if info, err := os.lstat(target, context.temp_allocator); err == nil {
			if info.type == .Directory {
				if os.remove(target) != nil {
					append(&theirs, change.path)
					continue
				}
			} else if change.status == 'A' {
				// There, though the copies do not know it: an ignored file.
				append(&theirs, change.path)
				continue
			}
		}
		strings.write_string(&list, change.path)
		strings.write_byte(&list, 0)
		append(&done, change.path)
	}
	if strings.builder_len(list) > 0 {
		names := fmt.tprintf("%s/restore.list", f.dir)
		if err := os.write_entire_file(names, strings.to_string(list)); err != nil {
			return nil, nil, fmt.aprintf("%s cannot be written: %v", names, err)
		}
		if said, ok := ran(f, {index = "restore.index"}, "read-tree", to); !ok {
			return nil, nil, fmt.aprintf("the copy cannot be read: %s", strings.trim_space(said))
		}
		if said, ok := ran(f, {index = "restore.index", input = names}, "checkout-index", "-f", "-z", "--stdin"); !ok {
			return nil, nil, fmt.aprintf("not every file came back: %s", strings.trim_space(said))
		}
	}
	return done[:], theirs[:], ""
}

// touched says whether a path, or a folder on the way to it, is not as the copy has it.
@(private)
touched :: proc(drifted: map[string]bool, path: string) -> bool {
	if path in drifted {
		return true
	}
	for c, i in transmute([]byte)path {
		if c == '/' && path[:i] in drifted {
			return true
		}
	}
	return false
}

// tidy lets git pack the copies when there are many. It returns at once.
tidy :: proc(f: Folder) {
	ran(f, {}, "gc", "--auto", "-q")
}
