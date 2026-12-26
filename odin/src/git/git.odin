// package git reads repositories, a person's own too, and keeps the folders that
// nodecode writes under git, with a commit per change.
package git

import "../programs"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"

GIT_LIMIT :: 10 * time.Minute

// run runs git in a folder under nodecode's name, with no hook of anybody's, and
// never asks for a password.
run :: proc(folder: string, args: ..string, cancel: ^bool = nil) -> (output: string, ok: bool) {
	argv := make([dynamic]string, context.temp_allocator)
	// A git that started this process must not say where the repository is.
	environment := []string{"GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_TERMINAL_PROMPT=0", "LC_ALL=C"}
	append(&argv, "git", "-C", folder, "-c", "user.name=nodecode", "-c", "user.email=nodecode@localhost", "-c", "commit.gpgsign=false", "-c", "core.hooksPath=/dev/null", "-c", "core.autocrlf=false")
	append(&argv, ..args)
	r := programs.run({argv = argv[:], environment = environment, timeout = GIT_LIMIT, cancel = cancel})
	return strings.trim_space(r.output), r.ending == .Exited && r.exit_code == 0
}

// has_history says whether the folder is a repository itself, and not only in one.
has_history :: proc(folder: string) -> bool {
	return os.exists(fmt.tprintf("%s/.git", folder))
}

// commit records the folder as it stands. The files are the truth; a commit
// that fails loses history and nothing else, so it is a warning.
commit :: proc(folder, message: string) -> (warning: string) {
	if !has_history(folder) {
		if said, ok := run(folder, "init", "-q"); !ok {
			return fmt.aprintf("%s has no history: git init failed: %s", folder, said)
		}
	}
	if said, ok := run(folder, "add", "-A"); !ok {
		return fmt.aprintf("not committed: %s", said)
	}
	if _, unchanged := run(folder, "diff", "--cached", "--quiet"); unchanged {
		return ""
	}
	if said, ok := run(folder, "commit", "-q", "-m", message); !ok {
		return fmt.aprintf("not committed: %s", said)
	}
	return ""
}

// head is the commit the folder stands at, empty when it has none.
head :: proc(folder: string) -> string {
	if !has_history(folder) {
		return ""
	}
	said, ok := run(folder, "rev-parse", "--verify", "-q", "HEAD")
	return said if ok else ""
}

// is_shared says whether the folder's history goes somewhere: such a
// repository is a person's own, and nodecode commits nothing in it.
is_shared :: proc(folder: string) -> bool {
	said, _ := run(folder, "remote")
	return has_history(folder) && said != ""
}

// put_back makes the files those of an earlier commit, in a commit of its own.
// What was not committed is committed first, so nothing is lost.
put_back :: proc(folder, revision, message: string) -> (problem: string) {
	if head(folder) == revision {
		if said, _ := run(folder, "status", "--porcelain"); said == "" {
			return ""
		}
	}
	if problem = commit(folder, "edited by hand"); problem != "" {
		return
	}
	if _, there := run(folder, "cat-file", "-e", fmt.tprintf("%s^{{commit}}", revision)); !there {
		return fmt.aprintf("%s no longer has the commit %s", folder, revision)
	}
	if said, ok := run(folder, "read-tree", "-u", "--reset", revision); !ok {
		return fmt.aprintf("%s cannot be put back: %s", folder, said)
	}
	return commit(folder, message)
}
