package inspect

import "core:fmt"
import "core:strings"
import "core:time"
import "nodecode:cell"
import "nodecode:git"
import "nodecode:programs"
import "nodecode:sys"

// Why something cannot be done, in words for who asked.
Problem :: Maybe(string)

GIT_LIMIT :: 20 * time.Second
OUTPUT_LIMIT :: 1 << 20

// asked is what git says of a repository, which it only reads, taking a path for what
// it is. problem is why it did not end by itself; a code that is not 0 is the
// caller's to understand.
asked :: proc(root: string, words: ..string) -> (output: string, code: int, problem: string) {
	r := git.look(repo(root), words, OUTPUT_LIMIT, errors = true, timeout = GIT_LIMIT)
	if r.ending == .Not_Started {
		return "", 0, "git is not installed"
	}
	return r.output, r.exit_code, programs.trouble(r)
}

// repo is a repository as git's own procedures take it.
repo :: proc(root: string) -> git.Repository {
	return {top = root, cancel = cell.off()}
}

// below is a path from the folder it is in, when it is in it.
below :: proc(path, folder: string) -> (rest: string, ok: bool) {
	above := strings.trim_right(folder, "/")
	if len(path) <= len(above) || path[len(above)] != '/' {
		return "", len(path) == len(above) && same_path(path, above)
	}
	return path[len(above) + 1:], same_path(path[:len(above)], above)
}

@(private = "file")
same_path :: proc(a, b: string) -> bool {
	when ODIN_OS == .Windows {
		return strings.equal_fold(a, b)
	} else {
		return a == b
	}
}

// within is the path in the repository of a file or folder that is there and may
// be read: nothing that a link or .. takes outside, nothing of git's own, and
// nothing that is ignored, where secrets are.
within :: proc(root, given: string) -> (path: string, problem: Problem) {
	named := sys.slashes(given)
	if !sys.is_absolute(named) {
		named = fmt.tprintf("%s/%s", root, named)
	}
	whole, there := sys.real_path(named)
	if !there {
		return "", fmt.tprintf("there is no %s", given)
	}
	base, _ := sys.real_path(root)
	inside: bool
	if path, inside = below(whole, base); !inside {
		return "", fmt.tprintf("%s is outside the repository, and only what is in it is read", given)
	}
	for part in strings.split(path, "/", context.temp_allocator) {
		if strings.equal_fold(part, ".git") {
			return "", fmt.tprintf("%s is git's own, and is not read", given)
		}
	}
	if path == "" {
		return ".", nil
	}
	switch _, code, wrong := asked(root, "check-ignore", "--quiet", "--", fmt.tprintf("./%s", path)); {
	case wrong != "":
		return "", wrong
	case code == 0:
		return "", fmt.tprintf("%s is ignored by git, and is not read", given)
	case code != 1:
		return "", fmt.tprintf("%s is not of this repository, and is not read", given)
	}
	return
}
