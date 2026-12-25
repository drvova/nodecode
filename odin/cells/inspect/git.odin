package inspect

import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"
import "nodecode:cell"

// Why something cannot be done, in words for who asked.
Problem :: Maybe(string)

GIT_LIMIT :: 20 * time.Second
OUTPUT_LIMIT :: 1 << 20

// Job is a program that runs to its end, its limit or the cell's.
Job :: struct {
	// The first word is the program's whole path.
	argv:        []string,
	directory:   string,
	environment: []string,
	limit:       time.Duration,
	output:      [dynamic]byte,
	code:        int,
	// Why it did not end by itself.
	problem:     string,
}

PRINTED_TOO_MUCH :: "it printed over a megabyte"

// overdue is why a job must end now, if it must.
overdue :: proc(job: ^Job, began: time.Tick) -> string {
	switch {
	case cell.ending():
		return "the cell was turned off"
	case time.tick_since(began) > job.limit:
		return "it took too long"
	case len(job.output) > OUTPUT_LIMIT:
		return PRINTED_TOO_MUCH
	}
	return ""
}

// git reads a repository. It runs no program that its config names, writes
// nothing, its index neither, and takes a path for what it is. problem is why it
// did not end by itself; a code that is not 0 is the caller's to understand.
git :: proc(root: string, words: ..string) -> (output: string, code: int, problem: string) {
	path, found := program_path("git")
	if !found {
		return "", 0, "git is not on the PATH; install it"
	}
	SET := [?]string{"GIT_OPTIONAL_LOCKS=0", "GIT_TERMINAL_PROMPT=0", "GIT_PAGER=cat", "LC_ALL=C"}
	// Where the repository is, the folder says.
	LEFT_OUT := [?]string{"GIT_DIR=", "GIT_WORK_TREE=", "GIT_INDEX_FILE=", "GIT_PREFIX="}
	all, _ := os.environ(context.temp_allocator)
	environment := make([dynamic]string, context.temp_allocator)
	next: for each in all {
		for name in SET {
			if strings.has_prefix(each, name[:strings.index_byte(name, '=') + 1]) {
				continue next
			}
		}
		for name in LEFT_OUT {
			if strings.has_prefix(each, name) {
				continue next
			}
		}
		append(&environment, each)
	}
	append(&environment, ..SET[:])
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, path, "--no-pager", "-c", "core.fsmonitor=false", "-c", "core.hooksPath=/dev/null", "-c", "core.quotePath=false", "-c", "core.safecrlf=false")
	if words[0] != "check-ignore" {
		// That one has no such paths, and refuses to be told.
		append(&argv, "--literal-pathspecs")
	}
	append(&argv, ..words)
	job := Job {
		argv = argv[:],
		directory = root,
		environment = environment[:],
		limit = GIT_LIMIT,
	}
	job.output.allocator = context.temp_allocator
	perform(&job)
	return string(job.output[:]), job.code, job.problem
}

// line_from is what git says in one line; empty when it fails.
line_from :: proc(root: string, words: ..string) -> string {
	said, code, problem := git(root, ..words)
	return strings.trim_space(said) if code == 0 && problem == "" else ""
}

commit_named :: proc(root, name: string) -> string {
	return line_from(root, "rev-parse", "--verify", "--quiet", fmt.tprintf("%s^{{commit}}", name))
}

// followed is where a path leads once every link in it is followed.
followed :: proc(path: string) -> (whole: string, ok: bool) {
	when ODIN_OS == .Windows {
		// There only an open file tells.
		file, err := os.open(path)
		if err != nil {
			return
		}
		defer os.close(file)
		info, failed := os.fstat(file, context.temp_allocator)
	} else {
		info, failed := os.stat(path, context.temp_allocator)
	}
	return slashes(info.fullpath), failed == nil
}

slashes :: proc(path: string) -> string {
	when ODIN_OS == .Windows {
		turned, _ := strings.replace_all(path, "\\", "/", context.temp_allocator)
		return turned
	} else {
		return path
	}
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
	named := slashes(given)
	if !os.is_absolute_path(named) {
		named = fmt.tprintf("%s/%s", root, named)
	}
	whole, there := followed(named)
	if !there {
		return "", fmt.tprintf("there is no %s", given)
	}
	base, _ := followed(root)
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
	switch _, code, wrong := git(root, "check-ignore", "--quiet", "--", fmt.tprintf("./%s", path)); {
	case wrong != "":
		return "", wrong
	case code == 0:
		return "", fmt.tprintf("%s is ignored by git, and is not read", given)
	case code != 1:
		return "", fmt.tprintf("%s is not of this repository, and is not read", given)
	}
	return
}
