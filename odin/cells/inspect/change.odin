package inspect

import "core:fmt"
import "core:os"
import "core:strings"
import "nodecode:cell"
import "nodecode:git"
import "nodecode:programs"
import "nodecode:sys"

// More than this is no reading but a skimming.
MOST_FILES, MOST_BYTES :: 200, 400_000

Change :: struct {
	// What it is called to a person.
	name:  string,
	// The commit whose files are read, or empty for the files as they lie there.
	at:    string,
	files: []File,
}

File :: struct {
	path, diff:   string,
	plus, minus:  int,
}

// The tree that has nothing, which git knows without being told.
NOTHING :: "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

NOT_COMMITTED :: "what is not committed"
NO_REPOSITORY :: "this folder is in no git repository"

root_of :: proc(folder: string) -> (root: string, problem: Problem) {
	r, lost := git.find_repository(folder, cell.off())
	if lost != "" {
		return "", NO_REPOSITORY if lost == git.NO_REPOSITORY else lost
	}
	return r.top, nil
}

// change_named is the change that words ask for, and what is left of them. The
// first may be a branch, a commit or a path; without one it is what is not
// committed, or else what the branch has that the default one does not.
change_named :: proc(root, folder, words: string) -> (c: Change, rest: string, problem: Problem) {
	first, _, after := strings.partition(words, " ")
	after = strings.trim_space(after)
	if first == "" || strings.equal_fold(first, "security") {
		c, problem = open_change(root, "")
		return c, words, problem
	}
	if !strings.has_prefix(first, "-") {
		for place in ([]string{"refs/heads/", "refs/remotes/"}) {
			if tip := git.commit_of(repo(root), strings.concatenate({place, first}, context.temp_allocator)); tip != "" {
				c, problem = branch_change(root, first, tip)
				return c, after, problem
			}
		}
		if path, wrong := path_named(root, folder, first); path != "" || wrong != nil {
			if wrong == nil {
				c, wrong = open_change(root, path)
			}
			return c, after, wrong
		}
		if commit := git.commit_of(repo(root), first); commit != "" {
			before := git.line_from(repo(root), "rev-parse", "--verify", "--quiet", fmt.tprintf("%s^1", commit))
			c, problem = change_between(root, before if before != "" else NOTHING, commit, "", fmt.tprintf("commit %s", commit[:min(7, len(commit))]))
			return c, after, problem
		}
	}
	if after == "" || is_like_a_name(first) {
		return {}, "", fmt.tprintf("there is no branch, commit or path %s here", first)
	}
	c, problem = open_change(root, "")
	return c, words, problem
}

// is_like_a_name tells a name that is not there from words that direct.
@(private = "file")
is_like_a_name :: proc(word: string) -> bool {
	if strings.contains_any(word, "/\\~^@{") || strings.contains_rune(strings.trim_right(word, ".,:;"), '.') || strings.has_prefix(word, "-") {
		return true
	}
	digits := false
	for c in word {
		switch c {
		case '0' ..= '9':
			digits = true
		case 'a' ..= 'f':
		case:
			return false
		}
	}
	return digits && len(word) >= 7
}

// path_named is a path in the repository, which may be one that was deleted.
@(private = "file")
path_named :: proc(root, folder, word: string) -> (path: string, problem: Problem) {
	named := sys.slashes(word)
	if !sys.is_absolute(named) {
		named = fmt.tprintf("%s/%s", folder, named)
	}
	if _, there := sys.real_path(named); there {
		return within(root, named)
	}
	base, _ := sys.real_path(root)
	at, _ := sys.real_path(folder)
	prefix, inside := below(at, base)
	if !inside || sys.is_absolute(sys.slashes(word)) {
		return
	}
	gone := strings.trim_prefix(sys.slashes(word), "./")
	if prefix != "" {
		gone = fmt.tprintf("%s/%s", prefix, gone)
	}
	if git.line_from(repo(root), "cat-file", "-t", fmt.tprintf("HEAD:%s", gone)) != "" {
		return gone, nil
	}
	return
}

// open_change is what is not committed yet, or else what is on the branch.
open_change :: proc(root, path: string) -> (c: Change, problem: Problem) {
	of := fmt.tprintf(" in %s", path) if path != "" && path != "." else ""
	head := git.commit_of(repo(root), "HEAD")
	c = change_between(root, head if head != "" else NOTHING, "", path, fmt.tprintf("%s%s", NOT_COMMITTED, of)) or_return
	if len(c.files) > 0 || head == "" {
		return
	}
	// Without a default branch to hold it against, nothing changed.
	if base := parting(root, "HEAD"); base != "" && base != head {
		return change_between(root, base, "", path, fmt.tprintf("the branch %s%s", git.line_from(repo(root), "rev-parse", "--abbrev-ref", "HEAD"), of))
	}
	return
}

@(private = "file")
branch_change :: proc(root, name, tip: string) -> (c: Change, problem: Problem) {
	base := parting(root, tip)
	if base == "" {
		return {}, fmt.tprintf("it cannot be told where %s began: no default branch is known here", name)
	}
	return change_between(root, base, tip, "", fmt.tprintf("the branch %s", name))
}

// parting is where a commit's line left the default branch.
@(private = "file")
parting :: proc(root, tip: string) -> string {
	default := git.line_from(repo(root), "rev-parse", "--verify", "--quiet", "refs/remotes/origin/HEAD^{commit}")
	for name in ([]string{"refs/remotes/origin/main", "refs/remotes/origin/master", "refs/heads/main", "refs/heads/master"}) {
		if default != "" {
			break
		}
		default = git.commit_of(repo(root), name)
	}
	return git.line_from(repo(root), "merge-base", default, tip) if default != "" else ""
}

// change_between is what stands between a commit and another, or the files as they
// are with those that git does not know yet.
change_between :: proc(root, before, after, path, name: string) -> (c: Change, problem: Problem) {
	c = {name = name, at = after}
	words := make([dynamic]string, context.temp_allocator)
	append(&words, "diff", "--no-ext-diff", "--no-textconv", "--no-color", "--submodule=short", "--src-prefix=a/", "--dst-prefix=b/", "-M", before)
	if after != "" {
		append(&words, after)
	}
	append(&words, "--")
	if path != "" {
		append(&words, path)
	}
	said, code, wrong := asked(root, ..words[:])
	switch {
	case wrong == programs.TOO_MUCH:
		return {}, too_much("over a megabyte")
	case wrong != "":
		return {}, wrong
	case code != 0:
		return {}, fmt.tprintf("git cannot tell the difference: %s", brief(said, 300))
	}
	files := make([dynamic]File, context.temp_allocator)
	append(&files, ..files_of(said))
	size := len(said)
	if after == "" {
		size += add_unknown(root, path, &files) or_return
	}
	switch {
	case len(files) > MOST_FILES:
		return {}, too_much(fmt.tprintf("%d files", len(files)))
	case size > MOST_BYTES:
		return {}, too_much(fmt.tprintf("%d KB", size / 1000))
	}
	c.files = files[:]
	return
}

too_much :: proc(how: string) -> string {
	return fmt.tprintf("the change has %s, more than one reading takes (%d files, %d KB); name a part, as in /inspect src/parser", how, MOST_FILES, MOST_BYTES / 1000)
}

// files_of cuts a difference into its files. No line of a file's own begins as
// the first line of each does.
files_of :: proc(diff: string) -> []File {
	HEAD :: "diff --git "
	files := make([dynamic]File, context.temp_allocator)
	at := 0
	for at < len(diff) {
		end := len(diff)
		if next := strings.index(diff[at:], "\n" + HEAD); next >= 0 {
			end = at + next + 1
		}
		if one := diff[at:end]; strings.has_prefix(one, HEAD) {
			append(&files, file_of(one))
		}
		at = end
	}
	return files[:]
}

@(private = "file")
file_of :: proc(diff: string) -> (f: File) {
	f.diff = diff
	head, _, _ := strings.partition(diff, "\n")
	// For one that has no lines, as when only its mode changed.
	f.path = head[strings.last_index(head, " b/") + 3:]
	rest, in_hunk := diff, false
	for line in strings.split_lines_iterator(&rest) {
		switch {
		case strings.has_prefix(line, "@@"):
			in_hunk = true
		case !in_hunk && strings.has_prefix(line, "--- a/"):
			f.path = strings.trim_right(line[6:], "\t")
		case !in_hunk && strings.has_prefix(line, "+++ b/"):
			f.path = strings.trim_right(line[6:], "\t")
		case in_hunk && strings.has_prefix(line, "+"):
			f.plus += 1
		case in_hunk && strings.has_prefix(line, "-"):
			f.minus += 1
		}
	}
	return
}

// add_unknown adds the files that git was not told of, each as all new. A link is
// told of and not followed.
@(private = "file")
add_unknown :: proc(root, path: string, files: ^[dynamic]File) -> (size: int, problem: Problem) {
	said, code, wrong := asked(root, "ls-files", "--others", "--exclude-standard", "-z", "--", path if path != "" else ".")
	if wrong != "" || code != 0 {
		return 0, (wrong if wrong != "" else fmt.tprintf("git cannot list the new files: %s", brief(said, 300)))
	}
	for name in strings.split_iterator(&said, "\x00") {
		// One that ends so is a repository of its own.
		if name == "" || strings.has_suffix(name, "/") {
			continue
		}
		if len(files) > MOST_FILES || size > MOST_BYTES {
			break
		}
		f := File{path = name}
		whole := fmt.tprintf("%s/%s", root, name)
		info, err := os.lstat(whole, context.temp_allocator)
		if err != nil {
			continue
		}
		b := strings.builder_make(context.temp_allocator)
		fmt.sbprintf(&b, "diff --git a/%s b/%s\n", name, name)
		#partial switch info.type {
		case .Symlink:
			to, _ := os.read_link(whole, context.temp_allocator)
			fmt.sbprintf(&b, "new link to %s\n", to)
		case .Regular:
			if info.size > MOST_BYTES {
				return 0, too_much(fmt.tprintf("a new file of %d KB, %s,", info.size / 1000, name))
			}
			data, failed := os.read_entire_file(whole, context.temp_allocator)
			if failed != nil {
				continue
			}
			text := string(data)
			if is_binary(text) {
				strings.write_string(&b, "new file, binary\n")
				break
			}
			fmt.sbprintf(&b, "new file\n--- /dev/null\n+++ b/%s\n", name)
			f.plus = strings.count(text, "\n") + (1 if text != "" && !strings.has_suffix(text, "\n") else 0)
			if f.plus > 0 {
				fmt.sbprintf(&b, "@@ -0,0 +1,%d @@\n", f.plus)
			}
			rest := text
			for line in strings.split_iterator(&rest, "\n") {
				fmt.sbprintf(&b, "+%s\n", line)
			}
		case:
			continue
		}
		f.diff = strings.to_string(b)
		size += len(f.diff)
		append(files, f)
	}
	return
}

is_binary :: proc(text: string) -> bool {
	return strings.index_byte(text[:min(len(text), 8000)], 0) >= 0
}
