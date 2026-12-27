package git

import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// Path_State is a path, from the top, that is not as the last commit has it, or
// not as what is staged.
Path_State :: struct {
	path:             string,
	// The path it had, if it was renamed.
	was:              string,
	// Git's letters for what is staged and what is not: blank for unchanged, ? for
	// one it does not know.
	staged, unstaged: u8,
	// The last commit has it as this blob; empty if it has none. And under the name
	// it had.
	head, was_head:   string,
}

is_staged :: proc(p: Path_State) -> bool {
	return p.staged != ' ' && p.staged != '?'
}

// read_states is every path that a commit could be of.
read_states :: proc(r: Repository) -> (states: []Path_State, problem: string) {
	said := look(r, {"status", "--porcelain=v1", "-z", "--untracked-files=all", "--find-renames"})
	if problem = why_not(said); problem != "" {
		return
	}
	found := make([dynamic]Path_State)
	rest := said.output
	for entry in strings.split_iterator(&rest, "\x00") {
		if len(entry) < 4 {
			continue
		}
		p := Path_State{path = entry[3:], staged = entry[0], unstaged = entry[1]}
		if p.staged == 'R' || p.staged == 'C' || p.unstaged == 'R' || p.unstaged == 'C' {
			p.was = strings.split_iterator(&rest, "\x00") or_break
		}
		append(&found, p)
	}
	states = found[:]
	if r.head == "" || len(states) == 0 {
		return
	}
	// This one never brings the index up to date.
	said = look(r, {"diff-index", "--raw", "-z", "--no-abbrev", "--no-renames", r.head, "--"})
	if problem = why_not(said); problem != "" {
		return
	}
	before := make(map[string]string, context.temp_allocator)
	rest = said.output
	for strings.has_prefix(rest, ":") {
		d := read_raw(&rest) or_break
		before[d.path] = d.before
	}
	for &p in states {
		p.head, p.was_head = before[p.path], before[p.was]
	}
	return
}

// branch_of is the branch it stands on, or nothing.
branch_of :: proc(r: Repository) -> string {
	return line_from(r, "symbolic-ref", "--short", "-q", "HEAD")
}

// subjects_of is what the last commits say in their first line, the newest first.
subjects_of :: proc(r: Repository, count: int) -> []string {
	return listed_by_log(r, count, "--format=%s")
}

// touched_by is whether one of the last commits changed a path.
touched_by :: proc(r: Repository, count: int, path: string) -> bool {
	return slice.contains(listed_by_log(r, count, "--format=", "--name-only", "--no-ext-diff"), path)
}

@(private)
listed_by_log :: proc(r: Repository, count: int, how: ..string) -> []string {
	if r.head == "" {
		return nil
	}
	args := make([dynamic]string, context.temp_allocator)
	append(&args, "log", "-z", fmt.tprintf("-%d", count))
	append(&args, ..how)
	append(&args, r.head, "--")
	said := look(r, args[:])
	if why_not(said) != "" || said.output == "" {
		return nil
	}
	return strings.split(strings.trim_suffix(said.output, "\x00"), "\x00")
}

// blob_id is the name git has for a file with these bytes, where it names by SHA-1.
blob_id :: proc(text: string) -> string {
	h: hash.Context
	hash.init(&h, .Insecure_SHA1)
	hash.update(&h, transmute([]byte)fmt.tprintf("blob %d\x00", len(text)))
	hash.update(&h, transmute([]byte)text)
	digest: [20]byte
	hash.final(&h, digest[:])
	return string(hex.encode(digest[:]))
}

// UNREADABLE stands for what no blob is equal to.
UNREADABLE :: "?"

// file_id is the blob that a file would be as it is now, byte by byte, or nothing if it is gone.
file_id :: proc(r: Repository, path: string) -> string {
	place := fmt.tprintf("%s/%s", r.top, path)
	info, err := os.lstat(place, context.temp_allocator)
	if err == .Not_Exist {
		return ""
	}
	if err == nil {
		#partial switch info.type {
		case .Symlink:
			if to, link_err := os.read_link(place, context.temp_allocator); link_err == nil {
				return blob_id(to)
			}
		case .Regular:
			data, read_err := os.read_entire_file(place, context.allocator)
			defer delete(data)
			if read_err == nil {
				return blob_id(string(data))
			}
		}
	}
	return UNREADABLE
}

// forms_of is every blob that a file may be, byte by byte, which the repository
// has as `kept`: it may have been given other line ends on its way out. What the
// repository does not have is only the blob that is none.
forms_of :: proc(r: Repository, kept: string) -> (forms: [3]string) {
	forms = kept
	if kept == "" {
		return
	}
	said := look(r, {"cat-file", "blob", kept})
	if why_not(said) != "" {
		return
	}
	forms[1] = blob_id(said.output)
	if !strings.contains(said.output, "\r\n") {
		whole, _ := strings.replace_all(said.output, "\n", "\r\n", context.temp_allocator)
		forms[2] = blob_id(whole)
	}
	return
}
