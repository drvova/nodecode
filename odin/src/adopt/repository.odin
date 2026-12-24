package adopt

import "../home"
import "../vcs"
import "core:fmt"
import "core:os"
import "core:strings"

// A repository as a source: its skills are linked from the copy that is kept of
// it, whose folder is named for its commit. Its rules and memories are its
// makers', so they are left alone.

@(private)
Repository :: struct {
	url, name, ref, folder: string,
}

@(private)
is_segment :: proc(text: string) -> bool {
	for c in text {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '.', '_', '-':
		case:
			return false
		}
	}
	return text != "" && text != "." && text != ".." && text[0] != '-'
}

// repository_of reads OWNER/REPO[/FOLDER], github:OWNER/REPO, an https address,
// GitHub's of a folder too, or file:///PATH, each maybe with #REF. named is
// false when the text means something else.
@(private)
repository_of :: proc(text: string) -> (r: Repository, named: bool, problem: string) {
	said, hash, ref := strings.partition(strings.trim_space(text), "#")
	r.ref = ref
	parts: []string
	host := "github.com"
	switch {
	case strings.has_prefix(said, "file://"):
		parts = pieces(said[7:])
		if len(parts) < 2 {
			return {}, true, fmt.aprintf("%s names no repository: file:///PATH is one on this machine", text)
		}
		parts = parts[len(parts) - 2:]
		host, r.url = "local", said
	case strings.has_prefix(said, "https://"):
		parts = pieces(said[8:])
		if len(parts) < 3 {
			return {}, true, fmt.aprintf("%s names no repository: https://HOST/OWNER/REPO does", text)
		}
		host, parts = parts[0], parts[1:]
		if len(parts) > 3 && (parts[2] == "tree" || parts[2] == "blob") {
			if r.ref == "" {
				r.ref = parts[3]
			}
			r.folder = strings.join(parts[4:], "/")
		} else if len(parts) > 2 {
			return {}, true, fmt.aprintf("%s names no repository: https://HOST/OWNER/REPO does", text)
		}
		parts = parts[:2]
	case strings.has_prefix(said, "github:"):
		parts = pieces(said[7:])
		if len(parts) < 2 {
			return {}, true, fmt.aprintf("%s names no repository: github:OWNER/REPO does", text)
		}
	case strings.contains(said, "/") && strings.index_byte("./~", said[0]) < 0 && !os.exists(said):
		parts = pieces(said)
		if len(parts) < 2 {
			return
		}
	case:
		return
	}
	if len(parts) > 2 {
		r.folder = strings.join(parts[2:], "/")
	}
	repo := strings.trim_suffix(parts[1], ".git")
	sound := is_segment(host) && is_segment(parts[0]) && is_segment(repo) && (hash == "" || ref != "") && !strings.has_prefix(r.ref, "-")
	for part in pieces(r.folder) {
		sound &&= is_segment(part)
	}
	if !sound {
		return {}, true, fmt.aprintf("%s names no repository", text)
	}
	r.name = fmt.aprintf("%s/%s/%s", host, parts[0], repo)
	if r.url == "" {
		r.url = fmt.aprintf("https://%s", r.name)
	}
	return r, true, ""
}

@(private)
pieces :: proc(path: string) -> []string {
	return strings.fields_proc(path, proc(r: rune) -> bool {return r == '/'})
}

// fetch keeps a copy of the repository at the commit its ref names, and is the
// source that the copy is.
@(private)
fetch :: proc(root: string, r: Repository) -> (source: Source, problem: string) {
	kept := fmt.aprintf("%s/odin/sources", root)
	staging := fmt.aprintf("%s/.staging-%d", kept, os.get_pid())
	if err := os.make_directory_all(kept, {.Read_User, .Write_User, .Execute_User}); err != nil && !os.is_directory(kept) {
		return {}, fmt.aprintf("%s cannot be made: %v", kept, err)
	}
	defer os.remove_all(staging)
	if said, ok := vcs.git(kept, "clone", "--quiet", "--no-checkout", "--", r.url, staging); !ok {
		return {}, fmt.aprintf("%s cannot be cloned: %s", r.name, said)
	}
	commit := ""
	for ref in ([]string{r.ref, fmt.tprintf("origin/%s", r.ref)}) {
		wanted := ref if r.ref != "" else "HEAD"
		if said, ok := vcs.git(staging, "rev-parse", "--verify", "--quiet", fmt.tprintf("%s^{{commit}}", wanted)); ok && commit == "" {
			commit = said
		}
	}
	if commit == "" {
		return {}, fmt.aprintf("%s has no %s", r.name, r.ref if r.ref != "" else "commit")
	}
	folder := fmt.aprintf("%s/%s@%s", kept, r.name, commit[:12])
	if !os.is_directory(folder) {
		if said, ok := vcs.git(staging, "checkout", "--quiet", "--detach", commit); !ok {
			return {}, fmt.aprintf("%s cannot be checked out: %s", r.name, said)
		}
		os.remove_all(fmt.tprintf("%s/.git", staging))
		if link := link_out(staging, home.resolved(staging)); link != "" {
			return {}, fmt.aprintf("%s has a link that leaves it, %s", r.name, from(staging, link))
		}
		os.make_directory_all(folder[:strings.last_index_byte(folder, '/')], {.Read_User, .Write_User, .Execute_User})
		if err := os.rename(staging, folder); err != nil {
			return {}, fmt.aprintf("%s cannot be kept: %v", r.name, err)
		}
	}
	at := fmt.aprintf("%s/%s", folder, r.folder) if r.folder != "" else folder
	if !os.is_directory(at) {
		return {}, fmt.aprintf("%s has no folder %s", r.name, r.folder)
	}
	source = {name = from(kept, at), label = from(kept, at), repository = true}
	source.roots = make([]string, 1)
	source.roots[0] = at
	return
}

@(private)
from :: proc(folder, path: string) -> string {
	return strings.trim_prefix(strings.trim_prefix(path, folder), "/")
}

// link_out is a link in the folder that leads out of it, or nowhere.
@(private)
link_out :: proc(folder, whole: string) -> string {
	all, _ := os.read_all_directory_by_path(folder, context.allocator)
	for entry in all {
		path := fmt.aprintf("%s/%s", folder, entry.name)
		if entry.type == .Symlink {
			// One that leads nowhere is only itself when it is resolved.
			if target := home.resolved(path); target == path || !strings.has_prefix(target, fmt.tprintf("%s/", whole)) {
				return path
			}
		} else if entry.type == .Directory {
			if link := link_out(path, whole); link != "" {
				return link
			}
		}
	}
	return ""
}
