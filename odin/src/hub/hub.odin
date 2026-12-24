// hub reads the two indexes that list cells beyond this build's own, and
// fetches one at the commit its index pins.
//
// Nodecode's index is reviewed in its repository, the community's at
// nodecode.ai. A name the first lists is never the second's. The formats are
// the Lisp build's.
package hub

import "../http"
import "../vcs"
import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"

INDEX_URL :: "https://nodecode.ai/dl/cells/index.json"
COMMUNITY_URL :: "https://nodecode.ai/cells/community.json"
@(private)
MAX_INDEX :: 1024 * 1024

Entry :: struct {
	name, git, commit: string,
	// The folder inside the repository, when it is not the whole of it.
	path:              string,
	about:             string,
	depends:           []string,
	// Which index lists it.
	by:                string,
}

// find looks a cell up in the indexes.
find :: proc(name: string) -> (entry: Entry, problem: string) {
	for source in ([][3]string{{"NODECODE_HUB_INDEX", INDEX_URL, "Nodecode"}, {"NODECODE_COMMUNITY_INDEX", COMMUNITY_URL, "the community"}}) {
		url := os.get_env(source[0], context.temp_allocator)
		if url == "" {
			url = source[1]
		}
		// One that cannot be read may list the name, so the other's word is not enough.
		text: string
		if text, problem = get(url); problem != "" {
			return
		}
		found: bool
		if entry, found, problem = listed(text, name); problem != "" {
			return {}, fmt.aprintf("the hub index at %s is refused: %s", url, problem)
		}
		if found {
			entry.by = source[2]
			return
		}
	}
	return {}, fmt.aprintf("the hub lists no cell named %s for this system", name)
}

@(private)
get :: proc(url: string) -> (text, problem: string) {
	got := strings.builder_make()
	response := http.send({
		method = "GET", url = url, idle = 30 * time.Second, data = &got,
		on_body = proc(data: rawptr, piece: []byte) -> bool {
			b := (^strings.Builder)(data)
			strings.write_bytes(b, piece)
			return strings.builder_len(b^) <= MAX_INDEX
		},
	})
	switch {
	case strings.builder_len(got) > MAX_INDEX:
		return "", fmt.aprintf("the hub index at %s is over a megabyte", url)
	case response.failure != .None:
		return "", fmt.aprintf("the hub index at %s could not be read: %s", url, response.detail)
	case response.status != 200:
		return "", fmt.aprintf("the hub index at %s answered %d", url, response.status)
	}
	return strings.to_string(got), ""
}

// listed finds a name in an index. An index with an entry that breaks the
// format is refused whole: a branch in place of a commit, or a path that climbs
// out, would make what was reviewed something else.
@(private)
listed :: proc(text, name: string) -> (entry: Entry, found: bool, problem: string) {
	index, ok := wire.parse(text)
	if format, _ := wire.integer(index, "format"); !ok || format != 1 {
		return {}, false, "it is not format 1"
	}
	for item in wire.array(index, "cells") {
		e := Entry{name = wire.str(item, "name"), git = wire.str(item, "git"), commit = wire.str(item, "commit"), path = wire.str(item, "path"), about = wire.str(item, "description")}
		switch {
		case !is_plain(e.name, false):
			return {}, false, fmt.aprintf("%q is not a cell's name", e.name)
		case !strings.has_prefix(e.git, "https://"):
			return {}, false, fmt.aprintf("%s: git is an https:// URL, not %q", e.name, e.git)
		case !is_commit(e.commit):
			return {}, false, fmt.aprintf("%s: commit is a full id, not %q", e.name, e.commit)
		case e.path != "" && !is_plain(e.path, true):
			return {}, false, fmt.aprintf("%s: path is a folder inside the repository, not %q", e.name, e.path)
		}
		if e.name != name {
			continue
		}
		platforms := wire.array(item, "platforms")
		here := len(platforms) == 0
		for platform in platforms {
			here |= (platform.(string) or_else "") == PLATFORM
		}
		if !here {
			continue
		}
		depends := make([dynamic]string)
		for each in wire.array(item, "depends_on") {
			append(&depends, each.(string) or_else "")
		}
		e.depends = depends[:]
		entry, found = e, true
	}
	return
}

@(private)
PLATFORM :: "macos" when ODIN_OS == .Darwin else "windows" when ODIN_OS == .Windows else "linux"

is_commit :: proc(text: string) -> bool {
	for c in text {
		switch c {
		case '0' ..= '9', 'a' ..= 'f':
		case:
			return false
		}
	}
	return len(text) == 40
}

// is_plain: letters, digits, dot, dash and underscore, none of its parts
// beginning with a dot or dash.
@(private)
is_plain :: proc(text: string, folders: bool) -> bool {
	start := true
	for c in text {
		switch c {
		case 'a' ..= 'z', '0' ..= '9', '_':
			start = false
		case 'A' ..= 'Z':
			if !folders {
				return false
			}
			start = false
		case '.', '-':
			if start {
				return false
			}
		case '/':
			if start || !folders {
				return false
			}
			start = true
		case:
			return false
		}
	}
	return !start
}

// fetch clones the pinned commit into `staging`, which must not be there, and
// answers the cell's folder in it. Nothing of the clone runs: no hook, and no
// submodule is fetched.
fetch :: proc(entry: Entry, staging: string, cancel: ^bool = nil) -> (folder, problem: string) {
	parent := staging[:strings.last_index_byte(staging, '/')]
	if said, ok := vcs.git(parent, "clone", "--quiet", "--no-checkout", "--", entry.git, staging, cancel = cancel); !ok {
		return "", fmt.aprintf("%s cannot be cloned from %s: %s", entry.name, entry.git, said)
	}
	if said, ok := vcs.git(staging, "checkout", "--quiet", "--detach", entry.commit, cancel = cancel); !ok {
		return "", fmt.aprintf("%s: %s has no commit %s: %s", entry.name, entry.git, entry.commit, said)
	}
	if at := vcs.head(staging); at != entry.commit {
		return "", fmt.aprintf("%s: the clone stands at %s, not %s", entry.name, at, entry.commit)
	}
	folder = fmt.aprintf("%s/%s", staging, entry.path) if entry.path != "" else strings.clone(staging)
	if !os.is_directory(folder) {
		return "", fmt.aprintf("%s: the repository has no folder %s", entry.name, entry.path)
	}
	return
}
