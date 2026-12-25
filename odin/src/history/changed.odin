package history

import "../organism"
import "../snapshot"
import "../store"
import "../sys"
import "../git"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

// What a turn's commands did to files. The host sees what nc.write_file and
// nc.edit do; the rest shows only between the copies from before the turn and
// after it, where the person, or another session, may have done it as well.

@(private)
CHANGES_LIMIT :: 5 * time.Second
@(private)
LISTED_FILES :: 32
// As organism.line_diff cuts what a step tells.
@(private)
LISTED_LINES, LISTED_COLUMNS :: 80, 300
@(private)
NAMED_FILES :: 1000

// Span is a turn that ended, and the copies from before it and after.
Span :: struct {
	turn, start, end: string,
}

// find_changes records the files that the turn that ended last changed, but for
// those that are as a step of it left them. It is for after the end was told, so
// it takes 5 seconds at most, and then says nothing. No request carries it.
find_changes :: proc(s: ^Session, cancel: ^bool) {
	context.allocator = context.temp_allocator
	span := s.last
	s.last = {}
	if span.start == "" || span.end == "" || span.start == span.end {
		return
	}
	copies := s.copies
	copies.cancel, copies.until = cancel, time.tick_add(time.tick_now(), CHANGES_LIMIT)
	found, problem := snapshot.changes(copies, span.start, span.end)
	if problem != "" {
		return
	}
	events: []store.Event
	if events, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.turn = ? and e.kind = '" + RESULT + "' order by e.seq", span.turn); problem != "" {
		return
	}
	left := make(map[string]string)
	for event in events {
		about, _ := wire.parse(event.payload)
		for file in written(about) {
			// Of a file it wrote before contents were noted, nothing is known.
			left[path_within(copies.path, s.folder, file.path)] = file.left
		}
	}
	ours := make([dynamic]git.Difference)
	for d in found {
		if as_left, known := left[d.path]; !known || as_left != "" && as_left != d.after {
			append(&ours, d)
		}
	}
	if len(ours) == 0 {
		return
	}
	listed := ours[:min(len(ours), LISTED_FILES)]
	paths := make([]string, len(listed))
	for d, i in listed {
		paths[i] = d.path
	}
	told: []git.Difference
	if told, problem = snapshot.differences(copies, span.start, span.end, paths, LISTED_LINES, LISTED_COLUMNS); problem != "" {
		return
	}
	b := strings.builder_make()
	strings.write_string(&b, `{"steps":[`)
	for d in told {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "kind", "created" if d.status == 'A' else "deleted" if d.status == 'D' else "edited")
		write_change(&b, d)
		wire.raw_member(&b, "added", fmt.tprint(d.added))
		wire.raw_member(&b, "removed", fmt.tprint(d.removed))
		wire.str_member(&b, "diff", organism.hidden(d.diff))
		strings.write_byte(&b, '}')
	}
	if rest := ours[len(listed):]; len(rest) > 0 {
		fmt.sbprintf(&b, `,{{"kind":"more","count":%d,"wrote":[`, len(rest))
		for d in rest[:min(len(rest), NAMED_FILES)] {
			wire.comma(&b)
			strings.write_byte(&b, '{')
			write_change(&b, d)
			strings.write_byte(&b, '}')
		}
		strings.write_string(&b, "]}")
	}
	strings.write_string(&b, "]}")
	sync.guard(&s.lock)
	// Losing it costs a line on the screen.
	record(s, {turn = span.turn, kind = CHANGED, payload = strings.to_string(b)})
}

@(private)
write_change :: proc(b: ^strings.Builder, d: git.Difference) {
	wire.str_member(b, "what", d.path)
	wire.str_member(b, "was", d.before)
	wire.str_member(b, "left", d.after)
}

// Written is a file as steps have it: its path as they name it, and what it held
// before and after, empty where it was not there or where that was not noted.
Written :: struct {
	path, was, left: string,
}

// written is the files that an event's steps wrote, in order.
written :: proc(about: wire.Value) -> []Written {
	files := make([dynamic]Written)
	for step in wire.array(about, "steps") {
		switch wire.str(step, "kind") {
		case "edited", "created", "deleted":
			append(&files, Written{wire.str(step, "what"), wire.str(step, "was"), wire.str(step, "left")})
		case "more":
			for file in wire.array(step, "wrote") {
				append(&files, Written{wire.str(file, "what"), wire.str(file, "was"), wire.str(file, "left")})
			}
		}
	}
	return files[:]
}

// Trace is what the turns of a session did to a file, the oldest first: what it
// was before each that wrote it and after, as blobs byte by byte.
Trace :: [dynamic][2]string

// traces is that of every file whose changes are in the session's files now, by
// its path within root, which is a real path.
traces :: proc(s: ^Session, root: string) -> (found: map[string]Trace, problem: string) {
	args := make([dynamic]store.Arg, context.temp_allocator)
	append(&args, s.files, s.files)
	seen := visible(s, &args)
	events: []store.Event
	events, problem = store.events(s.log, fmt.tprintf("%s select %s from events e join chain on chain.turn = e.turn where %s and e.kind in ('" + RESULT + "', '" + CHANGED + "') order by depth desc, e.seq", FILES_CHAIN, store.EVENT_COLUMNS, seen), ..args[:])
	if problem != "" {
		return
	}
	folder := s.copies.path if s.has_copies else s.folder
	turn := ""
	written_in := make(map[string]bool, context.temp_allocator)
	for event in events {
		if event.turn != turn {
			turn = event.turn
			clear(&written_in)
		}
		about, _ := wire.parse(event.payload)
		for file in written(about) {
			path := path_within(root, folder if event.kind == CHANGED else s.folder, file.path)
			trace := found[path]
			if !written_in[path] {
				append(&trace, [2]string{file.was, file.left})
				written_in[path] = true
			} else {
				last := &trace[len(trace) - 1]
				last[1] = file.left
				if event.kind == CHANGED {
					// From before the turn, and so from before its first step too.
					last[0] = file.was
				}
			}
			found[path] = trace
		}
	}
	return
}

// path_within is where a path that code in `folder` named is in root, which is a
// real path; one that is not in it stays as it is.
path_within :: proc(root, folder, path: string) -> string {
	whole := sys.slashes(path)
	if path == "~" || strings.has_prefix(path, "~/") {
		whole = fmt.tprintf("%s%s", sys.own_home(), path[1:])
	} else if !sys.is_absolute(path) {
		whole = fmt.tprintf("%s/%s", folder, whole)
	}
	at := strings.last_index_byte(whole, '/')
	// The file itself may be gone, or be a link.
	if parent, there := sys.real_path(whole[:max(at, 1)]); there {
		whole = fmt.tprintf("%s/%s", strings.trim_suffix(sys.slashes(parent), "/"), whole[at + 1:])
	}
	inside := fmt.tprintf("%s/", strings.trim_suffix(root, "/"))
	if strings.has_prefix(whole, inside) {
		return whole[len(inside):]
	}
	return whole
}
