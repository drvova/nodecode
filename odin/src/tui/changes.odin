package tui

import "../sys"
import "../git"
import "base:runtime"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// What git has to show in /review: read beside the loop, and once until it is
// asked for again.

@(private)
Reading :: struct {
	memory:       virtual.Arena,
	folder, name: string,
	stop:         bool,

	// Guards the rest, and what was read until it has ended.
	lock:         sync.Mutex,
	ended:        bool,
	// The review is closed or reads anew: whoever is last to look frees it.
	closed:       bool,

	// What was compared with what.
	title:        string,
	files:        []string,
	// Their file and places count from 0.
	lines:        []Review_Line,
	count:        int,
}

@(private)
start_reading :: proc(folder, name: string) -> ^Reading {
	context.allocator = runtime.heap_allocator()
	r := new(Reading)
	r.folder, r.name = strings.clone(folder), strings.clone(name)
	sys.apart(r, proc(r: ^Reading) {
		read_changes(r)
		free_all(context.temp_allocator)
		closed: bool
		{
			sync.guard(&r.lock)
			r.ended, closed = true, r.closed
		}
		if closed {
			forget_reading(r)
		} else {
			nudge()
		}
	})
	return r
}

@(private)
stop_reading :: proc(r: ^Reading) {
	if r == nil {
		return
	}
	ended: bool
	{
		sync.guard(&r.lock)
		sync.atomic_store(&r.stop, true)
		r.closed, ended = true, r.ended
	}
	if ended {
		forget_reading(r)
	}
}

@(private)
forget_reading :: proc(r: ^Reading) {
	context.allocator = runtime.heap_allocator()
	virtual.arena_destroy(&r.memory)
	delete(r.folder)
	delete(r.name)
	free(r)
}

@(private)
read_changes :: proc(r: ^Reading) {
	context.allocator = virtual.arena_allocator(&r.memory)
	lines := make([dynamic]Review_Line)
	tell :: proc(r: ^Reading, problem: string) {
		r.title = "Changes"
		r.lines = make([]Review_Line, 1)
		r.lines[0] = {kind = .Told, git = true, file = -1, text = problem}
	}
	if !os.is_directory(r.folder) {
		tell(r, fmt.aprintf("/review reads files on this machine only, and %s is not here", short_path(r.folder)))
		return
	}
	at, problem := git.find_repository(r.folder, &r.stop)
	if problem != "" {
		tell(r, fmt.aprintf("/review %s needs a git repository", r.name) if problem == git.NO_REPOSITORY else problem)
		return
	}
	compared: git.Comparison
	files: []git.Changed_File
	more: int
	if compared, problem = git.comparison(at, r.name); problem == "" {
		files, more, problem = git.read_changes(at, compared)
	}
	if problem != "" {
		tell(r, problem)
		return
	}
	r.count = len(files) + more
	r.files = make([]string, len(files))
	added, removed := 0, 0
	for file, i in files {
		r.files[i] = git.path_from(at, file.path)
		added += file.added
		removed += file.removed
		about := make([dynamic]string, context.temp_allocator)
		switch file.status {
		case 'A':
			append(&about, "new file")
		case 'D':
			append(&about, "deleted")
		case 'R':
			append(&about, fmt.tprintf("was %s", git.path_from(at, file.was)))
		case 'T':
			append(&about, "of another kind now")
		case 'U':
			append(&about, "in conflict")
		}
		quiet := file.lock || file.generated
		for known in ([]struct {
				is:   bool,
				said: string,
			}{{file.lock, "lock file"}, {file.generated, "generated"}, {file.module, "a repository of its own"}, {file.binary, "binary"}, {file.too_large, "too large to show"}}) {
			if known.is {
				append(&about, known.said)
			}
		}
		if len(about) == 0 && file.diff == "" {
			append(&about, "no line of it changed")
		}
		quiet &&= file.diff != ""
		append(&lines, Review_Line{kind = .File, git = true, file = i, text = r.files[i], about = strings.join(about[:], " · "), added = file.added, removed = file.removed, folds = quiet})
		append_diff(&lines, diff_lines(marked(file.diff)), {git = true, file = i, folded = quiet}, fresh = file.status == 'A')
	}
	if more > 0 {
		append(&lines, Review_Line{kind = .Told, git = true, file = -1, text = fmt.aprintf("and %d more file%s", more, "" if more == 1 else "s")})
	}
	if r.count == 0 {
		tell(r, "nothing is changed")
	} else {
		number_lines(lines[:])
		r.lines = lines[:]
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s · %d file%s", one_line(compared.about), r.count, "" if r.count == 1 else "s")
	if added > 0 {
		fmt.sbprintf(&b, " · +%d", added)
	}
	if removed > 0 {
		fmt.sbprintf(&b, "%s−%d", " " if added > 0 else " · ", removed)
	}
	r.title = strings.to_string(b)
}

// review_again has git read what there is now. What is on the sheet stays until then.
@(private)
review_again :: proc(app: ^App) {
	v := app.dialog.review
	stop_reading(v.reading)
	v.reading = start_reading(app.where_ if app.where_ != "" else app.folder, v.asked)
	if v.read_last == nil {
		lines := make([]Review_Line, 1, virtual.arena_allocator(&v.memory))
		lines[0] = {kind = .Told, git = true, file = -1, text = "reading the changes ..."}
		put_changes(v, nil, lines)
	}
}

// settle_reading shows what was read, once it was. A comment under way is
// written to its end first.
@(private)
settle_reading :: proc(v: ^Review) {
	r := v.reading
	if r == nil || v.writing {
		return
	}
	{
		sync.guard(&r.lock)
		if !r.ended {
			return
		}
	}
	v.reading = nil
	put_changes(v, r.files, r.lines)
	stop_reading(v.read_last)
	v.read_last = r
}

// put_changes has these lines in place of those read before. The comments go
// with the text they are on, and are kept for the message where that is gone.
@(private)
put_changes :: proc(v: ^Review, files: []string, lines: []Review_Line) {
	context.allocator = virtual.arena_allocator(&v.memory)
	own, own_files := len(v.lines), len(v.files)
	for own > 0 && v.lines[own - 1].git {
		own -= 1
	}
	if own < len(v.lines) {
		own_files = v.own_files
	}
	v.own_files = own_files
	all := slice.clone(files)
	all = slice.concatenate([][]string{v.files[:own_files], all})
	made := make([]Review_Line, own + len(lines))
	copy(made, v.lines[:own])
	for line in lines {
		line := line
		line.places += own
		line.file += own_files if line.file >= 0 else 0
		made[line.places[int(v.side > 0)]] = line
	}
	// find is where a line is now, the nearest if its text is there more than once.
	find :: proc(v: ^Review, files: []string, made: []Review_Line, line: Review_Line) -> int {
		best, far := -1, max(int)
		if line.file < 0 {
			return -1
		}
		for other, i in made {
			if !other.git || other.kind != line.kind || other.file < 0 || other.code.sign != line.code.sign || other.code.text != line.code.text || files[other.file] != v.files[line.file] {
				continue
			}
			if apart := abs(other.code.number - line.code.number); apart < far {
				best, far = i, apart
			}
		}
		return best
	}
	chosen := own
	if v.chosen < own {
		chosen = v.chosen
	} else if v.chosen < len(v.lines) {
		if at := find(v, all, made, v.lines[v.chosen]); at >= 0 {
			chosen = at
		}
	}
	for line in v.lines[own:] {
		if line.note == "" {
			continue
		}
		if at := find(v, all, made, line); at >= 0 && made[at].note == "" {
			made[at].note = line.note
			if made[at].folded {
				unfold_file(made, made[at].file)
			}
		} else {
			append(&v.orphans, strings.clone(noted_line(v, line)))
			delete(line.note, v.notes)
		}
	}
	v.files, v.lines = all, made
	v.top, v.chosen = min(v.top, chosen), chosen
	if v.git && !(can_comment(made[chosen].kind) && in_review(v, made[chosen])) {
		stand_on_line(v, own, 1)
	}
}

// unfold_file shows a file whose lines were left out as nobody reads them.
@(private)
unfold_file :: proc(lines: []Review_Line, file: int) {
	for &line in lines {
		if line.git && line.file == file {
			line.folded = false
		}
	}
}
