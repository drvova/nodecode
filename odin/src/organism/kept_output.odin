package organism

import "../proc_run"
import "../sys"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// What is printed past what the model reads of it is kept whole in a file for a
// while, HOME/odin/outputs/SESSION/EVAL-N.txt, and the model is told where.

@(private = "file")
OUTPUTS_AGE :: 7 * 24 * time.Hour
@(private = "file")
OUTPUTS_BYTES :: 200_000_000
@(private = "file")
OWNER_ALONE :: os.Permissions{.Read_User, .Write_User}

// Held while a file is made or cleared away, so that no folder goes from under one.
@(private = "file")
outputs_lock: sync.Mutex

// keep_output writes a text whole and answers where, in temporary memory; empty
// when it could not, or nothing is to be kept.
@(private)
keep_output :: proc(e: ^Eval, text: string) -> (path: string) {
	file: ^os.File
	if file, path = output_file(e); file == nil {
		return ""
	}
	n, err := os.write_string(file, text)
	if closed := os.close(file); err != nil || n < len(text) || closed != nil {
		os.remove(path)
		return ""
	}
	sweep_outputs(e.seat.organism.outputs)
	return
}

// hide_spilled takes the secrets out of the file of a command that printed too
// much, and out of both ends of it, where one may be cut in two. It is false when
// the file could not be read or written again, and is then gone.
@(private)
hide_spilled :: proc(path: string, r: ^proc_run.Result) -> (kept: bool) {
	data, unread := os.read_entire_file(path, context.allocator)
	defer delete(data)
	if unread != nil {
		os.remove(path)
		return false
	}
	safe := hidden(string(data))
	if raw_data(safe) == raw_data(data) {
		return true
	}
	defer delete(safe)
	unwritten := os.write_entire_file(path, safe)
	if unwritten != nil {
		os.remove(path)
	}
	delete(r.output)
	delete(r.tail)
	r.output = strings.clone(safe[:boundary(safe, min(proc_run.SPILL_ENDS, len(safe)))])
	from := boundary(safe, max(len(safe) - proc_run.SPILL_ENDS, len(r.output)))
	r.tail = strings.clone(safe[from:])
	r.cut = from - len(r.output)
	return unwritten == nil
}

// output_file is a new file for something the evaluation printed, or nil. The
// numbers of a session's evaluations begin anew when it is loaded again, so it
// takes the first name that is free.
@(private)
output_file :: proc(e: ^Eval) -> (file: ^os.File, path: string) {
	o := e.seat.organism
	if o.outputs == "" {
		return
	}
	of := e.seat.session
	if of == "" {
		of = e.cell.name if e.cell != nil else "none"
	}
	folder := fmt.tprintf("%s/%s", o.outputs, of)
	sync.guard(&outputs_lock)
	if sys.make_folders(folder, OWNER_ALONE + {.Execute_User}) != nil {
		return
	}
	for n in 1 ..= 10_000 {
		path = fmt.tprintf("%s/%d-%d.txt", folder, e.id, n)
		err: os.Error
		if file, err = os.open(path, {.Write, .Create, .Excl}, OWNER_ALONE); err == nil {
			return
		}
		if err != .Exist {
			break
		}
	}
	return nil, ""
}

// sweep_outputs clears away the files that are too old, and the oldest of the
// rest while they are too many bytes, with the folders this leaves empty.
@(private)
sweep_outputs :: proc(outputs: string, most: i64 = OUTPUTS_BYTES) {
	sync.guard(&outputs_lock)
	files := make([dynamic]os.File_Info, context.temp_allocator)
	folders, _ := os.read_all_directory_by_path(outputs, context.temp_allocator)
	bytes: i64
	for folder in folders {
		if folder.type != .Directory {
			continue
		}
		inside, _ := os.read_all_directory_by_path(folder.fullpath, context.temp_allocator)
		for file in inside {
			append(&files, file)
			bytes += file.size
		}
	}
	slice.sort_by(files[:], proc(a, b: os.File_Info) -> bool {
		return time.diff(a.modification_time, b.modification_time) > 0
	})
	now := time.now()
	for file in files {
		if bytes <= most && time.diff(file.modification_time, now) <= OUTPUTS_AGE {
			break
		}
		if os.remove(file.fullpath) == nil {
			bytes -= file.size
		}
	}
	for folder in folders {
		if folder.type == .Directory {
			// It refuses while something is in it.
			os.remove(folder.fullpath)
		}
	}
}

// cut_mark stands where a text was cut, and says where the whole of it is.
@(private)
cut_mark :: proc(bytes: int, path: string) -> string {
	if path == "" {
		return fmt.tprintf("[... %d bytes cut; print less, or write it to a file ...]", bytes)
	}
	return fmt.tprintf("[... %d bytes cut; all of it is in %s ...]", bytes, path)
}

// clipped keeps the head and the tail of a text over RESULT_LIMIT.
@(private)
clipped :: proc(text: string, path := "") -> string {
	if len(text) <= RESULT_LIMIT {
		return text
	}
	head := boundary(text, RESULT_LIMIT * 3 / 4)
	tail := boundary(text, len(text) - RESULT_LIMIT / 4)
	return fmt.aprintf("%s\n%s\n%s", text[:head], cut_mark(tail - head, path), text[tail:])
}

// How often a line is repeated before it is told as a number.
@(private = "file")
REPEATED :: 4

// plain is a printed text without what only a terminal understands: escape
// sequences and control bytes go, a line that was written over keeps its last
// state, and a line that comes again and again is told once and counted.
@(private)
plain :: proc(text: string) -> string {
	bare := strings.builder_make(0, len(text), context.temp_allocator)
	for i := 0; i < len(text); {
		c := text[i]
		switch {
		case c == 0x1b:
			i += escape_length(text[i:])
			continue
		case c >= 0x20 && c != 0x7f, c == '\t', c == '\n', c == '\r':
			strings.write_byte(&bare, c)
		}
		i += 1
	}
	rest := strings.to_string(bare)
	open := !strings.has_suffix(rest, "\n")
	b := strings.builder_make(0, len(rest) + 2)
	last, last_end: string
	times := 0
	flush :: proc(b: ^strings.Builder, line, end: string, times: int) {
		for _ in 0 ..< (1 if times >= REPEATED else times) {
			strings.write_string(b, line)
			strings.write_string(b, end)
		}
		if times >= REPEATED {
			fmt.sbprintf(b, "[the same line %d more times]%s", times - 1, end)
		}
	}
	for len(rest) > 0 {
		line, _, after := strings.partition(rest, "\n")
		rest = after
		end := "\r\n" if strings.has_suffix(line, "\r") && (rest != "" || !open) else "\n"
		line = strings.trim_right(line, "\r")
		line = line[strings.last_index_byte(line, '\r') + 1:]
		if times > 0 && line == last && (end == last_end || rest == "" && open) {
			times += 1
			continue
		}
		flush(&b, last, last_end, times)
		last, last_end, times = line, end, 1
	}
	flush(&b, last, last_end, times)
	said := strings.to_string(b)
	return strings.trim_suffix(strings.trim_suffix(said, "\n"), "\r") if open else said
}

// escape_length is how long the sequence is that a text begins with. One that is
// broken off ends ahead of what does not belong to it.
@(private = "file")
escape_length :: proc(text: string) -> int {
	if len(text) < 2 {
		return 1
	}
	at := 2
	switch text[1] {
	case '[':
		for at < len(text) && text[at] >= 0x20 && text[at] < 0x40 {
			at += 1
		}
		if at < len(text) && text[at] >= 0x40 && text[at] < 0x7f {
			at += 1
		}
	case ']', 'P', 'X', '^', '_':
		for at < len(text) && text[at] >= 0x20 {
			at += 1
		}
		if strings.has_prefix(text[at:], "\a") {
			at += 1
		} else if strings.has_prefix(text[at:], "\x1b\\") {
			at += 2
		}
	case 0x20 ..< 0x30:
		for at < len(text) && text[at] >= 0x20 && text[at] < 0x30 {
			at += 1
		}
		if at < len(text) && text[at] >= 0x30 && text[at] < 0x7f {
			at += 1
		}
	case 0x30 ..< 0x7f:
	case:
		return 1
	}
	return at
}
