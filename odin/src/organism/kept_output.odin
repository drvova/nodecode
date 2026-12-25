package organism

import "../sys"
import "core:fmt"
import "core:os"
import "core:slice"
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
