// package programs runs a child process in a process group of its own, with its
// output captured and the whole group killable from another thread.
//
// core:os starts processes too, but offers no process group, and killing only
// `sh` leaves what it started running.
package programs

import "core:os"
import "core:strings"
import "core:time"

OUTPUT_LIMIT :: 1_000_000
// Where a command that spills is ended, and how much of either end is given back.
SPILL_LIMIT :: 16_000_000
SPILL_ENDS :: 256_000

// How long output is still read after the child exits, for a grandchild that
// kept the pipe open: `server &` must not hold the call for the server's life.
@(private)
DRAIN_AFTER_EXIT :: 100 * time.Millisecond

Options :: struct {
	argv:      []string,
	directory: string,
	// NAME=value sets a variable for the child, NAME takes one away.
	environment: []string,
	// 0 waits for as long as the child runs.
	timeout:   time.Duration,
	// Set by another thread to kill the group.
	cancel:    ^bool,
	// Keeps stderr out of the output, for a caller that parses stdout.
	stdout_only: bool,
	// Has it apart, in the result's errors.
	errors:    bool,
	// What it leaves behind ends with it.
	whole:     bool,
	// A file to read as standard input; else the child has none.
	input:     string,
	// 0 is OUTPUT_LIMIT.
	limit:     int,
	// Set to be given the output as it comes, in place of the result and with no
	// limit; or beside it, with `both`.
	on_output: proc(data: rawptr, piece: []byte),
	both:      bool,
	data:      rawptr,
	// Set to go on past the limit, up to SPILL_LIMIT. It is asked once, when the
	// limit is passed, for a file to put all of the output into, and may have none
	// to give; run closes it. The result is then the output's two ends.
	spill:     proc(data: rawptr) -> ^os.File,
}

Ending :: enum {
	Exited,
	Not_Started,
	Timed_Out,
	Cancelled,
	Output_Limit,
}

Result :: struct {
	output:    string,
	errors:    string,
	exit_code: int,
	ending:    Ending,
	// Of one that spilled: the end of its output, how many bytes lie between
	// that and `output`, and whether the file has them all.
	tail:      string,
	cut:       int,
	spilled:   bool,
}

TOO_MUCH :: "it printed too much"

// trouble is why a program did not end by itself, or empty.
trouble :: proc(r: Result) -> string {
	switch r.ending {
	case .Exited:
	case .Not_Started:
		return "it could not be started"
	case .Timed_Out:
		return "it took too long"
	case .Cancelled:
		return "it was stopped"
	case .Output_Limit:
		return TOO_MUCH
	}
	return ""
}

// Taken is what was read of a child's output so far.
@(private)
Taken :: struct {
	out:      strings.Builder,
	errors:   [dynamic]byte,
	total:    int,
	// The rest is for one that spills.
	spilling: bool,
	file:     ^os.File,
	tail:     [dynamic]byte,
}

// take_error keeps what came of the errors, as far as the limit goes.
@(private)
take_error :: proc(t: ^Taken, options: Options, piece: []byte) -> bool {
	append(&t.errors, ..piece)
	return len(t.errors) <= (options.limit if options.limit > 0 else OUTPUT_LIMIT)
}

// take keeps what came, and is false when that is too much.
@(private)
take :: proc(t: ^Taken, options: Options, piece: []byte) -> bool {
	if options.on_output != nil {
		options.on_output(options.data, piece)
		if !options.both {
			return true
		}
	}
	piece := piece
	t.total += len(piece)
	limit := options.limit if options.limit > 0 else OUTPUT_LIMIT
	if !t.spilling {
		strings.write_bytes(&t.out, piece)
		if t.total <= limit || options.spill == nil {
			return t.total <= limit
		}
		t.spilling = true
		t.file = options.spill(options.data)
		piece = t.out.buf[:]
	}
	if over := t.total - SPILL_LIMIT; over > 0 {
		piece = piece[:max(len(piece) - over, 0)]
	}
	if t.file != nil {
		if n, err := os.write(t.file, piece); err != nil || n < len(piece) {
			os.close(t.file)
			t.file = nil
		}
	}
	append(&t.tail, ..piece[max(len(piece) - SPILL_ENDS, 0):])
	// Twice what is kept, so that not every piece moves all of it.
	if over := len(t.tail) - SPILL_ENDS; over > SPILL_ENDS {
		remove_range(&t.tail, 0, over)
	}
	return t.total <= SPILL_LIMIT
}

// taken is the result's part of what was read. No character is split.
@(private)
taken :: proc(t: ^Taken) -> (r: Result) {
	r.output, r.errors = strings.to_string(t.out), string(t.errors[:])
	if !t.spilling {
		return
	}
	if t.file != nil {
		r.spilled = os.close(t.file) == nil
	}
	head := min(SPILL_ENDS, len(r.output))
	for head > 0 && head < len(r.output) && r.output[head] & 0xc0 == 0x80 {
		head -= 1
	}
	r.output = r.output[:head]
	from := max(len(t.tail) - SPILL_ENDS, 0)
	for from < len(t.tail) && t.tail[from] & 0xc0 == 0x80 {
		from += 1
	}
	remove_range(&t.tail, 0, from)
	r.tail = string(t.tail[:])
	r.cut = min(t.total, SPILL_LIMIT) - len(r.output) - len(r.tail)
	return
}
