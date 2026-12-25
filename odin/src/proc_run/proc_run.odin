// proc_run runs a child process in a process group of its own, with its
// output captured and the whole group killable from another thread.
//
// core:os starts processes too, but offers no process group, and killing only
// `sh` leaves what it started running.
package proc_run

import "core:time"

OUTPUT_LIMIT :: 1_000_000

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
	// A file to read as standard input; else the child has none.
	input:     string,
	// 0 is OUTPUT_LIMIT.
	limit:     int,
	// Set to be given the output as it comes, in place of the result and with no
	// limit; or beside it, with `both`.
	on_output: proc(data: rawptr, piece: []byte),
	both:      bool,
	data:      rawptr,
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
	exit_code: int,
	ending:    Ending,
}
