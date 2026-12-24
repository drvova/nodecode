package proc_run

import "core:strings"
import "core:testing"
import "core:thread"
import "core:sync"
import "core:time"

@(private = "file")
sh :: proc(command: string, timeout: time.Duration = 0, cancel: ^bool = nil) -> Result {
	return run({argv = {"sh", "-c", command}, timeout = timeout, cancel = cancel}, context.temp_allocator)
}

@(test)
output_and_status_come_back :: proc(t: ^testing.T) {
	r := sh("echo out; echo err >&2; exit 3")
	testing.expect_value(t, r.output, "out\nerr\n")
	testing.expect_value(t, r.exit_code, 3)
	testing.expect_value(t, r.ending, Ending.Exited)
	testing.expect_value(t, run({argv = {"no-such-program-here"}}, context.temp_allocator).exit_code, 127)
	testing.expect_value(t, run({argv = {"pwd"}, directory = "/"}, context.temp_allocator).output, "/\n")
}

@(test)
a_background_grandchild_does_not_hold_the_call :: proc(t: ^testing.T) {
	started := time.tick_now()
	r := sh("sleep 20 & echo started")
	testing.expect_value(t, r.output, "started\n")
	testing.expect(t, time.tick_since(started) < 5 * time.Second)
}

@(test)
a_timeout_kills_the_whole_group :: proc(t: ^testing.T) {
	r := sh("sleep 31.4159 & sleep 31.4159", 200 * time.Millisecond)
	testing.expect_value(t, r.ending, Ending.Timed_Out)
	left := sh("sleep 0.1; ps -axo pid,ppid,pgid,stat,command | grep 'sleep 31[.]4159' || true")
	testing.expect_value(t, left.output, "")
}

@(test)
another_thread_cancels :: proc(t: ^testing.T) {
	cancel: bool
	th := thread.create_and_start_with_poly_data(&cancel, proc(cancel: ^bool) {
		time.sleep(100 * time.Millisecond)
		sync.atomic_store(cancel, true)
	})
	defer thread.destroy(th)
	r := sh("sleep 30", cancel = &cancel)
	testing.expect_value(t, r.ending, Ending.Cancelled)
}

@(test)
runaway_output_is_cut :: proc(t: ^testing.T) {
	r := sh("yes")
	testing.expect_value(t, r.ending, Ending.Output_Limit)
	testing.expect(t, strings.has_prefix(r.output, "y\ny\n"))
}
