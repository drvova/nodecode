package proc_run

import "../sys"
import "core:fmt"
import "core:os"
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
	testing.expect_value(t, run({argv = {"ls", "proc_run.odin"}, directory = #directory}, context.temp_allocator).output, "proc_run.odin\n")
	testing.expect_value(t, run({argv = {"ls"}, directory = "/no/such/folder"}, context.temp_allocator).exit_code, 126)
	testing.expect_value(t, run({argv = {"sh", "-c", `echo "$NC_ONE" "${NC_TWO-gone}"`}, environment = {"NC_ONE=a \"b\" c\\", "NC_TWO"}}, context.temp_allocator).output, "a \"b\" c\\ gone\n")
}

@(test)
a_detached_program_that_is_not_there_is_told :: proc(t: ^testing.T) {
	nowhere := sys.nowhere()
	defer sys.close(nowhere)
	testing.expect(t, !detach({"no-such-program-here"}, ".", nowhere, nowhere, nowhere))
	testing.expect(t, detach({"sh", "-c", "exit 0"}, ".", nowhere, nowhere, nowhere))
}

@(test)
a_background_grandchild_does_not_hold_the_call :: proc(t: ^testing.T) {
	started := time.tick_now()
	r := sh("sleep 20 & echo started")
	testing.expect_value(t, r.output, "started\n")
	testing.expect(t, time.tick_since(started) < 15 * time.Second)
}

@(test)
a_timeout_kills_the_whole_group :: proc(t: ^testing.T) {
	folder, _ := os.make_directory_temp("", "nc-*", context.temp_allocator)
	defer os.remove_all(folder)
	r := run({argv = {"sh", "-c", "(sleep 1; echo late >late) & sleep 30"}, directory = folder, timeout = 200 * time.Millisecond}, context.temp_allocator)
	testing.expect_value(t, r.ending, Ending.Timed_Out)
	time.sleep(1500 * time.Millisecond)
	testing.expect(t, os.is_directory(folder) && !os.exists(fmt.tprintf("%s/late", folder)))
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
