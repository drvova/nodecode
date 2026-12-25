package programs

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
	testing.expect_value(t, run({argv = {"ls", "programs.odin"}, directory = #directory}, context.temp_allocator).output, "programs.odin\n")
	testing.expect_value(t, run({argv = {"ls"}, directory = "/no/such/folder"}, context.temp_allocator).exit_code, 126)
	testing.expect_value(t, run({argv = {"sh", "-c", `echo "$NC_ONE" "${NC_TWO-gone}"`}, environment = {"NC_ONE=a \"b\" c\\", "NC_TWO"}}, context.temp_allocator).output, "a \"b\" c\\ gone\n")
}

@(test)
errors_can_be_had_apart :: proc(t: ^testing.T) {
	r := run({argv = {"sh", "-c", "echo out; echo err >&2; exec >&-; echo more >&2; exit 3"}, errors = true}, context.temp_allocator)
	testing.expect_value(t, r.output, "out\n")
	testing.expect_value(t, r.errors, "err\nmore\n")
	testing.expect_value(t, r.exit_code, 3)
	testing.expect_value(t, run({argv = {"sh", "-c", "yes >&2"}, errors = true}, context.temp_allocator).ending, Ending.Output_Limit)
}

@(test)
what_it_leaves_behind_can_end_with_it :: proc(t: ^testing.T) {
	folder, _ := os.make_directory_temp("", "nc-*", context.temp_allocator)
	defer os.remove_all(folder)
	r := run({argv = {"sh", "-c", "sleep 60 & echo $!"}, directory = folder, whole = true}, context.temp_allocator)
	testing.expect_value(t, r.exit_code, 0)
	// Whoever is its parent now has yet to be told.
	for i := 0; i < 500; i += 1 {
		if run({argv = {"sh", "-c", fmt.tprintf("kill -0 %s", strings.trim_space(r.output))}}, context.temp_allocator).exit_code != 0 {
			return
		}
		state := run({argv = {"ps", "-o", "stat=", "-p", strings.trim_space(r.output)}}, context.temp_allocator).output
		if strings.has_prefix(state, "Z") {
			return
		}
		time.sleep(10 * time.Millisecond)
	}
	testing.fail(t)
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

// What a command that prints too much spills into.
@(private = "file")
Spill :: struct {
	path:  string,
	asked: int,
}

@(private = "file")
spilling :: proc(s: ^Spill, command: string) -> Result {
	return run({argv = {"sh", "-c", command}, data = s, spill = proc(data: rawptr) -> ^os.File {
			s := (^Spill)(data)
			s.asked += 1
			file, _ := os.open(s.path, {.Write, .Create, .Excl})
			return file
		}}, context.temp_allocator)
}

@(test)
output_past_the_limit_spills_into_a_file :: proc(t: ^testing.T) {
	folder, _ := os.make_directory_temp("", "nc-*", context.temp_allocator)
	defer os.remove_all(folder)
	size :: proc(path: string) -> i64 {
		info, err := os.stat(path, context.temp_allocator)
		return info.size if err == nil else -1
	}
	// Three bytes to a character, so that the ends fall inside one.
	many :: `awk 'BEGIN { for (i = 0; i < 1000000; i++) printf "\342\202\254"; print "." }'; exit 7`

	s := Spill{path = fmt.tprintf("%s/three", folder)}
	r := spilling(&s, many)
	testing.expect_value(t, r.ending, Ending.Exited)
	testing.expect_value(t, r.exit_code, 7)
	testing.expect_value(t, s.asked, 1)
	testing.expect_value(t, size(s.path), 3_000_002)
	testing.expect(t, r.spilled && len(r.output) + r.cut + len(r.tail) == 3_000_002)
	testing.expect(t, len(r.output) > SPILL_ENDS - 3 && len(r.output) % 3 == 0 && strings.has_prefix(r.output, "€"))
	testing.expect(t, len(r.tail) > SPILL_ENDS - 3 && strings.has_prefix(r.tail, "€") && strings.has_suffix(r.tail, "€.\n"))

	s = {path = fmt.tprintf("%s/twenty", folder)}
	r = spilling(&s, "yes 123456789 | head -c 20000000; sleep 20")
	testing.expect_value(t, r.ending, Ending.Output_Limit)
	testing.expect(t, r.spilled && strings.has_suffix(r.tail, "123456789\n"))
	testing.expect_value(t, size(s.path), SPILL_LIMIT)

	// With nowhere to put it, it is still read to its end.
	s = {path = fmt.tprintf("%s/none/there", folder)}
	r = spilling(&s, many)
	testing.expect(t, r.ending == .Exited && r.exit_code == 7 && !r.spilled && r.cut > 0)

	s = {path = fmt.tprintf("%s/little", folder)}
	r = spilling(&s, "echo a")
	testing.expect(t, r.output == "a\n" && r.cut == 0 && s.asked == 0)
}

@(test)
work_is_held_awake_once_and_let_go_once :: proc(t: ^testing.T) {
	Span :: struct {
		from, to: int,
	}
	// count goes through a minute in seconds, with work in those spans.
	count :: proc(work: ..Span) -> (takes, gives, first, last: int) {
		a: Awake
		for second in 0 ..< 60 {
			busy := false
			for w in work {
				busy |= second >= w.from && second < w.to
			}
			switch awake_due(&a, busy, time.Tick{i64(second) * i64(time.Second)}) {
			case .Take:
				takes += 1
				first = second
			case .Give:
				gives += 1
				last = second
			case .Nothing:
			}
		}
		return
	}
	takes, gives, first, last := count({2, 20}, {10, 30})
	testing.expect_value(t, [4]int{takes, gives, first, last}, [4]int{1, 1, 7, 35})
	// A short turn takes nothing, and a short pause gives nothing back.
	takes, gives, _, _ = count({2, 3})
	testing.expect_value(t, [2]int{takes, gives}, [2]int{0, 0})
	takes, gives, _, _ = count({2, 20}, {22, 40})
	testing.expect_value(t, [2]int{takes, gives}, [2]int{1, 1})
	// A question in between that waits longer does.
	takes, gives, _, _ = count({2, 20}, {40, 50})
	testing.expect_value(t, [2]int{takes, gives}, [2]int{2, 2})
}
