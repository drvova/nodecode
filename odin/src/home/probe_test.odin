#+build windows
package home

// A probe for a hang on Windows, to be removed once it is understood.

import "../proc_run"
import "core:fmt"
import "core:sync"
import "core:testing"
import "core:thread"
import "core:time"

PROBE_LANES, PROBE_ROUNDS :: 6, 25
probe_since: [PROBE_LANES]i64
probe_round: [PROBE_LANES]i64
probe_slowest: [PROBE_LANES]time.Duration
probe_stuck: int

@(test)
probe_a_login_shell :: proc(t: ^testing.T) {
	lanes: [PROBE_LANES]^thread.Thread
	for &lane, i in lanes {
		lane = thread.create_and_start_with_poly_data(i, proc(i: int) {
			for round in 0 ..< PROBE_ROUNDS {
				sync.atomic_store(&probe_round[i], i64(round))
				sync.atomic_store(&probe_since[i], time.now()._nsec)
				began := time.tick_now()
				r := proc_run.run({argv = {"sh", "-lc" if i % 2 == 0 else "-c", "echo sk-1" if round % 2 == 0 else "false hunter2"}, timeout = 25 * time.Second, stdout_only = true})
				took := time.tick_since(began)
				probe_slowest[i] = max(probe_slowest[i], took)
				if r.ending != .Exited {
					sync.atomic_add(&probe_stuck, 1)
					fmt.eprintfln("PROBE lane %d round %d: %v exit %d in %v, %q", i, round, r.ending, r.exit_code, took, r.output)
				}
				delete(r.output)
				free_all(context.temp_allocator)
			}
			sync.atomic_store(&probe_since[i], 0)
		})
	}
	told := false
	for {
		time.sleep(200 * time.Millisecond)
		going := false
		for i in 0 ..< PROBE_LANES {
			going |= !thread.is_done(lanes[i])
			if since := sync.atomic_load(&probe_since[i]); since != 0 && time.now()._nsec - since > i64(9 * time.Second) && !told {
				told = true
				r := proc_run.run({argv = {"powershell", "-NoProfile", "-Command", "Get-CimInstance Win32_Process | Where-Object {$_.Name -notmatch 'svchost'} | ForEach-Object { \"$($_.ProcessId) $($_.ParentProcessId) $($_.CreationDate.ToString('HH:mm:ss.fff')) t=$($_.ThreadCount) cpu=$($_.UserModeTime) $($_.Name) $($_.CommandLine)\" }"}, timeout = 60 * time.Second})
				fmt.eprintfln("PROBE stuck: lane %d round %d\n%s\nPROBE end", i, sync.atomic_load(&probe_round[i]), r.output)
			}
		}
		if !going {
			break
		}
	}
	for lane in lanes {
		thread.destroy(lane)
	}
	testing.expectf(t, probe_stuck == 0 && !told, "PROBE %d stuck, slowest %v", probe_stuck, probe_slowest)
}
