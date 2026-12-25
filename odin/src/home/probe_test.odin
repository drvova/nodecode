#+build windows
package home

// A probe for a hang on Windows, to be removed once it is understood.

import "../proc_run"
import "core:fmt"
import "core:sync"
import "core:testing"
import "core:thread"
import "core:time"

probe_round, probe_since: i64
probe_ended: bool

@(test)
probe_a_login_shell :: proc(t: ^testing.T) {
	watch := thread.create_and_start(proc() {
		told := 0
		for !sync.atomic_load(&probe_ended) {
			time.sleep(200 * time.Millisecond)
			if since := sync.atomic_load(&probe_since); since != 0 && time.now()._nsec - since > i64(9 * time.Second) && told < 2 {
				told += 1
				r := proc_run.run({argv = {"powershell", "-NoProfile", "-Command", "Get-CimInstance Win32_Process | Where-Object {$_.Name -match 'sh|git|home|conhost|msys|cyg|locale|id.exe|tty'} | ForEach-Object { \"$($_.ProcessId) $($_.ParentProcessId) $($_.CreationDate.ToString('HH:mm:ss.fff')) t=$($_.ThreadCount) cpu=$($_.UserModeTime) $($_.CommandLine)\" }"}, timeout = 60 * time.Second})
				fmt.eprintfln("PROBE stuck in round %d\n%s\nPROBE end", sync.atomic_load(&probe_round), r.output)
				time.sleep(5 * time.Second)
			}
		}
	})
	for words, i in ([]string{"-lc", "-c", "-lc", "-c", "-lc", "-c", "-lc", "-c", "-lc", "-c", "-lc", "-c"}) {
		sync.atomic_store(&probe_round, i64(i))
		sync.atomic_store(&probe_since, time.now()._nsec)
		began := time.tick_now()
		r := proc_run.run({argv = {"sh", words, "echo sk-1"}, timeout = 25 * time.Second, stdout_only = true})
		fmt.eprintfln("PROBE round %d %s: %v exit %d in %v, %q", i, words, r.ending, r.exit_code, time.tick_since(began), r.output)
	}
	sync.atomic_store(&probe_ended, true)
	thread.destroy(watch)
}
