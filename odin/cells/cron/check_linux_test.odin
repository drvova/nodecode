#+build linux
package cron

import "core:testing"
import "core:time"

@(test)
a_check_ends_with_its_whole_group :: proc(t: ^testing.T) {
	run_check :: proc(command: string, limit: time.Duration) -> (Check, string) {
		check := Check{command = command, folder = "/", output = "cron-check-test.txt", limit = limit}
		perform(&check)
		return check, printed_by(&check)
	}
	check, printed := run_check("pwd; echo two >&2; exit 1", 20 * time.Second)
	testing.expect_value(t, check.code, 1)
	testing.expect_value(t, printed, "/\ntwo")
	// Its child would print once it was let go.
	began := time.tick_now()
	check, printed = run_check("(sleep 30; echo late) & echo $!; wait", 200 * time.Millisecond)
	testing.expect_value(t, check.problem, "took longer than check_timeout_seconds")
	testing.expect(t, time.tick_since(began) < 10 * time.Second)
}
