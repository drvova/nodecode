package cell

import "core:sync"
import "core:testing"
import "core:thread"
import "core:time"

@(private = "file")
fast, slow, later: int

// One test, since a cell has one thread.
@(test)
jobs_run_at_their_time_when_asked_and_until_the_end :: proc(t: ^testing.T) {
	runner := thread.create_and_start(proc() {
		jobs := [?]Job {
			{name = "fast", run = proc() {sync.atomic_add(&fast, 1)}, every = time.Millisecond},
			{name = "slow", run = proc() {sync.atomic_add(&slow, 1)}, every = time.Hour},
			{name = "later", run = proc() {
				sync.atomic_add(&later, 1)
				again("later", time.Hour)
			}, every = 0},
		}
		serve(nil, nil, jobs[:])
	})
	defer thread.destroy(runner)
	started()
	reach :: proc(n: ^int, to: int) -> bool {
		for _ in 0 ..< 1000 {
			if sync.atomic_load(n) >= to {
				return true
			}
			time.sleep(5 * time.Millisecond)
		}
		return false
	}
	testing.expect(t, reach(&fast, 5) && reach(&slow, 1) && reach(&later, 1))
	time.sleep(20 * time.Millisecond)
	testing.expect(t, sync.atomic_load(&slow) == 1 && sync.atomic_load(&later) == 1)
	again("slow")
	again("later", time.Millisecond)
	testing.expect(t, reach(&slow, 2) && reach(&later, 2))

	before := time.tick_now()
	halt(nil, true)
	thread.join(runner)
	testing.expect(t, time.tick_since(before) < END_LIMIT && !sleep(time.Hour))
}

@(test)
texts_are_cut_and_quoted_whole :: proc(t: ^testing.T) {
	testing.expect_value(t, clip("a\u00e9b", 4), "a\u00e9b")
	testing.expect_value(t, clip("a\u00e9b", 2), "a...")
	testing.expect_value(t, one_line(" a\n\tb  c "), "a b c")
	testing.expect_value(t, shell_word("it's"), `'it'\''s'`)
}
