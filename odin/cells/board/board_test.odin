package board

import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "core:thread"
import "core:time"

START :: "2026-12-25 14:02:11"

// afresh is the cell as it starts over a folder.
afresh :: proc(data: string) {
	folder, opened = "", false
	boards, places = nil, nil
	open(data)
}

// One test, since the cell has one state.
@(test)
test_a_board :: proc(t: ^testing.T) {
	// A process that runs for ever keeps what it knows; the test only ends.
	context.allocator = context.temp_allocator
	data, _ := os.make_directory_temp("", "board-*", context.temp_allocator)
	defer os.remove_all(data)
	now, _ := time_of(START)
	later :: proc(now: time.Time, seconds: int) -> time.Time {
		return time.time_add(now, time.Duration(seconds) * time.Second)
	}
	afresh(data)

	// Who joins is told nothing of what was said before, and never its own words.
	_, _, problem := put("s-a", "s-a", "hello", now)
	testing.expect(t, strings.contains(problem, "on no board"), problem)
	enter("s-a", "dev", now)
	put("s-a", "s-a", "said before b came", now)
	enter("s-b", "dev", now)
	testing.expect_value(t, news("s-b"), "")
	testing.expect_value(t, news("s-a"), "")

	name, readers, _ := put("s-a", "s-a", "two\nlines", later(now, 5))
	testing.expect_value(t, name, "dev")
	testing.expect(t, len(readers) == 1 && readers[0] == "s-b", fmt.tprint(readers))
	put("s-b", "s-b", "mine", later(now, 6))
	heard := news("s-b")
	testing.expect(t, strings.has_prefix(heard, "[board dev: 1 new post; ") && strings.has_suffix(heard, "\n[2026-12-25 14:02:16Z] s-a: two\n  lines"), heard)
	testing.expect_value(t, news("s-b"), "")

	// The operator is none of the sessions.
	_, readers, _ = put("s-a", OPERATOR, "rebase", later(now, 7))
	testing.expect_value(t, len(readers), 2)
	testing.expect(t, strings.contains(news("s-a"), "operator: rebase"))

	// The same words again, and none.
	_, _, problem = put("s-a", OPERATOR, "rebase", later(now, 30))
	testing.expect(t, strings.contains(problem, "said once"), problem)
	_, _, problem = put("s-a", OPERATOR, "rebase", later(now, 90))
	testing.expect_value(t, problem, "")
	_, _, problem = put("s-a", "s-a", "", now)
	testing.expect(t, strings.contains(problem, "needs words"), problem)

	// A restart changes nothing: who is on it, and what each was told.
	afresh(data)
	testing.expect_value(t, board_of("s-b"), "dev")
	testing.expect_value(t, len(members_of("dev")), 2)
	heard = news("s-a")
	testing.expect(t, strings.contains(heard, "[board dev: 1 new post;") && strings.has_suffix(heard, "operator: rebase"), heard)
	testing.expect(t, strings.contains(news("s-b"), "2 new posts"))
	testing.expect_value(t, len(recent("dev", 10)), 5)

	// One board at a time, and none.
	enter("s-b", "ops", now)
	testing.expect_value(t, len(members_of("dev")), 1)
	left, _ := quit("s-b", now)
	testing.expect_value(t, left, "ops")
	afresh(data)
	testing.expect_value(t, board_of("s-b"), "")

	// An entry that a crash cut short costs itself alone.
	file, _ := os.open(file_of("dev"), {.Write, .Append})
	os.write_string(file, "[2026-12-25 14:0")
	os.close(file)
	afresh(data)
	enter("s-b", "dev", now)
	afresh(data)
	testing.expect_value(t, board_of("s-b"), "dev")

	// What is over the room is counted, not told, and the newest always is.
	long := strings.repeat("x", 1500)
	for i in 0 ..< 4 {
		put("s-a", "s-a", fmt.tprintf("%d %s", i, long), now)
	}
	heard = news("s-b")
	testing.expect(t, strings.contains(heard, "2 new posts, and 2 older in the file") && strings.contains(heard, "s-a: 3 x") && !strings.contains(heard, "s-a: 1 x"), heard)
	put("s-a", "s-a", strings.repeat("y", 9000), now)
	testing.expect(t, strings.contains(news("s-b"), "yyy"))

	// Posts of many threads are each whole, and none is told twice.
	writers: [4]^thread.Thread
	for &w, i in writers {
		w = thread.create_and_start_with_poly_data(i, proc(i: int) {
			for n in 0 ..< 50 {
				put("s-a", fmt.tprintf("s-w%d", i), fmt.tprintf("post %d\nof many", n), time.now())
			}
		})
	}
	got := 0
	for done := false; !done; {
		done = true
		for w in writers {
			done &&= thread.is_done(w)
		}
		got += strings.count(news("s-b"), "s-w")
	}
	for w in writers {
		thread.destroy(w)
	}
	got += strings.count(news("s-b"), "s-w")
	whole := 0
	for e in recent("dev", 200) {
		whole += 1 if strings.has_prefix(e.author, "s-w") && strings.has_suffix(e.text, "\nof many") else 0
	}
	testing.expect_value(t, whole, 200)
	testing.expect(t, got <= 200)
}

@(test)
test_a_mention_is_a_whole_id :: proc(t: ^testing.T) {
	testing.expect(t, mentions("@s-ab, run the tests", "s-ab"))
	testing.expect(t, mentions("see @S-AB.", "s-ab"))
	testing.expect(t, mentions("@s-abc and @s-ab", "s-ab"))
	testing.expect(t, !mentions("@s-abc", "s-ab"))
	testing.expect(t, !mentions("s-ab", "s-ab"))
}

@(test)
test_names :: proc(t: ^testing.T) {
	for name in ([]string{"dev", "a.b-c_1"}) {
		testing.expect(t, is_name(name), name)
	}
	for name in ([]string{"", "-dev", "../x", "Bad", "a b", strings.repeat("x", 41, context.temp_allocator)}) {
		testing.expect(t, !is_name(name), name)
	}
}

@(test)
test_a_wake_is_counted_by_its_own_words :: proc(t: ^testing.T) {
	testing.expect_value(t, counted("[board dev, wake 3: s-a named you in a post]"), 3)
	testing.expect_value(t, counted("hello"), 0)
}
