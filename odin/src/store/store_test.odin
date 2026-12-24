package store

import "core:fmt"
import "core:os"
import "core:testing"

@(test)
the_log_keeps_events_whole_or_not_at_all :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	folder, _ := os.make_directory_temp("", "nodecode-store-*", context.allocator)
	defer os.remove_all(folder)
	path := fmt.tprintf("%s/history.db", folder)
	s, problem := open(path)
	testing.expect_value(t, problem, "")

	odd := "tab\t nul\x00 bad\xff 雪"
	first: int
	first, problem = append_events(s, {{session = "s", turn = "t", kind = "turn.started", text = odd}, {session = "s", kind = "note"}})
	testing.expect_value(t, problem, "")
	testing.expect_value(t, first, 1)
	// A turn starts once. The event before the refused one is not kept either.
	_, problem = append_events(s, {{session = "s", kind = "note"}, {session = "s", turn = "t", kind = "turn.started"}})
	testing.expect(t, problem != "")
	close(s)

	s, problem = open(path)
	testing.expect_value(t, problem, "")
	found: []Event
	found, problem = events(s, "select " + EVENT_COLUMNS + " from events e where e.session = ? and e.seq < ? order by e.seq", "s", 100)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(found), 2)
	testing.expect_value(t, found[0].text, odd)
	testing.expect_value(t, found[1].turn, "")
	info, _ := os.stat(path, context.allocator)
	testing.expect_value(t, info.mode if ODIN_OS != .Windows else {.Read_User, .Write_User}, os.Permissions{.Read_User, .Write_User})

	testing.expect_value(t, script(s, "pragma user_version = 99"), "")
	close(s)
	_, problem = open(path)
	testing.expect(t, problem != "", "a newer build's log was opened")
}
