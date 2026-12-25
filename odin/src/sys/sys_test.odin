package sys

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:sync"
import "core:testing"
import "core:thread"

@(test)
a_folder_many_make_at_once_is_there_for_each :: proc(t: ^testing.T) {
	Race :: struct {
		root:   string,
		gate:   sync.Barrier,
		failed: int,
	}
	RACERS :: 4
	race: Race
	race.root, _ = os.make_directory_temp("", "nc-folders-*", context.allocator)
	defer delete(race.root)
	defer os.remove_all(race.root)
	sync.barrier_init(&race.gate, RACERS)
	racers: [RACERS]^thread.Thread
	for &racer in racers {
		racer = thread.create_and_start_with_data(&race, proc(data: rawptr) {
			race := (^Race)(data)
			for round in 0 ..< 50 {
				path := fmt.tprintf("%s/%d/a/b/c", race.root, round)
				sync.barrier_wait(&race.gate)
				if make_folders(path) != nil || !os.is_directory(path) {
					sync.atomic_add(&race.failed, 1)
				}
			}
		})
	}
	for racer in racers {
		thread.destroy(racer)
	}
	testing.expect_value(t, race.failed, 0)

	file := fmt.tprintf("%s/file", race.root)
	testing.expect_value(t, os.write_entire_file(file, ""), nil)
	testing.expect(t, make_folders(file) != nil)
	testing.expect(t, make_folders(fmt.tprintf("%s/below", file)) != nil)
}

@(test)
threads_set_apart_each_have_their_data :: proc(t: ^testing.T) {
	Sum :: struct {
		total: int,
		left:  sync.Wait_Group,
	}
	Part :: struct {
		sum: ^Sum,
		n:   int,
	}
	sum: Sum
	sync.wait_group_add(&sum.left, 500)
	// Nothing of a thread is the caller's, whose allocator may be emptied first.
	context.allocator = runtime.panic_allocator()
	for n in 1 ..= 500 {
		started := apart(Part{&sum, n}, proc(part: Part) {
			sync.atomic_add(&part.sum.total, part.n)
			sync.wait_group_done(&part.sum.left)
		})
		testing.expect(t, started)
	}
	sync.wait_group_wait(&sum.left)
	testing.expect_value(t, sum.total, 500 * 501 / 2)
}
