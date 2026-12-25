package files

import "core:fmt"
import "core:os"
import "core:testing"
import "core:thread"
import "core:time"

@(test)
a_file_is_written_whole :: proc(t: ^testing.T) {
	root, _ := os.make_directory_temp("", "nc-files-*", context.temp_allocator)
	defer os.remove_all(root)
	path := fmt.tprintf("%s/deep/in/kept", root)
	testing.expect_value(t, write(path, "one"), "")
	testing.expect_value(t, write(fmt.tprintf("%s/open", root), "one", shared = true), "")
	testing.expect_value(t, write(path, "two", shared = true), "")
	now, _ := os.read_entire_file(path, context.temp_allocator)
	testing.expect_value(t, string(now), "two")
	when ODIN_OS != .Windows {
		info, _ := os.stat(path, context.temp_allocator)
		testing.expect_value(t, info.mode, os.Permissions{.Read_User, .Write_User})
		testing.expect_value(t, os.symlink(path, fmt.tprintf("%s/link", root)), nil)
		testing.expect_value(t, write(fmt.tprintf("%s/link", root), "three"), "")
		now, _ = os.read_entire_file(path, context.temp_allocator)
		testing.expect_value(t, string(now), "three")
	}
	left, _ := os.read_all_directory_by_path(fmt.tprintf("%s/deep/in", root), context.temp_allocator)
	testing.expect_value(t, len(left), 1)
}

@(test)
a_file_that_is_being_read_is_replaced :: proc(t: ^testing.T) {
	root, _ := os.make_directory_temp("", "nc-files-*", context.temp_allocator)
	defer os.remove_all(root)
	path, beside := fmt.tprintf("%s/kept", root), fmt.tprintf("%s/kept.new", root)
	testing.expect_value(t, os.write_entire_file(path, "old"), nil)
	testing.expect_value(t, os.write_entire_file(beside, "new"), nil)
	reader, err := os.open(path)
	testing.expect_value(t, err, nil)
	closing := thread.create_and_start_with_poly_data(reader, proc(reader: ^os.File) {
		time.sleep(100 * time.Millisecond)
		os.close(reader)
	})
	defer thread.destroy(closing)
	testing.expect_value(t, replace(beside, path), nil)
	now, _ := os.read_entire_file(path, context.temp_allocator)
	testing.expect_value(t, string(now), "new")
}
