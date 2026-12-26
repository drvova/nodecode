// package files is what cells and the host share for the files they keep.
package files

import "../sys"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// write replaces a file whole, or makes it with its folder. Where a link stands, it
// is the file that leads to. It is for its owner's eyes only, unless shared: then
// one that is there stays as open as it was, and a new one all may read.
write :: proc(path, text: string, shared := false) -> (problem: string) {
	if err := written(path, text, shared); err != nil {
		return fmt.aprintf("%s cannot be written: %v", path, err)
	}
	return ""
}

@(private)
written :: proc(path, text: string, shared: bool) -> (err: os.Error) {
	target := path
	if whole, there := sys.real_path(path); there {
		target = whole
	}
	if folder := target[:max(0, strings.last_index_byte(target, '/'))]; folder != "" && !os.is_directory(folder) {
		sys.make_folders(folder, os.Permissions_Default_Directory if shared else {.Read_User, .Write_User, .Execute_User}) or_return
	}
	mode := os.Permissions{.Read_User, .Write_User}
	if shared {
		mode += os.Permissions_Read_All
		if info, unknown := os.stat(target, context.temp_allocator); unknown == nil {
			mode = info.mode
		}
	}
	@(static)
	count: int
	beside := fmt.tprintf("%s.%d-%d.tmp", target, os.get_pid(), sync.atomic_add(&count, 1))
	if err = os.write_entire_file(beside, text, mode); err == nil {
		err = replace(beside, target)
	}
	if err != nil {
		os.remove(beside)
	}
	return
}

// replace puts a file, written beside another, in its place at once: who reads
// sees the old or the new, whole. Windows refuses while any program has the old
// one open, be it for a moment to read or to scan it, so there it tries again
// for two seconds; and there who opens it in the moment of the change is refused.
replace :: proc(beside, path: string) -> (err: os.Error) {
	started := time.tick_now()
	for {
		err = os.rename(beside, path)
		if ODIN_OS != .Windows || err != .Permission_Denied || time.tick_since(started) > 2 * time.Second {
			return
		}
		time.sleep(10 * time.Millisecond)
	}
}
