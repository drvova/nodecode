// package files is what cells and the host share for the files they keep.
package files

import "core:os"
import "core:time"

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
