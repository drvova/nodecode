package organism

import "base:intrinsics"
import "core:os"
import "core:strconv"
import "core:strings"

// program_counter reads where a thread was when a signal reached it. The
// offsets are the kernel's ABI for each processor. 0 where it is not known,
// which leaves a busy loop there unstoppable but breaks nothing.
@(private)
program_counter :: proc "contextless" (ucontext: rawptr) -> uintptr {
	when ODIN_ARCH == .amd64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 168))
	} else when ODIN_ARCH == .arm64 {
		return intrinsics.unaligned_load((^uintptr)(uintptr(ucontext) + 440))
	} else {
		return 0
	}
}

// mapped is where the library at `path` lies in memory.
@(private)
mapped :: proc(path: string, entry: rawptr) -> (span: Range, found: bool) {
	maps, err := os.read_entire_file("/proc/self/maps", context.temp_allocator)
	if err != nil {
		return
	}
	span = {max(uintptr), 0}
	rest := string(maps)
	for line in strings.split_lines_iterator(&rest) {
		if !strings.has_suffix(line, path) {
			continue
		}
		bounds, _, _ := strings.partition(line, " ")
		low, _, high := strings.partition(bounds, "-")
		from, _ := strconv.parse_u64(low, 16)
		to, _ := strconv.parse_u64(high, 16)
		span.low = min(span.low, uintptr(from))
		span.high = max(span.high, uintptr(to))
	}
	return span, span.high > 0
}
