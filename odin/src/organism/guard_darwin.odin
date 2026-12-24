package organism

import "core:c"

foreign import lib "system:System"

@(private)
Dl_Info :: struct {
	file:   cstring,
	base:   rawptr,
	symbol: cstring,
	at:     rawptr,
}

@(private, default_calling_convention = "c")
foreign lib {
	dladdr :: proc(address: rawptr, info: ^Dl_Info) -> c.int ---
}

// The parts of <mach-o/loader.h> that say how long a library's code is.
@(private)
Mach_Header :: struct {
	magic:                                              u32,
	cputype, cpusubtype:                                i32,
	filetype, command_count, command_size, flags, rest: u32,
}
@(private)
Load_Command :: struct {
	kind, size: u32,
}
@(private)
Segment :: struct {
	using command: Load_Command,
	name:          [16]byte,
	address, size_in_memory: u64,
}
@(private)
SEGMENT_64 :: 0x19

// program_counter reads where a thread was when a signal reached it: the
// ucontext_t of <sys/_types/_ucontext.h> points at the registers, which begin
// after 16 bytes about the fault.
@(private)
program_counter :: proc "contextless" (ucontext: rawptr) -> uintptr {
	registers := (^uintptr)(uintptr(ucontext) + 48)^ + 16
	when ODIN_ARCH == .arm64 {
		// After x0 to x28, fp, lr and sp.
		return (^uintptr)(registers + 32 * 8)^
	} else {
		// After rax to r15.
		return (^uintptr)(registers + 16 * 8)^
	}
}

// mapped is where the code of the library that `entry` belongs to lies in memory.
@(private)
mapped :: proc(path: string, entry: rawptr) -> (span: Range, found: bool) {
	info: Dl_Info
	if dladdr(entry, &info) == 0 || info.base == nil {
		return
	}
	low := uintptr(info.base)
	at := low + size_of(Mach_Header)
	for _ in 0 ..< (^Mach_Header)(info.base).command_count {
		segment := (^Segment)(at)
		// The code's own segment is the one that begins with the header.
		if segment.kind == SEGMENT_64 && string(cstring(&segment.name[0])) == "__TEXT" {
			return {low, low + uintptr(segment.size_in_memory)}, true
		}
		at += uintptr(segment.size)
	}
	return
}
