package service

import "core:os"
import "core:strings"
import "core:sys/posix"

// notify tells the service manager how this process stands. It does nothing in
// one that no manager started.
notify :: proc(message: string) {
	path := os.get_env("NOTIFY_SOCKET", context.temp_allocator)
	at: posix.sockaddr_un
	at.sun_family = .UNIX
	if path == "" || len(path) >= len(at.sun_path) {
		return
	}
	copy(at.sun_path[:], transmute([]u8)path)
	length := size_of(at.sun_family) + len(path) + 1
	if path[0] == '@' {
		// A name of the kernel's own, which is as long as it is.
		at.sun_path[0] = 0
		length -= 1
	}
	fd := posix.socket(.UNIX, .DGRAM)
	if fd == -1 {
		return
	}
	defer posix.close(fd)
	text := strings.clone_to_cstring(message, context.temp_allocator)
	posix.sendto(fd, rawptr(text), len(message), {}, (^posix.sockaddr)(&at), posix.socklen_t(length))
}
