package chrome

import "core:crypto/hash"
import "core:fmt"
import "core:net"
import "core:os"
import "core:sys/posix"
import "core:time"
import "nodecode:programs"
import "nodecode:sys"

// readable waits for something to read, or a connection's end.
readable :: proc(socket: net.TCP_Socket, limit: time.Duration) -> bool {
	watched := posix.pollfd{fd = posix.FD(socket), events = {.IN}}
	return posix.poll(&watched, 1, i32(limit / time.Millisecond)) > 0
}

// keep_private has no program that nodecode starts hold a socket open, and with it the port.
keep_private :: proc(socket: net.TCP_Socket) {
	posix.fcntl(posix.FD(socket), .SETFD, posix.FD_CLOEXEC)
}

// extension_origin is where the extension that Chrome loads from a folder says it is from.
extension_origin :: proc(folder: string) -> string {
	real, there := sys.real_path(folder)
	return fmt.tprintf("chrome-extension://%s", extension_id(real)) if there else ""
}

// extension_id is Chrome's for an extension without a key: the first 32 digits of
// its path's SHA-256, a to p for 0 to f (crx_file::id_util).
extension_id :: proc(path: string) -> string {
	id := make([]byte, 32, context.temp_allocator)
	for b, i in hash.hash_string(.SHA256, path, context.temp_allocator)[:16] {
		id[2 * i], id[2 * i + 1] = 'a' + b >> 4, 'a' + b & 15
	}
	return string(id)
}

// show_extensions_page opens it in the first Chrome there is.
show_extensions_page :: proc() {
	null, err := os.open("/dev/null", {.Read, .Write})
	if err != nil {
		return
	}
	defer os.close(null)
	for name in ([]string{"google-chrome-stable", "google-chrome", "chromium", "chromium-browser"}) {
		if sys.has_program(name) {
			fd := sys.FD(os.fd(null))
			programs.detach({name, "chrome://extensions"}, "/", fd, fd, fd)
			return
		}
	}
}
