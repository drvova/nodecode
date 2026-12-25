package chrome

import "core:net"
import win "core:sys/windows"
import "core:time"

readable :: proc(socket: net.TCP_Socket, limit: time.Duration) -> bool {
	watched := win.WSA_POLLFD{fd = win.SOCKET(socket), events = win.POLLIN}
	return win.WSAPoll(&watched, 1, i32(limit / time.Millisecond)) > 0
}

keep_private :: proc(socket: net.TCP_Socket) {
	win.SetHandleInformation(win.HANDLE(uintptr(socket)), win.HANDLE_FLAG_INHERIT, 0)
}

// extension_origin is not known ahead here, where Chrome spells the path its own
// way: the first extension with the secret is the one.
extension_origin :: proc(folder: string) -> string {
	return ""
}

// show_extensions_page does nothing: Chrome is not on the PATH here.
show_extensions_page :: proc() {}
