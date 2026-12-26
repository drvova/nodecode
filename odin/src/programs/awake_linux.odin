package programs

import "../sys"

@(private = "file")
holder: Maybe(Peer)
// It is not there or did not work, and is not tried again.
@(private = "file")
no_holder: bool

// stay_awake keeps the machine from falling asleep by idleness. The child
// reads a pipe, so that it ends with this process however that ends.
stay_awake :: proc() {
	if no_holder || holder != nil {
		return
	}
	no_holder = !sys.has_program("systemd-inhibit")
	if no_holder {
		return
	}
	nowhere := sys.nowhere()
	defer sys.close(nowhere)
	if p, ok := open({"systemd-inhibit", "--what=idle", "--who=Nodecode", "--why=a turn is running", "--mode=block", "cat"}, "/", nowhere); ok {
		holder = p
	} else {
		no_holder = true
	}
}

let_sleep :: proc() {
	p, held := holder.?
	if !held {
		return
	}
	said: [64]byte
	_, no_holder = hear(p, said[:], 0)
	hang_up(p)
	holder = nil
}
