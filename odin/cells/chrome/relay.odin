package chrome

import "core:fmt"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// The port is the extension's, so one process of the machine serves it. Any other
// that runs the cell, as one with --ephemeral or the Lisp build does, sends its
// commands through that one, by the secret of the home they share. It takes the
// port over as soon as that one is gone. A process of another home has another
// secret and is refused.

// perform sends a command from here, or through the process that has the port.
perform :: proc(b: ^Bridge, action, params: string, seconds: f64 = DEFAULT_SECONDS) -> (result: wire.Value, failure: Failure) {
	if b == nil {
		return nil, Trouble{.Offline, "the Chrome bridge is not running"}
	}
	if claim(b) {
		return send(b, action, params, seconds)
	}
	body := fmt.tprintf(`{{"action":%s,"params":%s,"timeoutMs":%d}}`, cell.quoted(action), params, int(seconds * 1000))
	r := nc.http(address(b, "/command"), "POST", bearer(b), body, int(seconds) + 10)
	answer, _ := wire.parse(r.body, allocator = context.temp_allocator)
	switch {
	case r.status == 200:
		return wire.at(answer, "result"), nil
	case r.status == 0:
		// It may have been carried out, so it is not sent again.
		return nil, Trouble{.Offline, fmt.tprintf("the process that serves 127.0.0.1:%d did not answer: %s. See with a snapshot whether the action was done before you repeat it.", b.port, r.failure)}
	case r.status == 401:
		return nil, Trouble{.Offline, refused_text(b)}
	}
	trouble := Trouble{.Failed, first(answer, "detail", "error")}
	if trouble.text == "" {
		trouble.text = fmt.tprintf("the bridge on 127.0.0.1:%d answered %d", b.port, r.status)
	}
	for name, kind in KINDS {
		if name == wire.str(answer, "kind") {
			trouble.kind = kind
		}
	}
	return nil, trouble
}

@(private)
address :: proc(b: ^Bridge, path: string) -> string {
	return fmt.tprintf("http://127.0.0.1:%d%s", b.port, path)
}

@(private)
bearer :: proc(b: ^Bridge) -> []nc.Header {
	headers := make([]nc.Header, 2, context.temp_allocator)
	headers[0] = {"authorization", fmt.tprintf("Bearer %s", b.secret)}
	headers[1] = {"content-type", "application/json"}
	return headers
}

@(private)
refused_text :: proc(b: ^Bridge) -> string {
	return fmt.tprintf("127.0.0.1:%d is served by a Chrome bridge in another process that refuses this home's secret: a nodecode of another home, or a pi-chrome host. Chrome works from the process that serves it.", b.port)
}

// state_of is the bridge and the extension, in two lines.
state_of :: proc(b: ^Bridge) -> string {
	if b == nil {
		return "bridge: not running"
	}
	if claim(b) {
		own, _ := wire.parse(status_json(b), allocator = context.temp_allocator)
		return fmt.tprintf("bridge: %s, for extension %s\nextension: %s", address(b, ""), b.version, extension_state(own))
	}
	r := nc.http(address(b, "/status"), seconds = 3)
	theirs, is_json := wire.parse(r.body, allocator = context.temp_allocator)
	if r.status != 200 || !is_json || wire.str(theirs, "mode") == "" {
		return fmt.tprintf("bridge: 127.0.0.1:%d cannot be had (%v), and what has it is no Chrome bridge; it is taken over once it is free", b.port, b.refused)
	}
	// Without an action it is refused after the secret is looked at: 400 when that holds.
	if probe := nc.http(address(b, "/command"), "POST", bearer(b), "{}", 3); probe.status != 400 {
		return fmt.tprintf("bridge: %s", refused_text(b))
	}
	return fmt.tprintf("bridge: %s, served by another process, for extension %s; this one sends through it\nextension: %s", address(b, ""), wire.str(theirs, "version"), extension_state(theirs))
}

// extension_state reads what /status says.
extension_state :: proc(status: wire.Value) -> string {
	ago :: proc(status: wire.Value, key: string) -> (seconds: i64, ever: bool) {
		at := wire.integer(status, key) or_return
		return time.to_unix_seconds(time.now()) + EPOCH - i64(at), true
	}
	if profiles, _ := wire.integer(status, "chromeProfiles"); profiles > 1 {
		return fmt.tprintf("%d Chrome profiles run it; commands are refused until it is off at chrome://extensions in all but one", profiles)
	}
	seen, ever := ago(status, "lastSeenAt")
	if ever && seen < 60 || wire.yes(status, "connected") {
		client := wire.str(status, "clientName")
		return fmt.tprintf("connected (%s, last heard %d s ago)", one_line(client) if client != "" else "unnamed", seen)
	}
	if asked, did := ago(status, "unauthorizedPollAt"); did && asked < 60 {
		return "one without this bridge's secret is polling; reload it at chrome://extensions, or load the folder that /chrome install names"
	}
	if other := wire.str(status, "foreignClient"); other != "" {
		return fmt.tprintf("'%s' polls instead; remove it at chrome://extensions, and load the folder that /chrome install names", one_line(other))
	}
	return fmt.tprintf("not polling, last heard %d s ago; is Chrome open?", seen) if ever else "never polled; /chrome install says how to load it"
}
