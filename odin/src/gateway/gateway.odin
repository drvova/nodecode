// gateway is the organism's one process and the socket its clients share. The
// line shell, a piped prompt, rpc, mcp and acp are all clients of it, and a
// home has at most one: whoever owns the log.
//
// The protocol is the Lisp gateway's sync protocol (gateway/protocol.schema.json),
// a JSON object a line both ways. It goes over a Unix socket that only its
// owner can open, so there is no port, token or challenge. The web page, once a
// person asks for it, brings its clients to the same place (web, link).
//
// Locks, outermost first: Gateway.errands; Live.admission; Live.work; the Organism's; Board.lock;
// Gateway.lock; the seat's; the history.Session's; Live.lock; Peer.lock and
// Chats.lock; a channel's own.
package gateway

import "../history"
import "../home"
import "../http"
import "../link"
import "../organism"
import "../programs"
import "../release"
import "../service"
import "../store"
import "../sys"
import "../web"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:sync"
import "core:time"

// Moves when a client built before cannot talk to a gateway built after.
PROTOCOL :: 1

// How long a gateway that lasts while it is used waits for its first client,
// when it was handed none.
FIRST_CLIENT :: 30 * time.Second
// How long evaluations and turns have to end when it stops.
STOP_LIMIT :: 3 * time.Second
// A start that lasted this long did not die of what it loaded.
SETTLED :: 5 * time.Second
@(private)
PULSE :: 5 * time.Second

Gateway :: struct {
	version:          string,
	began:            time.Time,
	// What is wrong with the layer, for whoever comes.
	warning:          string,
	// Told of each cell that the start compiles.
	building:         proc(cell: string),
	root, path:       string,
	log:              ^store.Store,
	body:             ^organism.Organism,
	listener:         sys.FD,
	// Rung, it makes serve look around.
	wake:             sys.Bell,
	// Set by a signal, or by serve itself; read atomically.
	stopping:         bool,
	board:            Board,
	chats:            Chats,
	// The page on this machine, and the way to it from others. An ephemeral
	// organism has neither.
	web:              web.Server,
	link:             link.Link,
	// Newer builds of this program. An ephemeral organism does not look for any.
	releases:         release.Watch,
	// Held while an errand is begun, ahead of any other lock.
	errands:          sync.Mutex,
	// The system starts it again, on the release that is current then. So it ends
	// once an update came and nothing runs in it.
	follows:          bool,
	// It ends with its last client.
	while_used:       bool,

	// Guards the rest.
	lock:             sync.Mutex,
	sessions:         map[string]^Live,
	peers:            [dynamic]^Peer,
	used:             bool,
}

socket_path :: proc(root: string, allocator := context.allocator) -> string {
	return fmt.aprintf("%s/odin/gateway.sock", root, allocator = allocator)
}

open_log :: proc(h: home.Home, ephemeral: bool) -> (log: ^store.Store, problem: string) {
	path := ""
	if !ephemeral {
		path = home.path(h, "odin/history.db")
		folder := home.path(h, "odin", context.temp_allocator)
		if err := sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User}); err != nil {
			return nil, fmt.aprintf("%s cannot be made: %v", folder, err)
		}
	}
	return store.open(path)
}

// create readies the organism over a log this process owns. An ephemeral one
// does not own the home, so its start says nothing of the next.
create :: proc(version: string, h: home.Home, log: ^store.Store, ephemeral := false, building: proc(cell: string) = nil) -> (g: ^Gateway, problem: string) {
	g = new(Gateway)
	g.version, g.root, g.log, g.began = version, h.root, log, time.now()
	g.building = building
	g.listener = sys.NONE
	rings: bool
	if g.wake, rings = sys.make_bell(); !rings {
		return nil, "the system has no pipe to give"
	}
	pristine := !ephemeral && organism.begin_launch(h.root)
	if g.body, g.warning, problem = organism.create(h.root, pristine, ephemeral); problem != "" {
		if !ephemeral {
			// It never came to what is kept, so this is no early death.
			organism.settled(h.root)
		}
		return
	}
	home.keep_catalog()
	if pristine {
		g.warning = "the last starts died early, so this one loaded nothing that is kept: no definition and no cell. The next start tries again; `generations` and `rollback N` go back to what worked"
		return
	}
	if warning := organism.start_cells(g.body, {data = g, request = request_of_cell, stopped = cell_stopped, changed = commands_changed, building = cell_built if building != nil else nil, no_channels = ephemeral}); warning != "" {
		g.warning = fmt.aprintf("%s%s%s", g.warning, "\n" if g.warning != "" else "", warning)
	}
	return
}

@(private)
cell_built :: proc(data: rawptr, cell: string) {
	(^Gateway)(data).building(cell)
}

// listen opens the socket. The caller owns the log, so a file in its place is a
// dead gateway's.
listen :: proc(g: ^Gateway) -> (problem: string) {
	g.path = socket_path(g.root)
	if g.listener, problem = sys.listen(g.path); problem == "" {
		sys.apart(g, sweep_forks)
		host_page(g)
	}
	return
}

// host_page readies the page and the link, and opens those an earlier
// organism left on. It has newer releases looked for, too. A failure of the page
// or the link is said, and stops nothing.
@(private)
host_page :: proc(g: ^Gateway) {
	take :: proc(data: rawptr, fd: sys.FD) {
		peer_start((^Gateway)(data), fd)
	}
	g.web.host, g.web.file = {g, take}, fmt.aprintf("%s/odin/web.json", g.root)
	g.link.host = {
		data = g, root = g.root, adopt = take,
		tell = proc(data: rawptr, text: string, warning: bool) {
			notice((^Gateway)(data), nil, {text = text, level = .Warning if warning else .Info})
		},
		stay = stay,
	}
	g.releases.root, g.releases.data, g.releases.tell = g.root, g, g.link.host.tell
	release.start(&g.releases)
	for problem in ([]string{web.resume(&g.web), link.resume(&g.link)}) {
		if problem != "" {
			g.warning = fmt.aprintf("%s%s%s", g.warning, "\n" if g.warning != "" else "", problem)
		}
	}
}

// stay has the system keep this organism's home running, now that somebody
// counts on it with no client open.
@(private)
stay :: proc(data: rawptr) -> (problem: string) {
	g := (^Gateway)(data)
	if !g.while_used || service.installed(g.root) {
		return ""
	}
	h: home.Home
	if h, problem = home.open(g.root); problem != "" {
		return
	}
	said, code := service.command(h, {"on"})
	return said if code != 0 else ""
}

// adopt takes a connected socket as a client.
adopt :: proc(g: ^Gateway, fd: sys.FD) {
	peer_start(g, fd)
}

// take_up opens every session a stop left with something to do.
take_up :: proc(g: ^Gateway) {
	ids, problem := history.unfinished(g.log)
	if problem != "" {
		fmt.eprintfln("nodecode: the unfinished sessions cannot be read: %s", problem)
	}
	for id in ids {
		if live, live_problem := find(g, id); live_problem != "" {
			fmt.eprintfln("nodecode: %s", live_problem)
		} else {
			let_go(live)
		}
	}
}

// serve takes clients until it is stopped or, while_used, until the last
// one leaves. It returns when nothing runs any more. alive is called every few
// seconds, for whoever watches over the process.
serve :: proc(g: ^Gateway, alive: proc()) {
	started := time.tick_now()
	told := started
	settled := false
	awake: programs.Awake
	for !sync.atomic_load(&g.stopping) {
		ready := sys.wait({g.wake.from, g.listener} if g.listener != sys.NONE else {g.wake.from}, time.Second)
		if 0 in ready {
			sys.hush(g.wake)
		}
		if 1 in ready {
			if fd := sys.accept(g.listener); fd != sys.NONE {
				peer_start(g, fd)
			} else {
				// Out of descriptors, most likely: some will come back.
				time.sleep(50 * time.Millisecond)
			}
		}
		if time.tick_since(told) > PULSE {
			// A lock that is never let go is the end of it, whatever else runs.
			sync.guard(&g.lock)
			alive()
			told = time.tick_now()
			if g.follows && release.overtaken() && !busy(g) {
				fmt.println("ending, for the release that is current now to start")
				break
			}
		}
		if !settled && time.tick_since(started) > SETTLED {
			settled = true
			organism.settled(g.root)
		}
		switch programs.awake_due(&awake, works(g), time.tick_now()) {
		case .Take:
			if may_stay_awake(g) {
				programs.stay_awake()
			}
		case .Give:
			programs.let_sleep()
		case .Nothing:
		}
		if g.while_used {
			sync.guard(&g.lock)
			if len(g.peers) == 0 && (g.used || time.tick_since(started) > FIRST_CLIENT) {
				break
			}
		}
	}
	close(g)
}

// works says whether a turn runs that does not just wait, for the person's
// answer or for a limit to end.
@(private)
works :: proc(g: ^Gateway) -> bool {
	runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD()
	asking := asking_sessions(g)
	sync.guard(&g.lock)
	for id, live in g.sessions {
		sync.guard(&live.lock)
		if live.working && live.resting == {} && !slice.contains(asking, id) {
			return true
		}
	}
	return false
}

@(private)
may_stay_awake :: proc(g: ^Gateway) -> bool {
	runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD()
	context.allocator = context.temp_allocator
	h, problem := home.open(g.root)
	return problem == "" && home.is_on(h, true, "general", "stay_awake")
}

// busy says whether a turn, a /btw or background work runs. The caller holds the lock. A prompt
// that comes right after stays in the log, and the next gateway takes it up.
@(private)
busy :: proc(g: ^Gateway) -> bool {
	for _, live in g.sessions {
		if !quiet(live) {
			return true
		}
	}
	return false
}

// stop makes serve return. It is async-signal-safe.
stop :: proc "contextless" (g: ^Gateway) {
	sync.atomic_store(&g.stopping, true)
	nudge(g)
}

@(private)
nudge :: proc "contextless" (g: ^Gateway) {
	sys.ring(g.wake)
}

// close stops everything in good order. Turns stay open in the log, to be
// taken up by the next gateway.
@(private)
close :: proc(g: ^Gateway) {
	sync.atomic_store(&g.stopping, true)
	context.allocator = runtime.heap_allocator()
	// Before the socket goes: who finds none may start the next at once.
	organism.settled(g.root)
	if g.listener != sys.NONE {
		// Gone before the log's lock is, so the next gateway's is not the one removed.
		os.remove(g.path)
		sys.close(g.listener)
	}
	organism.stop_cells(g.body)
	sync.guard(&g.lock)
	for _, live in g.sessions {
		halt(live)
	}
	limit := time.tick_add(time.tick_now(), STOP_LIMIT)
	for _, live in g.sessions {
		for !quiet(live) && time.tick_diff(time.tick_now(), limit) > 0 {
			time.sleep(5 * time.Millisecond)
		}
	}
	for peer in g.peers {
		sys.hang_up(peer.fd)
	}
}

@(private)
halt :: proc(live: ^Live) {
	history.freeze(live.past)
	organism.quit(live.seat)
	sync.guard(&live.lock)
	http.stop(&live.cancel)
	http.stop(&live.naming)
	http.stop(&live.beside)
	sync.cond_broadcast(&live.changed)
}
