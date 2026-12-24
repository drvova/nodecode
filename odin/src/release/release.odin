// release knows the install this program runs from, and moves it to another
// release. release/install.sh lays an install out and does the moving; the way
// a release host is laid out is release/pack.sh's.
//
// An install is one for all homes of an account, so what holds it at a release
// lies with it, not in a home.
package release

import "../home"
import "../http"
import "../proc_run"
import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"

@(private)
PROGRAM :: "nodecode-odin"
// As in the names of a release's files.
@(private)
PLATFORM :: "x86_64-windows" when ODIN_OS == .Windows else "x86_64-linux"

// How long the fetch of a release may take over a slow line.
@(private)
INSTALL_LIMIT :: 30 * time.Minute
@(private)
POINTER_IDLE :: 20 * time.Second
// How long the poller waits between looks when the config does not say.
@(private)
CHECK_MINUTES :: 30

// Build is a release: its label, and when the commit it was built from was
// made, in seconds since 1970, which tells the older of two.
Build :: struct {
	label: string,
	made:  i64,
}

Install :: struct {
	// The folder of the releases and of `current`.
	root:  string,
	// This process's, which `current` may have left behind.
	build: Build,
}

// installed is the install this program runs from. false for a source build.
installed :: proc() -> (i: Install, ok: bool) {
	self := sys.own_program() or_return
	return install_of(self)
}

@(private)
install_of :: proc(program: string) -> (i: Install, ok: bool) {
	folder, _ := os.split_path(program)
	root, label := os.split_path(folder)
	i.build = build_in(folder) or_return
	if i.build.label != label || current(root) == "" {
		return {}, false
	}
	i.root = strings.clone(root)
	return i, true
}

// current is the label of the release that runs from now on.
current :: proc(root: string) -> string {
	path := fmt.tprintf("%s/current", root)
	when ODIN_OS == .Windows {
		data, err := os.read_entire_file(path, context.temp_allocator)
		label := strings.trim_space(string(data))
	} else {
		label, err := os.read_link(path, context.temp_allocator)
	}
	return label if err == nil && is_label(label) else ""
}

// program is the path that others are to start this program by: one that an
// update moves, when an install has it.
program :: proc() -> (path: string, ok: bool) {
	if i, found := installed(); found {
		return fmt.tprintf("%s/bin/%s.exe" when ODIN_OS == .Windows else "%s/current/%s", i.root, PROGRAM), true
	}
	return sys.own_program()
}

// launch runs the current release's program in place of this one, when this is
// an install's bin/nodecode-odin.exe: a copy that no update has to touch while
// it runs, and that starts what `current` names at that moment.
launch :: proc() -> (problem: string) {
	when ODIN_OS == .Windows {
		self := sys.own_program() or_else ""
		folder, _ := os.split_path(self)
		root, name := os.split_path(folder)
		if label := current(root); name == "bin" && label != "" {
			argv := make([dynamic]string, context.temp_allocator)
			append(&argv, fmt.tprintf("%s/%s/%s.exe", root, label, PROGRAM))
			append(&argv, ..os.args[1:])
			return sys.replace(argv[:])
		}
	}
	return ""
}

// is_label has the rule of install.sh: a label becomes a folder there.
@(private)
is_label :: proc(text: string) -> bool {
	if len(text) == 0 || len(text) > 63 || text[0] == '.' {
		return false
	}
	for c in text {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '.', '_', '+', '-':
		case:
			return false
		}
	}
	return true
}

// build_of reads the line that a host's pointer and a release's own file have.
@(private)
build_of :: proc(line: string) -> (b: Build, ok: bool) {
	label, _, made := strings.partition(strings.trim_space(line), " ")
	b.made = strconv.parse_i64_of_base(made, 10) or_return
	b.label = strings.clone(label)
	return b, is_label(label)
}

@(private)
build_in :: proc(folder: string) -> (b: Build, ok: bool) {
	data, err := os.read_entire_file(fmt.tprintf("%s/release", folder), context.temp_allocator)
	if err != nil {
		return
	}
	return build_of(string(data))
}

// What comes before a folder's own path in a host's address. A path on Windows
// starts with its drive.
@(private)
FOLDER :: "file:///" when ODIN_OS == .Windows else "file://"

@(private)
Mode :: enum {
	Auto,
	Ask,
	Off,
}

@(private)
Settings :: struct {
	mode:          Mode,
	channel, host: string,
	minutes:       int,
}

// settings_of reads the config's `update`.
@(private)
settings_of :: proc(h: home.Home, i: Install) -> (s: Settings, problem: string) {
	switch mode := wire.str(h.config, "update", "mode"); mode {
	case "", "auto":
	case "ask":
		s.mode = .Ask
	case "off":
		s.mode = .Off
	case:
		return s, fmt.aprintf("update.mode in config.jsonc is %q, and may be auto, ask or off", mode)
	}
	s.channel = wire.str(h.config, "update", "channel")
	if s.channel == "" {
		s.channel = "stable"
	}
	if !is_label(s.channel) {
		return s, fmt.aprintf("update.channel in config.jsonc, %q, is not a channel's name", s.channel)
	}
	s.minutes = max(1, wire.integer(h.config, "update", "check_minutes") or_else CHECK_MINUTES)
	s.host = wire.str(h.config, "update", "url")
	if s.host == "" {
		kept, _ := os.read_entire_file(fmt.tprintf("%s/host", i.root), context.temp_allocator)
		s.host = strings.trim_space(string(kept))
	}
	s.host = strings.trim_right(s.host, "/")
	if s.host == "" {
		return s, fmt.aprintf("no release host is known: put one in update.url in config.jsonc")
	}
	// install.sh's rule too: over plain http, anyone on the way could answer.
	if !strings.has_prefix(s.host, "https://") && !strings.has_prefix(s.host, "file:///") {
		return s, fmt.aprintf("a release host is https://… or a folder as file:///…, not %s", s.host)
	}
	return
}

// How many hosts may send the question on. GitHub's keeps its files on another.
@(private)
MAX_REDIRECTS :: 5

// newest is the release that the channel's pointer names.
@(private)
newest :: proc(s: Settings) -> (b: Build, problem: string) {
	pointer := fmt.tprintf("%s/%s-%s-%s", s.host, PROGRAM, s.channel, PLATFORM)
	text: string
	if strings.has_prefix(pointer, "file://") {
		data, err := os.read_entire_file(pointer[len(FOLDER):], context.temp_allocator)
		if err != nil {
			return b, fmt.aprintf("the %s channel did not answer: %s: %v", s.channel, pointer, err)
		}
		text = string(data)
	} else {
		body := strings.builder_make(context.temp_allocator)
		// The query is past any cache on the way.
		url := fmt.tprintf("%s?at=%d", pointer, time.time_to_unix(time.now()))
		r: http.Response
		for _ in 0 ..= MAX_REDIRECTS {
			r = http.send({method = "GET", url = url, idle = POINTER_IDLE, data = &body, on_body = proc(data: rawptr, piece: []byte) -> bool {
					body := (^strings.Builder)(data)
					strings.write_bytes(body, piece)
					// One line. A page of a server that has no such file ends here.
					return strings.builder_len(body^) < 256
				}})
			next := http.header(r, "location")
			if r.status < 300 || r.status > 399 || !strings.has_prefix(next, "https://") {
				break
			}
			url = next
		}
		if r.status != 200 {
			return b, fmt.aprintf("the %s channel did not answer: %s: %s", s.channel, pointer, r.detail if r.status == 0 else fmt.tprintf("HTTP %d", r.status))
		}
		text = strings.to_string(body)
	}
	ok: bool
	if b, ok = build_of(text); !ok {
		return b, fmt.aprintf("%s names no release", pointer)
	}
	return b, ""
}

// take has the installer of this release bring in another and make it current.
@(private)
take :: proc(i: Install, host, label: string) -> (problem: string) {
	r := proc_run.run({
		argv = {"sh", fmt.tprintf("%s/%s/install.sh", i.root, i.build.label), "--update", "--from", host, "--version", label, "--into", i.root},
		timeout = INSTALL_LIMIT,
	}, context.temp_allocator)
	if r.ending == .Exited && r.exit_code == 0 {
		return ""
	}
	said := strings.trim_space(r.output)
	why := strings.trim_prefix(said[strings.last_index_byte(said, '\n') + 1:], PROGRAM + ": ")
	if r.ending == .Timed_Out {
		why = fmt.tprintf("the installer ran past %v and was ended", INSTALL_LIMIT)
	}
	return fmt.aprintf("%s was not installed: %s", label, why if why != "" else "the installer said nothing")
}

// held is the release a person named, which the install then stays at.
@(private)
held :: proc(i: Install) -> string {
	data, err := os.read_entire_file(hold_file(i), context.temp_allocator)
	label := strings.trim_space(string(data))
	return label if err == nil && is_label(label) else ""
}

@(private)
hold_file :: proc(i: Install) -> string {
	return fmt.tprintf("%s/held", i.root)
}

@(private)
hold :: proc(i: Install, label: string) -> (problem: string) {
	if label == "" {
		os.remove(hold_file(i))
		return fmt.aprintf("%s cannot be removed", hold_file(i)) if os.exists(hold_file(i)) else ""
	}
	return home.write_private(hold_file(i), fmt.tprintf("%s\n", label))
}

// WHO says which processes an update reaches. No running one is changed.
@(private)
WHO :: "what starts from now on runs it; a gateway that runs in the background goes over to it once nothing runs in it"

HELP :: `usage: nodecode-odin update [LABEL | --check]

Moves this install to the newest release of its channel. With LABEL it moves to
that release, older ones too, and stays there until a plain update.

  --check   only say what there is
Settings, under "update" in config.jsonc: mode (auto, ask or off), channel,
check_minutes and url, the release host.
`

// command carries out the words after "update". code is the exit status: 2 for
// words it cannot read.
command :: proc(h: home.Home, words: []string) -> (said: string, code: int) {
	if len(words) == 1 && slice.contains([]string{"help", "--help", "-h"}, words[0]) {
		return HELP, 0
	}
	check := len(words) == 1 && words[0] == "--check"
	label := words[0] if len(words) == 1 && !check else ""
	if len(words) > 1 || label != "" && (!is_label(label) || label[0] == '-') {
		return fmt.aprintf("update takes a release's label or --check; update help tells more"), 2
	}
	i, ok := installed()
	if !ok {
		return fmt.aprintf("this program is no install's, so there is nothing to update: build it again, or install a release with install.sh"), 1
	}
	s, problem := settings_of(h, i)
	if problem != "" {
		return problem, 1
	}
	now, held_at := strings.clone(current(i.root)), strings.clone(held(i))
	if label != "" {
		// Held first, so that no poller moves it on meanwhile.
		if problem = hold(i, label); problem != "" {
			return problem, 1
		}
		if label == now {
			return fmt.aprintf("already at %s, and held there; a plain update goes on with the channel", label), 0
		}
		if problem = take(i, s.host, label); problem != "" {
			hold(i, held_at)
			return problem, 1
		}
		return fmt.aprintf("%s is installed, and held; %s", label, WHO), 0
	}
	latest: Build
	if latest, problem = newest(s); problem != "" {
		return problem, 1
	}
	older := false
	if stands, known := build_in(fmt.tprintf("%s/%s", i.root, now)); known {
		older = latest.made < stands.made
	}
	switch {
	case check:
		is := "the installed one" if latest.label == now else fmt.tprintf("%s than %s, the installed one", "older" if older else "newer", now)
		return fmt.aprintf("%s, the newest of %s, is %s%s", latest.label, s.channel, is, fmt.tprintf("; the install is held at %s", held_at) if held_at != "" else ""), 0
	case latest.label != now && older:
		return fmt.aprintf("%s, the newest of %s, is older than %s, the installed one, which stays; `nodecode-odin update %s` goes back to it", latest.label, s.channel, now, latest.label), 1
	case latest.label != now:
		if problem = take(i, s.host, latest.label); problem != "" {
			return problem, 1
		}
	}
	if problem = hold(i, ""); problem != "" {
		return problem, 1
	}
	if latest.label == now {
		return fmt.aprintf("already at %s%s", now, ", and no longer held" if held_at != "" else ""), 0
	}
	return fmt.aprintf("%s is installed; %s", latest.label, WHO), 0
}

// state is a line for doctor.
state :: proc(h: home.Home) -> (said: string, ok: bool) {
	i, found := installed()
	if !found {
		return "a source build, which nothing updates", true
	}
	s, problem := settings_of(h, i)
	if problem != "" {
		return problem, false
	}
	at := fmt.aprintf("%s at %s", current(i.root), i.root)
	if label := held(i); label != "" {
		return fmt.aprintf("%s, held at %s", at, label), true
	}
	modes := [Mode]string{.Auto = "updated from", .Ask = "said when there is a newer one at", .Off = "never looks at"}
	return fmt.aprintf("%s; %s %s of %s", at, modes[s.mode], s.channel, s.host), true
}
