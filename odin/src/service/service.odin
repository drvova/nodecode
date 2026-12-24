// service keeps a home's organism running through the operating system: a
// unit of the account's own, one per home, that runs `serve`. On Linux it is
// systemd's, on macOS an agent of launchd's; what differs is in the file of
// each. The verbs are the Lisp build's; its units have other names, and are left
// alone.
package service

import "../home"
import "../proc_run"
import "../release"
import "../store"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sys/posix"
import "core:time"

// A comment ahead of all else in a unit nodecode wrote. One without it is
// somebody else's.
@(private)
MARK :: "nodecode-odin gateway: "

// How long the organism may go without a sign of life before systemd ends it.
WATCHDOG :: 60
// And while it builds its cells, before it can give one.
STARTING :: 300

@(private)
MANAGER_LIMIT :: 2 * time.Minute

HELP :: `usage: nodecode-odin gateway [VERB]

The gateway is this home's organism kept running by the operating system: with
no shell open, from each login on, and again after a crash.

  status             where it stands
  on                 run it from now on
  off [--force]      stop it, and run it no more
  restart [--force]  run this build of it, with the settings as they are now
  logs [--follow]    its last 60 lines
  setup NAME         join a chat: telegram, discord or slack. It says what to do
                     there, and takes the secrets without showing them; from a
                     pipe it reads them a line each
--force is for a stop from inside it, which ends what asked for it too.
`

// name_for is a home's unit, without its suffix.
name_for :: proc(root: string) -> string {
	switch name := home.name_of(root); name {
	case home.DEFAULT_PROFILE:
		if borrowed() {
			break
		}
		return "nodecode-odin-gateway"
	case "":
	case:
		if borrowed() {
			break
		}
		return fmt.tprintf("nodecode-odin-gateway-%s", name)
	}
	digest := hash.hash_string(.SHA256, root, context.temp_allocator)
	return fmt.tprintf("nodecode-odin-gateway-%s", string(hex.encode(digest[:4], context.temp_allocator)))
}

// borrowed says that HOME is not the account's own. The manager is the
// account's, so a home under another HOME may not take its unit's name.
@(private)
borrowed :: proc() -> bool {
	account := posix.getpwuid(posix.getuid())
	if account == nil {
		return false
	}
	return home.resolved(string(account.pw_dir)) != home.resolved(os.get_env("HOME", context.temp_allocator))
}

@(private)
file_for :: proc(root: string) -> string {
	return file_named(name_for(root))
}

// file_named is where a unit's file is. The Lisp build's are there too.
file_named :: proc(name: string) -> string {
	return fmt.tprintf("%s/%s%s", folder(), name, SUFFIX)
}

// installed says whether the system is to keep this home's organism running.
installed :: proc(root: string) -> bool {
	data, err := os.read_entire_file(file_for(root), context.temp_allocator)
	if err != nil {
		return false
	}
	// A plist has to begin with what it is.
	head := string(data)
	for _ in 0 ..< 2 {
		line := strings.split_lines_iterator(&head) or_break
		if strings.contains(line, MARK) {
			return true
		}
	}
	return false
}

@(private)
State :: struct {
	unit, file:    string,
	// others: a unit of that name is there, and nodecode did not write it.
	ours, others:  bool,
	phase:         Phase,
	// How it ended, for one that did.
	ended:         string,
	// Whether it comes back at the next login.
	enabled:       bool,
	// What the manager holds its processes together by, where it does.
	group:         string,
	// The unit's process, and the one that owns the log.
	main, owner:   int,
	// Why no gateway can be here.
	reason:        string,
}

@(private)
Phase :: enum {
	Stopped,
	Running,
	Failed,
	// It ended, and is about to start again.
	Again,
}

@(private)
state_of :: proc(root: string) -> (s: State) {
	s.unit, s.file = unit_of(name_for(root)), file_for(root)
	s.ours = installed(root)
	s.others = !s.ours && os.exists(s.file)
	s.owner = store.holder(fmt.tprintf("%s/odin/history.db", root))
	look(&s)
	return
}

@(private)
ran :: proc(argv: []string) -> (said: string, status: int) {
	r := proc_run.run({argv = argv, timeout = MANAGER_LIMIT}, context.temp_allocator)
	if r.ending != .Exited || r.exit_code == 127 {
		return "", -1
	}
	return strings.trim_space(r.output), r.exit_code
}

@(private)
first_line :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	return line
}

@(private)
account :: proc() -> string {
	entry := posix.getpwuid(posix.getuid())
	return strings.clone(string(entry.pw_name), context.temp_allocator) if entry != nil else os.get_env("USER", context.temp_allocator)
}

// CARRIED is what a shell has set that the unit needs too: the manager gives it
// none of the shell's own environment. Keys are not among it, since a unit is a
// file others may read.
@(private)
CARRIED := []string{"PATH", "NODECODE_ODIN", "XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_DATA_HOME", "SSL_CERT_FILE", "SSL_CERT_DIR"}

// write_unit answers whether the unit is another than before.
@(private)
write_unit :: proc(s: State, root: string) -> (changed: bool, problem: string) {
	program, known := release.program()
	if !known {
		return false, fmt.aprintf("this program's own file is not known")
	}
	text := unit_text(root, program)
	if was, _ := os.read_entire_file(s.file, context.temp_allocator); string(was) == text {
		return
	}
	os.make_directory_all(folder())
	beside := fmt.tprintf("%s.%d.tmp", s.file, os.get_pid())
	err := os.write_entire_file(beside, text, {.Read_User, .Write_User})
	if err == nil {
		err = os.rename(beside, s.file)
	}
	if err != nil {
		os.remove(beside)
		return false, fmt.aprintf("%s cannot be written: %v", s.file, err)
	}
	return true, ""
}

// command carries out the words after "gateway". code is the exit status: 2 for
// words it cannot read.
command :: proc(h: home.Home, words: []string) -> (said: string, code: int) {
	verb := words[0] if len(words) > 0 else "status"
	rest := words[1:] if len(words) > 0 else nil
	force := slice.contains(rest, "--force") && (verb == "off" || verb == "restart")
	if len(rest) != int(force) {
		return fmt.aprintf("gateway %s takes no %s; gateway help shows the verbs", verb, rest[0]), 2
	}
	s: State
	problem: string
	done := ""
	switch verb {
	case "setup":
		// The command itself asks for the secrets, which no slash line can hide.
		return fmt.aprintf("setup asks for secrets, so it is for a terminal: nodecode-odin gateway setup NAME"), 2
	case "help", "--help", "-h":
		return HELP, 0
	case "status":
	case "on", "off", "restart", "logs":
		if s = state_of(h.root); s.reason != "" {
			return strings.clone(s.reason), 1
		}
	case:
		return fmt.aprintf("gateway has no verb %s; gateway help lists them", verb), 2
	}
	switch verb {
	case "on":
		done = "the gateway is on\n"
		if s.others {
			problem = fmt.aprintf("%s is a unit nodecode did not write, and stays as it is; move it away first", s.file)
			break
		}
		changed: bool
		if changed, problem = write_unit(s, h.root); problem == "" {
			problem = start(s, changed)
		}
	case "off", "restart":
		if !s.ours {
			problem = "the gateway is off; gateway on starts it" if verb == "restart" else "the gateway is off already"
			break
		}
		if !force && inside(s) {
			problem = fmt.aprintf("this runs inside that gateway, %s, and would be ended by it part way; --force does it all the same", s.unit)
			break
		}
		if verb == "restart" {
			done = "the gateway restarted\n"
			if _, problem = write_unit(s, h.root); problem == "" {
				problem = restart(s)
			}
			break
		}
		done = "the gateway is off\n"
		// The file goes first: a client that loses the organism takes it for a
		// restart while the file is there. The stop goes by what the manager has read.
		forget(s)
		if err := os.remove(s.file); err != nil && os.exists(s.file) {
			problem = fmt.aprintf("%s cannot be removed: %v", s.file, err)
			break
		}
		problem = stop(s)
	case "logs":
		text, status := ran(log_argv(s.unit, false))
		if status != 0 {
			return fmt.aprintf("the log could not be read: %s", first_line(text)), 1
		}
		return strings.clone(text), 0
	}
	if problem != "" {
		return problem, 1
	}
	return fmt.aprintf("%s%s", done, report(state_of(h.root), h)), 0
}

// follow_argv is the command that prints the log as it grows.
follow_argv :: proc(root: string) -> []string {
	return log_argv(unit_of(name_for(root)), true)
}

@(private)
report :: proc(s: State, h: home.Home) -> string {
	b := strings.builder_make(context.temp_allocator)
	switch {
	case s.reason != "":
		fmt.sbprintf(&b, "unavailable: %s", s.reason)
		return strings.to_string(b)
	case s.others:
		fmt.sbprintf(&b, "off: %s is a unit nodecode did not write, and stays as it is", s.file)
		return strings.to_string(b)
	case !s.ours:
		return "off: the organism ends with its last shell. gateway on keeps it running"
	case s.phase == .Failed:
		fmt.sbprintf(&b, "on, but it failed (%s): gateway logs may say why, gateway restart tries again", s.ended)
	case s.phase == .Again:
		fmt.sbprintf(&b, "on, and about to start again after it ended (%s): gateway logs may say why", s.ended if s.ended != "" else "by itself")
	case s.phase == .Stopped:
		strings.write_string(&b, "on, but stopped: gateway restart starts it")
	case s.owner != 0 && s.owner != s.main:
		fmt.sbprintf(&b, "on, and waiting: process %d is the organism now, and the gateway takes over when it ends", s.owner)
	case s.owner == 0:
		fmt.sbprintf(&b, "on, and starting: process %d", s.main)
	case:
		fmt.sbprintf(&b, "on: process %d serves %s", s.main, h.root)
	}
	if s.enabled {
		fmt.sbprintf(&b, "\n%s", lasts())
	}
	fmt.sbprintf(&b, "\nunit %s", s.unit)
	if named := home.key_from_environment(h); named != "" {
		fmt.sbprintf(&b, "\nwarning: the model's key is only in %s, which the gateway does not see. Put it in config.jsonc, or sign in", named)
	}
	return strings.to_string(b)
}
