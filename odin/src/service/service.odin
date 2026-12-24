// service keeps a home's organism running through the operating system: a
// systemd user unit, one per home, that runs `serve`. The verbs are the
// Lisp build's; its units have other names, and are left alone.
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
import "core:strconv"
import "core:strings"
import "core:sys/posix"
import "core:time"

// The first line of a unit nodecode wrote. One without it is somebody else's.
@(private)
MARK :: "# nodecode-odin gateway: "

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

// folder is where a person's own units are.
folder :: proc() -> string {
	config := os.get_env("XDG_CONFIG_HOME", context.temp_allocator)
	if config == "" {
		config = fmt.tprintf("%s/.config", os.get_env("HOME", context.temp_allocator))
	}
	return fmt.tprintf("%s/systemd/user", config)
}

@(private)
file_for :: proc(root: string) -> string {
	return fmt.tprintf("%s/%s.service", folder(), name_for(root))
}

// installed says whether the system is to keep this home's organism running.
installed :: proc(root: string) -> bool {
	data, err := os.read_entire_file(file_for(root), context.temp_allocator)
	return err == nil && strings.has_prefix(string(data), MARK)
}

@(private)
State :: struct {
	unit, file:                 string,
	// others: a unit of that name is there, and nodecode did not write it.
	ours, others, enabled:      bool,
	active, sub, result, group: string,
	// The unit's process, and the one that owns the log.
	main, owner:                int,
	// Why no gateway can be here.
	reason:                     string,
}

@(private)
state_of :: proc(root: string) -> (s: State) {
	s.unit, s.file = fmt.tprintf("%s.service", name_for(root)), file_for(root)
	s.ours = installed(root)
	s.others = !s.ours && os.exists(s.file)
	s.owner = store.holder(fmt.tprintf("%s/odin/history.db", root))
	when ODIN_OS != .Linux {
		s.reason = "there is no background gateway on this system yet; `nodecode-odin serve` in a terminal you keep open does the same"
		return
	}
	said, status := manager("show", s.unit, "--property=ActiveState,SubState,UnitFileState,Result,MainPID,ControlGroup")
	if status == -1 {
		s.reason = "systemctl is not installed, and the gateway runs under systemd; `nodecode-odin serve` in a terminal you keep open does the same"
		return
	}
	if status != 0 {
		s.reason = fmt.tprintf("systemd runs nothing for this account here (%s); `sudo loginctl enable-linger %s` has it do so", first_line(said), account())
		return
	}
	for line in strings.split_lines_iterator(&said) {
		key, _, value := strings.partition(line, "=")
		switch key {
		case "ActiveState":
			s.active = value
		case "SubState":
			s.sub = value
		case "UnitFileState":
			s.enabled = value == "enabled"
		case "Result":
			s.result = value if value != "success" else ""
		case "MainPID":
			s.main, _ = strconv.parse_int(value, 10)
		case "ControlGroup":
			s.group = value
		}
	}
	return
}

@(private)
manager :: proc(args: ..string) -> (said: string, status: int) {
	argv := make([dynamic]string, context.temp_allocator)
	if os.get_env("XDG_RUNTIME_DIR", context.temp_allocator) == "" {
		// As after su, or from cron.
		if own := fmt.tprintf("/run/user/%d", posix.getuid()); os.is_directory(own) {
			append(&argv, "env", fmt.tprintf("XDG_RUNTIME_DIR=%s", own))
		}
	}
	append(&argv, "systemctl", "--user")
	append(&argv, ..args)
	return ran(argv[:])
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
must :: proc(args: ..string) -> (problem: string) {
	said, status := manager(..args)
	if status == 0 {
		return ""
	}
	return fmt.aprintf("systemctl --user %s failed: %s", strings.join(args, " ", context.temp_allocator), first_line(said))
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

@(private)
lingers :: proc() -> bool {
	said, status := ran({"loginctl", "show-user", account(), "--property=Linger"})
	return status == 0 && strings.contains(said, "Linger=yes")
}

// inside says whether stopping the unit would end this process.
@(private)
inside :: proc(s: State) -> bool {
	data, _ := os.read_entire_file("/proc/self/cgroup", context.temp_allocator)
	text := string(data)
	for line in strings.split_lines_iterator(&text) {
		at := strings.index(line, "::")
		if at < 0 || s.group == "" {
			continue
		}
		group := line[at + 2:]
		return group == s.group || strings.has_prefix(group, fmt.tprintf("%s/", s.group))
	}
	return false
}

// CARRIED is what a shell has set that the unit needs too: systemd gives it
// none of the shell's own environment. Keys are not among it, since a unit is a
// file others may read.
@(private)
CARRIED := []string{"PATH", "NODECODE_ODIN", "XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_DATA_HOME", "SSL_CERT_FILE", "SSL_CERT_DIR"}

@(private)
unit_text :: proc(root, program: string) -> string {
	name := home.name_of(root)
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "%s%s\n", MARK, root)
	fmt.sbprintf(&b, "[Unit]\nDescription=nodecode-odin gateway (%s)\nStartLimitIntervalSec=0\n\n", name if name != "" else quoted_percent(root))
	fmt.sbprintf(&b, "[Service]\nType=notify\nNotifyAccess=main\nWatchdogSec=%d\nTimeoutStartSec=%d\n", WATCHDOG, STARTING)
	fmt.sbprintf(&b, "ExecStart=%s", quoted(program, true))
	if name != "" {
		fmt.sbprintf(&b, " -p %s", name)
	}
	strings.write_string(&b, " serve\n")
	fmt.sbprintf(&b, "WorkingDirectory=%s\n", quoted_percent(root))
	if name == "" {
		fmt.sbprintf(&b, "Environment=%s\n", quoted(fmt.tprintf("NODECODE_HOME=%s", root)))
	}
	if borrowed() {
		fmt.sbprintf(&b, "Environment=%s\n", quoted(fmt.tprintf("HOME=%s", os.get_env("HOME", context.temp_allocator))))
	}
	for variable in CARRIED {
		if value := os.get_env(variable, context.temp_allocator); value != "" {
			fmt.sbprintf(&b, "Environment=%s\n", quoted(fmt.tprintf("%s=%s", variable, value)))
		}
	}
	strings.write_string(&b, "Restart=always\nRestartSec=5\nKillMode=mixed\nTimeoutStopSec=60\n\n[Install]\nWantedBy=default.target\n")
	return strings.to_string(b)
}

// quoted is a word as systemd reads one. In a command a dollar stands for a variable.
@(private)
quoted :: proc(text: string, command := false) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '"')
	for i in 0 ..< len(text) {
		switch c := text[i]; c {
		case '"', '\\':
			strings.write_byte(&b, '\\')
			strings.write_byte(&b, c)
		case '%':
			strings.write_string(&b, "%%")
		case '$':
			strings.write_string(&b, "$$" if command else "$")
		case '\n':
			strings.write_string(&b, `\n`)
		case:
			strings.write_byte(&b, c)
		}
	}
	strings.write_byte(&b, '"')
	return strings.to_string(b)
}

@(private)
quoted_percent :: proc(text: string) -> string {
	doubled, _ := strings.replace_all(text, "%", "%%", context.temp_allocator)
	return doubled
}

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
	return true, must("daemon-reload")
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
		if _, problem = write_unit(s, h.root); problem == "" {
			problem = must("enable", "--now", s.unit)
		}
		if problem == "" && !lingers() {
			// Most systems let an account ask this for itself. status tells when not.
			ran({"loginctl", "enable-linger", account()})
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
				problem = must("restart", s.unit)
			}
			break
		}
		done = "the gateway is off\n"
		// The file goes first: a client that loses the organism takes it for a
		// restart while the file is there. The stop goes by what systemd has read.
		manager("disable", s.unit)
		if err := os.remove(s.file); err != nil && os.exists(s.file) {
			problem = fmt.aprintf("%s cannot be removed: %v", s.file, err)
			break
		}
		problem = must("stop", s.unit)
		manager("daemon-reload")
		manager("reset-failed", s.unit)
	case "logs":
		text, status := ran({"journalctl", "--user", "--unit", s.unit, "--lines", "60", "--output", "short-iso", "--no-pager"})
		if status != 0 {
			return fmt.aprintf("journalctl could not read the log: %s", first_line(text)), 1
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
	return slice.clone([]string{"journalctl", "--user", "--unit", fmt.tprintf("%s.service", name_for(root)), "--lines", "60", "--output", "short-iso", "--follow"})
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
	case s.active == "failed":
		fmt.sbprintf(&b, "on, but it failed (%s): gateway logs may say why, gateway restart tries again", s.result)
	case s.sub == "auto-restart":
		fmt.sbprintf(&b, "on, and about to start again after it ended (%s): gateway logs may say why", s.result if s.result != "" else "by itself")
	case s.active != "active" && s.active != "activating":
		strings.write_string(&b, "on, but stopped: gateway restart starts it")
	case s.owner != 0 && s.owner != s.main:
		fmt.sbprintf(&b, "on, and waiting: process %d is the organism now, and the gateway takes over when it ends", s.owner)
	case s.owner == 0:
		fmt.sbprintf(&b, "on, and starting: process %d", s.main)
	case:
		fmt.sbprintf(&b, "on: process %d serves %s", s.main, h.root)
	}
	if s.enabled {
		if lingers() {
			strings.write_string(&b, "\nit starts with the system, and goes on after you log out")
		} else {
			fmt.sbprintf(&b, "\nit starts when you log in and stops when you log out; `sudo loginctl enable-linger %s` has it go on", account())
		}
	}
	fmt.sbprintf(&b, "\nunit %s", s.unit)
	if named := home.key_from_environment(h); named != "" {
		fmt.sbprintf(&b, "\nwarning: the model's key is only in %s, which the gateway does not see. Put it in config.jsonc, or sign in", named)
	}
	return strings.to_string(b)
}
