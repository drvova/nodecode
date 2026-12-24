package service

import "../home"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sys/posix"

@(private)
SUFFIX :: ".service"

@(private)
unit_of :: proc(name: string) -> string {
	return fmt.tprintf("%s%s", name, SUFFIX)
}

// supervised says whether systemd started this process as a home's gateway.
supervised :: proc(root: string) -> bool {
	return os.get_env("NOTIFY_SOCKET", context.temp_allocator) != ""
}

// folder is where a person's own units are.
@(private)
folder :: proc() -> string {
	config := os.get_env("XDG_CONFIG_HOME", context.temp_allocator)
	if config == "" {
		config = fmt.tprintf("%s/.config", os.get_env("HOME", context.temp_allocator))
	}
	return fmt.tprintf("%s/systemd/user", config)
}

// look asks how the unit stands.
@(private)
look :: proc(s: ^State) {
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
			switch value {
			case "failed":
				s.phase = .Failed
			case "active", "activating":
				s.phase = .Running
			}
		case "SubState":
			if value == "auto-restart" {
				s.phase = .Again
			}
		case "UnitFileState":
			s.enabled = value == "enabled"
		case "Result":
			s.ended = value if value != "success" else ""
		case "MainPID":
			s.main, _ = strconv.parse_int(value, 10)
		case "ControlGroup":
			s.group = value
		}
	}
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
must :: proc(args: ..string) -> (problem: string) {
	said, status := manager(..args)
	if status == 0 {
		return ""
	}
	return fmt.aprintf("systemctl --user %s failed: %s", strings.join(args, " ", context.temp_allocator), first_line(said))
}

@(private)
start :: proc(s: State, changed: bool) -> (problem: string) {
	if changed {
		if problem = must("daemon-reload"); problem != "" {
			return
		}
	}
	if problem = must("enable", "--now", s.unit); problem != "" {
		return
	}
	if !lingers() {
		// Most systems let an account ask this for itself. status tells when not.
		ran({"loginctl", "enable-linger", account()})
	}
	return
}

@(private)
restart :: proc(s: State) -> (problem: string) {
	if problem = must("daemon-reload"); problem != "" {
		return
	}
	return must("restart", s.unit)
}

// forget has it not start at the next login. It goes by the unit's file.
@(private)
forget :: proc(s: State) {
	manager("disable", s.unit)
}

@(private)
stop :: proc(s: State) -> (problem: string) {
	problem = must("stop", s.unit)
	manager("daemon-reload")
	manager("reset-failed", s.unit)
	return
}

@(private)
log_argv :: proc(unit: string, follow: bool) -> []string {
	return slice.clone([]string{"journalctl", "--user", "--unit", unit, "--lines", "60", "--output", "short-iso", "--follow" if follow else "--no-pager"})
}

// lasts says how long the gateway stays.
@(private)
lasts :: proc() -> string {
	if lingers() {
		return "it starts with the system, and goes on after you log out"
	}
	return fmt.tprintf("it starts when you log in and stops when you log out; `sudo loginctl enable-linger %s` has it go on", account())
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

@(private)
unit_text :: proc(root, program: string) -> string {
	name := home.name_of(root)
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "# %s%s\n", MARK, root)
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
