package service

import "../home"
import "../proc_run"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sys/posix"
import "core:time"

// An agent lives in the account's login on the screen, and ends with it. It has
// no sign of life to give, and no journal: what it says goes to a file.

@(private)
SUFFIX :: ".plist"

// How long launchd gives an agent it stops, and may take to let go of it.
@(private)
STOP_LIMIT :: 60

@(private)
unit_of :: proc(name: string) -> string {
	return name
}

// supervised says whether launchd started this process as the home's gateway.
supervised :: proc(root: string) -> bool {
	return os.get_env("XPC_SERVICE_NAME", context.temp_allocator) == name_for(root)
}

@(private)
folder :: proc() -> string {
	return fmt.tprintf("%s/Library/LaunchAgents", os.get_env("HOME", context.temp_allocator))
}

@(private)
log_file :: proc(unit: string) -> string {
	return fmt.tprintf("%s/Library/Logs/nodecode-odin/%s.log", os.get_env("HOME", context.temp_allocator), unit)
}

@(private)
domain :: proc() -> string {
	return fmt.tprintf("gui/%d", posix.getuid())
}

@(private)
target :: proc(unit: string) -> string {
	return fmt.tprintf("%s/%s", domain(), unit)
}

@(private)
look :: proc(s: ^State) {
	if said, status := ran({"launchctl", "print", domain()}); status != 0 {
		s.reason = fmt.tprintf("launchd runs an account's own programs only while it is logged in on the Mac's screen (%s); `nodecode-odin serve` in a terminal you keep open does the same", first_line(said))
		return
	}
	said, status := ran({"launchctl", "print", target(s.unit)})
	if status != 0 {
		return
	}
	s.enabled, s.phase = true, .Again
	for line in strings.split_lines_iterator(&said) {
		// What is about the agent itself is one tab in.
		if !strings.has_prefix(line, "\t") || strings.has_prefix(line, "\t\t") {
			continue
		}
		key, _, value := strings.partition(line[1:], " = ")
		switch key {
		case "pid":
			s.main, _ = strconv.parse_int(value, 10)
			s.phase = .Running
		case "last exit code":
			s.ended = fmt.tprintf("exit %s", value) if value != "(never exited)" else ""
		case "last terminating signal":
			s.ended = value
		}
	}
}

@(private)
start :: proc(s: State, changed: bool) -> (problem: string) {
	if s.enabled && !changed {
		return
	}
	return restart(s)
}

// restart has launchd read the file anew, which it does only for an agent it
// does not hold. A shell does it: asked from inside the gateway, this process
// ends with the first of the steps.
@(private)
restart :: proc(s: State) -> (problem: string) {
	STEPS :: `launchctl bootout "$1" 2>/dev/null
n=0
while launchctl print "$1" >/dev/null 2>&1; do
  n=$((n + 1)); [ "$n" -lt 350 ] || { echo "launchd did not let go of it"; exit 1; }
  sleep 0.2
done
launchctl enable "$1" && launchctl bootstrap "$2" "$3"`
	os.make_directory_all(fmt.tprintf("%s/Library/Logs/nodecode-odin", os.get_env("HOME", context.temp_allocator)))
	steps := []string{"/bin/sh", "-c", STEPS, "sh", target(s.unit), domain(), s.file}
	if inside(s) {
		nowhere := posix.open("/dev/null", {.RDWR, .CLOEXEC})
		defer posix.close(nowhere)
		if !proc_run.detach(steps, "/", nowhere, nowhere, nowhere) {
			return strings.clone("no process could be started")
		}
		return
	}
	if said, status := ran(steps); status != 0 {
		return fmt.aprintf("launchd did not take %s: %s", s.file, first_line(said))
	}
	return
}

@(private)
forget :: proc(s: State) {
	// It starts no agent whose file is gone.
}

@(private)
stop :: proc(s: State) -> (problem: string) {
	said, status := ran({"launchctl", "bootout", target(s.unit)})
	// It may answer before the agent has ended.
	began := time.tick_now()
	for time.tick_since(began) < (STOP_LIMIT + 10) * time.Second {
		if _, held := ran({"launchctl", "print", target(s.unit)}); held != 0 {
			return
		}
		time.sleep(200 * time.Millisecond)
	}
	return fmt.aprintf("launchctl bootout did not end it (%d): %s", status, first_line(said))
}

@(private)
log_argv :: proc(unit: string, follow: bool) -> []string {
	return slice.clone([]string{"tail", "-n", "60", "-F", log_file(unit)} if follow else []string{"tail", "-n", "60", log_file(unit)})
}

@(private)
lasts :: proc() -> string {
	return "it starts when you log in, and stops when you log out"
}

// inside says whether stopping the agent would end this process.
@(private)
inside :: proc(s: State) -> bool {
	at := int(posix.getpid())
	for at > 1 && s.main != 0 {
		if at == s.main {
			return true
		}
		said, status := ran({"ps", "-o", "ppid=", "-p", fmt.tprint(at)})
		above, ok := strconv.parse_int(said, 10)
		if status != 0 || !ok {
			return false
		}
		at = above
	}
	return false
}

@(private)
unit_text :: proc(root, program: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	word :: proc(b: ^strings.Builder, text: string) {
		strings.write_string(b, "<string>")
		for i in 0 ..< len(text) {
			switch text[i] {
			case '&':
				strings.write_string(b, "&amp;")
			case '<':
				strings.write_string(b, "&lt;")
			case '>':
				strings.write_string(b, "&gt;")
			case:
				strings.write_byte(b, text[i])
			}
		}
		strings.write_string(b, "</string>\n")
	}
	key :: proc(b: ^strings.Builder, name, text: string) {
		fmt.sbprintf(b, "<key>%s</key>", name)
		word(b, text)
	}
	name, unit := home.name_of(root), name_for(root)
	// Two dashes may not stand in a comment.
	plain, _ := strings.replace_all(root, "--", "- -", context.temp_allocator)
	fmt.sbprintf(&b, "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<!-- %s%s -->\n", MARK, plain)
	strings.write_string(&b, "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n<plist version=\"1.0\">\n<dict>\n")
	key(&b, "Label", unit)
	strings.write_string(&b, "<key>ProgramArguments</key><array>\n")
	word(&b, program)
	if name != "" {
		word(&b, "-p")
		word(&b, name)
	}
	word(&b, "serve")
	strings.write_string(&b, "</array>\n")
	key(&b, "WorkingDirectory", root)
	key(&b, "StandardOutPath", log_file(unit))
	key(&b, "StandardErrorPath", log_file(unit))
	strings.write_string(&b, "<key>EnvironmentVariables</key><dict>\n")
	if name == "" {
		key(&b, "NODECODE_HOME", root)
	}
	if borrowed() {
		key(&b, "HOME", os.get_env("HOME", context.temp_allocator))
	}
	for variable in CARRIED {
		if value := os.get_env(variable, context.temp_allocator); value != "" {
			key(&b, variable, value)
		}
	}
	fmt.sbprintf(&b, "</dict>\n<key>RunAtLoad</key><true/>\n<key>KeepAlive</key><true/>\n<key>ThrottleInterval</key><integer>5</integer>\n<key>ExitTimeOut</key><integer>%d</integer>\n</dict>\n</plist>\n", STOP_LIMIT)
	return strings.to_string(b)
}
