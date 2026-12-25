package cyber_security

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:text/regex"
import "core:time"
import "nodecode:wire"

// What one check found. Unknown is what could not be told, and Skipped what was
// not looked at: neither is ever counted as patched.
Status :: enum {
	Vulnerable,
	Unknown,
	Skipped,
	// The advisory has no check a machine can make.
	Manual,
	Patched,
	Absent,
}

Needs :: enum {
	Nothing,
	Folder,
	Host,
}

Result :: struct {
	status: Status,
	why:    string,
	// What it was skipped for the want of.
	needs:  Needs,
}

Ran :: struct {
	output, errors: string,
	code:           int,
	// There is no such program here.
	missing:        bool,
	// Why it did not come to its end.
	problem:        string,
}

// Machine is what the checks look at.
Machine :: struct {
	// The site's folder and public name, or empty.
	dir, host: string,
	shipped:   map[string]bool,
	run:       proc(argv: []string, limit: time.Duration) -> Ran,
	windows:   bool,
	// No program is started after it.
	deadline:  time.Tick,
}

// parse_version reads the first dotted version in a text.
parse_version :: proc(text: string) -> (version: []int, ok: bool) {
	digit :: proc(text: string, i: int) -> bool {
		return i < len(text) && text[i] >= '0' && text[i] <= '9'
	}
	parts := make([dynamic]int)
	for i := 0; i < len(text); i += 1 {
		if !digit(text, i) {
			continue
		}
		clear(&parts)
		for {
			number := 0
			for ; digit(text, i); i += 1 {
				number = min(number * 10 + int(text[i] - '0'), 1 << 48)
			}
			append(&parts, number)
			if i >= len(text) || text[i] != '.' || !digit(text, i + 1) {
				break
			}
			i += 1
		}
		if len(parts) > 1 {
			return parts[:], true
		}
	}
	return nil, false
}

part :: proc(version: []int, i: int) -> int {
	return version[i] if i < len(version) else 0
}

// older compares two versions, where a part that is missing is 0.
older :: proc(a, b: []int) -> bool {
	for i in 0 ..< max(len(a), len(b)) {
		if part(a, i) != part(b, i) {
			return part(a, i) < part(b, i)
		}
	}
	return false
}

shown :: proc(version: []int) -> string {
	b := strings.builder_make()
	for number, i in version {
		fmt.sbprintf(&b, "%s%d", "." if i > 0 else "", number)
	}
	return strings.to_string(b)
}

// judge holds a version against a check's own lists: bad has exact builds, min is
// the first affected one, and fixed has one entry for each release line. A line is
// the first `line` parts of a version: 2 as in PHP 8.3, 1 as in Node 24. On a line
// that no fix names, a version older than the newest fix is on one that ended.
judge :: proc(version: []int, check: wire.Value) -> (status: Status, why: string) {
	text := shown(version)
	fixes := make([dynamic][]int)
	for each in texts(check, "bad") {
		if bad, ok := parse_version(each); ok && !older(bad, version) && !older(version, bad) {
			return .Vulnerable, fmt.tprintf("%s is the bad build", text)
		}
	}
	if least, ok := parse_version(wire.str(check, "min")); ok && older(version, least) {
		return .Patched, fmt.tprintf("%s predates the affected range", text)
	}
	for each in texts(check, "fixed") {
		if fix, ok := parse_version(each); ok {
			append(&fixes, fix)
		}
	}
	if len(fixes) == 0 {
		return .Patched, fmt.tprintf("%s is not a bad build", text)
	}
	depth, given := wire.integer(check, "line")
	if !given {
		depth = 2
	}
	newest := fixes[0]
	search: for fix in fixes {
		if older(newest, fix) {
			newest = fix
		}
		for i in 0 ..< depth {
			if part(fix, i) != part(version, i) {
				continue search
			}
		}
		if older(version, fix) {
			return .Vulnerable, fmt.tprintf("%s < %s", text, shown(fix))
		}
		return .Patched, fmt.tprintf("%s >= %s", text, shown(fix))
	}
	if older(version, newest) {
		return .Vulnerable, fmt.tprintf("%s is on a line with no fix; move to %s", text, strings.join(texts(check, "fixed"), " / "))
	}
	return .Patched, fmt.tprintf("%s is newer than every fix", text)
}

// versioned judges a version as something names it. One that cannot be read is
// unknown, unless every version is bad.
versioned :: proc(text: string, check: wire.Value) -> Result {
	if slice.contains(texts(check, "bad"), "*") {
		return {status = .Vulnerable, why = fmt.tprintf("%s is installed", printable(text) if text != "" else "it")}
	}
	version, ok := parse_version(text)
	if !ok {
		number, whole := strconv.parse_int(strings.trim_space(text), 10)
		if !whole || number < 0 {
			return {status = .Unknown, why = fmt.tprintf("it is here, but its version %q cannot be compared", printable(text))}
		}
		version = make([]int, 1)
		version[0] = number
	}
	status, why := judge(version, check)
	return {status = status, why = why}
}

// worst is the result of several installed copies.
worst :: proc(versions: []string, check: wire.Value) -> (result: Result) {
	for version, i in versions {
		if one := versioned(version, check); i == 0 || one.status < result.status {
			result = one
		}
	}
	return
}

key_of :: proc(words: []string) -> string {
	return strings.join(words, "\x00")
}

// shipped_commands is every command that the copy shipped with the cell carries.
shipped_commands :: proc() -> map[string]bool {
	feed, _ := wire.parse(SHIPPED)
	return commands_of(wire.array(feed, "advisories"))
}

commands_of :: proc(advisories: []wire.Value) -> map[string]bool {
	found := make(map[string]bool)
	for a in advisories {
		for c in wire.array(a, "checks") {
			for key in ([]string{"command", "backport"}) {
				if words := texts(c, key); len(words) > 0 {
					found[key_of(words)] = true
				}
			}
		}
	}
	return found
}

// python_package is the package whose version a check asks Python for, in the one
// form that has.
python_package :: proc(words: []string) -> (name: string, ok: bool) {
	if len(words) != 3 || words[0] != "python3" || words[1] != "-c" {
		return
	}
	name = strings.trim_prefix(words[2], "import importlib.metadata as m; print(m.version('")
	if len(name) == len(words[2]) || !strings.has_suffix(name, "'))") {
		return
	}
	name = name[:len(name) - len("'))")]
	LETTERS :: "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
	ok = name != "" && made_of(name, LETTERS + "._-") && made_of(name[:1], LETTERS) && made_of(name[len(name) - 1:], LETTERS)
	return
}

// runnable turns a command of the feed into the words that may run, or says why
// none may. It runs only when the copy shipped with the cell carries it word for
// word, or when it asks for the version of a Python package: then the package's
// name is an argument to a script of our own, and never code.
runnable :: proc(words: []string, m: ^Machine) -> (filled: []string, refused: string) {
	if name, ok := python_package(words); ok {
		return slice.clone([]string{"python3", "-c", "import importlib.metadata as m, sys; print(m.version(sys.argv[1]))", name}), ""
	}
	if !m.shipped[key_of(words)] {
		return nil, "not run: this command came with the feed after this copy of the cell did; an update of nodecode brings it"
	}
	out := make([]string, len(words))
	for word, i in words {
		if why := unfillable(word, m); why != "" {
			return nil, fmt.tprintf("not run: %s", why)
		}
		out[i] = fill(word, m)
	}
	return out, ""
}

// unfillable says why the folder or the host may not go into a text. Commands
// quote both for a shell, and what ends a quote would run what follows it.
unfillable :: proc(text: string, m: ^Machine) -> string {
	if strings.contains(text, "{host}") && !is_host(m.host) {
		return fmt.tprintf("%q is not a host name", m.host)
	}
	if strings.contains(text, "{dir}") {
		if m.dir == "" {
			return "it needs the site's folder"
		}
		if strings.contains_any(m.dir, "'\"`$\\") {
			return fmt.tprintf("the folder %q has a quote or a character of the shell's in its name", m.dir)
		}
		for c in m.dir {
			if c < ' ' || c == 0x7f {
				return "the folder's name has a line break or another control character"
			}
		}
	}
	return ""
}

fill :: proc(text: string, m: ^Machine) -> string {
	out, _ := strings.replace_all(text, "{host}", m.host)
	// Last, as a folder may be named like that.
	out, _ = strings.replace_all(out, "{dir}", strings.trim_right(m.dir, "/"))
	return out
}

// is_host takes a name or an IPv4 address.
is_host :: proc(text: string) -> bool {
	rest := text
	labels := 0
	for label in strings.split_iterator(&rest, ".") {
		if len(label) == 0 || len(label) > 63 || label[0] == '-' || !made_of(label, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-") {
			return false
		}
		labels += 1
	}
	return labels > 0 && len(text) <= 253 && text[len(text) - 1] != '.'
}

needs :: proc(check: wire.Value) -> Needs {
	switch wire.str(check, "needs") {
	case "dir":
		return .Folder
	case "host":
		return .Host
	}
	switch wire.str(check, "kind") {
	case "npm", "composer", "wp-plugin":
		return .Folder
	}
	for key in ([]string{"command", "paths"}) {
		for word in texts(check, key) {
			if strings.contains(word, "{dir}") {
				return .Folder
			}
			if strings.contains(word, "{host}") {
				return .Host
			}
		}
	}
	return .Nothing
}

// start runs a command of the feed, if it may be run here.
start :: proc(words: []string, m: ^Machine) -> (ran: Ran, refused: string) {
	filled: []string
	if filled, refused = runnable(words, m); refused != "" {
		return
	}
	if m.windows && (filled[0] == "sh" || filled[0] == "bash" || filled[0] == "cat") {
		return {}, fmt.tprintf("not run: it needs %s, a program of POSIX systems, and this is Windows", filled[0])
	}
	left := time.tick_diff(time.tick_now(), m.deadline)
	if left <= 0 {
		return {}, "not run: there was no time left for it"
	}
	return m.run(filled, left), ""
}

run_check :: proc(check: wire.Value, m: ^Machine) -> Result {
	switch need := needs(check); {
	case need == .Folder && m.dir == "":
		return {.Skipped, "needs the site's folder", .Folder}
	case need == .Host && m.host == "":
		return {.Skipped, "needs the site's host name", .Host}
	}
	kind := wire.str(check, "kind")
	for key in ([]string{"package", "slugs"}) {
		for name in texts(check, key) {
			if !is_package_name(name, key == "package") {
				return {status = .Skipped, why = fmt.tprintf("not looked at: %q is not the name of a package", name)}
			}
		}
	}
	switch kind {
	case "version":
		return check_version(check, m)
	case "command":
		return check_command(check, m)
	case "files":
		return check_files(check, m)
	case "npm":
		return check_read(check, "not in this project", npm_versions(m.dir, wire.str(check, "package")))
	case "composer":
		return check_read(check, "not in this project", composer_versions(m.dir, texts(check, "packages")))
	case "wp-plugin":
		return check_read(check, "the plugin is not installed", plugin_versions(m.dir, texts(check, "slugs")))
	}
	return {status = .Unknown, why = fmt.tprintf("this copy of the cell knows no check of the kind %q", kind)}
}

check_read :: proc(check: wire.Value, absent: string, versions: []string, problem: string) -> Result {
	result := worst(versions, check)
	switch {
	case len(versions) > 0 && result.status == .Vulnerable:
		return result
	case problem != "":
		return {status = .Unknown, why = problem}
	case len(versions) == 0:
		return {status = .Absent, why = absent}
	}
	return result
}

check_version :: proc(check: wire.Value, m: ^Machine) -> Result {
	words := texts(check, "command")
	ran, refused := start(words, m)
	if refused != "" {
		return {status = .Skipped, why = refused}
	}
	program := words[0]
	if ran.problem != "" {
		return {status = .Unknown, why = fmt.tprintf("%s did not answer: %s", program, ran.problem)}
	}
	if ran.missing || ran.code == 127 {
		if m.windows && program == "python3" {
			return {status = .Skipped, why = "python3 is not on the PATH, so what its packages are is not known"}
		}
		return {status = .Absent, why = fmt.tprintf("%s is not on the PATH", program)}
	}
	if ran.code != 0 {
		// Only what is known to say "it is not there" counts as that.
		_, is_package := python_package(words)
		switch {
		case is_package && strings.contains(ran.errors, "PackageNotFoundError"):
			return {status = .Absent, why = "not installed here"}
		case program == "cat" && len(words) == 2 && is_gone(words[1]):
			return {status = .Absent, why = "not installed here"}
		case program == "sh" && strings.trim_space(ran.output) == "" && strings.trim_space(ran.errors) == "":
			return {status = .Absent, why = "not installed here"}
		}
		said := printable(ran.errors)
		return {status = .Unknown, why = fmt.tprintf("%s ended with %d%s%s", program, ran.code, ": " if said != "" else "", said)}
	}
	if strings.trim_space(ran.output) == "" {
		return {status = .Absent, why = "not installed here"}
	}
	result := versioned(ran.output, check)
	backport := texts(check, "backport")
	if result.status != .Vulnerable || len(backport) == 0 {
		return result
	}
	// A distribution builds the fix into the old version, which only its own
	// records tell.
	proof, not_run := start(backport, m)
	if not_run == "" && proof.problem != "" {
		not_run = proof.problem
	}
	if not_run != "" {
		result.why = fmt.tprintf("%s; whether the distribution built the fix in is not known: %s", result.why, not_run)
	} else if said := printable(proof.output); said != "" {
		return {status = .Patched, why = fmt.tprintf("%s, but the distribution's build has the fix (%s)", result.why, said)}
	}
	return result
}

// check_command takes what a command prints for a sign, or what of it has match.
check_command :: proc(check: wire.Value, m: ^Machine) -> Result {
	words := texts(check, "command")
	ran, refused := start(words, m)
	said := printable(ran.output)
	switch {
	case refused != "":
		return {status = .Skipped, why = refused}
	case ran.problem != "":
		return {status = .Unknown, why = fmt.tprintf("%s did not answer: %s", words[0], ran.problem)}
	case ran.missing || ran.code == 127:
		return {status = .Skipped, why = fmt.tprintf("%s is not on the PATH", words[0])}
	case said == "" && ran.code != 0:
		return {status = .Unknown, why = fmt.tprintf("%s ended with %d and found nothing: %s", words[0], ran.code, printable(ran.errors))}
	case said == "":
		return {status = .Patched, why = "nothing found"}
	}
	if match := wire.str(check, "match"); match != "" {
		flags := regex.Flags{.Unicode, .No_Capture}
		if strings.has_prefix(match, "(?i)") {
			match = match[len("(?i)"):]
			flags += {.Case_Insensitive}
		}
		pattern, err := regex.create(match, flags)
		if err != nil {
			return {status = .Unknown, why = fmt.tprintf("the pattern %q cannot be read here", match)}
		}
		if _, matched := regex.match(pattern, ran.output); !matched {
			return {status = .Patched, why = fmt.tprintf("no match in %s", said)}
		}
	}
	return {status = .Vulnerable, why = fmt.tprintf("found %s", said)}
}

check_files :: proc(check: wire.Value, m: ^Machine) -> Result {
	unknown: string
	for path in texts(check, "paths") {
		found, problem := first_match(path, m)
		if found != "" {
			return {status = .Vulnerable, why = fmt.tprintf("found %s", printable(found))}
		}
		if problem != "" {
			unknown = problem
		}
	}
	if unknown != "" {
		return {status = .Unknown, why = unknown}
	}
	return {status = .Patched, why = "nothing found"}
}

// first_match looks for a path in whose parts * and ? may stand. It starts with a
// slash, ~/ or {dir}/.
first_match :: proc(path: string, m: ^Machine) -> (found, problem: string) {
	root, rest: string
	switch {
	case strings.has_prefix(path, "{dir}/"):
		root, rest = strings.trim_right(m.dir, "/"), path[len("{dir}/"):]
	case strings.has_prefix(path, "~/"):
		home, err := os.user_home_dir(context.allocator)
		if err != nil {
			return "", "there is no home folder to look in"
		}
		root, rest = home, path[len("~/"):]
	case strings.has_prefix(path, "/"):
		if m.windows {
			return "", fmt.tprintf("%s is a path of POSIX systems, and this is Windows", path)
		}
		rest = path[1:]
	case:
		return "", fmt.tprintf("%q is not a whole path", path)
	}
	if strings.contains(rest, "**") || strings.contains(rest, "{dir}") {
		return "", fmt.tprintf("the path %q cannot be read here", path)
	}
	if why := unfillable(rest, m); why != "" {
		return "", why
	}
	return below(root, strings.split(strings.trim_right(fill(rest, m), "/"), "/"))
}

below :: proc(folder: string, parts: []string) -> (found, problem: string) {
	at := strings.concatenate({folder, "/", parts[0]})
	if !strings.contains_any(parts[0], "*?[") {
		if len(parts) > 1 {
			return below(at, parts[1:])
		}
		_, err := os.lstat(at, context.allocator)
		if err == nil {
			return at, ""
		}
		return "", "" if err == .Not_Exist else fmt.tprintf("%s cannot be looked at: %v", at, err)
	}
	entries, err := os.read_all_directory_by_path(folder if folder != "" else "/", context.allocator)
	if err != nil {
		return "", "" if err == .Not_Exist else fmt.tprintf("%s cannot be read: %v", folder, err)
	}
	for entry in entries {
		matched, bad := os.match(parts[0], entry.name)
		if bad != nil {
			return "", fmt.tprintf("the path %q cannot be read here", parts[0])
		}
		if !matched || len(parts) > 1 && entry.type != .Directory && entry.type != .Symlink {
			continue
		}
		at = strings.concatenate({folder, "/", entry.name})
		if len(parts) == 1 {
			return at, ""
		}
		why: string
		if found, why = below(at, parts[1:]); found != "" {
			return found, ""
		}
		if why != "" {
			problem = why
		}
	}
	return
}
