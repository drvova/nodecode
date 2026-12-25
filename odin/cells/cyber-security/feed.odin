package cyber_security

import "base:runtime"
import "core:encoding/json"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:wire"

// The copy that came with the cell. It answers when the feed cannot be had, and
// it alone vouches for the commands a check may run.
SHIPPED :: #load("advisories.json", string)

// Latest is what the last reading of the feed left.
Latest :: struct {
	lock:    sync.Mutex,
	// The last copy that was in form, from the heap. Empty before the first.
	text:    string,
	// Why the last reading brought nothing.
	problem: string,
	// Unix seconds of when text came, and of the last reading.
	came:    i64,
	asked:   i64,
}

latest: Latest

Feed :: struct {
	advisories: []wire.Value,
	// Which copy this is and how old, in a line.
	status:     string,
}

// take keeps what the feed's address answered, if it is a feed, and otherwise why
// it is not. A feed with one entry out of form is refused whole.
take :: proc(l: ^Latest, url: string, status: int, body, failure: string, now: time.Time) {
	problem: string
	switch {
	case status == 0:
		problem = failure if failure != "" else "no answer"
	case status != 200:
		problem = fmt.tprintf("the feed answered HTTP %d", status)
	case:
		if feed, ok := wire.parse(body, allocator = context.temp_allocator); !ok {
			problem = fmt.tprintf("what %s answers is not JSON", url)
		} else if why := form_problem(feed); why != "" {
			problem = fmt.tprintf("what %s answers is refused: %s", url, why)
		}
	}
	heap := runtime.heap_allocator()
	text := strings.clone(body, heap) if problem == "" else ""
	problem = strings.clone(problem, heap)
	sync.guard(&l.lock)
	delete(l.problem, heap)
	l.problem, l.asked = problem, time.to_unix_seconds(now)
	if text != "" {
		delete(l.text, heap)
		l.text, l.came = text, l.asked
	}
}

// current is the feed that answers now, the caller's own copy.
current :: proc(l: ^Latest) -> Feed {
	text, problem: string
	came, asked: i64
	{
		sync.guard(&l.lock)
		text, problem, came, asked = strings.clone(l.text), strings.clone(l.problem), l.came, l.asked
	}
	which: string
	switch {
	case text == "" && asked == 0:
		which = "the copy that came with the cell, as the live one is not read yet"
	case text == "":
		which = "the copy that came with the cell, as the live one cannot be had"
	case problem != "":
		which = "the last good copy, as the live one cannot be had"
	case:
		which = "live"
	}
	feed, _ := wire.parse(text if text != "" else SHIPPED)
	b := strings.builder_make()
	updated := wire.str(feed, "updated")
	fmt.sbprintf(&b, "feed: %s, written %s", which, updated)
	if written, used := time.iso8601_to_time_utc(updated); used > 0 {
		days := int(time.duration_hours(time.diff(written, time.now())) / 24)
		if days > 0 {
			fmt.sbprintf(&b, " (%d day%s ago)", days, "" if days == 1 else "s")
		}
	}
	if asked != 0 {
		// When the copy that answers was fetched, or for the shipped one, tried for.
		moment, _ := time.time_to_rfc3339(time.unix(came if came != 0 else asked, 0), 0, false)
		fmt.sbprintf(&b, ", %s %s", "read" if came != 0 else "tried", moment)
	}
	if problem != "" {
		fmt.sbprintf(&b, " (%s)", printable(problem))
	}
	return {wire.array(feed, "advisories"), strings.to_string(b)}
}

advisory :: proc(feed: Feed, id: string) -> (found: wire.Value, ok: bool) {
	for each in feed.advisories {
		if strings.equal_fold(wire.str(each, "id"), id) {
			return each, true
		}
	}
	return
}

KINDS :: []string{"version", "npm", "composer", "wp-plugin", "command", "files"}
SEVERITIES :: []string{"critical", "high", "medium", "low"}

// form_problem says why a text is not a feed, or nothing. It is the gate the
// feed is published through, but for a kind of check it does not know: that one
// is said to be unknown in the report, and does not cost the rest.
form_problem :: proc(feed: wire.Value) -> string {
	if !wire.is_object(feed) {
		return "it is not a JSON object"
	}
	if wire.integer(feed, "format") != 1 {
		return "format is not 1"
	}
	if updated := wire.str(feed, "updated"); !shaped(updated, "dddd-dd-ddTdd:ddZ") && !shaped(updated, "dddd-dd-ddTdd:dd:ddZ") {
		return "updated is not a time like 2026-10-22T04:00:00Z"
	}
	advisories := wire.array(feed, "advisories")
	if len(advisories) == 0 {
		return "advisories is not a list with something in it"
	}
	if !all_printable(feed) {
		return "it has a control character in a text"
	}
	known := make(map[string]bool)
	for a, i in advisories {
		id := wire.str(a, "id")
		if why := advisory_problem(a, id); why != "" {
			return fmt.tprintf("%s: %s", id if id != "" else fmt.tprintf("advisory %d", i + 1), why)
		}
		if known[id] {
			return fmt.tprintf("%s: id is used twice", id)
		}
		known[id] = true
	}
	return ""
}

advisory_problem :: proc(a: wire.Value, id: string) -> string {
	if !wire.is_object(a) {
		return "it is not an object"
	}
	if id == "" || id[0] == '-' || id[0] == '.' || !made_of(id, "abcdefghijklmnopqrstuvwxyz0123456789.-") {
		return "id is not a slug in small letters"
	}
	for key in ([]string{"title", "summary", "affected"}) {
		if strings.trim_space(wire.str(a, key)) == "" {
			return fmt.tprintf("%s is missing", key)
		}
	}
	if !shaped(wire.str(a, "date"), "dddd-dd-dd") {
		return "date is not YYYY-MM-DD"
	}
	if !slice.contains(SEVERITIES, wire.str(a, "severity")) {
		return "severity is not one of critical, high, medium, low"
	}
	if _, is_bool := wire.at(a, "exploited").(bool); !is_bool {
		return "exploited is not true or false"
	}
	if !are_texts(wire.at(a, "patch")) {
		return "patch says no fix"
	}
	if !are_texts(wire.at(a, "sources")) {
		return "sources is not a list of links"
	}
	for link in texts(a, "sources") {
		if !strings.has_prefix(link, "https://") && !strings.has_prefix(link, "http://") || strings.contains_any(link, " \t\n") {
			return "sources are not links"
		}
	}
	for cve in texts(a, "cves") {
		named := len(cve) >= 13 && shaped(cve[:9], "CVE-dddd-") && made_of(cve[9:], "0123456789")
		if !named && !shaped(cve, "GHSA-aaaa-aaaa-aaaa") {
			return fmt.tprintf("%q is not a CVE or GHSA id", cve)
		}
	}
	for key in ([]string{"mitigation", "iocs", "fixed"}) {
		value := wire.at(a, key)
		if _, is_text := value.(string); value != nil && !is_text && !are_texts(value, least = 0) {
			return fmt.tprintf("%s is not a list of texts", key)
		}
	}
	for c, i in wire.array(a, "checks") {
		if why := check_problem(c); why != "" {
			return fmt.tprintf("check %d: %s", i + 1, why)
		}
	}
	return ""
}

check_problem :: proc(c: wire.Value) -> string {
	kind := wire.str(c, "kind")
	if kind == "" {
		return "it names no kind"
	}
	list: string
	versions := true
	switch kind {
	case "version":
		list = "command"
	case "composer":
		list = "packages"
	case "wp-plugin":
		list = "slugs"
	case "npm":
		if strings.trim_space(wire.str(c, "package")) == "" {
			return "package is missing"
		}
	case "command":
		list, versions = "command", false
	case "files":
		list, versions = "paths", false
	case:
		return ""
	}
	if list != "" && !are_texts(wire.at(c, list)) {
		return fmt.tprintf("%s is not a list of texts", list)
	}
	if versions {
		fixed, bad := wire.at(c, "fixed"), wire.at(c, "bad")
		if fixed == nil && bad == nil {
			return "names neither fixed nor bad versions"
		}
		if fixed != nil && !are_texts(fixed) || bad != nil && !are_texts(bad) {
			return "fixed or bad is not a list of texts"
		}
		if least := wire.at(c, "min"); least != nil {
			if _, ok := parse_version(least.(string) or_else ""); !ok {
				return "min is not a version"
			}
		}
		for key in ([]string{"fixed", "bad"}) {
			for version in texts(c, key) {
				if _, ok := parse_version(version); !ok && !(key == "bad" && version == "*") {
					return fmt.tprintf("version %q does not parse", version)
				}
			}
		}
	}
	if value := wire.at(c, "backport"); value != nil && !are_texts(value) {
		return "backport is not a list of texts"
	}
	if value := wire.at(c, "needs"); value != nil {
		if needs := wire.str(c, "needs"); needs != "dir" && needs != "host" {
			return "needs is not dir or host"
		}
	}
	if value := wire.at(c, "line"); value != nil {
		if line, _ := wire.integer(c, "line"); line < 1 || line > 4 {
			return "line is not 1 to 4"
		}
	}
	if value := wire.at(c, "match"); value != nil && wire.str(c, "match") == "" {
		return "match is not a regular expression"
	}
	return ""
}

// texts reads a list of texts, or a text alone as a list of one.
texts :: proc(value: wire.Value, key: string) -> []string {
	found := make([dynamic]string)
	if alone := wire.str(value, key); alone != "" {
		append(&found, alone)
	}
	for each in wire.array(value, key) {
		append(&found, each.(string) or_else "")
	}
	return found[:]
}

are_texts :: proc(value: wire.Value, least := 1) -> bool {
	items := wire.array(value)
	for each in items {
		if strings.trim_space(each.(string) or_else "") == "" {
			return false
		}
	}
	_, is_list := value.(json.Array)
	return is_list && len(items) >= least
}

// shaped compares a text with a shape in which d is a digit, a a small letter or
// a digit, and all else itself.
shaped :: proc(text, shape: string) -> bool {
	if len(text) != len(shape) {
		return false
	}
	for i in 0 ..< len(shape) {
		c := text[i]
		switch shape[i] {
		case 'd':
			if c < '0' || c > '9' {
				return false
			}
		case 'a':
			if (c < '0' || c > '9') && (c < 'a' || c > 'z') {
				return false
			}
		case:
			if c != shape[i] {
				return false
			}
		}
	}
	return true
}

made_of :: proc(text, letters: string) -> bool {
	for i in 0 ..< len(text) {
		if strings.index_byte(letters, text[i]) < 0 {
			return false
		}
	}
	return true
}

is_control :: proc(c: rune) -> bool {
	return c < ' ' && c != '\n' && c != '\t' || c >= 0x7f && c < 0xa0
}

// all_printable keeps what would move the cursor or color a terminal out of the
// feed.
all_printable :: proc(value: wire.Value) -> bool {
	#partial switch v in value {
	case string:
		for c in v {
			if is_control(c) {
				return false
			}
		}
	case json.Array:
		for each in v {
			all_printable(each) or_return
		}
	case json.Object:
		for _, each in v {
			all_printable(each) or_return
		}
	}
	return true
}

// printable is a program's first line of output, for a line of the report.
printable :: proc(text: string) -> string {
	line, _, _ := strings.partition(strings.trim_space(text), "\n")
	b := strings.builder_make()
	for c in line {
		if strings.builder_len(b) >= 160 {
			break
		}
		if !is_control(c) {
			strings.write_rune(&b, c)
		}
	}
	return strings.to_string(b)
}
