package cyber_security

import "core:fmt"
import "core:slice"
import "core:strings"
import "nodecode:wire"

Row :: struct {
	advisory: wire.Value,
	status:   Status,
	labels:   []string,
	results:  []Result,
}

// verdict is that of an advisory whose checks found these. One check that could
// not be made keeps the others from calling it patched.
verdict :: proc(results: []Result) -> Status {
	if len(results) == 0 {
		return .Manual
	}
	status := Status.Absent
	for r in results {
		status = min(status, r.status)
	}
	return status
}

// check_all holds the machine against every advisory, the worst first.
check_all :: proc(feed: Feed, m: ^Machine) -> []Row {
	rows := make([]Row, len(feed.advisories))
	for a, i in feed.advisories {
		checks := wire.array(a, "checks")
		row := Row{a, nil, make([]string, len(checks)), make([]Result, len(checks))}
		for c, k in checks {
			row.labels[k] = wire.str(c, "label") if wire.str(c, "label") != "" else wire.str(c, "kind")
			row.results[k] = run_check(c, m)
		}
		row.status = verdict(row.results)
		rows[i] = row
	}
	slice.stable_sort_by(rows, proc(a, b: Row) -> bool {
		return weight(a) < weight(b)
	})
	return rows
}

weight :: proc(row: Row) -> int {
	severity, _ := slice.linear_search(SEVERITIES, wire.str(row.advisory, "severity"))
	return int(row.status) * 10 + severity
}

heading :: proc(a: wire.Value) -> string {
	return fmt.tprintf("%s%s %s -- %s", strings.to_upper(wire.str(a, "severity")), " (exploited)" if wire.at(a, "exploited").(bool) or_else false else "", wire.str(a, "id"), wire.str(a, "title"))
}

// report names each advisory that calls for something on lines of its own, and
// the rest by their ids.
report :: proc(feed: Feed, m: ^Machine) -> string {
	rows := check_all(feed, m)
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s\nchecked: this machine", feed.status)
	if m.dir != "" {
		fmt.sbprintf(&b, ", the site in %s", m.dir)
	}
	if m.host != "" {
		fmt.sbprintf(&b, ", the host %s%s", m.host, "" if asks_for_host(feed) else " (no advisory has a check of a host now)")
	}
	strings.write_string(&b, "\n\n")
	WORDS :: [Status]string {
		.Vulnerable = "PATCH",
		.Unknown    = "ERROR",
		.Skipped    = "SKIP ",
		.Manual     = "READ ",
		.Patched    = "ok   ",
		.Absent     = "--   ",
	}
	words := WORDS
	counts: [Status]int
	groups: [Needs][dynamic]string
	absent: [dynamic]string
	for row in rows {
		counts[row.status] += 1
		id := wire.str(row.advisory, "id")
		if row.status == .Absent {
			append(&absent, id)
			continue
		}
		if need := only_wants(row); need != .Nothing {
			append(&groups[need], id)
			continue
		}
		fmt.sbprintf(&b, "%s %s\n", words[row.status], heading(row.advisory))
		for r, i in row.results {
			if r.status != .Absent {
				fmt.sbprintf(&b, "    %s: %s\n", row.labels[i], r.why)
			}
		}
	}
	if ids := groups[.Folder]; len(ids) > 0 {
		fmt.sbprintf(&b, "\nSKIP, as each needs a site's folder: %s\n", strings.join(ids[:], ", "))
	}
	if ids := groups[.Host]; len(ids) > 0 {
		fmt.sbprintf(&b, "\nSKIP, as each needs a site's host name: %s\n", strings.join(ids[:], ", "))
	}
	if len(absent) > 0 {
		fmt.sbprintf(&b, "\nNot found here, on the PATH, in the system's python3 or in the site: %s\n", strings.join(absent[:], ", "))
	}
	fmt.sbprintf(&b, "\n%d to patch%s. %d not known: ERROR and SKIP are not a sign of being safe. %d to READ: they have no check, and matter if you use what they name.\n", counts[.Vulnerable], "; show ID gives each fix" if counts[.Vulnerable] > 0 else "", counts[.Unknown] + counts[.Skipped], counts[.Manual])
	return strings.to_string(b)
}

// only_wants is what an advisory was skipped for, if nothing else is to be told.
only_wants :: proc(row: Row) -> (need: Needs) {
	for r in row.results {
		if r.status == .Absent {
			continue
		}
		if r.needs == .Nothing || need != .Nothing && need != r.needs {
			return .Nothing
		}
		need = r.needs
	}
	return
}

asks_for_host :: proc(feed: Feed) -> bool {
	for a in feed.advisories {
		for c in wire.array(a, "checks") {
			if needs(c) == .Host {
				return true
			}
		}
	}
	return false
}

list :: proc(feed: Feed) -> string {
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s\n\n", feed.status)
	for a in feed.advisories {
		fmt.sbprintf(&b, "%s  %s\n", wire.str(a, "date"), heading(a))
	}
	return strings.to_string(b)
}

// show gives one advisory whole. Its checks are told as this copy would run them,
// for a machine that is reached some other way.
show :: proc(feed: Feed, id: string, seen: Machine) -> string {
	m := seen
	a, found := advisory(feed, id)
	if !found {
		return fmt.tprintf("there is no advisory %q; the list has their names", id)
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%s\n%s\n%s", feed.status, heading(a), wire.str(a, "date"))
	for cve in texts(a, "cves") {
		fmt.sbprintf(&b, ", %s", cve)
	}
	fmt.sbprintf(&b, "\n\n%s\n\nAffected: %s\n", wire.str(a, "summary"), wire.str(a, "affected"))
	if fixed := texts(a, "fixed"); len(fixed) > 0 {
		fmt.sbprintf(&b, "Fixed in: %s\n", strings.join(fixed, ", "))
	}
	for part in ([][2]string{{"patch", "Patch"}, {"mitigation", "Until you can patch"}, {"iocs", "Signs of compromise"}, {"sources", "Sources"}}) {
		if items := texts(a, part[0]); len(items) > 0 {
			fmt.sbprintf(&b, "\n%s:\n- %s\n", part[1], strings.join(items, "\n- "))
		}
	}
	if checks := wire.array(a, "checks"); len(checks) > 0 {
		strings.write_string(&b, "\nChecks:\n")
		for c in checks {
			fmt.sbprintf(&b, "- %s\n", told(c, &m))
		}
	}
	return strings.to_string(b)
}

told :: proc(check: wire.Value, m: ^Machine) -> string {
	b := strings.builder_make()
	kind := wire.str(check, "kind")
	fmt.sbprintf(&b, "%s: ", wire.str(check, "label") if wire.str(check, "label") != "" else kind)
	switch kind {
	case "version", "command":
		command(&b, texts(check, "command"), m)
	case "npm":
		fmt.sbprintf(&b, "%s in package-lock.json or node_modules", wire.str(check, "package"))
	case "composer":
		fmt.sbprintf(&b, "%s in composer.lock", strings.join(texts(check, "packages"), " or "))
	case "wp-plugin":
		fmt.sbprintf(&b, "Version in the header of wp-content/plugins/%s", strings.join(texts(check, "slugs"), " or "))
	case "files":
		fmt.sbprintf(&b, "a sign is any of %s", strings.join(texts(check, "paths"), ", "))
	case:
		fmt.sbprintf(&b, "of the kind %q, which this copy does not know", kind)
	}
	for key in ([]string{"min", "bad", "fixed"}) {
		if versions := texts(check, key); len(versions) > 0 {
			fmt.sbprintf(&b, "; %s %s", key == "min" ? "affected from" : key, strings.join(versions, ", "))
		}
	}
	if backport := texts(check, "backport"); len(backport) > 0 {
		strings.write_string(&b, "; a distribution's build has the fix if this prints something: ")
		command(&b, backport, m)
	}
	return strings.to_string(b)
}

// command writes words as a POSIX shell takes them.
command :: proc(b: ^strings.Builder, words: []string, m: ^Machine) {
	filled, refused := runnable(words, m)
	if refused != "" {
		fmt.sbprintf(b, "NOT RUN%s", strings.trim_prefix(refused, "not run"))
		return
	}
	for word, i in filled {
		if i > 0 {
			strings.write_byte(b, ' ')
		}
		if made_of(word, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._/-") && word != "" {
			strings.write_string(b, word)
			continue
		}
		quoted, _ := strings.replace_all(word, "'", `'\''`)
		fmt.sbprintf(b, "'%s'", quoted)
	}
}
