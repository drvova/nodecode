package qa

import "core:fmt"
import "core:slice"
import "core:strings"
import "nodecode:wire"

// The page: counts by name, added up. What this build cannot know is left out,
// never written as a number: see the notes on it in report.schema.json.

Page :: struct {
	body, until: string,
}

Lane :: struct {
	provider, model:                 string,
	requests, input, output, cached: int,
}

Tally :: struct {
	tool:      string,
	calls:     int,
	errors:    int,
	durations: [dynamic]int,
}

Issue :: struct {
	tool, symptom: string,
	count:         int,
}

PLATFORM :: ("x86_64" when ODIN_ARCH == .amd64 else "arm64") + "-" + ("windows" when ODIN_OS == .Windows else "linux")

// page writes the same bytes each time for the same counts, so what is shown is
// what goes: it ends when the last thing in it did, not when it is written.
page :: proc(window: Window, counted: []Count, notes: []Note) -> Page {
	lanes := make([dynamic]Lane)
	tools := make([dynamic]Tally)
	issues := make([dynamic]Issue)
	completed, cancelled, failed := 0, 0, 0
	until := window.since
	for c in counted {
		if until < c.ended {
			until = c.ended
		}
		switch c.stage {
		case "completed":
			completed += 1
		case "cancelled":
			cancelled += 1
		case "failed":
			failed += 1
		}
		for r in c.rounds {
			at := -1
			for l, i in lanes {
				if l.provider == r.provider && l.model == r.model {
					at = i
				}
			}
			if at < 0 {
				at = len(lanes)
				append(&lanes, Lane{provider = r.provider, model = r.model})
			}
			lane := &lanes[at]
			lane.requests += 1
			lane.input += r.input
			lane.output += r.output
			lane.cached += r.cache_read
		}
		for call in c.calls {
			at := -1
			for t, i in tools {
				if t.tool == call.tool {
					at = i
				}
			}
			if at < 0 {
				at = len(tools)
				append(&tools, Tally{tool = call.tool})
			}
			tools[at].calls += 1
			tools[at].errors += int(call.failed)
			append(&tools[at].durations, call.milliseconds)
		}
	}
	next: for n in notes {
		if until < n.at {
			until = n.at
		}
		name := public_name(n.tool)
		for &issue in issues {
			if issue.tool == name && issue.symptom == n.symptom {
				issue.count += 1
				continue next
			}
		}
		append(&issues, Issue{name, n.symptom, 1})
	}
	slice.sort_by(lanes[:], proc(a, b: Lane) -> bool {return a.provider < b.provider || a.provider == b.provider && a.model < b.model})
	slice.sort_by(tools[:], proc(a, b: Tally) -> bool {return a.tool < b.tool})
	slice.sort_by(issues[:], proc(a, b: Issue) -> bool {return a.tool < b.tool || a.tool == b.tool && a.symptom < b.symptom})

	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "report", "nodecode/weekly/1")
	wire.str_member(&b, "nonce", window.nonce)
	wire.str_member(&b, "version", version)
	wire.str_member(&b, "platform", PLATFORM)
	wire.str_member(&b, "since", window.since)
	wire.str_member(&b, "until", until)
	strings.write_string(&b, `,"rounds":[`)
	for l in lanes {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "provider", l.provider)
		wire.str_member(&b, "model", l.model)
		fmt.sbprintf(&b, `,"requests":%d,"input_tokens":%d,"output_tokens":%d,"cached_tokens":%d}}`, l.requests, thousands(l.input), thousands(l.output), thousands(l.cached))
	}
	fmt.sbprintf(&b, `],"turns":{{"completed":%d,"cancelled":%d,"failed":{{`, completed, cancelled)
	if failed > 0 {
		fmt.sbprintf(&b, `"unknown":%d`, failed)
	}
	strings.write_string(&b, `}},"tools":[`)
	for t in tools {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "tool", t.tool)
		slice.sort(t.durations[:])
		fmt.sbprintf(&b, `,"calls":%d,"errors":%d,"duration_ms":%d}}`, t.calls, t.errors, t.durations[len(t.durations) / 2])
	}
	strings.write_string(&b, `],"issues":[`)
	for issue in issues {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "tool", issue.tool)
		wire.str_member(&b, "symptom", issue.symptom)
		fmt.sbprintf(&b, `,"count":%d}}`, issue.count)
	}
	strings.write_string(&b, "]}")
	return {strings.to_string(b), until}
}

// notes_body has the notes' text, and no session, time or id.
notes_body :: proc(notes: []Note) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "report", "nodecode/notes/1")
	wire.str_member(&b, "version", version)
	wire.str_member(&b, "platform", PLATFORM)
	strings.write_string(&b, `,"notes":[`)
	for n in notes {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "tool", n.tool)
		wire.str_member(&b, "symptom", n.symptom)
		wire.str_member(&b, "note", n.note)
		if n.provider != "" {
			wire.str_member(&b, "provider", n.provider)
		}
		if n.model != "" {
			wire.str_member(&b, "model", n.model)
		}
		strings.write_byte(&b, '}')
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

// thousands says how much, never exactly.
thousands :: proc(n: int) -> int {
	return (n + 500) / 1000 * 1000
}

// public_name lets a name through and nothing else a name's place may hold: the
// model writes a tool's name as it likes, and a local model may be named by its file.
public_name :: proc(name: string) -> string {
	OTHER :: "other"
	if len(name) == 0 || len(name) > 100 || name[0] == '/' || name[0] == '.' || strings.contains(name, ":/") {
		return OTHER
	}
	for c in name {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '-', '_', '.', ':', '/', '@', '+':
		case:
			return OTHER
		}
	}
	return name
}
