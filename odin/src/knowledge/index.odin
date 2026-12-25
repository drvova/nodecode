package knowledge

import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// Settings are the config's `index` section.
Settings :: struct {
	// Characters of the index below its first line.
	hot_budget: int,
	// A skill or a definition unused for this many days is left out of it.
	stale_days: int,
}

HOT_BUDGET :: 8192
LEAST_BUDGET :: 120
STALE_DAYS :: 30

settings_of :: proc(config: wire.Value) -> Settings {
	s := Settings{HOT_BUDGET, STALE_DAYS}
	if budget, said := wire.integer(config, "index", "hot_budget"); said && budget >= LEAST_BUDGET {
		s.hot_budget = budget
	}
	if days, said := wire.integer(config, "index", "stale_days"); said && days >= 1 {
		s.stale_days = days
	}
	return s
}

@(private)
ledger_lock: sync.Mutex

// note_use appends to the record of what is used: view, keep, call or forget,
// now or, for what is brought from elsewhere, when it was.
note_use :: proc(ledger, kind, session: string, names: ..string, at := time.Time{}) {
	b := strings.builder_make(context.temp_allocator)
	stamp, _ := time.time_to_rfc3339(at if at != {} else time.now(), 0, false, context.temp_allocator)
	for name in names {
		strings.write_byte(&b, '{')
		wire.str_member(&b, "at", stamp)
		wire.str_member(&b, "name", name)
		wire.str_member(&b, "kind", kind)
		if session != "" {
			wire.str_member(&b, "session", session)
		}
		strings.write_string(&b, "}\n")
	}
	sync.guard(&ledger_lock)
	// Ranking is all it is for, so a line that cannot be written is no failure.
	file, err := os.open(ledger, {.Write, .Create, .Append}, {.Read_User, .Write_User})
	if err == nil {
		os.write_string(file, strings.to_string(b))
		os.close(file)
	}
}

@(private)
Use :: struct {
	score: int,
	last:  time.Time,
}

// Hot first, the best of them ahead, then the cold by name.
@(private)
Ranked :: struct {
	using entry: Entry,
	score:       int,
	last:        time.Time,
	hot:         bool,
}

@(private)
rank :: proc(entries: []Entry, ledger: string, stale_days: int, now: time.Time) -> []Ranked {
	uses := make(map[string]Use, context.temp_allocator)
	since := time.time_add(now, -time.Duration(stale_days) * 24 * time.Hour)
	{
		sync.guard(&ledger_lock)
		data, _ := os.read_entire_file(ledger, context.temp_allocator)
		rest := string(data)
		for line in strings.split_lines_iterator(&rest) {
			use, ok := wire.parse(line, false, context.temp_allocator)
			at, read := time.rfc3339_to_time_utc(wire.str(use, "at"))
			if !ok || read == 0 {
				continue
			}
			total := uses[wire.str(use, "name")]
			// What is brought from elsewhere stands after lines that are newer.
			if time.diff(total.last, at) > 0 {
				total.last = at
			}
			if wire.str(use, "kind") != "forget" && time.diff(since, at) > 0 {
				total.score += 1
			}
			uses[wire.str(use, "name")] = total
		}
	}
	ranked := make([]Ranked, len(entries), context.temp_allocator)
	for entry, i in entries {
		use := uses[entry.name]
		last := use.last if use.last != {} else entry.written
		// A preference that held for a year is not stale. Room is what ends a memory's stay.
		ranked[i] = {entry, use.score, last, entry.kind == .Memory || time.diff(since, last) > 0}
	}
	slice.sort_by(ranked, proc(a, b: Ranked) -> bool {
		word :: proc(r: Ranked) -> bool {
			return r.kind == .Memory && (r.type == "feedback" || r.type == "user")
		}
		switch {
		case a.hot != b.hot:
			return a.hot
		case a.hot && a.score != b.score:
			return a.score > b.score
		case a.hot && word(a) != word(b):
			return word(a)
		case a.hot && a.last != b.last:
			return time.diff(b.last, a.last) > 0
		}
		return a.name < b.name
	})
	return ranked
}

// line_of is an entry as the index describes it. A definition's about is its
// declaration, which names it already.
@(private)
line_of :: proc(entry: Entry) -> string {
	if entry.kind == .Definition {
		return entry.about
	}
	return fmt.tprintf("%s: %s", entry.name, gist(entry.about))
}

// gist is a description's first sentence, clipped.
@(private)
gist :: proc(about: string) -> string {
	line := strings.join(strings.fields(about, context.temp_allocator), " ", context.temp_allocator)
	if stop := strings.index(line, ". "); stop > 0 {
		line = line[:stop + 1]
	}
	MOST :: 160
	if strings.rune_count(line) > MOST {
		return fmt.tprintf("%s…", strings.cut(line, 0, MOST - 1))
	}
	return line
}

// index is what the model reads of all that is kept: the hot ones described
// under their folder as far as half the budget goes, the next only named, the
// rest counted. Empty when nothing is kept.
index :: proc(entries: []Entry, ledger: string, settings: Settings, now := time.Time{}) -> string {
	if len(entries) == 0 {
		return ""
	}
	ranked := rank(entries, ledger, settings.stale_days, now if now != {} else time.now())
	hot := 0
	all := 0
	for r in ranked {
		if r.hot {
			hot += 1
			all += len(line_of(r)) + 1
		}
	}
	room := settings.hot_budget if all <= settings.hot_budget else settings.hot_budget / 2
	described, named, used := 0, 0, 0
	for described < hot && used + len(line_of(ranked[described])) + 1 <= room {
		used += len(line_of(ranked[described])) + 1
		described += 1
	}
	named = described
	for named < hot && used + len(ranked[named].name) + 1 <= settings.hot_budget {
		used += len(ranked[named].name) + 1
		named += 1
	}
	b := strings.builder_make()
	strings.write_string(&b, "What you keep. nc.help(name) reads one; read a memory or a skill before you follow it.")
	if left := len(ranked) - named; left > 0 {
		fmt.sbprintf(&b, " nc.index(text) finds %d more.", left)
	}
	labels := make([dynamic]string, context.temp_allocator)
	for r in ranked[:described] {
		if !slice.contains(labels[:], r.label) {
			append(&labels, r.label)
		}
	}
	for label in labels {
		fmt.sbprintf(&b, "\n[%s]", label)
		for r in ranked[:described] {
			if r.label == label {
				fmt.sbprintf(&b, "\n%s", line_of(r))
			}
		}
	}
	for r, i in ranked[described:named] {
		fmt.sbprintf(&b, "%s%s", "\nalso: " if i == 0 else " ", r.name)
	}
	return strings.to_string(b)
}

// search lists the entries whose name, description or text has the needle.
search :: proc(entries: []Entry, needle, ledger: string, settings: Settings) -> string {
	LIMIT :: 20
	low := strings.to_lower(strings.trim_space(needle), context.temp_allocator)
	b := strings.builder_make()
	found := 0
	for r in rank(entries, ledger, settings.stale_days, time.now()) {
		whole_text := strings.to_lower(strings.join({r.name, r.about, r.body}, "\n", context.temp_allocator), context.temp_allocator)
		if !strings.contains(whole_text, low) {
			continue
		}
		if found += 1; found <= LIMIT {
			fmt.sbprintf(&b, "%s[%s] %s", "\n" if found > 1 else "", r.label, line_of(r))
		}
	}
	switch {
	case found == 0:
		return fmt.aprintf("nothing kept mentions %q", needle) if needle != "" else strings.clone("nothing is kept yet")
	case found > LIMIT:
		fmt.sbprintf(&b, "\n%d more: a longer text narrows it", found - LIMIT)
	}
	return strings.to_string(b)
}
