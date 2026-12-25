package gateway

import "../history"
import "../home"
import "../organism"
import "../release"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

// overview is how this organism stands, from what it knows already: nothing is
// tried out for it. session is the one that asks, if one does. All of it is the
// temp allocator's.
@(private)
overview :: proc(g: ^Gateway, session: string) -> []Fact {
	context.allocator = context.temp_allocator
	facts := make([dynamic]Fact)
	stamp, _ := time.time_to_rfc3339(time.now(), 0, false)
	_, _, now := strings.partition(local_time(stamp), " ")
	fact :: proc(facts: ^[dynamic]Fact, label, about: string, does := "", kind := Fact_Kind.plain) {
		line, _, _ := strings.partition(about, "\n")
		append(facts, Fact{label, line, does, kind})
	}

	fact(&facts, "Needs attention", "", kind = .heading)
	h, problem := home.open(g.root)
	if problem != "" {
		fact(&facts, "Settings", problem, kind = .bad)
	}
	model := "none is set"
	if h.root != "" && problem == "" {
		p, trouble := home.described(h, wire.str(h.config, "general", "default_model", "provider"), wire.str(h.config, "general", "default_model", "model"))
		if p.id != "" {
			model = fmt.tprintf("%s on %s", p.model, p.id)
		}
		if trouble != "" {
			fact(&facts, "Default model", trouble, "/models", .bad)
		}
	}
	rows, _ := organism.cells(g.body)
	warnings := g.warning
	warned: for line in strings.split_lines_iterator(&warnings) {
		for row in rows {
			// The cell's own row says it.
			if first, _, _ := strings.partition(row.problem, "\n"); first != "" && strings.contains(line, first) {
				continue warned
			}
		}
		if line != "" {
			fact(&facts, "Start", line, kind = .bad)
		}
	}
	if said := release.standing(&g.releases); said != "" {
		fact(&facts, "Update", said, kind = .bad)
	}
	on := 0
	for row in rows {
		if row.state == "on" {
			on += 1
		}
		if row.problem != "" {
			fact(&facts, row.name, row.problem, "/cells", .bad)
		}
	}
	calm := make([dynamic]Standing)
	{
		sync.guard(&g.board.lock)
		for n in g.board.notices {
			kept := Standing{cell = strings.clone(n.cell), key = strings.clone(n.key), text = strings.clone(n.text), level = n.level}
			if n.level == .Info {
				append(&calm, kept)
			} else {
				fact(&facts, kept.key if kept.key != "" else kept.cell, kept.text, "/cells", .bad)
			}
		}
	}
	if len(facts) == 1 {
		fact(&facts, "Nothing is reported", "nothing was tried out for this")
	}

	fact(&facts, "Runtime", fmt.tprintf("as of %s", now), kind = .heading)
	fact(&facts, "Version", g.version)
	profile := home.name_of(g.root)
	fact(&facts, "Profile", profile if profile != "" else g.root)
	fact(&facts, "Serving", fmt.tprintf("%s · uptime %s", "with the shell" if g.while_used else "in the background", duration_text(int(time.duration_seconds(time.since(g.began))))))
	fact(&facts, "Default model", model, "/models")
	if stored, count_problem := history.stored(g.log); count_problem == "" {
		fact(&facts, "Saved sessions", grouped(stored), "/sessions")
	}
	if session != "" {
		if live, unknown := find(g, session); unknown == "" {
			defer let_go(live)
			if own := wanted(live, {}); fmt.tprintf("%s on %s", own.model, own.provider) != model {
				fact(&facts, "This session's model", fmt.tprintf("%s on %s", own.model, own.provider), "/models")
			}
		}
	}

	fact(&facts, "Connections & cells", "", kind = .heading)
	fact(&facts, "Cells", fmt.tprintf("%d on", on) if on > 0 else "none is on", "/cells")
	for n in calm {
		fact(&facts, n.key if n.key != "" else n.cell, n.text, "/cells")
	}

	fact(&facts, "Work now", "", kind = .heading)
	Working :: struct {
		session, turn: string,
	}
	working := make([dynamic]Working)
	{
		sync.guard(&g.lock)
		for id, live in g.sessions {
			sync.guard(&live.lock)
			if live.running != "" {
				append(&working, Working{strings.clone(id), strings.clone(live.running)})
			}
		}
	}
	fact(&facts, "Active sessions", fmt.tprint(len(working)), "/sessions")
	known: map[string]history.Told
	if len(working) > 0 {
		known, _ = history.told(g.log)
	}
	for w in working {
		title := known[w.session].title
		fact(&facts, title if title != "" else w.session, fmt.tprintf("running %s", duration_text(int(time.duration_seconds(time.since(history.began(g.log, w.turn)))))), fmt.tprintf("session %s", w.session))
	}

	fact(&facts, "Today", "at API prices", kind = .heading)
	if t, trouble := tally(g, .Today); trouble != "" {
		fact(&facts, "Usage", trouble, kind = .bad)
	} else {
		unpriced := fmt.tprintf(" · %s unpriced calls", grouped(t.all.unpriced)) if t.all.unpriced > 0 else ""
		spend := fmt.tprintf("%s%s", "at least " if t.all.unpriced > 0 else "", spend_text(t.all)) if is_priced(t.all) else "unavailable"
		fact(&facts, "Estimated spend", fmt.tprintf("%s%s", spend, unpriced), "/usage today")
		if most, amiss := limit_of(h, .Day); amiss != "" {
			fact(&facts, "Day's limit", amiss, kind = .bad)
		} else if most > 0 {
			fact(&facts, "Day's limit", dollars(most), "/settings limits", .bad if t.all.cost >= most else .plain)
		}
		fact(&facts, "Turns", fmt.tprintf("%s · %s failed · %s", grouped(t.all.turns), grouped(t.all.failed), counted(t.all.calls, "model call")), "/usage today")
		fact(&facts, "From cache", share_text(t.all.usage), "/usage today")
		fact(&facts, "First word", first_word(t), "/usage today")
	}
	fact(&facts, "Refresh", "reads all of it again", "again")
	return facts[:]
}

@(private)
overview_text :: proc(facts: []Fact) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, "Nodecode status")
	for f, i in facts {
		if f.does == "again" {
			continue
		}
		fmt.sbprintf(&b, "%s\n%s%s  %s", "\n" if f.kind == .heading && i > 0 else "", "! " if f.kind == .bad else "", f.label, f.about)
	}
	return strings.to_string(b)
}
