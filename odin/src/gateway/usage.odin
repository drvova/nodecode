package gateway

import "../engine"
import "../history"
import "../home"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:time"

// What every session of this home spent over some days, at the prices the
// models' sellers ask for their API. Whatever was really paid is not known here.

Range :: enum {
	Today,
	Week,
	Month,
	All,
}

// Of each range: the word for it on the wire, its name, the days it takes in
// with today, and how a sentence says it.
RANGES := [Range]struct {
	word, name: string,
	days:       int,
	phrase:     string,
} {
	.Today = {"today", "Today", 1, "today"},
	.Week  = {"7d", "7 days", 7, "this week"},
	.Month = {"30d", "30 days", 30, "these 30 days"},
	.All   = {"all", "All", 0, "all told"},
}

NO_RANGE :: "usage: no range by that name; /usage alone offers today, 7 days, 30 days and all"

range_named :: proc(word: string) -> (range: Range, ok: bool) {
	switch strings.to_lower(word, context.temp_allocator) {
	case "today":
		return .Today, true
	case "", "7d", "week":
		return .Week, true
	case "30d", "month":
		return .Month, true
	case "all":
		return .All, true
	}
	return
}

// Sum is calls added up. cost is what is known of it: unpriced says how many
// calls it leaves out.
@(private)
Sum :: struct {
	name:                  string,
	calls, unpriced:       int,
	usage:                 engine.Usage,
	cost, saved:           f64,
	sessions, turns, failed, ms: int,
}

@(private)
Tally :: struct {
	range:                    Range,
	since:                    time.Time,
	all, side:                Sum,
	models, sessions, folders: []Sum,
	told:                     map[string]history.Told,
	// How long a first word takes, in milliseconds; -1 when nothing says.
	typical, slow:            int,
}

@(private)
add :: proc(sum: ^Sum, c: history.Calls, price: home.Price, priced: bool) {
	sum.calls += c.count
	sum.usage.input += c.usage.input
	sum.usage.output += c.usage.output
	sum.usage.cache_read += c.usage.cache_read
	sum.usage.cache_write += c.usage.cache_write
	if !priced {
		sum.unpriced += c.count
		return
	}
	read, write := f64(c.usage.cache_read), f64(c.usage.cache_write)
	sum.cost += (f64(c.usage.input) * price.input + f64(c.usage.output) * price.output + read * price.cache_read + write * price.cache_write) / 1e6
	sum.saved += (read * (price.input - price.cache_read) - write * (price.cache_write - price.input)) / 1e6
}

// tally is all the temp allocator's.
@(private)
tally :: proc(g: ^Gateway, range: Range) -> (t: Tally, problem: string) {
	context.allocator = context.temp_allocator
	t.range, t.typical, t.slow = range, -1, -1
	since: string
	if days := RANGES[range].days; days > 0 {
		t.since = midnight(days - 1)
		since, _ = time.time_to_rfc3339(t.since)
	}
	spent: history.Spending
	if spent, problem = history.spending(g.log, since); problem != "" {
		return
	}
	if t.told, problem = history.told(g.log); problem != "" {
		return
	}
	models, sessions, folders := make(map[string]Sum), make(map[string]Sum), make(map[string]Sum)
	named :: proc(sums: ^map[string]Sum, name: string) -> ^Sum {
		if name not_in sums {
			sums[name] = {name = name}
		}
		return &sums[name]
	}
	for c in spent.calls {
		price, priced := home.price_of(c.provider, c.model)
		add(&t.all, c, price, priced)
		add(named(&models, c.model), c, price, priced)
		add(named(&sessions, c.session), c, price, priced)
		add(named(&folders, t.told[c.session].folder), c, price, priced)
		if c.side {
			add(&t.side, c, price, priced)
		}
	}
	for turns in spent.turns {
		for sum in ([?]^Sum{&t.all, named(&sessions, turns.session), named(&folders, t.told[turns.session].folder)}) {
			sum.turns += turns.count
			sum.failed += turns.failed
			sum.ms += turns.ms
		}
	}
	for id in sessions {
		named(&folders, t.told[id].folder).sessions += 1
	}
	t.all.sessions = len(sessions)
	if count := len(spent.firsts); count > 0 {
		t.typical, t.slow = spent.firsts[(count - 1) / 2], spent.firsts[(count - 1) * 9 / 10]
	}
	ranked :: proc(sums: map[string]Sum) -> []Sum {
		list := make([dynamic]Sum)
		for _, sum in sums {
			append(&list, sum)
		}
		slice.sort_by(list[:], proc(a, b: Sum) -> bool {
			if a.cost != b.cost {
				return a.cost > b.cost
			}
			return a.calls > b.calls if a.calls != b.calls else a.name < b.name
		})
		return list[:]
	}
	t.models, t.sessions, t.folders = ranked(models), ranked(sessions), ranked(folders)
	return
}

@(private)
is_priced :: proc(sum: Sum) -> bool {
	return sum.calls > sum.unpriced
}

@(private)
dollars :: proc(amount: f64) -> string {
	return fmt.tprintf("$%.3f" if amount < 0.01 else "$%.2f", amount)
}

@(private)
spend_text :: proc(sum: Sum) -> string {
	return dollars(sum.cost) if is_priced(sum) else "-"
}

@(private)
share_text :: proc(u: engine.Usage) -> string {
	whole := u.input + u.cache_read + u.cache_write
	return fmt.tprintf("%d%%", (u.cache_read * 100 + whole / 2) / whole) if whole > 0 else "-"
}

@(private)
wait_text :: proc(ms: int) -> string {
	switch {
	case ms < 0:
		return "-"
	case ms < 1000:
		return fmt.tprintf("%d ms", ms)
	case ms < 10_000:
		return fmt.tprintf("%.1f s", f64(ms) / 1000)
	}
	return duration_text(ms / 1000)
}

@(private)
duration_text :: proc(seconds: int) -> string {
	switch {
	case seconds < 60:
		return fmt.tprintf("%ds", seconds)
	case seconds < 3600:
		return fmt.tprintf("%dm", seconds / 60)
	case seconds < 86400:
		return fmt.tprintf("%dh %dm", seconds / 3600, seconds / 60 % 60)
	}
	return fmt.tprintf("%dd %dh", seconds / 86400, seconds / 3600 % 24)
}

@(private)
grouped :: proc(n: int) -> string {
	digits := fmt.tprint(n)
	b := strings.builder_make(context.temp_allocator)
	for i in 0 ..< len(digits) {
		if i > 0 && (len(digits) - i) % 3 == 0 && digits[i - 1] != '-' {
			strings.write_byte(&b, ',')
		}
		strings.write_byte(&b, digits[i])
	}
	return strings.to_string(b)
}

@(private)
counted :: proc(n: int, word: string) -> string {
	return fmt.tprintf("%s %s%s", grouped(n), word, "" if n == 1 else "s")
}

// folder_tail is a path's last two names, which tell one project from another.
@(private)
folder_tail :: proc(path: string) -> string {
	parts := strings.split(strings.trim(path, "/"), "/", context.temp_allocator)
	if path == "" {
		return "-"
	}
	return strings.join(parts[max(len(parts) - 2, 0):], "/", context.temp_allocator)
}

@(private)
session_title :: proc(t: Tally, id: string) -> string {
	title := t.told[id].title
	return title if title != "" else id
}

@(private)
headline :: proc(t: Tally) -> string {
	phrase := RANGES[t.range].phrase
	return fmt.tprintf("%c%s, %s across %s.", phrase[0] - 32, phrase[1:], spend_text(t.all) if is_priced(t.all) else counted(t.all.calls, "model call"), counted(t.all.sessions, "session"))
}

@(private)
since_text :: proc(t: Tally) -> string {
	if t.since == {} {
		return ""
	}
	day := local_clock(t.since)
	return fmt.tprintf("%s %d", MONTHS[day.month - 1], day.day)
}

MONTHS := [12]string{"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"}

// sentences follow the headline, each where it says something.
@(private)
sentences :: proc(t: Tally) -> []string {
	said := make([dynamic]string, context.temp_allocator)
	priced := is_priced(t.all)
	if priced {
		append(&said, fmt.tprintf("%s.", counted(t.all.calls, "model call")))
	}
	were :: proc(n: int, one, many: string) -> string {
		return fmt.tprintf("1 call %s", one) if n == 1 else fmt.tprintf("%s calls %s", grouped(n), many)
	}
	if t.side.calls > 0 {
		append(&said, fmt.tprintf("%s side work, a session's title or a note%s.", were(t.side.calls, "was", "were"), fmt.tprintf(", %s", spend_text(t.side)) if is_priced(t.side) else ""))
	}
	switch {
	case t.all.saved > 0.005:
		append(&said, fmt.tprintf("Reusing the prompt from cache saved about %s.", dollars(t.all.saved)))
	case t.all.saved < -0.005:
		append(&said, fmt.tprintf("Writing the prompt to cache cost about %s more than reading it back saved.", dollars(-t.all.saved)))
	case share_text(t.all.usage) != "-":
		append(&said, fmt.tprintf("%s of the prompt came from cache.", share_text(t.all.usage)))
	}
	if t.all.unpriced > 0 {
		append(&said, fmt.tprintf("%s no price%s.", were(t.all.unpriced, "has", "have"), ", so the spend is a floor" if priced else ""))
	}
	if t.all.turns > 0 {
		append(&said, fmt.tprintf("%s of %s failed.", grouped(t.all.failed), counted(t.all.turns, "turn")))
	}
	return said[:]
}

// usage_text is the read as text, for where there is no dialog.
@(private)
usage_text :: proc(t: Tally) -> string {
	context.allocator = context.temp_allocator
	b := strings.builder_make(context.temp_allocator)
	clip :: proc(text: string, width: int) -> string {
		return text if strings.rune_count(text) <= width else fmt.tprintf("%s~", strings.cut(text, 0, width - 1))
	}
	took :: proc(ms: int) -> string {
		return wait_text(ms) if ms > 0 else "-"
	}
	since := since_text(t)
	fmt.sbprintf(&b, "Usage · %s%s · API-equivalent prices\n%s\n%s\n", RANGES[t.range].phrase, fmt.tprintf(" (since %s)", since) if since != "" else "", headline(t), strings.join(sentences(t), " ", context.temp_allocator))
	if t.typical >= 0 {
		fmt.sbprintfln(&b, "First word %s typical (TTFT p50), %s at p90.", wait_text(t.typical), wait_text(t.slow))
	}
	if len(t.models) > 0 {
		fmt.sbprintf(&b, "\n%-32s %8s %6s %9s\n", "model", "calls", "cache", "spend")
		for m in t.models[:min(len(t.models), 6)] {
			fmt.sbprintfln(&b, "%-32s %8s %6s %9s", clip(m.name, 32), grouped(m.calls), share_text(m.usage), spend_text(m))
		}
	}
	if len(t.sessions) > 0 {
		fmt.sbprintf(&b, "\n%s\n", "costliest sessions" if is_priced(t.all) else "busiest sessions")
		for s in t.sessions[:min(len(t.sessions), 5)] {
			fmt.sbprintfln(&b, "%-32s %-16s %8s %9s", clip(session_title(t, s.name), 32), clip(folder_tail(t.told[s.name].folder), 16), took(s.ms), spend_text(s) if is_priced(s) else counted(s.calls, "call"))
		}
	}
	if len(t.folders) > 0 {
		fmt.sbprintf(&b, "\n%-32s %16s %8s %9s\n", "folder", "sessions", "time", "spend")
		for f in t.folders[:min(len(t.folders), 5)] {
			fmt.sbprintfln(&b, "%-32s %16d %8s %9s", clip(folder_tail(f.name), 32), f.sessions, took(f.ms), spend_text(f))
		}
	}
	return strings.trim_right(strings.to_string(b), "\n")
}

// Fact is a line of a page that tells how things stand.
@(private)
Fact :: struct {
	label, about: string,
	// What Enter on it does: a slash line, "session ID" or "again". Empty for nothing.
	does:         string,
	kind:         Fact_Kind,
}

@(private)
Fact_Kind :: enum {
	plain,
	// Over those that follow, up to the next.
	heading,
	// The one the page leads with.
	lead,
	bad,
}

// of is what they tell of: a range's word, or nothing for the overview.
@(private)
facts_answer :: proc(facts: []Fact, of: string) -> Answer {
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "of", of)
	strings.write_string(&b, `,"facts":[`)
	for f in facts {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "label", f.label)
		wire.str_member(&b, "about", f.about)
		wire.str_member(&b, "does", f.does)
		wire.str_member(&b, "kind", fmt.tprint(f.kind))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("facts", strings.to_string(b))
}

@(private)
usage_facts :: proc(t: Tally) -> []Fact {
	MOST :: 8
	facts := make([dynamic]Fact, context.temp_allocator)
	if t.all.calls == 0 && t.all.turns == 0 {
		return nil
	}
	fact :: proc(facts: ^[dynamic]Fact, label, about: string, does := "", kind := Fact_Kind.plain) {
		append(facts, Fact{label, about, does, kind})
	}
	since := since_text(t)
	fact(&facts, headline(t), fmt.tprintf("%sAPI-equivalent prices", fmt.tprintf("since %s · ", since) if since != "" else ""), kind = .lead)
	for said in sentences(t) {
		fact(&facts, said, "")
	}
	fact(&facts, "Spend", fmt.tprintf("%s  sum cost_usd%s", spend_text(t.all), fmt.tprintf(" · %s unpriced", grouped(t.all.unpriced)) if t.all.unpriced > 0 else ""))
	fact(&facts, "Model calls", fmt.tprintf("%s  provider requests", grouped(t.all.calls)))
	fact(&facts, "Sessions", fmt.tprintf("%s  %s", grouped(t.all.sessions), counted(t.all.turns, "turn")))
	fact(&facts, "From cache", fmt.tprintf("%s  cache hit", share_text(t.all.usage)))
	fact(&facts, "First word, typical", fmt.tprintf("%s  TTFT p50 · p90 %s", wait_text(t.typical), wait_text(t.slow)))
	fact(&facts, "Failed turns", fmt.tprintf("%s  turn.failed", grouped(t.all.failed)))
	if len(t.models) > 0 {
		fact(&facts, "Models", "calls · from cache · spend", kind = .heading)
		for m in t.models[:min(len(t.models), MOST)] {
			fact(&facts, m.name, fmt.tprintf("%s · %s · %s", grouped(m.calls), share_text(m.usage), spend_text(m)))
		}
	}
	if len(t.sessions) > 0 {
		fact(&facts, "Costliest sessions" if is_priced(t.all) else "Busiest sessions", "enter opens one", kind = .heading)
		for s in t.sessions[:min(len(t.sessions), MOST)] {
			fact(&facts, session_title(t, s.name), fmt.tprintf("%s · %s · %s", folder_tail(t.told[s.name].folder), wait_text(s.ms) if s.ms > 0 else "-", spend_text(s) if is_priced(s) else counted(s.calls, "call")), fmt.tprintf("session %s", s.name))
		}
	}
	if len(t.folders) > 0 {
		fact(&facts, "Folders", "sessions · time · spend", kind = .heading)
		for f in t.folders[:min(len(t.folders), MOST)] {
			fact(&facts, folder_tail(f.name), fmt.tprintf("%d · %s · %s", f.sessions, wait_text(f.ms) if f.ms > 0 else "-", spend_text(f)))
		}
	}
	return facts[:]
}

@(private)
usage_page :: proc(g: ^Gateway, word: string) -> Answer {
	range, ok := range_named(word)
	if !ok {
		return rejected("invalid_request", NO_RANGE)
	}
	t, problem := tally(g, range)
	if problem != "" {
		return rejected("not_done", problem)
	}
	return facts_answer(usage_facts(t), RANGES[range].word)
}
