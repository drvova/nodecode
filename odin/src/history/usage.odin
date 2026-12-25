package history

import "../engine"
import "../store"
import "core:strings"
import "core:time"

// Spending is what every session of a log did since a time, as sums that can be
// added up by session, by model or by folder.
Spending :: struct {
	calls:  []Calls,
	turns:  []Turns_Of,
	// Of each answer that says, how long its first word took, the shortest first.
	firsts: []int,
}

// Calls is what one session asked of one model.
Calls :: struct {
	session, provider, model: string,
	// Beside the conversation: a title, for one.
	side:                     bool,
	count:                    int,
	usage:                    engine.Usage,
}

// Turns_Of is a session's turns that ended, and how long they ran together.
Turns_Of :: struct {
	session:          string,
	count, failed, ms: int,
}

// Told is what a session is known by.
Told :: struct {
	title, folder: string,
}

// OF_ONE narrows events to one session and the forks and errands that worked for
// it. It takes the session three times.
@(private)
OF_ONE :: ` in (select ? union all select session from events
  where kind = '` + CREATED + `' and (session glob '` + FORK_PREFIX + `*' and json_extract(payload, '$.parent') = ? or json_extract(payload, '$.payer') = ?))`

// spending reads the log from a stamp in its own form on; empty is all of it.
// With a session it is what that one did, and the forks that worked for it.
// What was brought over from other programs names no provider and is left out:
// nothing was asked for it here.
spending :: proc(log: ^store.Store, since: string, of := "") -> (s: Spending, problem: string) {
	if s.calls, problem = calls(log, since, of); problem != "" {
		return
	}
	rows :: proc(log: ^store.Store, what, column, last, since, of: string) -> ([][]string, string) {
		if of == "" {
			return store.rows(log, strings.concatenate({what, last}, context.temp_allocator), since)
		}
		return store.rows(log, strings.concatenate({what, " and ", column, OF_ONE, last}, context.temp_allocator), since, of, of, of)
	}
	found: [][]string
	if found, problem = rows(log, `
select e.session, count(*), sum(e.kind = '` + FAILED + `'), total(max((julianday(e.at) - julianday(b.at)) * 86400000, 0))
from events e join events b on b.turn = e.turn and b.kind = '` + STARTED + `'
where e.kind in ` + ENDS + ` and e.at >= ?
  and not exists (select 1 from events a where a.turn = e.turn and a.kind = '` + ANSWER + `' and coalesce(json_extract(a.payload, '$.provider'), '') = '')`, "e.session", " group by 1", since, of); problem != "" {
		return
	}
	s.turns = make([]Turns_Of, len(found))
	for row, i in found {
		s.turns[i] = {row[0], count(row[1]), count(row[2]), count(row[3])}
	}
	if found, problem = rows(log, `
select json_extract(payload, '$.first-ms') as ms from events
where kind = '` + ANSWER + `' and at >= ? and ms is not null`, "session", " order by ms", since, of); problem != "" {
		return
	}
	s.firsts = make([]int, len(found))
	for row, i in found {
		s.firsts[i] = count(row[0])
	}
	return
}

// What is summed of the calls since a stamp, and which are.
@(private)
SUMS :: `count(*),
  total(json_extract(payload, '$.usage.input')), total(json_extract(payload, '$.usage.output')),
  total(json_extract(payload, '$.usage.cache-read')), total(json_extract(payload, '$.usage.cache-write'))
from events where kind in ('` + ANSWER + `', '` + SIDE_CALL + `') and at >= ? and coalesce(json_extract(payload, '$.provider'), '') <> ''
`

@(private)
sums_of :: proc(row: []string) -> (int, engine.Usage) {
	return count(row[0]), {count(row[1]), count(row[2]), count(row[3]), count(row[4])}
}

// calls is what was asked since a stamp: all of it, or what one session did and
// the forks that worked for it.
calls :: proc(log: ^store.Store, since: string, of := "") -> (sums: []Calls, problem: string) {
	WHAT :: `
select session, json_extract(payload, '$.provider'), json_extract(payload, '$.model'), kind = '` + SIDE_CALL + `', ` + SUMS
	BY :: ` group by 1, 2, 3, 4`
	found: [][]string
	if of == "" {
		found, problem = store.rows(log, WHAT + BY, since)
	} else {
		found, problem = store.rows(log, WHAT + ` and session` + OF_ONE + BY, since, of, of, of)
	}
	if problem != "" {
		return
	}
	sums = make([]Calls, len(found))
	for row, i in found {
		asked, usage := sums_of(row[4:])
		sums[i] = {row[0], row[1], row[2], row[3] == "1", asked, usage}
	}
	return
}

// daily is what all sessions asked of each model from each stamp up to the next,
// and from the last on. The stamps go up; no session is named.
daily :: proc(log: ^store.Store, from: []string) -> (days: [][]Calls, problem: string) {
	days = make([][]Calls, len(from))
	if len(from) == 0 {
		return
	}
	stamps := strings.join(from, `","`)
	found: [][]string
	if found, problem = store.rows(log, `
select (select count(*) from json_each(?) where value <= at) - 1, json_extract(payload, '$.provider'), json_extract(payload, '$.model'), ` + SUMS + ` group by 1, 2, 3 order by 1`,
		strings.concatenate({`["`, stamps, `"]`}), from[0]); problem != "" {
		return
	}
	sums := make([]Calls, len(found))
	start := 0
	for row, i in found {
		asked, usage := sums_of(row[3:])
		sums[i] = {provider = row[1], model = row[2], count = asked, usage = usage}
		if i + 1 == len(found) || found[i + 1][0] != row[0] {
			days[count(row[0])] = sums[start:i + 1]
			start = i + 1
		}
	}
	return
}

// Used is when a model gave its newest answer.
Used :: struct {
	provider, model, at: string,
}

// used leaves out what was brought over from other programs, as spending does.
used :: proc(log: ^store.Store) -> (models: []Used, problem: string) {
	found: [][]string
	if found, problem = store.rows(log, `
select json_extract(payload, '$.provider'), json_extract(payload, '$.model'), max(at)
from events where kind = '` + ANSWER + `' and coalesce(json_extract(payload, '$.provider'), '') <> '' group by 1, 2`); problem != "" {
		return
	}
	models = make([]Used, len(found))
	for row, i in found {
		models[i] = {row[0], row[1], row[2]}
	}
	return
}

// told is each session's name and folder.
told :: proc(log: ^store.Store) -> (known: map[string]Told, problem: string) {
	found: [][]string
	if found, problem = store.rows(log, `
select session, json_extract(payload, '$.cwd'), coalesce(
    (select nullif(text, '') from (select text from events where session = c.session and kind = '` + TITLE + `' order by seq desc limit 1)),
    (select ` + TYPED + ` from events where session = c.session and kind = '` + STARTED + `' order by seq limit 1), '')
from events c where kind = '` + CREATED + `'`); problem != "" {
		return
	}
	for row in found {
		known[row[0]] = {strings.clone(line_of(row[2], TITLE_LENGTH)), row[1]}
	}
	return
}

// stored is how many sessions the log has.
stored :: proc(log: ^store.Store) -> (int, string) {
	return store.number(log, "select count(*) from events where kind = '" + CREATED + "'")
}

// began is when a turn did; now, when the log does not have it yet.
began :: proc(log: ^store.Store, turn: string) -> time.Time {
	found, _ := store.rows(log, "select at from events where turn = ? and kind = '" + STARTED + "'", turn)
	if len(found) == 0 {
		return time.now()
	}
	moment, _ := time.rfc3339_to_time_utc(found[0][0])
	return moment
}
