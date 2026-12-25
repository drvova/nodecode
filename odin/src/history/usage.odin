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

// spending reads the log from a stamp in its own form on; empty is all of it.
// What was brought over from other programs names no provider and is left out:
// nothing was asked for it here.
spending :: proc(log: ^store.Store, since: string) -> (s: Spending, problem: string) {
	if s.calls, problem = calls(log, since); problem != "" {
		return
	}
	found: [][]string
	if found, problem = store.rows(log, `
select e.session, count(*), sum(e.kind = '` + FAILED + `'), total(max((julianday(e.at) - julianday(b.at)) * 86400000, 0))
from events e join events b on b.turn = e.turn and b.kind = '` + STARTED + `'
where e.kind in ` + ENDS + ` and e.at >= ?
  and not exists (select 1 from events a where a.turn = e.turn and a.kind = '` + ANSWER + `' and coalesce(json_extract(a.payload, '$.provider'), '') = '')
group by 1`, since); problem != "" {
		return
	}
	s.turns = make([]Turns_Of, len(found))
	for row, i in found {
		s.turns[i] = {row[0], count(row[1]), count(row[2]), count(row[3])}
	}
	if found, problem = store.rows(log, `
select json_extract(payload, '$.first-ms') as ms from events
where kind = '` + ANSWER + `' and at >= ? and ms is not null order by ms`, since); problem != "" {
		return
	}
	s.firsts = make([]int, len(found))
	for row, i in found {
		s.firsts[i] = count(row[0])
	}
	return
}

// calls is what was asked since a stamp: all of it, or what one session did and
// the forks that worked for it.
calls :: proc(log: ^store.Store, since: string, of := "") -> (sums: []Calls, problem: string) {
	WHAT :: `
select session, json_extract(payload, '$.provider'), json_extract(payload, '$.model'), kind = '` + SIDE_CALL + `', count(*),
  total(json_extract(payload, '$.usage.input')), total(json_extract(payload, '$.usage.output')),
  total(json_extract(payload, '$.usage.cache-read')), total(json_extract(payload, '$.usage.cache-write'))
from events where kind in ('` + ANSWER + `', '` + SIDE_CALL + `') and at >= ? and coalesce(json_extract(payload, '$.provider'), '') <> ''
`
	BY :: ` group by 1, 2, 3, 4`
	found: [][]string
	if of == "" {
		found, problem = store.rows(log, WHAT + BY, since)
	} else {
		found, problem = store.rows(log, WHAT + `
and session in (select ? union all select session from events
  where kind = '` + CREATED + `' and session glob '` + FORK_PREFIX + `*' and json_extract(payload, '$.parent') = ?)` + BY, since, of, of)
	}
	if problem != "" {
		return
	}
	sums = make([]Calls, len(found))
	for row, i in found {
		sums[i] = {row[0], row[1], row[2], row[3] == "1", count(row[4]), {count(row[5]), count(row[6]), count(row[7]), count(row[8])}}
	}
	return
}

// told is each session's name and folder.
told :: proc(log: ^store.Store) -> (known: map[string]Told, problem: string) {
	found: [][]string
	if found, problem = store.rows(log, `
select session, json_extract(payload, '$.cwd'), coalesce(
    (select nullif(text, '') from (select text from events where session = c.session and kind = '` + TITLE + `' order by seq desc limit 1)),
    (select text from events where session = c.session and kind = '` + STARTED + `' order by seq limit 1), '')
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
