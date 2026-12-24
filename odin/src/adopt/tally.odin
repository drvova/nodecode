package adopt

import "../store"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:math"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"

// Which models a home ran, how much and how lately. Its settings name the one
// it is set to; on a machine in use that is often not the one that did the work.
//
// A model's score is its share of the home's tokens on each day it ran, halved
// for every HALF_LIFE since. A day counts one however a home counts tokens, so
// homes compare, and steady use this month outranks a burst long ago.

@(private)
TALLY_DAYS :: 90
@(private)
HALF_LIFE :: 14.0
@(private)
DAY :: 86400.0

@(private)
Ran :: struct {
	using origin:            Origin,
	provider, model, effort: string,
	score, tokens, last:     f64,
	days:                    int,
	// The homes it ran in.
	worlds:                  []string,
}

@(private)
Row :: struct {
	at, tokens:              f64,
	provider, model, effort: string,
}

@(private)
read_tally :: proc(source: ^Source, now: f64) {
	if source.world == nil {
		return
	}
	for pattern in source.world.tally {
		path := newest(pattern)
		if path == "" {
			continue
		}
		rows: []Row
		problem: string
		if strings.has_suffix(path, ".json") {
			data, _ := os.read_entire_file(path, context.allocator)
			value, _ := wire.parse(string(data))
			rows = daily_rows(value)
		} else {
			rows, problem = session_rows(path, now - TALLY_DAYS * DAY)
		}
		if problem != "" {
			append(&source.notes, fmt.aprintf("which models it ran is not known: %s: %s", shown(path), problem))
		}
		scored(&source.ran, rows, {source.name, shown(path)}, now)
	}
}

// newest is the file a path with a * in its last part names. An older one the
// agent moved on from would count the same use twice.
@(private)
newest :: proc(pattern: string) -> (path: string) {
	whole := under(pattern)
	ahead, star, behind := strings.partition(base_of(whole), "*")
	if star == "" {
		return whole if os.is_file(whole) else ""
	}
	folder := whole[:strings.last_index_byte(whole, '/')]
	files, _ := entries(folder)
	at: time.Time
	for name in files {
		if strings.has_prefix(name, ahead) && strings.has_suffix(name, behind) {
			one := fmt.aprintf("%s/%s", folder, name)
			if when_changed := changed(one); path == "" || time.diff(at, when_changed) > 0 {
				path, at = one, when_changed
			}
		}
	}
	return
}

@(private)
number :: proc(value: wire.Value) -> (n: f64, ok: bool) {
	#partial switch v in value {
	case json.Integer:
		return f64(v), true
	case json.Float:
		return v, true
	}
	return
}

// daily_rows reads lists of days, each a date beside maps of models to tokens.
@(private)
daily_rows :: proc(value: wire.Value) -> []Row {
	rows := make([dynamic]Row)
	for list in members(value) {
		for one in wire.array(list.value) {
			at, ok := day(wire.str(one, "date"))
			if !ok {
				continue
			}
			for counts in members(one) {
				for count in members(counts.value) {
					if tokens, is_number := number(count.value); is_number {
						append(&rows, Row{at = f64(time.to_unix_seconds(at)), tokens = tokens, model = count.key})
					}
				}
			}
		}
	}
	return rows[:]
}

// column_named is the column whose folded name is the first of the names there is.
@(private)
column_named :: proc(columns: []string, names: ..string) -> string {
	for name in names {
		for column in columns {
			if folded_key(column) == name {
				return column
			}
		}
	}
	return ""
}

@(private)
quoted_name :: proc(name: string) -> string {
	if name == "" {
		return "null"
	}
	doubled, _ := strings.replace_all(name, `"`, `""`)
	return fmt.aprintf(`"%s"`, doubled)
}

@(private)
tables_of :: proc(db: ^store.Store) -> (names: []string, problem: string) {
	found: [][]string
	found, problem = store.rows(db, "select name from sqlite_master where type = 'table'")
	names = make([]string, len(found))
	for row, i in found {
		names[i] = row[0]
	}
	return
}

// session_rows reads a table of sessions that has a model, a time and tokens.
@(private)
session_rows :: proc(path: string, since: f64) -> (rows: []Row, problem: string) {
	db: ^store.Store
	if db, problem = store.look(path); problem != "" {
		return
	}
	defer store.close(db)
	tables: []string
	if tables, problem = tables_of(db); problem != "" {
		return
	}
	for name in ([]string{"threads", "sessions", "session"}) {
		table := column_named(tables, name)
		if table == "" {
			continue
		}
		about: [][]string
		if about, problem = store.rows(db, fmt.tprintf("pragma table_info(%s)", quoted_name(table))); problem != "" {
			return
		}
		columns := make([]string, len(about))
		tokens := make([dynamic]string)
		for row, i in about {
			columns[i] = row[1]
			if strings.contains(folded_key(row[1]), "token") && slice.contains([]string{"INTEGER", "INT", "REAL"}, strings.to_upper(row[2])) {
				append(&tokens, fmt.aprintf("coalesce(%s, 0)", quoted_name(row[1])))
			}
		}
		model := column_named(columns, "model", "modelid")
		at := column_named(columns, "updatedat", "timeupdated", "startedat", "createdat", "timecreated")
		if model == "" || at == "" || len(tokens) == 0 {
			continue
		}
		at = quoted_name(at)
		latest: [][]string
		if latest, problem = store.rows(db, fmt.tprintf("select max(%s) from %s", at, quoted_name(table))); problem != "" {
			return
		}
		// Some count milliseconds.
		scale := 1000.0 if (strconv.parse_f64(latest[0][0]) or_else 0) > 1e11 else 1.0
		found: [][]string
		found, problem = store.rows(db, fmt.tprintf("select %s, %s, %s, %s, %s, %s from %s where %s > %.0f",
			quoted_name(column_named(columns, "modelprovider", "billingprovider", "provider", "providerid")), quoted_name(model), strings.join(tokens[:], " + "), at,
			quoted_name(column_named(columns, "reasoningeffort", "effort")), quoted_name(column_named(columns, "modelconfig", "config")),
			quoted_name(table), at, since * scale))
		if problem != "" {
			return
		}
		read := make([dynamic]Row)
		for row in found {
			one := Row {
				provider = provider_id(row[0]),
				model    = row[1],
				tokens   = strconv.parse_f64(row[2]) or_else 0,
				at       = (strconv.parse_f64(row[3]) or_else 0) / scale,
				effort   = row[4],
			}
			if strings.has_prefix(row[1], "{") {
				// An object that names the provider and the effort too.
				value, _ := wire.parse(row[1])
				named := index_of(value)
				one.model = first(named, "id", "modelid", "model")
				if id := provider_id(first(named, "providerid", "provider")); id != "" {
					one.provider = id
				}
				if one.effort == "" {
					one.effort = effort_in(value)
				}
			}
			if one.effort == "" {
				settings, _ := wire.parse(row[5])
				one.effort = effort_in(settings)
			}
			one.effort = strings.to_lower(one.effort)
			append(&read, one)
		}
		return read[:], ""
	}
	return
}

@(private)
effort_in :: proc(value: wire.Value) -> string {
	if said := first(index_of(value), "effort", "reasoningeffort", "variant"); said != "" {
		return said
	}
	for member in members(value) {
		if said := first(index_of(member.value), "effort", "reasoningeffort"); said != "" {
			return said
		}
	}
	return ""
}

@(private)
scored :: proc(all: ^[dynamic]Ran, rows: []Row, origin: Origin, now: f64) {
	Key :: struct {
		provider, model: string,
	}
	counts :: proc(row: Row, now: f64) -> bool {
		return row.tokens > 0 && row.model != "" && row.at >= now - TALLY_DAYS * DAY && row.at <= now + DAY
	}
	in_day := make(map[int]f64)
	for row in rows {
		if counts(row, now) {
			in_day[int(row.at / DAY)] += row.tokens
		}
	}
	Held :: struct {
		using ran: Ran,
		on:        map[int]bool,
		efforts:   map[string]f64,
	}
	held := make(map[Key]Held)
	for row in rows {
		if !counts(row, now) {
			continue
		}
		key := Key{row.provider, row.model}
		one := held[key]
		one.origin, one.provider, one.model = origin, row.provider, row.model
		one.score += row.tokens / in_day[int(row.at / DAY)] * math.pow(0.5, max(0, now - row.at) / DAY / HALF_LIFE)
		one.tokens += row.tokens
		one.last = max(one.last, row.at)
		one.on[int(row.at / DAY)] = true
		if row.effort != "" {
			one.efforts[row.effort] += row.tokens
		}
		held[key] = one
	}
	from := len(all)
	for _, one in held {
		ran := one.ran
		ran.days = len(one.on)
		ran.worlds = slice.clone([]string{origin.world})
		most := 0.0
		for effort, tokens in one.efforts {
			if tokens > most || (tokens == most && effort < ran.effort) {
				ran.effort, most = effort, tokens
			}
		}
		append(all, ran)
	}
	slice.sort_by(all[from:], most_run)
}

@(private)
most_run :: proc(a, b: Ran) -> bool {
	return a.score > b.score if a.score != b.score else a.model < b.model
}

// amount is a number of tokens as a report has it.
@(private)
amount :: proc(tokens: f64) -> string {
	switch {
	case tokens >= 1e9:
		return fmt.aprintf("%.1fB", tokens / 1e9)
	case tokens >= 1e6:
		return fmt.aprintf("%.0fM", tokens / 1e6)
	case tokens >= 1e3:
		return fmt.aprintf("%.0fk", tokens / 1e3)
	}
	return fmt.aprintf("%.0f", tokens)
}
