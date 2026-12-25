package history

import "../store"
import "../wire"
import "core:fmt"
import "core:strconv"
import "core:strings"

// Reading the log back. Undone turns and evicted ones are both in it. Thinking
// is not shown: what can be recalled is what was said and done.

@(private)
RECALLED :: "('" + STARTED + "', '" + ANSWER + "', '" + CALL + "', '" + RESULT + "')"

@(private)
CLIP :: 200
@(private)
MAX_ROWS :: 200

// recall is the session's rows before a seq (0 for the end) whose text matches,
// oldest first. match is what SQL LIKE looks for: % and _ are wildcards.
recall :: proc(s: ^Session, match: string, before, limit: int) -> (text, problem: string) {
	args := make([dynamic]store.Arg, context.temp_allocator)
	seen := visible(s, &args)
	// A call that has no result yet is the one that is asking.
	append(&args, s.id, before, before, like(match), like(quoted(match)), clamp(limit, 1, MAX_ROWS))
	found: []store.Event
	found, problem = store.events(s.log, fmt.tprintf(`select * from (select %s from events e where %s and e.kind in %s and e.text <> ''
  and not (e.kind = '%s' and e.seq > coalesce((select max(seq) from events where session = ? and kind = '%s'), 0))
  and (? = 0 or e.seq < ?) and (e.text like ? or (e.kind = '%s' and e.text like ?))
  order by e.seq desc limit ?) order by seq`, store.EVENT_COLUMNS, seen, RECALLED, CALL, RESULT, CALL), ..args[:])
	return listed(found, false), problem
}

// search is the newest rows of every session that have every word.
search :: proc(s: ^Session, words: string, limit: int) -> (text, problem: string) {
	args := make([dynamic]store.Arg, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "select %s from events e where e.kind in %s and e.text <> ''", store.EVENT_COLUMNS, RECALLED)
	for word in strings.fields(words, context.temp_allocator) {
		strings.write_string(&b, " and e.text like ?")
		append(&args, like(word))
	}
	if len(args) == 0 {
		return "", "recall_search needs a word to look for"
	}
	strings.write_string(&b, " order by e.seq desc limit ?")
	append(&args, clamp(limit, 1, MAX_ROWS))
	found: []store.Event
	found, problem = store.events(s.log, strings.to_string(b), ..args[:])
	return listed(found, true), problem
}

// Mention is what was found of some words in a session: how many prompts and
// answers have every one of them, and the newest of these around the first word.
Mention :: struct {
	session, text: string,
	count:         int,
}

// mentions is the sessions in which it was said. What code printed is not
// searched: a listing has any word.
mentions :: proc(log: ^store.Store, words: string) -> (found: []Mention, problem: string) {
	context.allocator = context.temp_allocator
	looked := strings.fields(words)
	if len(looked) == 0 {
		return
	}
	args := make([dynamic]store.Arg)
	b := strings.builder_make()
	// Beside a lone max() SQLite answers the text of that very row.
	strings.write_string(&b, "select session, count(*), text, max(seq) from events where kind in ('" + STARTED + "', '" + ANSWER + "')")
	for word in looked {
		// Typed by a person: % and _ are themselves.
		strings.write_string(&b, ` and text like ? escape '\'`)
		plain, _ := strings.replace_all(word, `\`, `\\`)
		plain, _ = strings.replace_all(plain, "%", `\%`)
		plain, _ = strings.replace_all(plain, "_", `\_`)
		append(&args, like(plain))
	}
	strings.write_string(&b, " group by session")
	rows: [][]string
	rows, problem = store.rows(log, strings.to_string(b), ..args[:])
	found = make([]Mention, len(rows))
	for row, i in rows {
		count, _ := strconv.parse_int(row[1])
		found[i] = {row[0], around(row[2], looked[0]), count}
	}
	return
}

// around is the part of a text that a word is in, on one line.
@(private)
around :: proc(text, word: string) -> string {
	BEFORE, LENGTH :: 40, 240
	context.allocator = context.temp_allocator
	line := strings.join(strings.fields(text), " ")
	// Runes: a letter's other case may take more bytes.
	lower := strings.to_lower(line)
	at := strings.index(lower, strings.to_lower(word))
	from := max(strings.rune_count(lower[:max(at, 0)]) - BEFORE, 0)
	part := strings.cut(line, from, LENGTH)
	return fmt.tprintf("%s%s%s", "…" if from > 0 else "", part, "…" if from + LENGTH < strings.rune_count(line) else "")
}

// entry is one event, whole.
entry :: proc(s: ^Session, seq: int) -> (text, problem: string) {
	found: []store.Event
	if found, problem = store.events(s.log, "select " + store.EVENT_COLUMNS + " from events e where e.seq = ?", seq); problem != "" {
		return
	}
	if len(found) == 0 {
		return "", fmt.aprintf("the log has no entry %d", seq)
	}
	return strings.clone(found[0].text), ""
}

@(private)
like :: proc(text: string) -> string {
	return fmt.tprintf("%%%s%%", text)
}

// quoted is the text as it stands inside a call's JSON arguments.
@(private)
quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, text)
	whole := strings.to_string(b)
	return whole[1:len(whole) - 1]
}

@(private)
listed :: proc(events: []store.Event, sessions: bool) -> string {
	if len(events) == 0 {
		return strings.clone("nothing found")
	}
	b := strings.builder_make()
	for event in events {
		what := "call"
		switch event.kind {
		case STARTED:
			what = "prompt"
		case ANSWER:
			what = "answer"
		case RESULT:
			what = "result"
		}
		fmt.sbprintf(&b, "seq %d · %s · ", event.seq, event.at)
		if sessions {
			fmt.sbprintf(&b, "%s · ", event.session)
		}
		fmt.sbprintf(&b, "%s · ", what)
		clip := strings.cut(event.text, 0, CLIP)
		for r in clip {
			strings.write_rune(&b, ' ' if r == '\n' || r == '\r' || r == '\t' else r)
		}
		strings.write_string(&b, "…\n" if len(clip) < len(event.text) else "\n")
	}
	return strings.to_string(b)
}
