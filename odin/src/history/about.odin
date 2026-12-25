package history

import "../store"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:time"

// turn_text is what the log has of a turn, as a cell reads it: whose it was, who
// asked, how it went, and each request and call in it. It is empty for a turn
// the log does not know.
turn_text :: proc(log: ^store.Store, turn: string) -> (text, problem: string) {
	o: Outcome
	if o, problem = outcome(log, turn); problem != "" || o.stage == .Unknown {
		return
	}
	found: []store.Event
	if found, problem = store.events(log, "select " + store.EVENT_COLUMNS + " from events e where turn = ? order by seq", turn); problem != "" {
		return
	}
	began, ended, prompt, asked_by, session, last: string
	names := make(map[string]string, context.temp_allocator)
	rounds := strings.builder_make(context.temp_allocator)
	calls := strings.builder_make(context.temp_allocator)
	for event in found {
		about, _ := wire.parse(event.payload, false, context.temp_allocator)
		switch event.kind {
		case QUEUED, STARTED:
			session, prompt, asked_by = event.session, event.text, wire.str(about, "cell")
			if event.kind == STARTED {
				began, last = event.at, event.at
			}
		case ANSWER:
			wire.comma(&rounds)
			usage := wire.at(about, "usage")
			strings.write_byte(&rounds, '{')
			wire.str_member(&rounds, "provider", wire.str(about, "provider"))
			wire.str_member(&rounds, "model", wire.str(about, "model"))
			fmt.sbprintf(&rounds, `,"milliseconds":%d,"input":%d,"output":%d,"cache_read":%d,"cache_write":%d}}`, between(last, event.at), wire.integer(usage, "input"), wire.integer(usage, "output"), wire.integer(usage, "cache-read"), wire.integer(usage, "cache-write"))
			last = event.at
		case CALL:
			names[wire.str(about, "id")] = wire.str(about, "name")
		case RESULT:
			wire.comma(&calls)
			strings.write_byte(&calls, '{')
			wire.str_member(&calls, "tool", names[wire.str(about, "id")])
			fmt.sbprintf(&calls, `,"milliseconds":%d,"failed":%v}}`, between(last, event.at), strings.has_prefix(event.text, "ERROR"))
			last = event.at
		case COMPLETED, FAILED, CANCELLED:
			ended = event.at
		}
	}
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "id", turn)
	wire.str_member(&b, "session", session)
	wire.str_member(&b, "stage", strings.to_lower(fmt.tprint(o.stage), context.temp_allocator))
	wire.str_member(&b, "cell", asked_by)
	fmt.sbprintf(&b, `,"wake":%v`, o.wake)
	wire.str_member(&b, "prompt", prompt)
	wire.str_member(&b, "answer", o.answer)
	wire.str_member(&b, "reason", o.reason)
	wire.str_member(&b, "began", began)
	wire.str_member(&b, "ended", ended)
	fmt.sbprintf(&b, `,"rounds":[%s],"calls":[%s]}}`, strings.to_string(rounds), strings.to_string(calls))
	return strings.to_string(b), ""
}

// between is the milliseconds from one of the log's times to a later one.
@(private)
between :: proc(from, to: string) -> int {
	start, _ := time.iso8601_to_time_utc(from)
	end, _ := time.iso8601_to_time_utc(to)
	return max(0, int(time.duration_milliseconds(time.diff(start, end))))
}
