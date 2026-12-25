package gateway

import "../history"
import "../store"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"
import "core:time/datetime"
import "core:time/timezone"

// export_session writes a session out for a person to read: its prompts, its
// answers and one line for each call. Thinking and what calls printed stay in
// the log, and a turn that still runs is left for the next copy.
@(private)
export_session :: proc(live: ^Live) -> Answer {
	context.allocator = context.temp_allocator
	past := live.past
	// So that the head does not move between the reads.
	sync.guard(&past.lock)
	if past.head == "" {
		return rejected("nothing_to_export", "nothing to export yet: the session has no prompt")
	}
	events, problem := history.shown(past, 0)
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	title := history.title(past)
	body := strings.builder_make()
	turns := 0
	speaking, listing: bool
	begin: string
	for event in events {
		if event.turn == past.turn {
			continue
		}
		about, _ := wire.parse(event.payload)
		switch event.kind {
		case history.STARTED:
			if turns == 0 {
				begin = event.at
			}
			turns += 1
			speaking, listing = false, false
			fmt.sbprintf(&body, "\n**You** · %s\n", local_time(event.at))
			if event.text != "" {
				fmt.sbprintf(&body, "\n%s\n", event.text)
			}
			if images := len(wire.array(about, "images")); images > 0 {
				fmt.sbprintf(&body, "\n_Sent with %d picture%s_\n", images, "" if images == 1 else "s")
			}
		case history.ANSWER:
			if strings.trim_space(event.text) == "" {
				continue
			}
			if !speaking {
				strings.write_string(&body, "\n**Nodecode**\n")
			}
			speaking, listing = true, false
			fmt.sbprintf(&body, "\n%s\n", event.text)
		case history.CALL:
			if !speaking {
				strings.write_string(&body, "\n**Nodecode**\n")
			}
			if !listing {
				strings.write_byte(&body, '\n')
			}
			speaking, listing = true, true
			said, _ := call_title(wire.str(about, "name"), event.text)
			fmt.sbprintf(&body, "- `%s` %s\n", wire.str(about, "name"), said)
		}
	}
	text := strings.builder_make()
	fmt.sbprintf(&text, "# %s\n\n- Session: `%s` · %s\n- Started %s · %d turn%s\n", title if title != "" else past.id, past.id, past.folder, local_time(begin), turns, "" if turns == 1 else "s")
	if past.parent != "" {
		fmt.sbprintf(&text, "- Forked from `%s`\n", past.parent)
	}
	strings.write_string(&text, strings.to_string(body))
	if past.turn != "" {
		strings.write_string(&text, "\n_A turn is running: this copy ends before it._\n")
	}
	b := strings.builder_make()
	wire.str_member(&b, "name", file_name(title, past.id))
	wire.str_member(&b, "text", strings.to_string(text))
	return accepted("exported", strings.to_string(b))
}

// file_name is a title in lower case with a dash for whatever is no letter or digit.
@(private)
file_name :: proc(title, id: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for r in strings.to_lower(title, context.temp_allocator) {
		if r >= 'a' && r <= 'z' || r >= '0' && r <= '9' {
			strings.write_rune(&b, r)
		} else if said := strings.to_string(b); said != "" && !strings.has_suffix(said, "-") {
			strings.write_byte(&b, '-')
		}
	}
	slug := strings.to_string(b)
	slug = strings.trim_right(slug[:min(len(slug), 60)], "-")
	return fmt.tprintf("%s.md", slug if slug != "" else id)
}

@(private)
region: ^datetime.TZ_Region
@(private)
region_read: sync.Once

// local_time is a log's stamp as a clock on this machine showed it, to the
// minute: a day, a space and a time. The answer is the temp allocator's.
local_time :: proc(at: string) -> string {
	moment, read := time.rfc3339_to_time_utc(at)
	if read == 0 {
		return at
	}
	local := local_clock(moment)
	return fmt.tprintf("%04d-%02d-%02d %02d:%02d", local.year, local.month, local.day, local.hour, local.minute)
}

// call_title is what a call does in one line, the note its code begins with if
// it has one, and what kind of work it is: execute, edit, read, search or other.
call_title :: proc(name, arguments: string) -> (title, kind: string) {
	asked, _ := wire.parse(arguments, false, context.temp_allocator)
	title, kind = name, "other"
	source := strings.trim_space(wire.str(asked, "run"))
	if source != "" {
		kind = kind_of(source)
	} else if source = strings.trim_space(wire.str(asked, "define")); source != "" {
		kind = "edit"
	}
	if source != "" {
		title = title_of(source)
	}
	return
}

// title_of is code in one line: the note it begins with, else its first.
@(private)
title_of :: proc(source: string) -> string {
	title, _, _ := strings.partition(source, "\n")
	if strings.has_prefix(title, "//") {
		title = strings.trim_left(title, "/")
	}
	return strings.trim_space(title)
}

@(private)
kind_of :: proc(source: string) -> string {
	at := strings.index(source, "nc.")
	for at >= 0 {
		rest := source[at + 3:]
		for known in ([][2]string{{"sh(", "execute"}, {"edit(", "edit"}, {"write_file(", "edit"}, {"read_file(", "read"}, {"recall", "search"}}) {
			if strings.has_prefix(rest, known[0]) {
				return known[1]
			}
		}
		next := strings.index(rest, "nc.")
		at = at + 3 + next if next >= 0 else -1
	}
	return "other"
}

// What a full screen lists. Texts are cut: a list shows one line of each.
@(private)
LISTED_LENGTH :: 200

@(private)
list_turns :: proc(live: ^Live) -> Answer {
	context.allocator = context.temp_allocator
	turns: []history.Turn
	problem: string
	{
		sync.guard(&live.past.lock)
		turns, problem = history.turns(live.past)
	}
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	b := strings.builder_make()
	strings.write_string(&b, `"turns":[`)
	for t in turns {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "turn_id", t.id)
		wire.str_member(&b, "prompt", history.line_of(t.prompt, LISTED_LENGTH))
		wire.member(&b, "number")
		fmt.sbprint(&b, t.number)
		wire.member(&b, "parent")
		fmt.sbprint(&b, t.parent)
		wire.raw_member(&b, "shown", "true" if t.shown else "false")
		wire.raw_member(&b, "head", "true" if t.head else "false")
		wire.str_member(&b, "at", t.at)
		wire.str_member(&b, "state", t.state)
		wire.member(&b, "calls")
		fmt.sbprintf(&b, `%d,"took_ms":%d`, t.calls, int(time.duration_milliseconds(t.took)))
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	if !live.past.has_copies {
		// Why no move can take the files along.
		wire.str_member(&b, "no_files", live.past.why_not)
	}
	return accepted("turns", strings.to_string(b))
}

@(private)
list_prompts :: proc(log: ^store.Store) -> Answer {
	context.allocator = context.temp_allocator
	prompts, problem := history.prompts(log, 500)
	if problem != "" {
		return rejected("admission_failed", problem)
	}
	b := strings.builder_make()
	strings.write_string(&b, `"prompts":[`)
	for prompt in prompts {
		wire.comma(&b)
		wire.quote(&b, prompt)
	}
	strings.write_byte(&b, ']')
	return accepted("prompts", strings.to_string(b))
}

// local_clock is a moment as a clock on this machine shows it.
@(private)
local_clock :: proc(moment: time.Time) -> (local: datetime.DateTime) {
	utc, ok := time.time_to_datetime(moment)
	sync.once_do(&region_read, proc() {
		region, _ = timezone.region_load("local", runtime.heap_allocator())
	})
	local = utc
	if ok && region != nil {
		local, _ = timezone.datetime_to_tz(utc, region)
	}
	return
}

// midnight is when the local day that many days ago began.
@(private)
midnight :: proc(days_ago: int) -> time.Time {
	local := local_clock(time.now())
	day, _ := datetime.add_days_to_date(local.date, i64(-days_ago))
	// By the local clock of then: summer time may have begun since.
	utc, _ := timezone.datetime_to_utc({date = day, tz = local.tz})
	moment, _ := time.datetime_to_time(utc)
	return moment
}
