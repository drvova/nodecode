package cron

import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:time/datetime"

// The language of schedules and what follows from one: pure, with the moment and
// the zone passed in. Moments are Unix seconds.

Kind :: enum {
	Every,
	Cron,
	Once,
}

Schedule :: struct {
	kind:    Kind,
	// Of an interval.
	seconds: i64,
	// Of what comes once.
	at:      i64,
	// The five fields.
	fields:  string,
	// As a person reads it.
	shown:   string,
}

GRAMMAR :: `a schedule is one of: an interval "30m" / "every 2h" / "every hour" / "1h 30m" (recurring); "in 45m" (once, that far from now); "at 17:30" (once, the next such time); "every day at 9am" / "weekdays at 9:30" / "every monday 9am" / "every mon,wed at 18:00" (recurring, local wall clock); five-field cron "0 9 * * 1-5"; or a time "2026-09-10T09:00" (once)`

MINUTE :: 60
HOUR :: 60 * MINUTE
DAY :: 24 * HOUR
// February 29 comes within them.
DAYS_AHEAD :: 5 * 366
// What a number of a schedule's may come to.
LONGEST :: 3660 * DAY

parse_schedule :: proc(text: string, now: i64, zone: ^datetime.TZ_Region) -> (s: Schedule, problem: string) {
	said := strings.trim_space(text)
	lower := strings.to_lower(said, context.temp_allocator)
	s.shown = said
	switch {
	case lower == "":
		return {}, GRAMMAR
	case strings.has_prefix(lower, "in "):
		seconds, ok := parse_duration(lower[3:])
		if !ok {
			return {}, fmt.tprintf("cannot read the duration in %q; %s", said, GRAMMAR)
		}
		return {kind = .Once, at = now + seconds, shown = fmt.tprintf("once, in %s", duration_text(seconds))}, ""
	case strings.has_prefix(lower, "at "):
		hour, minute, ok := parse_clock(lower[3:])
		if !ok {
			return {}, fmt.tprintf("cannot read the time in %q; %s", said, GRAMMAR)
		}
		c, _ := parse_fields(fmt.tprintf("%d %d * * *", minute, hour))
		at, _ := cron_next(c, now, zone)
		return {kind = .Once, at = at, shown = fmt.tprintf("once, at %s", local_text(at, zone))}, ""
	}
	recurring := strings.trim_space(strings.trim_prefix(lower, "every "))
	if fields, ok := spoken_days(recurring); ok {
		s.kind, s.fields = .Cron, fields
		return
	}
	if seconds, ok := parse_duration(recurring); ok {
		// Each is a turn of a model: one a second is a bill, not a schedule.
		if seconds < MINUTE {
			return {}, fmt.tprintf("an interval under a minute is refused: %s", duration_text(seconds))
		}
		return {kind = .Every, seconds = seconds, shown = fmt.tprintf("every %s", duration_text(seconds))}, ""
	}
	if len(strings.fields(lower, context.temp_allocator)) == 5 {
		c: Cron
		if c, problem = parse_fields(lower); problem != "" {
			return {}, problem
		}
		if _, comes := cron_next(c, now, zone); !comes {
			return {}, fmt.tprintf("%q names a day that never comes", said)
		}
		s.kind, s.fields = .Cron, lower
		return
	}
	if at, ok := parse_moment(said, zone); ok {
		if at <= now {
			return {}, fmt.tprintf("%q is in the past; it is %s now", said, local_text(now, zone))
		}
		return {kind = .Once, at = at, shown = fmt.tprintf("once, at %s", local_text(at, zone))}, ""
	}
	return {}, fmt.tprintf("cannot read %q; %s", said, GRAMMAR)
}

// next_fire is the first fire after a moment; found is false when none is left.
// An interval counts from its anchor, the fire before, so that it keeps its phase.
next_fire :: proc(s: Schedule, after: i64, zone: ^datetime.TZ_Region, anchor: i64 = 0) -> (at: i64, found: bool) {
	switch s.kind {
	case .Once:
		return s.at, s.at > after
	case .Every:
		from := anchor if anchor != 0 else after
		return from + s.seconds * ((after - from) / s.seconds + 1), true
	case .Cron:
		c, problem := parse_fields(s.fields)
		if problem != "" {
			return
		}
		return cron_next(c, after, zone)
	}
	return
}

// grace is how late the fire due at a moment may still go out: half the time to
// the next one, between two minutes and two hours. So a daily job outlasts an
// hour without nodecode, and one of every five minutes does not make up for it.
grace :: proc(s: Schedule, at: i64, zone: ^datetime.TZ_Region) -> i64 {
	if s.kind == .Once {
		return 2 * MINUTE
	}
	next, found := next_fire(s, at, zone, at)
	return clamp((next - at) / 2, 2 * MINUTE, 2 * HOUR) if found else 2 * MINUTE
}

// parse_duration reads "45m", "1h 30m", "2 hours" and "hour".
parse_duration :: proc(text: string) -> (seconds: i64, ok: bool) {
	rest := strings.trim_space(text)
	number: i64 = 1
	first := true
	for rest != "" {
		digits := 0
		for digits < len(rest) && rest[digits] >= '0' && rest[digits] <= '9' {
			digits += 1
		}
		if digits > 0 {
			if digits > 9 {
				return 0, false
			}
			number, _ = strconv.parse_i64_of_base(rest[:digits], 10)
			rest = strings.trim_left_space(rest[digits:])
		} else if !first {
			return 0, false
		}
		letters := 0
		for letters < len(rest) && rest[letters] >= 'a' && rest[letters] <= 'z' {
			letters += 1
		}
		size: i64
		switch rest[:letters] {
		case "s", "sec", "secs", "second", "seconds":
			size = 1
		case "m", "min", "mins", "minute", "minutes":
			size = MINUTE
		case "h", "hr", "hrs", "hour", "hours":
			size = HOUR
		case "d", "day", "days":
			size = DAY
		case "w", "week", "weeks":
			size = 7 * DAY
		case:
			return 0, false
		}
		seconds += number * size
		rest = strings.trim_left(rest[letters:], " \t,")
		first = false
	}
	return seconds, seconds > 0 && seconds <= LONGEST
}

duration_text :: proc(seconds: i64) -> string {
	left := seconds
	b := strings.builder_make(context.temp_allocator)
	for unit in ([]struct {
			size: i64,
			name: string,
		}{{DAY, "d"}, {HOUR, "h"}, {MINUTE, "m"}, {1, "s"}}) {
		if left >= unit.size {
			fmt.sbprintf(&b, "%s%d%s", " " if strings.builder_len(b) > 0 else "", left / unit.size, unit.name)
			left %= unit.size
		}
	}
	return strings.to_string(b) if strings.builder_len(b) > 0 else "0s"
}

// parse_clock reads "9", "9am", "9:30 pm", "17:30", "noon" and "midnight".
parse_clock :: proc(text: string) -> (hour, minute: int, ok: bool) {
	clock := strings.trim_space(text)
	switch clock {
	case "noon":
		return 12, 0, true
	case "midnight":
		return 0, 0, true
	}
	afternoon := strings.has_suffix(clock, "pm")
	half := afternoon || strings.has_suffix(clock, "am")
	if half {
		clock = strings.trim_right_space(clock[:len(clock) - 2])
	}
	hours, colon, minutes := strings.partition(clock, ":")
	hour = small_number(hours, 1, 2) or_return
	if colon != "" {
		minute = small_number(minutes, 2, 2) or_return
	}
	if half {
		if hour < 1 || hour > 12 {
			return
		}
		hour = hour % 12 + (12 if afternoon else 0)
	}
	return hour, minute, hour <= 23 && minute <= 59
}

// small_number reads digits alone, from least to most of them.
@(private)
small_number :: proc(text: string, least, most: int) -> (number: int, ok: bool) {
	if len(text) < least || len(text) > most {
		return
	}
	for c in transmute([]byte)text {
		if c < '0' || c > '9' {
			return
		}
		number = number * 10 + int(c - '0')
	}
	return number, true
}

@(private)
weekday_of :: proc(word: string) -> (day: int, ok: bool) {
	switch word {
	case "sunday", "sun":
		return 0, true
	case "monday", "mon":
		return 1, true
	case "tuesday", "tue", "tues":
		return 2, true
	case "wednesday", "wed", "weds":
		return 3, true
	case "thursday", "thu", "thur", "thurs":
		return 4, true
	case "friday", "fri":
		return 5, true
	case "saturday", "sat":
		return 6, true
	}
	return
}

// spoken_days is the five fields of "monday 9am", "weekdays at 9:30" or "mon, wed
// and fri at 18:00".
@(private)
spoken_days :: proc(text: string) -> (fields: string, ok: bool) {
	spaced, _ := strings.replace_all(text, ",", " ", context.temp_allocator)
	words := strings.fields(spaced, context.temp_allocator)
	if len(words) == 0 {
		return
	}
	days: string
	switch words[0] {
	case "day", "daily", "everyday":
		days = "*"
	case "weekday", "weekdays":
		days = "1-5"
	case "weekend", "weekends":
		days = "0,6"
	}
	rest := words[1:]
	if days == "" {
		b := strings.builder_make(context.temp_allocator)
		rest = words
		for len(rest) > 0 {
			day, named := weekday_of(rest[0])
			if named {
				fmt.sbprintf(&b, "%s%d", "," if strings.builder_len(b) > 0 else "", day)
			} else if rest[0] != "and" {
				break
			}
			rest = rest[1:]
		}
		days = strings.to_string(b)
	}
	if days == "" || len(rest) == 0 {
		return
	}
	if rest[0] == "at" {
		rest = rest[1:]
	}
	hour, minute := parse_clock(strings.join(rest, " ", context.temp_allocator)) or_return
	return fmt.tprintf("%d %d * * %s", minute, hour, days), true
}

Field :: struct {
	// A bare *, which Vixie's rule for the two fields of days goes by.
	any:    bool,
	values: bit_set[0 ..= 59;u64],
}

Cron :: struct {
	minutes, hours, days, months, weekdays: Field,
}

@(private)
FIELDS := [5]struct {
	name:      string,
	low, high: int,
}{{"minute", 0, 59}, {"hour", 0, 23}, {"day-of-month", 1, 31}, {"month", 1, 12}, {"day-of-week", 0, 7}}

parse_fields :: proc(text: string) -> (c: Cron, problem: string) {
	words := strings.fields(text, context.temp_allocator)
	if len(words) != 5 {
		return {}, fmt.tprintf("a cron expression has five fields (minute hour day month weekday), %q has %d", text, len(words))
	}
	parsed: [5]Field
	for word, i in words {
		if parsed[i], problem = parse_field(word, i); problem != "" {
			return {}, problem
		}
	}
	return {parsed[0], parsed[1], parsed[2], parsed[3], parsed[4]}, ""
}

// parse_field reads lists, ranges, steps and names: 5  1-5  */15  5/10  mon,wed.
@(private)
parse_field :: proc(text: string, index: int) -> (field: Field, problem: string) {
	number :: proc(word: string, index: int) -> (int, bool) {
		if index == 3 && len(word) >= 3 {
			for month, i in ([]string{"january", "february", "march", "april", "may", "june", "july", "august", "september", "october", "november", "december"}) {
				if strings.has_prefix(month, word) {
					return i + 1, true
				}
			}
		} else if index == 4 {
			if day, ok := weekday_of(word); ok {
				return day, true
			}
		}
		return small_number(word, 1, 4)
	}
	about := FIELDS[index]
	if text == "*" {
		return {any = true}, ""
	}
	items := text
	for item in strings.split_by_byte_iterator(&items, ',') {
		range, slash, steps := strings.partition(item, "/")
		step, step_reads := 1, true
		if slash != "" {
			step, step_reads = small_number(steps, 1, 4)
		}
		low, dash, high := strings.partition(range, "-")
		from, to := about.low, about.high
		reads := true
		if range != "*" {
			from, reads = number(low, index)
			if dash != "" {
				high_reads: bool
				to, high_reads = number(high, index)
				reads &&= high_reads
			} else if slash == "" {
				to = from
			}
		}
		switch {
		case !reads || !step_reads:
			return {}, fmt.tprintf("cron %s field: %q cannot be read", about.name, item)
		case step == 0:
			return {}, fmt.tprintf("cron %s field: step 0 in %q", about.name, item)
		case from < about.low || to > about.high || from > to:
			return {}, fmt.tprintf("cron %s field: %q is outside %d-%d", about.name, item, about.low, about.high)
		}
		for value := from; value <= to; value += step {
			// 7 is Sunday too.
			field.values += {0 if index == 4 && value == 7 else value}
		}
	}
	return
}

@(private)
takes :: proc(field: Field, value: int) -> bool {
	return field.any || value in field.values
}

@(private)
takes_day :: proc(c: Cron, date: datetime.Date, weekday: int) -> bool {
	if !takes(c.months, int(date.month)) {
		return false
	}
	if !c.days.any && !c.weekdays.any {
		// Vixie's rule: with both given, either is enough.
		return takes(c.days, int(date.day)) || takes(c.weekdays, weekday)
	}
	return takes(c.days, int(date.day)) && takes(c.weekdays, weekday)
}

// cron_next is the first minute after a moment that the fields match. Where the
// clock jumps ahead, what names an hour and fell into the gap comes as the clock
// lands; where it goes back, that comes the first time alone. A * for the hour goes by
// the minutes that pass.
cron_next :: proc(c: Cron, after: i64, zone: ^datetime.TZ_Region) -> (at: i64, found: bool) {
	first := (floor_div(after, MINUTE) + 1) * MINUTE
	today := floor_div(first + offset_at(zone, first), DAY)
	for day in today ..< today + DAYS_AHEAD {
		if !takes_day(c, date_of(day), weekday_on(day)) {
			continue
		}
		start, end := day * DAY, (day + 1) * DAY
		from := start - max(offset_at(zone, start - DAY), offset_at(zone, start + DAY))
		to := end - min(offset_at(zone, end - DAY), offset_at(zone, end + DAY))
		for t := max(from, first); t < to; t += MINUTE {
			offset, before := offset_at(zone, t), offset_at(zone, t - MINUTE)
			wall := t + offset
			if floor_div(wall, DAY) != day {
				continue
			}
			if !c.hours.any {
				if offset > before && skipped(c, t + before, wall) {
					return t, true
				}
				if said_before(zone, t, wall) {
					continue
				}
			}
			if takes_minute(c, wall) {
				return t, true
			}
		}
	}
	return
}

@(private)
takes_minute :: proc(c: Cron, wall: i64) -> bool {
	second := wall %% DAY
	return takes(c.hours, int(second / HOUR)) && takes(c.minutes, int(second % HOUR / MINUTE))
}

@(private)
skipped :: proc(c: Cron, from, to: i64) -> bool {
	for wall := from; wall < to; wall += MINUTE {
		if takes_minute(c, wall) {
			return true
		}
	}
	return false
}

// said_before says whether the clock showed this already, before it went back.
@(private)
said_before :: proc(zone: ^datetime.TZ_Region, t, wall: i64) -> bool {
	earlier := offset_at(zone, t - 3 * HOUR)
	first := wall - earlier
	return first < t && offset_at(zone, first) == earlier
}

// parse_moment reads "2026-09-10", "2026-09-10 09:00" and "2026-09-10T09:00:30+02:00".
// Without a zone it is local, and a date alone is its midnight.
parse_moment :: proc(text: string, zone: ^datetime.TZ_Region) -> (at: i64, ok: bool) {
	if len(text) < 10 || text[4] != '-' || text[7] != '-' {
		return
	}
	year := small_number(text[:4], 4, 4) or_return
	month := small_number(text[5:7], 2, 2) or_return
	day := small_number(text[8:10], 2, 2) or_return
	ordinal, wrong := datetime.date_to_ordinal({i64(year), i8(month), i8(day)})
	if wrong != nil {
		return
	}
	wall := (i64(ordinal) - EPOCH) * DAY
	rest := text[10:]
	if rest != "" {
		if len(rest) < 6 || rest[0] != 'T' && rest[0] != 't' && rest[0] != ' ' || rest[3] != ':' {
			return
		}
		hour := small_number(rest[1:3], 2, 2) or_return
		minute := small_number(rest[4:6], 2, 2) or_return
		second: int
		rest = rest[6:]
		if strings.has_prefix(rest, ":") && len(rest) >= 3 {
			second = small_number(rest[1:3], 2, 2) or_return
			rest = rest[3:]
		}
		if hour > 23 || minute > 59 || second > 59 {
			return
		}
		wall += i64(hour) * HOUR + i64(minute) * MINUTE + i64(second)
		rest = strings.trim_space(rest)
	}
	switch {
	case rest == "":
		return moment_of(wall, zone), true
	case rest == "Z" || rest == "z":
		return wall, true
	case rest[0] == '+' || rest[0] == '-':
		digits, _ := strings.remove_all(rest[1:], ":", context.temp_allocator)
		off := small_number(digits, 4, 4) or_return
		seconds := i64(off / 100) * HOUR + i64(off % 100) * MINUTE
		return wall - seconds if rest[0] == '+' else wall + seconds, true
	}
	return
}

// moment_of is when the local clock shows this: the first time when it does twice,
// and as the clock lands when it never does.
@(private)
moment_of :: proc(wall: i64, zone: ^datetime.TZ_Region) -> i64 {
	before, after := offset_at(zone, wall - DAY), offset_at(zone, wall + DAY)
	at := wall - before
	if offset_at(zone, at) == before {
		return at
	}
	if later := wall - after; offset_at(zone, later) == after {
		return later
	}
	at -= at %% MINUTE
	for offset_at(zone, at - MINUTE) == after {
		at -= MINUTE
	}
	return at
}

local_text :: proc(at: i64, zone: ^datetime.TZ_Region) -> string {
	wall := at + offset_at(zone, at)
	date := date_of(floor_div(wall, DAY))
	second := wall %% DAY
	return fmt.tprintf("%04d-%02d-%02d %02d:%02d", date.year, date.month, date.day, second / HOUR, second % HOUR / MINUTE)
}

// left_text is how far a moment is: "in 23h 55m", "3m ago". From a minute on it is in
// whole ones, as is the clock beside it.
left_text :: proc(at, now: i64) -> string {
	span := abs(at - now)
	if span >= MINUTE {
		span -= span % MINUTE
	}
	switch {
	case at > now:
		return fmt.tprintf("in %s", duration_text(span))
	case at < now:
		return fmt.tprintf("%s ago", duration_text(span))
	}
	return "now"
}

at_text :: proc(at, now: i64, zone: ^datetime.TZ_Region) -> string {
	return fmt.tprintf("%s (%s)", local_text(at, zone), left_text(at, now))
}
