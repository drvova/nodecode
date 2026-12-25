package cron

import "core:time/datetime"
import "core:time/timezone"

// core:time/timezone reads the system's zone. Its own conversions take the changes of
// a rule for UTC, and so are hours off around them, and on Windows all changes
// come from a rule. offset_at reads the same data as it is meant.

// 1970-01-01, counted from 0001-01-01.
EPOCH :: 719163

// zone_named loads the zone of a name such as Europe/Berlin, or the system's for an
// empty one. nil is UTC, which it also is with a problem.
zone_named :: proc(name: string) -> (zone: ^datetime.TZ_Region, problem: string) {
	loaded: bool
	if zone, loaded = timezone.region_load(name if name != "" else "local", context.temp_allocator); loaded {
		return
	}
	if name != "" {
		return nil, "the setting timezone names no zone this system knows, so times are in UTC"
	}
	if zone, loaded = zone_missed(); loaded {
		return
	}
	return nil, "the system's time zone cannot be read, so times are in UTC; the setting timezone names one"
}

// offset_at is how many seconds the local clock is ahead of UTC at a moment.
offset_at :: proc(zone: ^datetime.TZ_Region, at: i64) -> i64 {
	if zone == nil {
		return 0
	}
	low, high := 0, len(zone.records)
	for low < high {
		middle := (low + high) / 2
		if zone.records[middle].time <= at {
			low = middle + 1
		} else {
			high = middle
		}
	}
	rule := zone.rrule
	if low > 0 && (low < len(zone.records) || rule.std_name == "") {
		return zone.records[low - 1].utc_offset
	}
	if !rule.has_dst {
		return rule.std_offset
	}
	// Each date is the end of its time, in that time's own clock.
	year := date_of(floor_div(at + rule.std_offset, DAY)).year
	std_ends := change_in(year, rule.std_date) - rule.std_offset
	dst_ends := change_in(year, rule.dst_date) - rule.dst_offset
	summer := std_ends <= at && at < dst_ends if std_ends < dst_ends else !(dst_ends <= at && at < std_ends)
	return rule.dst_offset if summer else rule.std_offset
}

@(private)
change_in :: proc(year: i64, change: datetime.TZ_Transition_Date) -> i64 {
	day := i64(datetime.unsafe_date_to_ordinal({year, 1, 1})) - EPOCH
	switch change.type {
	case .Leap:
		day += i64(change.day)
	case .No_Leap:
		day += i64(change.day) - (0 if datetime.is_leap_year(year) && change.day >= 60 else 1)
	case .Month_Week_Day:
		day = i64(datetime.unsafe_date_to_ordinal({year, i8(change.month), 1})) - EPOCH
		last, _ := datetime.last_day_of_month(year, change.month)
		in_month := i64(int(change.day) - weekday_on(day)) %% 7 + 7 * (i64(change.week) - 1)
		// The fifth is the last, be it the fourth.
		day += in_month if in_month < i64(last) else in_month - 7
	}
	return day * DAY + change.time
}

@(private)
date_of :: proc(day: i64) -> datetime.Date {
	return datetime.unsafe_ordinal_to_date(datetime.Ordinal(day + EPOCH))
}

// weekday_on counts from Sunday, 0.
@(private)
weekday_on :: proc(day: i64) -> int {
	return int(datetime.day_of_week(datetime.Ordinal(day + EPOCH)))
}

@(private)
floor_div :: proc(a, b: i64) -> i64 {
	return (a - a %% b) / b
}
