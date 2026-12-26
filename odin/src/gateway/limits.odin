package gateway

import "../engine"
import "../history"
import "../home"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:time"

// The dollars a session, and all of them in a day, may spend at the prices that
// /usage goes by. A model without a known price counts for nothing here.

@(private)
Limit :: enum {
	Session,
	Day,
}

// Of each: its key in the config's limits, and how a sentence begins that says
// what was spent.
@(private)
LIMITS := [Limit]struct {
	key, whose: string,
} {
	.Session = {"session_dollars", "this session has"},
	.Day     = {"day_dollars", "today's sessions have"},
}

// From this share of a limit on it is spoken of.
@(private)
LIMIT_NEAR :: 0.8

// What a turn that was refused goes on by, and nothing else does.
@(private)
THEN_RETRY :: ", then /retry"

@(private)
RAISE_IT :: "raise it with /settings limits"

// is_limit says of why a turn failed that something was used up: what the person
// allowed, or what the provider does. Providers say so in words alone, if they do
// not say until when.
is_limit :: proc(detail: string) -> bool {
	said := strings.to_lower(detail, context.temp_allocator)
	for words in ([]string{RAISE_IT, engine.LIMIT_UNTIL, "usage limit", "usage_limit", "insufficient_quota", "current quota", "quota exceeded", "credit balance is too low"}) {
		if strings.contains(said, words) {
			return true
		}
	}
	return false
}

// limit_of is a limit in dollars; 0 is none. One that is there and cannot be
// read is a problem, for who wrote it counts on it.
@(private)
limit_of :: proc(h: home.Home, limit: Limit) -> (most: f64, problem: string) {
	key := LIMITS[limit].key
	most = wire.number(h.config, "limits", key)
	if most <= 0 && wire.at(h.config, "limits", key) != nil {
		problem = fmt.tprintf("limits.%s in config.jsonc is not a number of dollars above 0", key)
	}
	return
}

@(private)
spent_of :: proc(live: ^Live, limit: Limit) -> (cost: f64, problem: string) {
	calls: []history.Calls
	switch limit {
	case .Session:
		calls, problem = history.calls(live.g.log, "", history.payer(live.past))
	case .Day:
		since, _ := time.time_to_rfc3339(midnight(0))
		calls, problem = history.calls(live.g.log, since)
	}
	return priced(calls).cost, problem
}

// over_limit says why nothing more may be asked, or which limits are near and
// what to say of them. Its texts are the temp allocator's.
@(private)
over_limit :: proc(live: ^Live) -> (why: string, near: [Limit]string) {
	context.allocator = context.temp_allocator
	h, problem := home.open(live.g.root)
	if problem != "" {
		return problem, {}
	}
	for limit in Limit {
		most, cost: f64
		if most, problem = limit_of(h, limit); problem != "" {
			return problem, {}
		}
		if most == 0 {
			continue
		}
		if cost, problem = spent_of(live, limit); problem != "" {
			return problem, {}
		}
		said := fmt.tprintf("%s spent %s of the %s allowed", LIMITS[limit].whose, dollars(cost), dollars(most))
		if cost >= most {
			return fmt.tprintf("%s; %s%s", said, RAISE_IT, THEN_RETRY), {}
		}
		if cost >= most * LIMIT_NEAR {
			near[limit] = said
		}
	}
	return
}

// on_request is asked ahead of each request of a turn. One already made is
// never cut off, so the last may go past the limit.
@(private)
on_request :: proc(data: rawptr) -> string {
	live := (^Live)(data)
	why, near := over_limit(live)
	for said, limit in near {
		if said == "" {
			live.near -= {limit}
		} else if limit not_in live.near {
			live.near += {limit}
			on_notice(live, said)
		}
	}
	return fmt.aprint(why) if why != "" else ""
}
