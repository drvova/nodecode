package engine

import "../home"
import "../http"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// Until when a model takes no request, as its provider said. It is kept for
// each login, in this process alone.

// A time further ahead is no limit's end.
@(private)
LONGEST_LIMIT :: 8 * 24 * time.Hour
// How long a turn waits for one at most, and how often.
@(private)
LONGEST_WAIT :: 24 * time.Hour
@(private)
MOST_WAITS :: 3
// With less left the usual retries see it through.
@(private)
SHORT_LIMIT :: time.Minute
// What every problem says that ends in the time from which it works again.
LIMIT_UNTIL :: "limit reached until "

@(private)
Out :: struct {
	id, model: string,
	until:     time.Time,
}

@(private)
outs_lock: sync.Mutex
@(private)
outs: map[Digest]Out

// The clock on the wall, which a test sets.
@(private)
wall: proc "contextless" () -> time.Time = time.now

@(private)
login_of :: proc(p: home.Provider) -> Digest {
	return digest(p.id, p.model, p.endpoint, p.key)
}

@(private)
hold_out :: proc(p: home.Provider, until: time.Time) {
	who := login_of(p)
	context.allocator = runtime.heap_allocator()
	sync.guard(&outs_lock)
	if outs == nil {
		outs = make(map[Digest]Out)
	}
	if out, there := &outs[who]; there {
		out.until = until
	} else {
		outs[who] = {strings.clone(p.id), strings.clone(p.model), until}
	}
}

@(private)
forget_out :: proc(who: Digest) {
	context.allocator = runtime.heap_allocator()
	_, out := delete_key(&outs, who)
	delete(out.id)
	delete(out.model)
}

// answers notes that a model does after all.
@(private)
answers :: proc(p: home.Provider) {
	who := login_of(p)
	sync.guard(&outs_lock)
	if who in outs {
		forget_out(who)
	}
}

// out_until says whether a model is out, and until when.
@(private)
out_until :: proc(p: home.Provider) -> (until: time.Time, out: bool) {
	who := login_of(p)
	sync.guard(&outs_lock)
	held := outs[who] or_return
	if time.diff(wall(), held.until) <= 0 {
		forget_out(who)
		return {}, false
	}
	return held.until, true
}

// try_anyway forgets that a model is out, with every login: a person picked it.
try_anyway :: proc(id, model: string) {
	sync.guard(&outs_lock)
	found := make([dynamic]Digest, context.temp_allocator)
	for who, out in outs {
		if out.id == id && out.model == model {
			append(&found, who)
		}
	}
	for who in found {
		forget_out(who)
	}
}

// reset_of is when a refused request may be made again, as the answer's headers
// or its body say it. What is past, too far ahead or cannot be read says nothing.
@(private)
reset_of :: proc(headers: []http.Header, body: wire.Value) -> (until: time.Time, known: bool) {
	now := wall()
	fits :: proc(now, until: time.Time) -> bool {
		ahead := time.diff(now, until)
		return ahead > 0 && ahead <= LONGEST_LIMIT
	}
	for h in headers {
		if h.name == "retry-after" {
			if until, known = moment_of(h.value, now); known && fits(now, until) {
				return
			}
		}
	}
	// The one that nothing is left of, or else the latest.
	spent := false
	known = false
	for h in headers {
		name := strings.trim_suffix(h.name, "-reset")
		if name == h.name || !strings.has_prefix(name, "anthropic-ratelimit-") {
			continue
		}
		at, read := moment_of(h.value, {})
		if !read || !fits(now, at) {
			continue
		}
		left := false
		for other in headers {
			left |= other.name == fmt.tprintf("%s-remaining", name) && strings.trim_space(other.value) == "0"
		}
		if !known || left && !spent || left == spent && time.diff(until, at) > 0 {
			until, known, spent = at, true, left
		}
	}
	if known {
		return
	}
	for place in ([]wire.Value{body, wire.at(body, "error"), wire.at(body, "response", "error")}) {
		if at := wire.number(place, "resets_at"); at > 0 && at < 1e11 {
			until = time.unix(i64(at), 0)
		} else if wait := wire.number(place, "resets_in_seconds"); wait > 0 && wait < 1e9 {
			until = time.time_add(now, time.Duration(wait * f64(time.Second)))
		} else {
			continue
		}
		if fits(now, until) {
			return until, true
		}
	}
	return {}, false
}

// moment_of reads a time: seconds, from `from` on or else as Unix counts them,
// a date as HTTP writes it, or one of RFC 3339.
@(private)
moment_of :: proc(text: string, from: time.Time) -> (at: time.Time, ok: bool) {
	text := text
	text = strings.trim_space(text)
	if seconds, is_number := strconv.parse_f64(text); is_number {
		if !(seconds > 0 && seconds < 1e11) {
			return
		}
		if from == {} {
			return time.unix(i64(seconds), 0), true
		}
		return time.time_add(from, time.Duration(min(seconds, 1e9) * f64(time.Second))), true
	}
	if moment, read := time.rfc3339_to_time_utc(text); read > 0 {
		return moment, true
	}
	// Wed, 21 Oct 2015 07:28:00 GMT
	words := strings.fields(text, context.temp_allocator)
	if len(words) != 6 || words[5] != "GMT" || len(words[2]) != 3 {
		return
	}
	month := strings.index("JanFebMarAprMayJunJulAugSepOctNovDec", words[2])
	if month < 0 || month % 3 != 0 {
		return
	}
	day := strconv.parse_int(words[1], 10) or_return
	stamp := fmt.tprintf("%s-%02d-%02dT%sZ", words[3], month / 3 + 1, day, words[4])
	moment, read := time.rfc3339_to_time_utc(stamp)
	return moment, read > 0
}

// says_limit tells an error about a usage limit by its words.
@(private)
says_limit :: proc(text: string) -> bool {
	lower := strings.to_lower(text, context.temp_allocator)
	return strings.contains(lower, "usage limit") || strings.contains(lower, "usage_limit_reached")
}

// clock_text is a moment by the clock on the wall, to the minute that has begun
// by then, with the day when it is another one. It is the temp allocator's.
clock_text :: proc(moment: time.Time) -> string {
	MONTHS := [?]string{"Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"}
	today := sys.local_clock(wall())
	at := sys.local_clock(time.time_add(moment, 59 * time.Second))
	if at.date == today.date {
		return fmt.tprintf("%02d:%02d", at.hour, at.minute)
	}
	return fmt.tprintf("%s %d %02d:%02d", MONTHS[clamp(int(at.month), 1, 12) - 1], at.day, at.hour, at.minute)
}

// begin_route is where a turn starts: at the chosen model, or, while that is
// out, at the first of its chain that is not. With all of them out it is the
// chosen one again.
@(private)
begin_route :: proc(s: ^Session, observer: Observer) -> (route: Route) {
	if len(s.failover.chain) == 0 || .Rate_Limit not_in s.failover.on {
		return
	}
	until, out := out_until(s.provider)
	if !out {
		return
	}
	for {
		p := candidate(s, route)
		until_then := out_until(p^) or_break
		append(&route.failures, fmt.aprintf("%d. %s/%s · %s%s", len(route.failures) + 1, p.id, p.model, LIMIT_UNTIL, clock_text(until_then)))
		if route.at += 1; route.at > len(s.failover.chain) {
			return {}
		}
	}
	next := candidate(s, route)
	said := fmt.tprintf("%s/%s is out until %s; answering with %s/%s", s.provider.id, s.provider.model, clock_text(until), next.id, next.model)
	if said != s.out_said {
		delete(s.out_said)
		s.out_said = strings.clone(said)
		if observer.notice != nil {
			observer.notice(observer.data, said)
		}
	}
	return
}

// earliest is when the first of the models that were tried is back, if that is
// near enough to wait for.
@(private)
earliest :: proc(s: ^Session, route: Route) -> (until: time.Time, found: bool) {
	for at in 0 ..= route.at {
		if then, out := out_until(candidate(s, {at = at})^); out && (!found || time.diff(then, until) > 0) {
			until, found = then, true
		}
	}
	return until, found && time.diff(wall(), until) <= LONGEST_WAIT
}

// wait_out waits until then by the clock on the wall, for a machine may sleep
// meanwhile. false when the turn was stopped.
@(private)
wait_out :: proc(s: ^Session, until: time.Time, observer: Observer) -> bool {
	if observer.waiting != nil {
		observer.waiting(observer.data, until)
	}
	defer if observer.waiting != nil {
		observer.waiting(observer.data, {})
	}
	for time.diff(wall(), until) > 0 {
		if http.is_stopped(s.cancel) {
			return false
		}
		time.sleep(200 * time.Millisecond)
	}
	return !http.is_stopped(s.cancel)
}
