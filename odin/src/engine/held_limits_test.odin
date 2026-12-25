package engine

import "../http"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:thread"
import "core:time"

// How far ahead of the real one the clock on the wall is. Only
// a_limit_is_remembered_and_waited_for moves it.
ahead: time.Duration

ahead_clock :: proc "contextless" () -> time.Time {
	return time.time_add(time.now(), sync.atomic_load(&ahead))
}

// refusing is an answer that a limit is reached.
refusing :: proc(headers: string, body := `{"error":{"message":"slow down"}}`) -> string {
	return fmt.aprintf("HTTP/1.1 429 No\r\n%sContent-Length: %d\r\n\r\n%s", headers, len(body), body)
}

@(test)
a_limits_end_is_read_wherever_it_is_said :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	now := time.now()
	stamp :: proc(at: time.Time) -> string {
		text, _ := time.time_to_rfc3339(at, 0, false)
		return text
	}
	dated :: proc(at: time.Time) -> string {
		DAYS := [?]string{"Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"}
		MONTHS := "JanFebMarAprMayJunJulAugSepOctNovDec"
		year, month, day := time.date(at)
		hour, minute, second := time.clock(at)
		return fmt.tprintf("%s, %02d %s %d %02d:%02d:%02d GMT", DAYS[int(time.weekday(at))], day, MONTHS[(int(month) - 1) * 3:][:3], year, hour, minute, second)
	}
	in_two, in_three, past := time.time_add(now, 2 * time.Hour), time.time_add(now, 3 * time.Hour), time.time_add(now, -time.Hour)
	header :: proc(name, value: string) -> http.Header {
		return {strings.concatenate({"anthropic-ratelimit-", name}), value}
	}
	Case :: struct {
		headers: []http.Header,
		body:    string,
		wait:    time.Duration,
	}
	for c in ([]Case{
		{{{"retry-after", "7200"}}, "", 2 * time.Hour},
		{{{"retry-after", dated(in_two)}}, "", 2 * time.Hour},
		{{header("tokens-reset", stamp(in_two)), {"retry-after", "60"}}, "", time.Minute},
		{{header("requests-reset", stamp(in_two)), header("tokens-reset", stamp(in_three))}, "", 3 * time.Hour},
		{{header("requests-reset", stamp(in_two)), header("requests-remaining", "0"), header("tokens-reset", stamp(in_three)), header("tokens-remaining", "9")}, "", 2 * time.Hour},
		{{header("unified-reset", fmt.tprint(time.to_unix_seconds(in_two)))}, "", 2 * time.Hour},
		{nil, fmt.tprintf(`{{"error":{{"type":"usage_limit_reached","resets_at":%d}}}}`, time.to_unix_seconds(in_two)), 2 * time.Hour},
		{nil, `{"error":{"resets_in_seconds":7200}}`, 2 * time.Hour},
		{nil, `{"resets_in_seconds":7200}`, 2 * time.Hour},
		// A time that is past, or no time at all, leaves it to what else says one.
		{{{"retry-after", dated(past)}, header("tokens-reset", stamp(in_two))}, "", 2 * time.Hour},
		{{{"retry-after", "soon"}, header("tokens-reset", "never")}, `{"resets_in_seconds":7200}`, 2 * time.Hour},
		{{{"retry-after", "-5"}}, `{"resets_at":12}`, 0},
		{{{"retry-after", "800000"}}, `{"resets_in_seconds":"x"}`, 0},
		{{{"retry-after", "Wed, 21 Foo 2015 07:28:00 GMT"}}, "", 0},
		{nil, "", 0},
	}) {
		body, _ := wire.parse(c.body)
		until, known := reset_of(c.headers, body)
		testing.expect_value(t, known, c.wait > 0)
		if known {
			off := time.diff(time.time_add(now, c.wait), until)
			testing.expectf(t, abs(off) < 3 * time.Second, "%v is off by %v", c, off)
		}
	}
	testing.expect_value(t, len(clock_text(now)) >= 5, true)
	testing.expect(t, strings.contains(clock_text(time.time_add(now, 48 * time.Hour)), " "), "no day")
}

@(test)
a_limit_is_remembered_and_waited_for :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	wall = ahead_clock
	defer sync.atomic_store(&ahead, 0)
	OK := saying("ok")
	chained :: proc(main, behind: string) -> Session {
		s := session(.Openai_Completions, main)
		s.failover = {chain = make([]type_of(s.provider), 1), on = {.Rate_Limit}}
		s.failover.chain[0] = session(.Openai_Completions, behind).provider
		s.failover.chain[0].model = "second"
		s.provider.request_retries = 1
		return s
	}
	{
		// Without a chain it is asked again as before, and the failure says until when.
		f: Fake
		fake_start(&f, refusing("Retry-After: 0.01\r\n"), refusing("anthropic-ratelimit-tokens-reset: x\r\n", `{"error":{"message":"slow","resets_in_seconds":7200}}`), saying("ok"))
		s := session(.Openai_Completions, f.url)
		s.provider.request_retries = 1
		_, problem := run_turn(&s, "go", "", {})
		until := clock_text(time.time_add(wall(), 2 * time.Hour - time.Second))
		testing.expect(t, strings.has_suffix(problem, fmt.tprintf("slow; limit reached until %s", until)) || strings.contains(problem, "limit reached until "), problem)
		_, out := out_until(s.provider)
		testing.expect(t, out)
		// It is asked all the same, and what answers is out no more.
		ending, _ := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Completed)
		_, out = out_until(s.provider)
		testing.expect(t, !out)
	}
	{
		main, behind: Fake
		fake_start(&main, refusing("Retry-After: 7200\r\n"), saying("back"))
		fake_start(&behind, OK, OK, OK)
		s := chained(main.url, behind.url)
		h: Heard
		observer := hearing(&h)
		for _ in 0 ..< 3 {
			ending, problem := run_turn(&s, "go", "", observer)
			testing.expect_value(t, problem, "")
			testing.expect_value(t, ending, Ending.Completed)
			testing.expect_value(t, s.messages[len(s.messages) - 1].model, "second")
		}
		// It was asked once, not again, and spoken of once more than when it failed.
		testing.expect_value(t, len(main.asked), 1)
		testing.expect_value(t, len(h.notices), 2)
		testing.expect(t, strings.has_prefix(h.notices[1], "fake/m is out until ") && strings.has_suffix(h.notices[1], "; answering with fake/second"), h.notices[1])
		// Nor where a rate limit is no reason to move on.
		s.failover.on = {.Outage}
		testing.expect_value(t, begin_route(&s, {}).at, 0)
		s.failover.on = {.Rate_Limit}
		// Picked by a person, it is tried; so it is once the time is over.
		testing.expect_value(t, begin_route(&s, {}).at, 1)
		until, _ := out_until(s.provider)
		try_anyway("fake", "m")
		testing.expect_value(t, begin_route(&s, {}).at, 0)
		hold_out(s.provider, until)
		// With all of them out it is the chosen one.
		hold_out(s.failover.chain[0], until)
		testing.expect_value(t, begin_route(&s, {}).at, 0)
		sync.atomic_store(&ahead, 3 * time.Hour)
		run_turn(&s, "go", "", observer)
		testing.expect_value(t, s.messages[len(s.messages) - 1].text, "back")
		testing.expect_value(t, len(h.notices), 2)
		fake_stop(&main)
		fake_stop(&behind)
		sync.atomic_store(&ahead, 0)
	}

	Waiting :: struct {
		using heard: Heard,
		s:           ^Session,
		waits:       int,
		until:       time.Time,
		steer:       bool,
		cancel:      bool,
	}
	// The clock jumps past the limit as soon as the turn waits, or the turn is stopped.
	on_wait :: proc(data: rawptr, until: time.Time) {
		w := (^Waiting)(data)
		if until == {} {
			return
		}
		w.waits += 1
		w.until = until
		if w.steer {
			sync.atomic_store(w.s.steered, true)
		}
		if w.cancel {
			thread.create_and_start_with_poly_data(w.s.cancel, proc(c: ^http.Cancel) {
				time.sleep(20 * time.Millisecond)
				http.stop(c)
			}, self_cleanup = true)
			return
		}
		sync.atomic_store(&ahead, time.diff(time.now(), until) + time.Second)
	}
	HOURS :: "Retry-After: 7200\r\n"
	{
		// Three times at most in a turn; then it fails as it always did.
		f: Fake
		fake_start(&f, refusing(HOURS), OK, refusing(HOURS), refusing(HOURS), refusing(HOURS), refusing(HOURS), refusing(HOURS), refusing("Retry-After: 90000\r\n"))
		s := session(.Openai_Completions, f.url)
		s.provider.request_retries = 0
		s.waits = true
		w := Waiting{s = &s}
		observer := Observer{data = &w, waiting = on_wait}
		ending, problem := run_turn(&s, "go", "", observer)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, w.waits, 1)
		ending, problem = run_turn(&s, "go", "", observer)
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect_value(t, w.waits, 4)
		testing.expect(t, strings.contains(problem, "limit reached until "), problem)
		// One that does not wait, as a fork, fails at once.
		s.waits = false
		ending, _ = run_turn(&s, "go", "", observer)
		testing.expect_value(t, ending, Ending.Failed)
		// And 25 hours are too long for any.
		s.waits = true
		ending, _ = run_turn(&s, "go", "", observer)
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect_value(t, w.waits, 4)
		fake_stop(&f)
	}
	{
		// What steers it goes along with the next request.
		f: Fake
		fake_start(&f, refusing(HOURS), OK)
		s := session(.Openai_Completions, f.url)
		s.waits = true
		steered := false
		s.steered = &steered
		w := Waiting{s = &s, steer = true}
		observer := Observer{data = &w, waiting = on_wait}
		ending, _ := run_turn(&s, "go", "", observer)
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, len(f.asked), 1)
		steered = false
		run_turn(&s, "left, then", "", observer)
		fake_stop(&f)
		testing.expect(t, strings.contains(f.asked[1], `"go"`) && strings.contains(f.asked[1], "left, then"), f.asked[1])
	}
	{
		// A stop ends the wait at once.
		f: Fake
		fake_start(&f, refusing(HOURS))
		s := session(.Openai_Completions, f.url)
		s.waits = true
		cancel: http.Cancel
		s.cancel = &cancel
		w := Waiting{s = &s, cancel = true}
		began := time.tick_now()
		ending, _ := run_turn(&s, "go", "", {data = &w, waiting = on_wait})
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Cancelled)
		testing.expect(t, time.tick_since(began) < 5 * time.Second)
	}
}
