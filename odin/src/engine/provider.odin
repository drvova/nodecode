package engine

import "../home"
import "../http"
import "../wire"
import "core:fmt"
import "core:math/rand"
import "core:strconv"
import "core:strings"
import "core:time"

BASE_DELAY :: 200 * time.Millisecond

@(private)
Outcome :: enum {
	Answered,
	// Before anything streamed: connection, or a status that is not 2xx.
	Request_Failed,
	// After a 200: cut, garbled, empty, or an error inside the stream.
	Stream_Failed,
	Cancelled,
}

@(private)
Attempt :: struct {
	outcome:     Outcome,
	status:      int,
	detail:      string,
	retry_after: time.Duration,
	message:     Message,
	usage:       Usage,
	finish:      Finish,
}

// ask sends the conversation and returns the model's answer, retrying what
// may pass. A stream that fails is asked again whole. The two budgets multiply,
// as src/engine/provider.lisp's do: each stream attempt has its own requests.
@(private)
ask :: proc(p: home.Provider, system: string, messages: []Message, cancel: ^http.Cancel, observer: Observer) -> (answer: Attempt, problem: string) {
	request_failures, stream_failures := 0, 0
	for {
		answer = attempt(p, system, messages, cancel, observer)
		count, budget: int
		switch answer.outcome {
		case .Answered, .Cancelled:
			return answer, ""
		case .Request_Failed:
			request_failures += 1
			count, budget = request_failures, p.request_retries
		case .Stream_Failed:
			stream_failures += 1
			request_failures = 0
			count, budget = stream_failures, p.stream_retries
		}
		if !retryable(answer.status) || count > budget {
			return answer, answer.detail
		}
		delay := retry_delay(count, answer.status, answer.retry_after)
		if observer.notice != nil {
			observer.notice(observer.data, fmt.tprintf("%s; trying again in %.1fs (%d of %d)", answer.detail, time.duration_seconds(delay), count, budget))
		}
		if observer.voided != nil {
			observer.voided(observer.data)
		}
		if !pause(delay, cancel) {
			answer.outcome = .Cancelled
			return answer, ""
		}
	}
}

// retryable: no status (the connection failed), 408, 409, 425, 429 and every
// 5xx may pass on a second try. Another 4xx would be refused again.
@(private)
retryable :: proc(status: int) -> bool {
	switch status {
	case 0, 408, 409, 425, 429:
		return true
	}
	return status >= 500
}

// retry_delay is the wait before retry number `count`: what the provider asked
// for, at most a minute; else doubling from BASE_DELAY up to 8 seconds, or from
// 5 seconds up to a minute for a 503, give or take a tenth.
@(private)
retry_delay :: proc(count, status: int, asked: time.Duration) -> time.Duration {
	if asked > 0 {
		return min(asked, time.Minute)
	}
	base, ceiling := BASE_DELAY, 8 * time.Second
	if status == 503 {
		base, ceiling = 5 * time.Second, time.Minute
	}
	delay := min(base << uint(min(count - 1, 20)), ceiling)
	return time.Duration(f64(delay) * (0.9 + 0.2 * rand.float64()))
}

// pause sleeps, and returns false as soon as the turn is stopped.
@(private)
pause :: proc(duration: time.Duration, cancel: ^http.Cancel) -> bool {
	until := time.tick_add(time.tick_now(), duration)
	for {
		if http.is_stopped(cancel) {
			return false
		}
		left := time.tick_diff(time.tick_now(), until)
		if left <= 0 {
			return true
		}
		time.sleep(min(left, 50 * time.Millisecond))
	}
}

@(private)
attempt :: proc(p: home.Provider, system: string, messages: []Message, cancel: ^http.Cancel, observer: Observer) -> (result: Attempt) {
	answer := Assembly{observer = observer}
	defer assembly_destroy(&answer)
	events := Events{answer = &answer}
	defer events_destroy(&events)

	body, prefix: string
	headers := make([dynamic]http.Header, context.temp_allocator)
	append(&headers, http.Header{"Content-Type", "application/json"}, http.Header{"Accept", "text/event-stream"}, http.Header{"User-Agent", "nodecode-odin"})
	switch p.dialect {
	case .Anthropic:
		prefix = thinking_prefix(p, system)
		body = anthropic_body(p, system, messages, prefix)
		events.handle = anthropic_event
		append(&headers, http.Header{"x-api-key", p.key}, http.Header{"anthropic-version", "2023-06-01"})
	case .Openai_Completions:
		body = completions_body(p, system, messages)
		events.handle = completions_event
		append(&headers, http.Header{"Authorization", fmt.tprintf("Bearer %s", p.key)})
	}
	defer delete(body)

	response := http.send({
		method = "POST", url = p.endpoint, headers = headers[:], body = body, proxy = p.proxy,
		idle = p.idle, cancel = cancel, on_body = events_feed, data = &events,
	})
	defer delete(response.headers)
	if response.failure == .Cancelled {
		result.outcome = .Cancelled
		return
	}
	good := response.status >= 200 && response.status < 300
	if !good {
		result.outcome = .Request_Failed
		result.status = response.status
		result.detail = response.detail
		if response.status != 0 {
			result.detail = fmt.aprintf("%s answered HTTP %d: %s", p.id, response.status, said(response.body))
		}
		if seconds, ok := strconv.parse_f64(http.header(response, "retry-after")); ok && seconds > 0 {
			result.retry_after = time.Duration(seconds * f64(time.Second))
		}
		return
	}
	// A host may leave out the blank line after its last event.
	if response.failure == .None {
		dispatch(&events)
	}
	result.message = message_of(&answer)
	result.message.prefix = prefix
	result.usage, result.finish = answer.usage, answer.finish
	result.outcome = .Stream_Failed
	whole := answer.complete || (response.failure == .None && answer.finish != .None)
	empty := result.message.text == "" && len(result.message.calls) == 0
	switch {
	case answer.error != "":
		result.status = answer.status
		result.detail = fmt.aprintf("%s failed while it answered: %s", p.id, answer.error)
	case events.garbled:
		result.detail = fmt.aprintf("%s sent an event that is not JSON", p.id)
	case !whole:
		result.detail = response.detail if response.detail != "" else fmt.aprintf("%s ended its answer in the middle", p.id)
	case empty && answer.finish != .Refused && answer.finish != .Length:
		result.detail = fmt.aprintf("%s answered with nothing", p.id)
	case:
		result.outcome = .Answered
	}
	return
}

// said is what an error body tells a person: its message, or its first text.
@(private)
said :: proc(body: string) -> string {
	if value, ok := wire.parse(body, false, context.temp_allocator); ok {
		for message in ([]string{wire.str(value, "error", "message"), wire.str(value, "message"), wire.str(value, "error"), wire.str(value, "detail")}) {
			if message != "" {
				return message
			}
		}
	}
	text := strings.trim_space(body)
	if text == "" {
		return "no reason given"
	}
	if text[0] == '<' {
		return "a web page, not an API's answer; check the provider's base_url"
	}
	return text[:min(len(text), 500)]
}
