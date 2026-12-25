package engine

import "../home"
import "../http"
import "../organism"
import "../wire"
import "core:fmt"
import "core:math/rand"
import "core:strings"
import "core:sync"
import "core:thread"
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
	// When the limit that was reached ends, where that was said.
	until:       time.Time,
	message:     Message,
	usage:       Usage,
	finish:      Finish,
	trouble:     home.Trouble,
}

// ask sends the conversation and returns the model's answer, retrying what
// may pass. A stream that fails is asked again whole. The two budgets multiply,
// as src/engine/provider.lisp's do: each stream attempt has its own requests.
// An answer that has not begun after first_token is given up at once; 0 waits.
// gives_way: there is something better to do than to ask again before a limit ends.
@(private)
ask :: proc(p: home.Provider, system: string, messages: []Message, cancel: ^http.Cancel, observer: Observer, first_token: time.Duration = 0, tools: []organism.Tool = nil, gives_way := false) -> (answer: Attempt, problem: string) {
	request_failures, stream_failures := 0, 0
	for {
		answer = attempt(p, system, messages, cancel, observer, first_token, tools)
		count, budget: int
		switch answer.outcome {
		case .Answered:
			answers(p)
			return answer, ""
		case .Cancelled:
			return answer, ""
		case .Request_Failed:
			request_failures += 1
			count, budget = request_failures, p.request_retries
		case .Stream_Failed:
			stream_failures += 1
			request_failures = 0
			count, budget = stream_failures, p.stream_retries
		}
		if learn_thinking(p, answer) {
			continue
		}
		if answer.until != {} {
			hold_out(p, answer.until)
		}
		far := gives_way && answer.until != {} && time.diff(wall(), answer.until) > SHORT_LIMIT
		if !retryable(answer.status) || count > budget || answer.trouble == .Slow_Start || far {
			if answer.until != {} && time.diff(wall(), answer.until) > 0 {
				answer.detail = fmt.aprintf("%s; limit reached until %s", answer.detail, clock_text(answer.until))
			}
			return answer, answer.detail
		}
		delay := retry_delay(count, answer.status, answer.retry_after)
		if observer.voided != nil {
			observer.voided(observer.data)
		}
		if observer.retry != nil {
			observer.retry(observer.data, {answer.detail, delay, count, budget})
		}
		if !pause(delay, cancel) {
			answer.outcome = .Cancelled
			return answer, ""
		}
	}
}

// complete asks one question outside any conversation, with no tools, and
// answers the text. Its caller has something to do without: it is asked again once.
complete :: proc(p: home.Provider, system, question: string, cancel: ^http.Cancel) -> (text: string, usage: Usage, problem: string) {
	p := p
	p.request_retries, p.stream_retries = min(p.request_retries, 1), min(p.stream_retries, 1)
	answer: Attempt
	answer, problem = ask(p, system, {{role = .User, text = question}}, cancel, {})
	if problem == "" && answer.outcome != .Answered {
		problem = "it was stopped"
	}
	return answer.message.text, answer.usage, problem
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
attempt :: proc(p: home.Provider, system: string, messages: []Message, cancel: ^http.Cancel, observer: Observer, first_token: time.Duration, tools: []organism.Tool) -> (result: Attempt) {
	answer := Assembly{observer = observer, guard = {level = p.watch}}
	defer assembly_destroy(&answer)
	if p.dialect == .Acp {
		return {outcome = .Request_Failed, status = 400, detail = fmt.aprintf("%s answers only in the conversation itself: it is a program that works in a folder, not a model that can be asked", p.id), trouble = .Outage}
	}
	events := Events{answer = &answer}
	defer events_destroy(&events)

	body: string
	feed := events_feed
	url := p.endpoint
	prefix := thinking_prefix(p, system, tools)
	headers := make([dynamic]http.Header, context.temp_allocator)
	append(&headers, http.Header{"Content-Type", "application/json"}, http.Header{"Accept", "text/event-stream"}, http.Header{"User-Agent", "nodecode-odin"})
	switch p.dialect {
	case .Anthropic:
		body = anthropic_body(p, system, messages, prefix, tools)
		events.handle = anthropic_event
		if p.way != .Vertex {
			append(&headers, http.Header{"anthropic-version", "2023-06-01"})
		}
	case .Openai_Completions:
		body = completions_body(p, system, messages, tools)
		events.handle = completions_event
		if p.way == .Sap {
			request := body
			body = sap_body(p, request)
			delete(request)
			events.handle = sap_event
		}
	case .Openai_Responses:
		if !p.websocket {
			body = responses_body(p, system, messages, prefix, tools)
		}
		events.handle = responses_event
	case .Google:
		url = google_url(p)
		body = google_body(p, system, messages, prefix, tools)
		events.handle = google_event
	case .Acp:
		// Refused above.
	case .Converse:
		body = converse_body(p, system, messages, prefix, tools)
		events.handle = converse_event
		feed = frames_feed
	case .Xai:
		body = xai_body(p, system, messages, prefix, tools)
		feed = xai_feed
		clear(&headers)
		append(&headers, http.Header{"content-type", "application/grpc"}, http.Header{"te", "trailers"}, http.Header{"user-agent", "nodecode-odin"})
	}
	if at, ok := http.parse_url(url); ok && (at.host == "openrouter.ai" || strings.has_suffix(at.host, ".openrouter.ai")) {
		// It lists the programs its traffic comes from.
		append(&headers, http.Header{"HTTP-Referer", "https://nodecode.ai"}, http.Header{"X-OpenRouter-Title", "NODECODE"}, http.Header{"X-OpenRouter-Categories", "cli-agent,personal-agent"})
	}
	defer delete(body)

	own: http.Cancel
	cancel := cancel if cancel != nil else &own
	refusal: home.Refusal
	if url, refusal = home.authorize(p, url, body, &headers, cancel = cancel); refusal.why != "" {
		if http.is_stopped(cancel) {
			result.outcome = .Cancelled
			return
		}
		return {outcome = .Request_Failed, status = refusal.status, detail = refusal.why, trouble = .Rate_Limit if refusal.status == 429 else .Outage}
	}
	late := Late{cancel = cancel, limit = first_token}
	if first_token > 0 {
		events.begun = &late.begun
		late.watcher = thread.create_and_start_with_poly_data(&late, cut_when_late)
	}
	asked := time.tick_now()
	response: http.Response
	talk: Talk
	if p.websocket {
		talk, response = ask_on_line(p, url, headers[:], system, messages, prefix, tools, cancel, &events)
	} else {
		response = http.send({
			method = "POST", url = url, headers = headers[:], body = body, proxy = p.proxy,
			idle = p.idle, cancel = cancel, on_body = feed, data = &events, h2 = p.dialect == .Xai,
		})
	}
	defer end_talk(talk, result.outcome == .Answered && answer.complete, answer.id, result.message, cancel)
	defer delete(response.headers)
	if late.watcher != nil {
		if events.begun != nil {
			sync.sema_post(&late.begun)
		}
		thread.join(late.watcher)
		thread.destroy(late.watcher)
	}
	if response.failure == .Cancelled {
		result.outcome = .Cancelled
		return
	}
	if late.fired {
		result.outcome = .Request_Failed if response.status == 0 else .Stream_Failed
		result.trouble = .Slow_Start
		result.detail = fmt.aprintf("no first token in %.0f s", time.duration_seconds(first_token))
		return
	}
	if p.dialect == .Xai && response.status == 200 {
		if status, why := grpc_ending(response); status == 200 {
			answer.complete = true
		} else if status != 0 && events.first == {} {
			response.status, response.body = status, why
		} else if status != 0 {
			answer.error, answer.status = strings.clone(why), status
		}
	}
	good := response.status >= 200 && response.status < 300
	if !good {
		result.outcome = .Request_Failed
		result.status = response.status
		result.trouble = .Rate_Limit if response.status == 429 else .Outage
		result.detail = response.detail
		if response.status != 0 {
			result.detail = fmt.aprintf("%s answered HTTP %d: %s", p.id, response.status, said(response.body))
		}
		if at, ok := moment_of(http.header(response, "retry-after"), wall()); ok {
			result.retry_after = max(time.diff(wall(), at), 0)
		}
		if response.status == 429 || says_limit(response.body) {
			result.trouble = .Rate_Limit
			body_value, _ := wire.parse(response.body, false, context.temp_allocator)
			result.until, _ = reset_of(response.headers[:], body_value)
		}
		return
	}
	// A host may leave out the blank line after its last event.
	if response.failure == .None {
		dispatch(&events)
	}
	if answer.looped == "" {
		answer.looped = watch_end(&answer.guard)
	}
	result.message = message_of(&answer)
	result.message.prefix = prefix
	if events.first != {} {
		result.message.first = time.tick_diff(asked, events.first)
	}
	result.usage, result.finish = answer.usage, answer.finish
	result.outcome, result.trouble = .Stream_Failed, .Broken_Answer
	whole := answer.complete || (response.failure == .None && answer.finish != .None)
	empty := result.message.text == "" && len(result.message.calls) == 0
	switch {
	case answer.error != "":
		result.status = answer.status
		result.trouble = .Rate_Limit if answer.status == 429 else .Outage
		result.until = answer.until
		result.detail = fmt.aprintf("%s failed while it answered: %s", p.id, answer.error)
	case events.garbled:
		result.detail = fmt.aprintf("%s sent an event that cannot be read", p.id)
	case answer.looped != "":
		result.detail = answer.looped
	case !whole:
		if response.failure != .None {
			result.trouble = .Outage
		}
		result.detail = response.detail if response.detail != "" else fmt.aprintf("%s ended its answer in the middle", p.id)
	case empty && answer.finish != .Refused && answer.finish != .Length:
		result.detail = fmt.aprintf("%s answered with nothing", p.id)
	case:
		result.outcome = .Answered
	}
	return
}

// Late ends a request whose answer does not begin in time.
@(private)
Late :: struct {
	begun:   sync.Sema,
	cancel:  ^http.Cancel,
	limit:   time.Duration,
	watcher: ^thread.Thread,
	// Read once the watcher is joined.
	fired:   bool,
}

@(private)
cut_when_late :: proc(l: ^Late) {
	if sync.sema_wait_with_timeout(&l.begun, l.limit) {
		return
	}
	l.fired = true
	// Again and again, because a connection still being made cannot be cut.
	for {
		http.cut(l.cancel)
		if sync.sema_wait_with_timeout(&l.begun, 50 * time.Millisecond) {
			return
		}
	}
}

// said is what an error body tells a person: its message, or its first text.
@(private)
said :: proc(body: string) -> string {
	if value, ok := wire.parse(body, false, context.temp_allocator); ok {
		for message in ([]string{wire.str(value, "error", "message"), wire.str(value, "message"), wire.str(value, "Message"), wire.str(value, "error"), wire.str(value, "detail")}) {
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
