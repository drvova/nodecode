package engine

import "../home"
import "../http"
import "../organism"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:time"

Session :: struct {
	provider:     home.Provider,
	failover:     home.Failover,
	seat:         ^organism.Seat,
	folder:       string,
	// AGENTS.md text, sent ahead of the first prompt.
	instructions: string,
	// The whole history. What a request carries of it is window's to say.
	messages:     [dynamic]Message,
	// Messages up to floor are evicted; floor_seq is where the log says so.
	floor, floor_seq: int,
	// Guards messages, floor, asked and what a question beside the conversation
	// takes along (see beside) against who reads or edits the window while the
	// turn goes on.
	lock:         sync.Mutex,
	// Edits that wait for the next request.
	asked:        [dynamic]Edit,
	// Why the running turn's images are not sent; "" when they are.
	withheld:     string,
	// The person knows that a secret was hidden from the model.
	told_hidden:  bool,
	// Whether a turn waits for a limit to end when no model is left.
	waits:        bool,
	// What was last told of a model that is out.
	out_said:     string,
	journal:      Journal,
	// What the prompt says of what is kept. It stands while the conversation goes
	// on, or no request could be read from the cache, and is taken anew when the
	// window moved, or something it may name went away.
	index:        string,
	has_index:    bool,
	index_at, index_floor: int,
	// The prompt that the last request went with.
	system:       string,
	// The cells' tools, offered beside eval.
	tools:        []organism.Tool,
	has_tools:    bool,
	tools_at:     int,
	// Past it no call is carried out; unset is never.
	deadline:     time.Tick,
	// Stops the turn; nil when nothing will.
	cancel:       ^http.Cancel,
	// Set while a prompt waits to run as soon as the turn can end; read atomically.
	steered:      ^bool,
	// organism.eval, but for a test of the turn alone.
	evaluate:     proc(seat: ^organism.Seat, input: organism.Input) -> string,
}

Ending :: enum {
	Completed,
	Failed,
	Cancelled,
}

MAX_TOO_LONG :: 3
// How often in a row an answer that reached the output limit is gone on with.
MAX_ONWARD :: 2
@(private)
GO_ON :: "Your answer reached the output limit. Go on exactly where it stopped, without repeating anything."
@(private)
THINK_LESS :: "Your thinking used up the output limit. Think less now, and take only the next step."
@(private)
CUT_THERE :: "the answer reached the output limit and was cut there"

// run_turn gives the model a prompt and works until it stops calling the tool.
// `aside` is told to the model ahead of the prompt.
run_turn :: proc(s: ^Session, prompt, aside: string, observer: Observer, images: []Image = nil) -> (ending: Ending, problem: string) {
	m := Message{role = .User, text = strings.clone(prompt), aside = strings.clone(aside), images = images}
	if is_unruled(s) {
		m.instructions = s.instructions
	}
	if problem = add(s, m); problem != "" {
		return .Failed, problem
	}
	return continue_turn(s, observer)
}

// is_unruled says whether the next prompt is the first to run under this
// session's instructions: a new session's, or one's that another program began.
// Once an answer was given here they stay as they were, for what goes ahead of
// an answer is what its thinking is signed for.
@(private)
is_unruled :: proc(s: ^Session) -> bool {
	for m in s.messages {
		if m.instructions != "" || m.provider != "" {
			return false
		}
	}
	return true
}

// add writes a message to the journal, then to the history.
@(private)
add :: proc(s: ^Session, m: Message) -> (problem: string) {
	m := m
	if s.journal.wrote != nil {
		if m.seq, problem = s.journal.wrote(s.journal.data, m); problem != "" {
			return fmt.aprintf("the session cannot be saved, so the turn stops here: %s", problem)
		}
	} else {
		m.seq = len(s.messages) + 1
	}
	// They are the log's alone.
	delete(m.steps)
	m.steps = ""
	sync.guard(&s.lock)
	append(&s.messages, m)
	return ""
}

// Route is which model a turn is at: the chosen one, or an entry of the chain
// that stands behind it. It starts at the chosen one each turn.
@(private)
Route :: struct {
	// 0 is the chosen model, n the chain's n-th.
	at:       int,
	// An entry answers this one round, because the chosen model refused it.
	borrowed: bool,
	failures: [dynamic]string,
}

@(private)
candidate :: proc(s: ^Session, r: Route) -> ^home.Provider {
	return &s.provider if r.at == 0 else &s.failover.chain[r.at - 1]
}

// move_on goes to the next model of the chain, if this trouble is one to move
// for. An entry was moved to, so any trouble of its own moves on.
@(private)
move_on :: proc(s: ^Session, r: ^Route, trouble: home.Trouble, detail: string, observer: Observer) -> bool {
	p := candidate(s, r^)
	if len(r.failures) > 0 || r.at < len(s.failover.chain) {
		append(&r.failures, fmt.aprintf("%d. %s/%s · %s", len(r.failures) + 1, p.id, p.model, detail))
	}
	if r.at >= len(s.failover.chain) || (r.at == 0 && trouble not_in s.failover.on) {
		return false
	}
	r.borrowed |= r.at == 0 && trouble == .Refusal
	r.at += 1
	// One that is out is passed over, unless all behind it are too.
	for at := r.at; at <= len(s.failover.chain); at += 1 {
		if _, out := out_until(candidate(s, {at = at})^); !out {
			for r.at < at {
				passed := candidate(s, r^)
				append(&r.failures, fmt.aprintf("%d. %s/%s · its limit is reached", len(r.failures) + 1, passed.id, passed.model))
				r.at += 1
			}
			break
		}
	}
	next := candidate(s, r^)
	if observer.notice != nil {
		observer.notice(observer.data, fmt.tprintf("%s/%s: %s; going on with %s/%s", p.id, p.model, detail, next.id, next.model))
	}
	if observer.voided != nil {
		observer.voided(observer.data)
	}
	return true
}

@(private)
all_failed :: proc(r: Route, problem: string) -> string {
	if r.at == 0 {
		return problem
	}
	return fmt.aprintf("every model failed\n%s", strings.join(r.failures[:], "\n", context.temp_allocator))
}

// Whether a refusal may be about the images in the request: it is about what
// the request says, not about the key, the address or the account.
@(private)
may_be_images :: proc(s: ^Session, p: home.Provider, status: int) -> bool {
	if s.withheld != "" || p.images == .No || status < 400 || status >= 500 || retryable(status) {
		return false
	}
	switch status {
	case 401, 402, 403, 404:
		return false
	}
	for m, i in s.messages[last_prompt(s):] {
		if len(m.images) > 0 && carried(s, last_prompt(s) + i) {
			return true
		}
	}
	return false
}

// continue_turn works on from the history as it stands. Unless the journal
// fails, every call in the history has its result however this ends: a
// conversation with an unanswered call is refused by every provider.
continue_turn :: proc(s: ^Session, observer: Observer) -> (ending: Ending, problem: string) {
	system := system_prompt(s, observer)
	refusals := 0
	route := begin_route(s, observer)
	// How often this turn waited for a limit to end.
	waited := 0
	withhold(s, "")
	// The model was told that its window is nearly full, and has this round to
	// make room itself.
	warned := false
	rounds: Rounds
	// Answers in a row that reached the output limit.
	cuts := 0
	for {
		free_all(context.temp_allocator)
		if observer.barred != nil {
			if why := observer.barred(observer.data); why != "" {
				return .Failed, why
			}
		}
		take_tools(s)
		{
			sync.guard(&s.lock)
			s.system = system
		}
		if problem = take_edits(s, system, observer); problem != "" {
			return .Failed, problem
		}
		p := candidate(s, route)
		limit := EVICT_AT_ONCE if warned else EVICT_AT
		if occupied := occupancy(s, system); p.window > 0 && f64(occupied) > limit * f64(p.window) {
			if _, problem = evict_to(s, system, int(EVICT_TO * f64(p.window)), observer); problem != "" {
				return .Failed, problem
			}
		}
		answer: Attempt
		if p.dialect == .Acp {
			answer = by_agent(s, p^, observer)
			problem = answer.detail
		} else {
			request := window(s, p^)
			defer delete(request)
			waits := route.at < len(s.failover.chain) && (route.at > 0 || .Slow_Start in s.failover.on)
			answer, problem = ask(p^, system, request, s.cancel, observer, s.failover.first_token if waits else 0, offers(s), route.at < len(s.failover.chain) && .Rate_Limit in s.failover.on || s.waits && waited < MOST_WAITS)
		}
		if answer.outcome == .Cancelled {
			return .Cancelled, ""
		}
		if problem != "" && refusals < MAX_TOO_LONG && too_long(answer.status, answer.detail) {
			refusals += 1
			occupied := occupancy(s, system)
			p.window = min(p.window, occupied) if p.window > 0 else occupied
			if s.journal.too_long != nil && route.at == 0 {
				s.journal.too_long(s.journal.data, occupied)
			}
			moved, evict_problem := evict_to(s, system, int(EVICT_TO * f64(p.window)), observer)
			if evict_problem != "" {
				return .Failed, evict_problem
			}
			if moved {
				continue
			}
		}
		if problem != "" && may_be_images(s, p^, answer.status) && !too_long(answer.status, answer.detail) {
			withhold(s, answer.detail)
			if observer.notice != nil {
				observer.notice(observer.data, fmt.tprintf("%s; asking again without the images", answer.detail))
			}
			continue
		}
		if problem != "" {
			if move_on(s, &route, answer.trouble, answer.detail, observer) {
				continue
			}
			if until, near := earliest(s, route); near && s.waits && waited < MOST_WAITS && (route.at > 0 || answer.trouble == .Rate_Limit) {
				waited += 1
				if !wait_out(s, until, observer) {
					return .Cancelled, ""
				}
				if s.steered != nil && sync.atomic_load(s.steered) {
					return .Completed, ""
				}
				route = begin_route(s, observer)
				continue
			}
			return .Failed, all_failed(route, problem)
		}
		if answer.finish == .Refused && (route.at > 0 || len(s.failover.chain) > 0) {
			if move_on(s, &route, .Refusal, "the model refused this request", observer) {
				continue
			}
			if route.at > 0 {
				return .Failed, all_failed(route, "")
			}
		}
		if route.borrowed {
			route = {}
		}
		answer.message.usage = answer.usage
		answer.message.provider, answer.message.model = p.id, p.model
		cuts = cuts + 1 if answer.finish == .Length else 0
		goes_on := cuts > 0 && cuts <= MAX_ONWARD && p.dialect != .Acp
		steered := s.steered != nil && sync.atomic_load(s.steered)
		if goes_on && !steered && len(answer.message.calls) == 0 {
			answer.message.onward = GO_ON if strings.trim_space(answer.message.text) != "" else THINK_LESS
		}
		if problem = add(s, answer.message); problem != "" {
			return .Failed, problem
		}
		if answer.finish == .Refused {
			return .Failed, "the model refused this request"
		}
		if p.dialect == .Acp && http.is_stopped(s.cancel) {
			return .Cancelled, ""
		}
		if len(answer.message.calls) == 0 {
			switch {
			case answer.message.onward != "":
				tell_cut(observer)
				continue
			case cuts > 0 && !steered:
				return .Failed, CUT_THERE
			}
			return .Completed, ""
		}
		told := warned
		warned = false
		same := 0
		for call, i in answer.message.calls {
			last := i == len(answer.message.calls) - 1
			text: string
			images: []Image
			steps: string
			began := time.tick_now()
			switch {
			case http.is_stopped(s.cancel):
				text = "[not run: the operator stopped the turn]"
			case answer.finish == .Length && last:
				// Its arguments may be cut short and still parse.
				text = "ERROR: not run: your answer reached the output limit inside this call. Send it again, shorter."
			case:
				text = evaluated(s, call)
			}
			took := time.tick_since(began)
			if s.seat != nil {
				// The compiler's time is none that the call waited for anything.
				took -= organism.readied(s.seat)
				images = organism.looked(s.seat)
				steps = organism.stepped(s.seat)
			}
			round_call(&rounds, call, text, images, steps, took)
			if s.seat != nil {
				if ended := organism.finished(s.seat) if last else ""; ended != "" {
					text = fmt.aprintf("%s\n\n%s", text, ended)
					rounds.exempt = true
				}
				if last && !http.is_stopped(s.cancel) {
					if news := news(s, "round", observer); news != "" {
						text = fmt.aprintf("%s\n\n%s", text, news)
						rounds.exempt = true
					}
				}
			}
			result := Message{role = .Tool, call_id = call.id, text = text, images = images, steps = steps}
			result.text = organism.hidden(result.text)
			text = result.text
			tell_hidden(s, text, observer)
			if last {
				if same = round_over(&rounds); same == SAME_TOLD {
					result.text = fmt.aprintf("%s\n\n%s", text, SAME_TEXT)
				}
			}
			if last && p.window > 0 && !told {
				if occupied := occupancy(s, system) + weight(result); f64(occupied) > EVICT_AT * f64(p.window) {
					warned = true
					result.text = fmt.aprintf("%s\n\n[context: ~%d of %d tokens are in use. Take out what you no longer need: nc.window() lists it, nc.window_drop(first, last, note = \"what to remember\") drops it. If you do not, the oldest history leaves after your next round.]", result.text, occupied, p.window)
				}
			}
			if observer.result != nil {
				observer.result(observer.data, call, text)
			}
			if problem = add(s, result); problem != "" {
				return .Failed, problem
			}
		}
		if http.is_stopped(s.cancel) {
			return .Cancelled, ""
		}
		if s.steered != nil && sync.atomic_load(s.steered) {
			return .Completed, ""
		}
		if goes_on {
			tell_cut(observer)
		} else if cuts > 0 {
			return .Failed, CUT_THERE
		}
		if same >= SAME_ENDS {
			return .Failed, fmt.aprintf("stopped: the same call was made %d times with the same result", same)
		}
	}
}

@(private)
tell_cut :: proc(observer: Observer) {
	if observer.notice != nil {
		observer.notice(observer.data, "cut at the output limit; going on")
	}
}

// tell_hidden says once in a session that the model was not given a secret.
@(private)
tell_hidden :: proc(s: ^Session, result: string, observer: Observer) {
	if s.told_hidden || observer.notice == nil {
		return
	}
	names := organism.marks_in(result)
	if len(names) == 0 {
		return
	}
	s.told_hidden = true
	// The session may have been told before nodecode was started anew.
	for m in s.messages {
		if m.role == .Tool && strings.contains(m.text, "[secret") {
			return
		}
	}
	more := fmt.tprintf(" and %d more", len(names) - 3) if len(names) > 3 else ""
	observer.notice(observer.data, fmt.tprintf("%s hidden from the model (%s%s)", "a secret was" if len(names) == 1 else "secrets were", strings.join(names[:min(len(names), 3)], ", ", context.temp_allocator), more))
}

// withhold keeps the running turn's images out of its requests, for that reason.
@(private)
withhold :: proc(s: ^Session, why: string) {
	sync.guard(&s.lock)
	s.withheld = why
	if why != "" {
		s.floor_seq = s.messages[len(s.messages) - 1].seq
	}
}

// offers is every tool a request names.
@(private)
offers :: proc(s: ^Session) -> []organism.Tool {
	tools := make([dynamic]organism.Tool, context.temp_allocator)
	append(&tools, EVAL)
	append(&tools, ..s.tools)
	return tools[:]
}

@(private)
evaluated :: proc(s: ^Session, call: Tool_Call) -> string {
	if s.deadline != {} && time.tick_diff(time.tick_now(), s.deadline) <= 0 {
		return "ERROR, not run: the time this turn was given is over. Answer now, with what you have."
	}
	if s.seat != nil {
		if why := organism.refused(s.seat, call.name, call.arguments); why != "" {
			return fmt.aprintf("ERROR, %s", why)
		}
	}
	if call.name != "eval" {
		if s.seat != nil {
			if text, known := organism.use(s.seat, call.name, call.arguments); known {
				return text
			}
		}
		return fmt.aprintf("ERROR: there is no tool named %q. nc.sh, nc.edit and the rest are procedures inside eval.", call.name)
	}
	arguments, ok := wire.parse(call.arguments)
	if !ok {
		return "ERROR: the arguments are not JSON"
	}
	return s.evaluate(s.seat, {
		define = wire.str(arguments, "define"),
		run = wire.str(arguments, "run"),
		strings = wire.at(arguments, "strings"),
		yield_ms = wire.integer(arguments, "yield_time_ms"),
	})
}

// news is what the cells tell the session now.
news :: proc(s: ^Session, at: string, observer: Observer) -> string {
	text, warnings := organism.news(s.seat, at)
	if observer.notice != nil {
		for warning in warnings {
			observer.notice(observer.data, warning)
		}
	}
	return text
}

// take_tools has the next request offer the tools of the cells that are on now.
@(private)
take_tools :: proc(s: ^Session) {
	if s.seat == nil {
		return
	}
	if gone := organism.gone_count(s.seat.organism); s.tools_at != gone || !s.has_tools {
		tools := organism.tools(s.seat.organism)
		sync.guard(&s.lock)
		s.tools, s.tools_at, s.has_tools = tools, gone, true
	}
}

@(private)
system_prompt :: proc(s: ^Session, observer: Observer) -> string {
	if s.seat == nil {
		return fmt.aprintf("%s\n\nThe session's folder is %s.", SYSTEM_PROMPT, s.folder)
	}
	if gone := organism.gone_count(s.seat.organism); !s.has_index || s.index_at != gone || s.index_floor != s.floor {
		s.index, s.index_at, s.index_floor, s.has_index = organism.index(s.seat), gone, s.floor, true
	}
	text := fmt.aprintf("%s\n\nThe session's folder is %s.%s%s", SYSTEM_PROMPT, s.folder, "\n\n" if s.index != "" else "", s.index)
	hooked, warnings := organism.hooked(s.seat, text)
	if observer.notice != nil {
		for warning in warnings {
			observer.notice(observer.data, warning)
		}
	}
	return hooked
}
