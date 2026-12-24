package engine

import "../home"
import "../http"
import "../organism"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:sync"

Session :: struct {
	provider:     home.Provider,
	seat:         ^organism.Seat,
	folder:       string,
	// AGENTS.md text, sent ahead of the first prompt.
	instructions: string,
	// The whole history. What a request carries of it is window's to say.
	messages:     [dynamic]Message,
	// Messages up to floor are evicted; floor_seq is where the log says so.
	floor, floor_seq: int,
	journal:      Journal,
	usage:        Usage,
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

// run_turn gives the model a prompt and works until it stops calling the tool.
// `aside` is told to the model ahead of the prompt.
run_turn :: proc(s: ^Session, prompt, aside: string, observer: Observer) -> (ending: Ending, problem: string) {
	m := Message{role = .User, text = strings.clone(prompt), aside = strings.clone(aside)}
	if len(s.messages) == 0 {
		m.instructions = s.instructions
	}
	if problem = add(s, m); problem != "" {
		return .Failed, problem
	}
	return continue_turn(s, observer)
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
	append(&s.messages, m)
	return ""
}

// continue_turn works on from the history as it stands. Unless the journal
// fails, every call in the history has its result however this ends: a
// conversation with an unanswered call is refused by every provider.
continue_turn :: proc(s: ^Session, observer: Observer) -> (ending: Ending, problem: string) {
	system := system_prompt(s, observer)
	refusals := 0
	for {
		free_all(context.temp_allocator)
		if occupied := occupancy(s, system); s.provider.window > 0 && f64(occupied) > EVICT_AT * f64(s.provider.window) {
			if _, problem = evict_to(s, system, int(EVICT_TO * f64(s.provider.window)), observer); problem != "" {
				return .Failed, problem
			}
		}
		answer: Attempt
		{
			request := window(s)
			defer delete(request)
			answer, problem = ask(s.provider, system, request, s.cancel, observer)
		}
		s.usage.input += answer.usage.input
		s.usage.output += answer.usage.output
		s.usage.cache_read += answer.usage.cache_read
		s.usage.cache_write += answer.usage.cache_write
		if answer.outcome == .Cancelled {
			return .Cancelled, ""
		}
		if problem != "" && refusals < MAX_TOO_LONG && too_long(answer.status, answer.detail) {
			refusals += 1
			occupied := occupancy(s, system)
			s.provider.window = min(s.provider.window, occupied) if s.provider.window > 0 else occupied
			if s.journal.too_long != nil {
				s.journal.too_long(s.journal.data, occupied)
			}
			moved, evict_problem := evict_to(s, system, int(EVICT_TO * f64(s.provider.window)), observer)
			if evict_problem != "" {
				return .Failed, evict_problem
			}
			if moved {
				continue
			}
		}
		if problem != "" {
			return .Failed, problem
		}
		answer.message.usage = answer.usage
		if problem = add(s, answer.message); problem != "" {
			return .Failed, problem
		}
		if answer.finish == .Refused {
			return .Failed, "the model refused this request"
		}
		if len(answer.message.calls) == 0 {
			if answer.finish == .Length {
				return .Failed, "the answer reached the output limit and was cut there"
			}
			return .Completed, ""
		}
		for call, i in answer.message.calls {
			text: string
			switch {
			case http.is_stopped(s.cancel):
				text = "[not run: the operator stopped the turn]"
			case answer.finish == .Length && i == len(answer.message.calls) - 1:
				// Its arguments may be cut short and still parse.
				text = "ERROR: not run: your answer reached the output limit inside this call. Send it again, shorter."
			case:
				text = evaluated(s, call)
			}
			if s.seat != nil && i == len(answer.message.calls) - 1 {
				if ended := organism.finished(s.seat); ended != "" {
					text = fmt.aprintf("%s\n\n%s", text, ended)
				}
			}
			if observer.result != nil {
				observer.result(observer.data, call, text)
			}
			if problem = add(s, {role = .Tool, call_id = call.id, text = text}); problem != "" {
				return .Failed, problem
			}
		}
		if http.is_stopped(s.cancel) {
			return .Cancelled, ""
		}
		if s.steered != nil && sync.atomic_load(s.steered) {
			return .Completed, ""
		}
	}
}

@(private)
evaluated :: proc(s: ^Session, call: Tool_Call) -> string {
	if call.name != "eval" {
		return fmt.aprintf("ERROR: there is no tool named %q. The one tool is eval; nc.sh, nc.edit and the rest are procedures inside it.", call.name)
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

@(private)
system_prompt :: proc(s: ^Session, observer: Observer) -> string {
	b := strings.builder_make()
	strings.write_string(&b, SYSTEM_PROMPT)
	fmt.sbprintf(&b, "\n\nThe session's folder is %s.", s.folder)
	if s.seat == nil {
		return strings.to_string(b)
	}
	if kept := organism.definitions(s.seat.organism); len(kept) > 0 {
		strings.write_string(&b, "\nYou have kept these definitions, callable by name:")
		for d in kept {
			fmt.sbprintf(&b, "\n%s", signature(d.text))
		}
	}
	text := strings.to_string(b)
	if organism.defines(s.seat.organism, organism.HOOK_PROMPT) {
		changed, ok := organism.call(s.seat, organism.HOOK_PROMPT, text)
		if ok && strings.trim_space(changed) != "" {
			return changed
		}
		// The shipped prompt stands: a broken hook must not leave the model without one.
		if observer.notice != nil {
			observer.notice(observer.data, fmt.tprintf("the kept hook_prompt is passed over: %s", changed if !ok else "it returned nothing"))
		}
	}
	return text
}

// signature is a kept file's declaration line, without the imports above it
// and the body after it.
signature :: proc(source: string) -> string {
	rest := source
	for line in strings.split_lines_iterator(&rest) {
		trimmed := strings.trim_space(line)
		if trimmed == "" || strings.has_prefix(trimmed, "package ") || strings.has_prefix(trimmed, "//") || strings.has_prefix(trimmed, "@") {
			continue
		}
		if strings.contains(line, "::") || strings.contains(line, ":=") || strings.contains(line, ":") {
			body := strings.index(line, " {")
			text := line[:body] if body > 0 else line
			return text[:min(len(text), 200)]
		}
	}
	return ""
}
