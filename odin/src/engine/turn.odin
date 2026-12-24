package engine

import "../home"
import "../http"
import "../organism"
import "../wire"
import "core:fmt"
import "core:strings"

Session :: struct {
	provider:     home.Provider,
	body:         ^organism.Organism,
	folder:       string,
	// AGENTS.md text, sent ahead of the first prompt.
	instructions: string,
	messages:     [dynamic]Message,
	usage:        Usage,
	// organism.eval, but for a test of the turn alone.
	evaluate:     proc(body: ^organism.Organism, input: organism.Input) -> string,
}

Ending :: enum {
	Completed,
	Failed,
	Cancelled,
}

// run_turn gives the model a prompt and works until it stops calling the tool.
// However it ends, every call in the history has its result, since a
// conversation with an unanswered call is refused by every provider.
run_turn :: proc(s: ^Session, prompt: string, observer: Observer) -> (ending: Ending, problem: string) {
	system := system_prompt(s, observer)
	first := len(s.messages) == 0 && s.instructions != ""
	append(&s.messages, Message{role = .User, text = fmt.aprintf("%s\n%s", s.instructions, prompt) if first else strings.clone(prompt)})
	for {
		free_all(context.temp_allocator)
		answer: Attempt
		answer, problem = ask(s.provider, system, s.messages[:], observer)
		s.usage.input += answer.usage.input
		s.usage.output += answer.usage.output
		s.usage.cache_read += answer.usage.cache_read
		s.usage.cache_write += answer.usage.cache_write
		if answer.outcome == .Cancelled {
			return .Cancelled, ""
		}
		if problem != "" {
			return .Failed, problem
		}
		append(&s.messages, answer.message)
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
			case http.is_aborted():
				text = "[not run: the operator stopped the turn]"
			case answer.finish == .Length && i == len(answer.message.calls) - 1:
				// Its arguments may be cut short and still parse.
				text = "ERROR: not run: your answer reached the output limit inside this call. Send it again, shorter."
			case:
				text = evaluated(s, call)
			}
			if observer.result != nil {
				observer.result(observer.data, call, text)
			}
			append(&s.messages, Message{role = .Tool, call_id = call.id, text = text})
		}
		if http.is_aborted() {
			return .Cancelled, ""
		}
		if s.body != nil {
			if ended := organism.finished(s.body); ended != "" {
				last := &s.messages[len(s.messages) - 1]
				last.text = fmt.aprintf("%s\n\n%s", last.text, ended)
			}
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
	return s.evaluate(s.body, {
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
	if s.body == nil {
		return strings.to_string(b)
	}
	if kept := organism.definitions(s.body); len(kept) > 0 {
		strings.write_string(&b, "\nYou have kept these definitions, callable by name:")
		for d in kept {
			fmt.sbprintf(&b, "\n%s", signature(d.text))
		}
	}
	text := strings.to_string(b)
	if organism.defines(s.body, organism.HOOK_PROMPT) {
		changed, ok := organism.call(s.body, organism.HOOK_PROMPT, text)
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
