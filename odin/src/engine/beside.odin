package engine

import "../home"
import "../http"
import "../organism"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"

// A question beside the conversation is asked with what the conversation's next
// request would carry, tools and all, so that the provider reads it from its
// cache. Nothing of it comes into the conversation.

@(private)
BESIDE_INSTRUCTION :: "The person asks this beside the conversation, which goes on without it: neither the question nor your answer will be part of it, and the work under way is not yours to take up here. Answer briefly, from what you already know. Call no tool, for none will be carried out. If you do not know, say so.\n\n"

// Beside is such a request. It shares nothing that the conversation may free.
Beside :: struct {
	provider: home.Provider,
	system:   string,
	tools:    []organism.Tool,
	messages: []Message,
}

// ready has a session at rest know what its next request goes with. A turn does
// it itself. The caller sees to it that none runs.
ready :: proc(s: ^Session) {
	system := system_prompt(s, {})
	take_tools(s)
	sync.guard(&s.lock)
	s.system = system
}

// is_ready says whether it knows that.
is_ready :: proc(s: ^Session) -> bool {
	sync.guard(&s.lock)
	return s.system != ""
}

// beside makes the request for a question, in the temp allocator. false while
// the session has not readied one of its own.
beside :: proc(s: ^Session, question: string) -> (b: Beside, ok: bool) {
	context.allocator = context.temp_allocator
	sync.guard(&s.lock)
	if s.system == "" {
		return
	}
	b.provider, b.system, b.tools = s.provider, strings.clone(s.system), offers(s)
	messages := make([dynamic]Message)
	for m in settled(window(s, s.provider)) {
		append(&messages, copied(m))
	}
	// Ahead of a first prompt nobody has said yet what the session runs under.
	rules := s.instructions if len(messages) == 0 else ""
	append(&messages, Message{role = .User, text = joined({rules, strings.concatenate({BESIDE_INSTRUCTION, question})})})
	b.messages = messages[:]
	return b, true
}

// ask_beside asks it. Somebody waits: it is asked again once.
ask_beside :: proc(b: Beside, cancel: ^http.Cancel) -> (text: string, usage: Usage, problem: string) {
	p := b.provider
	p.request_retries, p.stream_retries = min(p.request_retries, 1), min(p.stream_retries, 1)
	answer: Attempt
	answer, problem = ask(p, b.system, b.messages, cancel, {}, 0, b.tools)
	text, usage = strings.trim_space(answer.message.text), answer.usage
	switch {
	case problem != "":
	case answer.outcome != .Answered:
		problem = "it was stopped"
	case answer.finish == .Refused:
		problem = "the model refused this request"
	case text == "" && len(answer.message.calls) > 0:
		problem = "the model gave no answer: it called a tool, and none is carried out beside the conversation"
	case answer.finish == .Length:
		text = fmt.tprintf("%s\n\n[the answer reached the output limit and was cut there]", text)
	}
	return
}

// settled is the messages ahead of a round whose results are not all there:
// every provider refuses a call without one.
@(private)
settled :: proc(messages: []Message) -> []Message {
	#reverse for m, i in messages {
		if m.role != .Tool {
			return messages[:i] if len(messages) - 1 - i < len(m.calls) else messages
		}
	}
	return messages
}

@(private)
copied :: proc(m: Message) -> Message {
	m := m
	m.text, m.call_id, m.prefix = strings.clone(m.text), strings.clone(m.call_id), strings.clone(m.prefix)
	m.thinking, m.calls = slice.clone_to_dynamic(m.thinking[:]), slice.clone_to_dynamic(m.calls[:])
	for &t in m.thinking {
		t = {strings.clone(t.text), strings.clone(t.signature), strings.clone(t.id), strings.clone(t.redacted)}
	}
	for &c in m.calls {
		c = {strings.clone(c.id), strings.clone(c.name), strings.clone(c.arguments), strings.clone(c.signature)}
	}
	m.images = slice.clone(m.images)
	for &image in m.images {
		image = {strings.clone(image.file), strings.clone(image.media)}
	}
	return m
}
