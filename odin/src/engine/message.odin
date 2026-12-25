// engine runs a conversation: it shapes requests for a provider's dialect,
// reads the answer as it streams, evaluates what the model calls and goes
// again until the model has nothing more to call.
package engine

import "core:strings"
import "core:time"

Role :: enum {
	User,
	Assistant,
	Tool,
}

Thinking :: struct {
	// signature is what lets the API take its own thinking back. On
	// openai-responses it is the thinking itself, encrypted, and id names it.
	text, signature: string,
	id:       string,
	// Ciphertext the API sent instead of text. It goes back as it came.
	redacted: string,
}

Tool_Call :: struct {
	id, name:  string,
	// JSON, exactly as streamed.
	arguments: string,
	// Google's, which wants it back with the call.
	signature: string,
}

// What is left of a message that was taken out of the window.
Kept :: enum {
	Whole,
	// A result whose call stays: a line says it was here.
	Blank,
	Gone,
}

Message :: struct {
	role:     Role,
	text:     string,
	thinking: [dynamic]Thinking,
	calls:    [dynamic]Tool_Call,
	// Tool: which call this answers.
	call_id:  string,
	// User and Tool: shown while the turn runs.
	images:   []Image,
	// Tool: what the call did, as a JSON list for the log. See organism.stepped.
	steps:    string,
	kept:     Kept,
	// Blank: the person took it out, to make room.
	roomed:   bool,
	// What stands for the dropped messages that were ahead of this one.
	ahead:    string,
	// Assistant: it ended at the output limit, and what it was told then. That is
	// the harness's, no prompt of a person's, and goes behind it in each request.
	onward:   string,
	// Assistant: who answered.
	provider, model: string,
	// Assistant: what its thinking is bound to (see thinking_prefix).
	prefix:   string,
	// Assistant: what the provider counted for the request it answers.
	usage:    Usage,
	// Assistant: how long its first word took; 0 when nothing says.
	first:    time.Duration,
	// User: what goes ahead of the prompt. instructions is on the first one that
	// was given here only, and stays in the window when that prompt has left it.
	instructions, aside: string,
	// Where the log keeps it. Grows along the history.
	seq:      int,
}

// answer_of is what a turn's answer says so far: a message, behind the ones that
// ended at the output limit just before it.
answer_of :: proc(messages: []Message) -> string {
	first := len(messages) - 1
	for first > 0 && messages[first - 1].onward != "" {
		first -= 1
	}
	parts := make([dynamic]string, context.temp_allocator)
	for m in messages[max(first, 0):] {
		append(&parts, m.text)
	}
	return strings.concatenate(parts[:])
}

Usage :: struct {
	input, output, cache_read, cache_write: int,
}

Finish :: enum {
	// The stream ended without the dialect's own ending.
	None,
	Stop,
	Tool_Calls,
	Length,
	Refused,
	Other,
}

// Part is one thing a stream just said, for whoever is showing it.
Part_Kind :: enum {
	Text,
	Thinking,
	Call,
}

Observer :: struct {
	data:   rawptr,
	part:   proc(data: rawptr, kind: Part_Kind, text: string),
	result: proc(data: rawptr, call: Tool_Call, text: string),
	notice: proc(data: rawptr, text: string),
	// Asked ahead of each request: why it may not be made, or nothing.
	barred: proc(data: rawptr) -> string,
	// A request that failed is made again after a while.
	retry:  proc(data: rawptr, r: Retry),
	// What the answer said so far does not count: it is asked again whole.
	voided: proc(data: rawptr),
	// The turn waits until then for a limit to end; zero is that it does no more.
	waiting: proc(data: rawptr, until: time.Time),
}

// Retry is a try to come: the count-th of so many, and why it is needed.
Retry :: struct {
	why:       string,
	wait:      time.Duration,
	count, of: int,
}

// Journal makes a conversation durable as it happens. A turn stops at the
// first thing that cannot be written, so nothing runs that was not recorded.
Journal :: struct {
	data:     rawptr,
	wrote:    proc(data: rawptr, m: Message) -> (seq: int, problem: string),
	// Everything up to `through` has left the window.
	evicted:  proc(data: rawptr, through: int) -> (seq: int, problem: string),
	// The model took messages out of its window.
	edited:   proc(data: rawptr, edit: Edit) -> (seq: int, problem: string),
	// The provider refused a request of about this many tokens as too long.
	too_long: proc(data: rawptr, tokens: int),
}

// Assembly is an answer being put together from its stream.
Assembly :: struct {
	text:     strings.Builder,
	blocks:   [dynamic]Block,
	usage:    Usage,
	finish:   Finish,
	// The dialect's ending arrived, so nothing is missing.
	complete: bool,
	// An error the provider sent inside a 200 answer. status is 0 when it named none.
	error:    string,
	status:   int,
	// When a limit it speaks of ends.
	until:    time.Time,
	// openai-responses: the answer's name there.
	id:       string,
	observer: Observer,
	guard:    Guard,
	// How it went in circles; the stream is not read on.
	looped:   string,
}

@(private)
Block :: struct {
	index:     int,
	kind:      Part_Kind,
	id, name:  string,
	text:      strings.Builder,
	signature: strings.Builder,
	redacted:  string,
}

@(private)
block_at :: proc(a: ^Assembly, index: int, kind: Part_Kind) -> ^Block {
	for &block in a.blocks {
		if block.index == index && block.kind == kind {
			return &block
		}
	}
	a.guard.calling |= kind == .Call
	append(&a.blocks, Block{index = index, kind = kind})
	return &a.blocks[len(a.blocks) - 1]
}

@(private)
show :: proc(a: ^Assembly, kind: Part_Kind, text: string) {
	if a.looped == "" {
		a.looped = watch(&a.guard, kind, text)
	}
	if a.observer.part != nil && text != "" {
		a.observer.part(a.observer.data, kind, text)
	}
}

@(private)
message_of :: proc(a: ^Assembly) -> (m: Message) {
	m.role = .Assistant
	m.text = strings.clone(strings.to_string(a.text))
	for &block in a.blocks {
		switch block.kind {
		case .Thinking:
			append(&m.thinking, Thinking{text = strings.clone(strings.to_string(block.text)), signature = strings.clone(strings.to_string(block.signature)), id = block.id, redacted = block.redacted})
		case .Call:
			append(&m.calls, Tool_Call{block.id, block.name, strings.clone(strings.to_string(block.text)), strings.clone(strings.to_string(block.signature))})
		case .Text:
		}
	}
	return
}

@(private)
assembly_destroy :: proc(a: ^Assembly) {
	for &block in a.blocks {
		strings.builder_destroy(&block.text)
		strings.builder_destroy(&block.signature)
	}
	delete(a.blocks)
	guard_destroy(&a.guard)
	strings.builder_destroy(&a.text)
}

@(private)
thought_of :: proc(m: Message) -> string {
	b := strings.builder_make(context.temp_allocator)
	for t in m.thinking {
		strings.write_string(&b, t.text)
	}
	return strings.to_string(b)
}
