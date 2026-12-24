// engine runs a conversation: it shapes requests for a provider's dialect,
// reads the answer as it streams, evaluates what the model calls and goes
// again until the model has nothing more to call.
package engine

import "core:strings"

Role :: enum {
	User,
	Assistant,
	Tool,
}

Thinking :: struct {
	text, signature: string,
	// Ciphertext the API sent instead of text. It goes back as it came.
	redacted: string,
}

Tool_Call :: struct {
	id, name:  string,
	// JSON, exactly as streamed.
	arguments: string,
}

Message :: struct {
	role:     Role,
	text:     string,
	thinking: [dynamic]Thinking,
	calls:    [dynamic]Tool_Call,
	// Tool: which call this answers.
	call_id:  string,
	// Assistant: the prefix its thinking is bound to (see thinking_prefix).
	prefix:   string,
	// Assistant: what the provider counted for the request it answers.
	usage:    Usage,
	// User: what goes ahead of the prompt. instructions is on a session's first
	// one only, and stays in the window when that prompt has left it.
	instructions, aside: string,
	// Where the log keeps it. Grows along the history.
	seq:      int,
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
	// What the answer said so far does not count: it is asked again whole.
	voided: proc(data: rawptr),
}

// Journal makes a conversation durable as it happens. A turn stops at the
// first thing that cannot be written, so nothing runs that was not recorded.
Journal :: struct {
	data:     rawptr,
	wrote:    proc(data: rawptr, m: Message) -> (seq: int, problem: string),
	// Everything up to `through` has left the window.
	evicted:  proc(data: rawptr, through: int) -> (seq: int, problem: string),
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
	observer: Observer,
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
	append(&a.blocks, Block{index = index, kind = kind})
	return &a.blocks[len(a.blocks) - 1]
}

@(private)
show :: proc(a: ^Assembly, kind: Part_Kind, text: string) {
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
			append(&m.thinking, Thinking{strings.clone(strings.to_string(block.text)), strings.clone(strings.to_string(block.signature)), block.redacted})
		case .Call:
			append(&m.calls, Tool_Call{block.id, block.name, strings.clone(strings.to_string(block.text))})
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
	strings.builder_destroy(&a.text)
}
