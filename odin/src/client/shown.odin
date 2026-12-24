package client

import "core:strings"

// Shown is what a client was already sent of the answer under way, so that the
// whole one, or a stream begun again, adds only the rest.
Shown :: struct {
	sent, said: strings.Builder,
}

// unsent is what `text`, streamed next, adds to what was sent.
unsent :: proc(s: ^Shown, text: string) -> string {
	strings.write_string(&s.said, text)
	return rest_of(s, strings.to_string(s.said))
}

// unsent_of is what a whole answer adds. The next one starts anew.
unsent_of :: proc(s: ^Shown, whole: string) -> string {
	rest := strings.clone(rest_of(s, whole), context.temp_allocator)
	reset(s)
	return rest
}

reset :: proc(s: ^Shown) {
	strings.builder_reset(&s.sent)
	strings.builder_reset(&s.said)
}

@(private)
rest_of :: proc(s: ^Shown, said: string) -> string {
	sent := strings.to_string(s.sent)
	if strings.has_prefix(sent, said) {
		// Still inside what a stream before said.
		return ""
	}
	if !strings.has_prefix(said, sent) {
		// The model says something else this time, and it is sent from the start.
		strings.builder_reset(&s.sent)
		sent = ""
	}
	rest := strings.clone(said[len(sent):], context.temp_allocator)
	strings.write_string(&s.sent, rest)
	return rest
}

// voided is told that the stream under way counts for nothing, and begins again.
voided :: proc(s: ^Shown) {
	strings.builder_reset(&s.said)
}
