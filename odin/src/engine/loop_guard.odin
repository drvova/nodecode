package engine

import "../home"
import "core:fmt"
import "core:hash"
import "core:strings"
import "core:time"
import "core:unicode/utf8"

// A model that goes in circles writes until its output limit. The guard reads
// a stream as it comes and says when it has: one passage back to back or, for
// families known to do it, paragraphs that only reword each other.
//
// Ported from oh-my-pi's thinking-loop.ts (18.14.2), by way of
// src/engine/loop-guard.lisp. MIT License.
// Copyright (c) 2025 Mario Zechner
// Copyright (c) 2025-2026 Can Boluk
// Copyright (c) 2026 Stencil Labs, Inc.

@(private)
TAIL_BYTES :: 4096
@(private)
MAX_UNIT :: 1024
// The tail is looked over again each time this much has come.
@(private)
STRIDE :: 128
@(private)
MIN_LOOP :: 180
@(private)
PARAGRAPH_BYTES :: 700
@(private)
MIN_PARAGRAPH :: 60
@(private)
CLUSTER_WINDOW :: 16
@(private)
CLUSTER_SIZE :: 4
@(private)
RECENT :: 8
@(private)
STALL_RUN :: 8

@(private)
Detector :: struct {
	tail:      [dynamic]byte,
	fresh:     int,
	// The paragraph being written, and whether it is inside a code fence.
	paragraph: strings.Builder,
	fenced:    bool,
	judged:    [dynamic]Judged,
	count:     int,
	stall:     int,
	anchors:   map[string]bool,
}

@(private)
Judged :: struct {
	trigrams, words: map[string]bool,
}

@(private)
Guard :: struct {
	level:     home.Watch,
	reasoning: Detector,
	text:      Detector,
	answering: bool,
	calling:   bool,
}

// watch reads what a stream just said, and answers how it loops, or "".
@(private)
watch :: proc(g: ^Guard, kind: Part_Kind, text: string) -> string {
	if g.level == .Off {
		return ""
	}
	#partial switch kind {
	case .Thinking:
		if !g.answering {
			return looped(detect(&g.reasoning, text, g.level == .Semantic), "reasoning")
		}
	case .Text:
		if !g.answering && strings.trim_space(text) != "" {
			g.answering = true
		}
		// What follows a call's opening is its arguments.
		if !g.calling {
			return looped(detect(&g.text, text, g.level == .Semantic), "answer")
		}
	}
	return ""
}

// watch_end judges the paragraphs that the end of the stream closed.
@(private)
watch_end :: proc(g: ^Guard) -> string {
	if g.level != .Semantic {
		return ""
	}
	if why := looped(judge(&g.reasoning), "reasoning"); why != "" {
		return why
	}
	return looped(judge(&g.text), "answer")
}

@(private)
looped :: proc(how, what: string) -> string {
	return fmt.aprintf("the model looped: its %s %s", what, how) if how != "" else ""
}

@(private)
guard_destroy :: proc(g: ^Guard) {
	for d in ([]^Detector{&g.reasoning, &g.text}) {
		delete(d.tail)
		strings.builder_destroy(&d.paragraph)
		for j in d.judged {
			forget(j)
		}
		delete(d.judged)
		for anchor in d.anchors {
			delete(anchor)
		}
		delete(d.anchors)
	}
}

@(private)
forget :: proc(j: Judged) {
	for set in ([]map[string]bool{j.trigrams, j.words}) {
		for key in set {
			delete(key)
		}
		delete(set)
	}
}

@(private)
detect :: proc(d: ^Detector, text: string, semantic: bool) -> string {
	append(&d.tail, text)
	if over := len(d.tail) - TAIL_BYTES; over > 0 {
		remove_range(&d.tail, 0, over)
	}
	d.fresh += len(text)
	if d.fresh >= STRIDE {
		d.fresh = 0
		if unit, times := cycle(d.tail[:]); times > 0 {
			return fmt.tprintf("repeated one %d-character passage %d times back to back", unit, times)
		}
	}
	if !semantic {
		return ""
	}
	rest := text
	for rest != "" {
		line := strings.index_byte(rest, '\n')
		piece := rest if line < 0 else rest[:line + 1]
		strings.write_string(&d.paragraph, piece)
		rest = rest[len(piece):]
		whole := strings.to_string(d.paragraph)
		// Blank lines end a paragraph, and so does its length.
		if len(whole) >= PARAGRAPH_BYTES || (line >= 0 && ends_blank(whole)) {
			if how := judge(d); how != "" {
				return how
			}
		}
	}
	return ""
}

@(private)
ends_blank :: proc(text: string) -> bool {
	body := text[:len(text) - 1]
	before := strings.last_index_byte(body, '\n')
	return strings.trim_space(body[before + 1:]) == "" && strings.trim_space(body) != ""
}

// cycle finds the shortest unit the end of a text repeats, and how many times.
// The Z-array of the reversed text says, for each length, how far the text
// before the last `length` bytes agrees with its end.
@(private)
cycle :: proc(tail: []byte) -> (unit, times: int) {
	n := len(tail)
	if n < MIN_LOOP {
		return
	}
	z: [TAIL_BYTES]int
	at :: proc(tail: []byte, i: int) -> byte {
		return tail[len(tail) - 1 - i]
	}
	left, right := 0, 0
	for i in 1 ..< n {
		if i < right {
			z[i] = min(right - i, z[i - left])
		}
		for i + z[i] < n && at(tail, z[i]) == at(tail, i + z[i]) {
			z[i] += 1
		}
		if i + z[i] > right {
			left, right = i, i + z[i]
		}
	}
	for length in 2 ..= min(MAX_UNIT, n / 3) {
		repeats := 1 + z[length] / length
		if repeats < (4 if length <= 60 else 3) {
			continue
		}
		passage := string(tail[n - length:])
		if strings.trim_space(strings.trim(passage, "0123456789 \t\r\n")) == "" {
			// A column of numbers, or space.
			continue
		}
		// A short phrase over and over is a loop at once; a rule of dashes, a
		// table or repeated lines of code only once there is a lot of it.
		needed := MAX_UNIT
		if length <= 60 && !strings.contains(passage, "\n") && has_letter(passage) {
			needed = MIN_LOOP
		}
		if length * repeats >= needed {
			return utf8.rune_count_in_string(passage), repeats
		}
	}
	return
}

@(private)
has_letter :: proc(text: string) -> bool {
	for r in text {
		if (r >= 'a' && r <= 'z') || (r >= 'A' && r <= 'Z') || r > 0xbf {
			return true
		}
	}
	return false
}

// judge closes the paragraph being written and holds it against the last ones.
@(private)
judge :: proc(d: ^Detector) -> string {
	text := strings.clone(strings.to_string(d.paragraph), context.temp_allocator)
	strings.builder_reset(&d.paragraph)
	prose := prose_of(d, text)
	words := words_of(prose)
	if len(strings.join(words, " ", context.temp_allocator)) < MIN_PARAGRAPH {
		return ""
	}
	this: Judged
	for word, i in words {
		put(&this.words, word)
		if i + 2 < len(words) {
			put(&this.trigrams, strings.join(words[i:i + 3], " ", context.temp_allocator))
		}
	}
	alike := 1
	for before in d.judged {
		if similar(before.trigrams, this.trigrams) {
			alike += 1
		}
	}
	unseen := 0
	next: for word in this.words {
		for before in d.judged[max(0, len(d.judged) - RECENT):] {
			if word in before.words {
				continue next
			}
		}
		unseen += 1
	}
	// A name it had not used is progress, however alike the rest is.
	news := new_anchors(d, prose)
	d.count += 1
	d.stall = d.stall + 1 if unseen * 5 <= len(this.words) && !news && d.count > 1 else 0
	append(&d.judged, this)
	if len(d.judged) >= CLUSTER_WINDOW {
		forget(d.judged[0])
		ordered_remove(&d.judged, 0)
	}
	if d.count < RECENT {
		return ""
	}
	if alike >= CLUSTER_SIZE {
		return fmt.tprintf("wrote %d near-identical paragraphs within its last %d", alike, CLUSTER_WINDOW)
	}
	if d.stall >= STALL_RUN {
		return fmt.tprintf("wrote %d paragraphs in a row that only reshuffle its recent wording", d.stall)
	}
	return ""
}

@(private)
put :: proc(set: ^map[string]bool, key: string) {
	if key not_in set {
		set[strings.clone(key)] = true
	}
}

// similar: at least four fifths of the trigrams of the two are in both.
@(private)
similar :: proc(a, b: map[string]bool) -> bool {
	shared := 0
	for key in b {
		if key in a {
			shared += 1
		}
	}
	all := len(a) + len(b) - shared
	return all > 0 && shared * 5 >= all * 4
}

// prose_of leaves out code, headings and titles: they repeat for good reasons.
@(private)
prose_of :: proc(d: ^Detector, text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	rest := text
	for line in strings.split_lines_iterator(&rest) {
		trimmed := strings.trim_space(line)
		if strings.has_prefix(trimmed, "```") {
			d.fenced = !d.fenced
			continue
		}
		if d.fenced || trimmed == "" {
			continue
		}
		listed := strings.has_prefix(trimmed, "- ") || strings.has_prefix(trimmed, "* ") || strings.has_prefix(trimmed, "+ ") || (trimmed[0] >= '0' && trimmed[0] <= '9')
		if (strings.has_prefix(line, "  ") || strings.has_prefix(line, "\t")) && !listed {
			continue
		}
		if strings.contains_rune("{}[](;,>", rune(trimmed[len(trimmed) - 1])) {
			continue
		}
		if marks := len(trimmed) - len(strings.trim_left(trimmed, "#")); marks > 0 && marks <= 6 && strings.has_prefix(trimmed[marks:], " ") {
			continue
		}
		if len(trimmed) > 4 && strings.has_prefix(trimmed, "**") && strings.has_suffix(trimmed, "**") {
			continue
		}
		strings.write_string(&b, trimmed)
		strings.write_byte(&b, '\n')
	}
	return strings.to_string(b)
}

// words_of is a text's words in small letters, without the bare numbers.
@(private)
words_of :: proc(text: string) -> []string {
	words := strings.fields_proc(strings.to_lower(text, context.temp_allocator), proc(r: rune) -> bool {
		return !((r >= 'a' && r <= 'z') || (r >= '0' && r <= '9'))
	}, context.temp_allocator)
	kept := make([dynamic]string, context.temp_allocator)
	for word in words {
		if strings.trim(word, "0123456789") != "" {
			append(&kept, word)
		}
	}
	return kept[:]
}

// new_anchors notes the names of things in a text: code in backticks, files,
// paths and identifiers. It says whether any is new.
@(private)
new_anchors :: proc(d: ^Detector, text: string) -> (news: bool) {
	note :: proc(d: ^Detector, name: string) -> bool {
		key := strings.to_lower(name, context.temp_allocator)
		if key in d.anchors {
			return false
		}
		d.anchors[strings.clone(key)] = true
		return true
	}
	for span, i in strings.split(text, "`", context.temp_allocator) {
		if i % 2 == 1 {
			if span != "" && !strings.contains(span, "\n") {
				news |= note(d, span)
			}
			continue
		}
		for word in strings.fields(span, context.temp_allocator) {
			name := strings.trim(word, ".,;:!?()[]{}\"'*")
			if is_name(name) {
				news |= note(d, name)
			}
		}
	}
	return
}

@(private)
is_name :: proc(word: string) -> bool {
	if len(word) < 3 {
		return false
	}
	if strings.count(word, "/") >= 2 {
		return true
	}
	for i in 1 ..< len(word) - 1 {
		before, c, after := word[i - 1], word[i], word[i + 1]
		small := before >= 'a' && before <= 'z' || before >= '0' && before <= '9'
		if small && (c >= 'A' && c <= 'Z') {
			return true
		}
		if (c == '_' || c == '.') && before != c && after != c && after != ' ' {
			return true
		}
	}
	return false
}

// Rounds counts how often in a row a turn's round was the same: the same calls
// with the same results.
@(private)
Rounds :: struct {
	last:   u64,
	count:  int,
	// The running round's calls and results so far.
	sum:    u64,
	// Something in it is reason enough to do the same again.
	exempt: bool,
}

@(private)
SAME_TOLD :: 3
@(private)
SAME_ENDS :: 6
@(private)
SAME_TEXT :: "This is the third time in a row that the same call gave the same result. Do something else, or say what is in the way."

// round_call takes a call and its result, before anything is added to that.
@(private)
round_call :: proc(r: ^Rounds, call: Tool_Call, result: string, images: []Image, steps: string, took: time.Duration) {
	note :: proc(r: ^Rounds, text: string) {
		// Its end is a part of it, or "ab" and "c" were "a" and "bc".
		r.sum = hash.fnv64a({0}, hash.fnv64a(transmute([]byte)text, r.sum))
	}
	note(r, call.name)
	note(r, strings.trim_space(call.arguments))
	// The number of an evaluation in the background is new each time.
	BEHIND :: "[running in the background as eval "
	head, mark, tail := strings.partition(result, BEHIND)
	note(r, head)
	if mark != "" {
		for part in strings.split_multi(tail, {"0", "1", "2", "3", "4", "5", "6", "7", "8", "9"}, context.temp_allocator) {
			if part != "" {
				note(r, part)
			}
		}
	}
	for image in images {
		note(r, image.file)
	}
	// To wait is honest work, and the person may answer otherwise.
	waited := took > 5 * time.Second || strings.contains(call.arguments, "sleep") || strings.contains(call.arguments, "eval_await")
	r.exempt ||= waited || strings.contains(steps, `{"kind":"asked"`)
}

// round_over answers how many rounds in a row were the same as this one, with it.
@(private)
round_over :: proc(r: ^Rounds) -> int {
	sum, exempt := r.sum, r.exempt
	r.sum, r.exempt = 0, false
	if exempt {
		r.last, r.count = 0, 0
		return 0
	}
	r.count = r.count + 1 if r.count > 0 && sum == r.last else 1
	r.last = sum
	return r.count
}
