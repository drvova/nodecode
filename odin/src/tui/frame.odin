package tui

import "core:strings"

// A frame is oh-my-pi's: a rounded rule around something, whose top, dividers
// and bottom carry labels, and whose colour says how it stands. Its rows are
// lines like any others, so what flows in the transcript and what stands on a
// sheet have the same.

// LEAD is how many signs of rule stand before a label.
@(private)
LEAD :: 3

// FRAMED is what a frame takes of the width.
@(private)
FRAMED :: 4

@(private)
Edge :: enum {
	Top,
	Divider,
	Bottom,
}

@(private)
CORNERS := [Edge][2]string {
	.Top     = {"╭", "╮"},
	.Divider = {"├", "┤"},
	.Bottom  = {"╰", "╯"},
}

// frame_edge is a row of rule, with a label where there is one. The label is
// cut where it does not fit.
@(private)
frame_edge :: proc(edge: Edge, width: int, rule: Style, label: []Span = nil, bg := Color{}) -> Line {
	rule := rule
	rule.bg = bg
	corners := CORNERS[edge]
	spans := make([dynamic]Span)
	room := max(width - 2, 0)
	if len(label) == 0 || room < LEAD + 4 {
		append(&spans, Span{strings.concatenate({corners[0], strings.repeat("─", room, context.temp_allocator), corners[1]}), rule})
		return {spans = spans[:], bg = bg, gutter = width}
	}
	said := cut_spans(label, room - LEAD - 3, bg)
	append(&spans, Span{strings.concatenate({corners[0], strings.repeat("─", LEAD, context.temp_allocator), " "}), rule})
	append(&spans, ..said)
	rest := room - LEAD - 2 - spans_width(said)
	append(&spans, Span{strings.concatenate({" ", strings.repeat("─", rest, context.temp_allocator), corners[1]}), rule})
	return {spans = spans[:], bg = bg, gutter = LEAD + 2, trailer = rest + 2}
}

// frame_row is a line of what a frame holds, between its sides. It is laid out
// for FRAMED less than the width.
@(private)
frame_row :: proc(line: Line, width: int, rule: Style, bg := Color{}) -> Line {
	rule := rule
	rule.bg = bg
	line := line
	room := max(width - FRAMED, 0)
	aside := Span{line.aside, {fg = rule.fg}}
	taken := 0 if line.aside == "" else width_of(line.aside) + 1
	said := cut_spans(line.spans, room - taken, bg)
	spans := make([dynamic]Span, 0, len(said) + 4)
	append(&spans, Span{"│ ", rule})
	append(&spans, ..said)
	append(&spans, Span{strings.repeat(" ", max(room - taken - spans_width(said), 0)), {bg = bg}})
	if taken > 0 {
		append(&spans, Span{" ", {bg = bg}}, aside)
	}
	append(&spans, Span{" │", rule})
	line.spans, line.aside = spans[:], ""
	line.bg, line.from = bg, 0
	line.gutter, line.trailer = line.gutter + 2, 2 + (taken if taken > 0 else 0)
	return line
}

// cut_spans are as many of the spans as fit, on a ground where they have none.
@(private)
cut_spans :: proc(spans: []Span, width: int, bg := Color{}) -> []Span {
	kept := make([dynamic]Span, 0, len(spans))
	left := max(width, 0)
	for span in spans {
		if left == 0 {
			break
		}
		span := span
		if !span.style.bg.set {
			span.style.bg = bg
		}
		if width_of(span.text) > left {
			span.text = strings.clone(fitted(span.text, left))
		}
		left -= width_of(span.text)
		append(&kept, span)
	}
	return kept[:]
}
