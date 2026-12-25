package tui

import "../wire"
import "core:strings"

// Plan is what the model says is to be done, and how far that has come. A
// finished one goes with the next prompt. An unfinished one is kept for the
// model to go on with, and is out of the way once PASSED prompts said nothing
// of it: the first may only steer it.
Plan :: struct {
	steps:   [dynamic]string,
	done:    int,
	prompts: int,
	shown:   bool,
}

@(private)
PASSED :: 2

// take_plan is told a plan's step, as organism.planned writes it. Without
// lines it is about the plan there is.
@(private)
take_plan :: proc(t: ^Transcript, entry: wire.Value) {
	if what := wire.str(entry, "what"); what != "" {
		forget_plan(t)
		for line in strings.split(what, "\n", context.temp_allocator) {
			append(&t.plan.steps, strings.clone(line))
		}
	}
	t.plan.done = clamp(wire.integer(entry, "done"), 0, len(t.plan.steps))
	t.plan.shown, t.plan.prompts = len(t.plan.steps) > 0, 0
}

@(private)
forget_plan :: proc(t: ^Transcript) {
	for step in t.plan.steps {
		delete(step)
	}
	clear(&t.plan.steps)
	t.plan.done, t.plan.prompts, t.plan.shown = 0, 0, false
}

// prompted is for a new prompt, which the plan may have nothing to do with.
@(private)
prompted :: proc(t: ^Transcript) {
	if t.plan.done == len(t.plan.steps) {
		forget_plan(t)
	}
	t.plan.prompts += 1
	if t.plan.prompts >= PASSED {
		t.plan.shown = false
	}
}

@(private)
plan_mark :: proc(app: ^App, step: int) -> (mark: string, tone, text: Tone) {
	switch {
	case step < app.plan.done:
		return "✓", .Success, .Muted
	case step == app.plan.done:
		return "▸", .User if app.busy else .Muted, .Foreground
	}
	return "○", .Muted, .Chrome
}


// todo_lines is the plan as a tree over the prompt.
@(private)
todo_lines :: proc(app: ^App, width: int) -> []Line {
	return nil
}
