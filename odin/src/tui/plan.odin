package tui

import "../wire"
import "core:fmt"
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

// todo_item is a step with its mark: done, under way or to come.
@(private)
todo_item :: proc(p: ^Palette, text: string, step, done: int) -> []Span {
	mark, tone, said := plan_mark(step, done, true)
	return with(one(fmt.aprintf("%s ", mark), p[tone]), {strings.clone(one_line(text)), p[said]})
}

// todo_window is which steps are listed where there is room for so many rows:
// the last that is done, and what is left. `more` are to come after those, and
// take a row to say so.
@(private)
todo_window :: proc(count, done, room: int) -> (first, end, more: int) {
	first = max(done - 1, 0) if done < count else max(count - room, 0)
	if room == 1 {
		first = min(done, count - 1)
	}
	end = min(first + room, count)
	if end < count && room > 1 {
		end -= 1
		more = count - end
	}
	return
}

// lay_todo is a change of the plan, as it stood then: how far it had come and
// the step that brought it there. Every step is only where all is asked for: the
// plan itself, with what is next, stands over the prompt.
@(private)
lay_todo :: proc(t: ^Transcript, step: Step, lines: ^[dynamic]Line, width: int, whole: bool) {
	p := &t.palette
	apart(lines)
	card := Card{lines, width, p[.Border]}
	steps := strings.split(step.what, "\n", context.temp_allocator)
	came := fmt.aprintf(" · %d of %d done", step.done, len(steps)) if step.done > 0 else fmt.aprintf(" · %d step%s", len(steps), "" if len(steps) == 1 else "s")
	head := with(one("Plan", bold(p[.Foreground])), {came, p[.Muted]})
	if !whole && step.done > 0 {
		last := todo_item(p, steps[step.done - 1], step.done - 1, step.done)
		head = with(head, {" · ", p[.Border]})
		head = with(with(head, last[0]), {strings.clone(fitted(last[1].text, max(width - EDGED - spans_width(head) - 4, 8))), last[1].style})
	}
	card_head(card, head)
	if whole {
		for text, i in steps {
			card_head(card, todo_item(p, text, i, step.done))
		}
	}
}

// todo_lines is the plan as it stands over the prompt, on at most a third of
// the window's rows. They are the temp allocator's.
@(private)
todo_lines :: proc(app: ^App, width: int) -> []Line {
	context.allocator = context.temp_allocator
	p, plan := &app.palette, &app.plan
	count := len(plan.steps)
	if !plan.shown || count == 0 {
		return nil
	}
	lines := make([dynamic]Line)
	append(&lines, Line{spans = with(one(" Plan", bold(p[.Foreground])), {fmt.tprintf(" · %d of %d done", plan.done, count), p[.Muted]})})
	first, end, more := todo_window(count, plan.done, max(app.screen.height / 3 - 1, 1))
	for text, i in plan.steps[first:end] {
		item := todo_item(p, text, first + i, plan.done)
		append(&lines, Line{spans = with(with(one(" ", {}), item[0]), {fitted(item[1].text, width - 4), item[1].style})})
	}
	if more > 0 {
		append(&lines, Line{spans = one(fmt.tprintf("   … %d more", more), p[.Muted])})
	}
	return lines[:]
}

@(private)
plan_mark :: proc(step, done: int, busy: bool) -> (mark: string, tone, text: Tone) {
	switch {
	case step < done:
		return "✓", .Success, .Muted
	case step == done:
		return "▸", .User if busy else .Muted, .Foreground
	}
	return "○", .Muted, .Chrome
}
