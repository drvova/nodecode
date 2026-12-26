package organism

import "../git"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"
import "core:unicode/utf8"

// What evaluated code did to files and ran, kept as the host does it. The code
// itself says only what it might do. The log keeps the steps beside the call's
// result, for a person to read; the model is not sent them.

Step_Kind :: enum {
	Read,
	Edited,
	Created,
	Ran,
	// The person, who took that long.
	Asked,
	// What is to be done, a line for each, of which `done` are.
	Planned,
	// It ended there: the result says why, after what had been printed.
	Failed,
}

@(private)
Step :: struct {
	kind:           Step_Kind,
	// The file as the code named it, or the command's first line.
	what:           string,
	added, removed: int,
	// Edited, Created: hunks as diff -u writes them, cut to DIFF_LINES.
	diff:           string,
	// Likewise: what the file held before and after, as git names contents.
	was, left:      string,
	exit_code:      int,
	done:           int,
	took:           time.Duration,
}

// A call that does more has the rest counted.
@(private)
MOST_STEPS :: 100
@(private)
DIFF_LINES :: 80
@(private)
DIFF_COLUMNS :: 300
// Lines of either side that are matched one by one take as much memory as
// their product. Beyond it all old ones go and all new ones come.
@(private)
MATCHED :: 250_000
// Unchanged lines shown around a change.
@(private)
AROUND :: 2

@(private)
did :: proc(e: ^Eval, step: Step) {
	if e.name == HOOK_NEWS || e.name == ON_NEWS {
		// It runs behind the calls, so it would be told as the next one's.
		delete(step.diff)
		delete(step.was)
		delete(step.left)
		return
	}
	seat := e.seat
	sync.guard(&seat.lock)
	if len(seat.steps) >= MOST_STEPS && step.kind != .Failed {
		seat.unlisted += 1
		delete(step.diff)
		if step.left != "" {
			append(&seat.wrote, [3]string{strings.clone(step.what), step.was, step.left})
		}
		return
	}
	kept := step
	shown := hidden(step.what)
	kept.what = strings.clone(cut(shown, DIFF_COLUMNS))
	if raw_data(shown) != raw_data(step.what) {
		delete(shown)
	}
	append(&seat.steps, kept)
}

@(private)
did_run :: proc(e: ^Eval, command: string, exit_code: int, took: time.Duration) {
	line, _, _ := strings.partition(strings.trim_space(command), "\n")
	did(e, {kind = .Ran, what = line, exit_code = exit_code, took = took})
}

@(private)
did_write :: proc(e: ^Eval, path, old, new: string, created := false) {
	diff, added, removed := line_diff(old, new)
	before, after := hidden(old), hidden(new)
	if raw_data(before) != raw_data(old) || raw_data(after) != raw_data(new) {
		delete(diff)
		diff, _, _ = line_diff(before, after)
	}
	defer {
		if raw_data(before) != raw_data(old) {
			delete(before)
		}
		if raw_data(after) != raw_data(new) {
			delete(after)
		}
	}
	did(e, {kind = .Created if created else .Edited, what = path, added = added, removed = removed, diff = diff, was = "" if created else git.blob_id(old), left = git.blob_id(new)})
}

@(private)
write_ids :: proc(b: ^strings.Builder, was, left: string) {
	if was != "" {
		wire.str_member(b, "was", was)
	}
	wire.str_member(b, "left", left)
	delete(was)
	delete(left)
}

@(private)
MOST_PLANNED :: 40

// did_plan keeps the call's last word on the plan: how many steps are done, and
// them if they are given. It answers both as the session is to be told.
@(private)
did_plan :: proc(e: ^Eval, arguments: []string) -> []string {
	lines := make([dynamic]string, context.temp_allocator)
	for step in arguments[1:] {
		if line := one_line(step, DIFF_COLUMNS / 2); line != "" && len(lines) < MOST_PLANNED {
			append(&lines, line)
		}
	}
	done := max(strconv.parse_int(arguments[0], 10) or_else 0, 0)
	what := strings.join(lines[:], "\n", context.temp_allocator)
	told := make([]string, 2, context.temp_allocator)
	told[0], told[1] = fmt.tprint(done), what

	seat := e.seat
	sync.guard(&seat.lock)
	for &step in seat.steps {
		if step.kind == .Planned {
			step.done = done
			if what != "" {
				delete(step.what)
				step.what = strings.clone(what)
			}
			return told
		}
	}
	append(&seat.steps, Step{kind = .Planned, what = strings.clone(what), done = done})
	return told
}

@(private)
one_line :: proc(text: string, most: int) -> string {
	return cut(strings.join(strings.fields(text, context.temp_allocator), " ", context.temp_allocator), most)
}

// planned is a plan as a step says it: see stepped.
planned :: proc(done: int, what: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `{"kind":"plan"`)
	wire.str_member(&b, "what", what)
	wire.raw_member(&b, "done", fmt.tprint(done))
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

// stepped takes the steps since it was last asked, as a JSON list. It is empty
// when there were none.
stepped :: proc(seat: ^Seat) -> string {
	NAMES := [Step_Kind]string{.Read = "read", .Edited = "edited", .Created = "created", .Ran = "ran", .Asked = "asked", .Planned = "plan", .Failed = "failed"}
	sync.guard(&seat.lock)
	if len(seat.steps) == 0 {
		return ""
	}
	b := strings.builder_make()
	strings.write_byte(&b, '[')
	for step in seat.steps {
		wire.comma(&b)
		if step.kind == .Planned {
			strings.write_string(&b, planned(step.done, step.what))
			delete(step.what)
			continue
		}
		strings.write_byte(&b, '{')
		wire.str_member(&b, "kind", NAMES[step.kind])
		wire.str_member(&b, "what", step.what)
		#partial switch step.kind {
		case .Edited, .Created:
			wire.raw_member(&b, "added", fmt.tprint(step.added))
			wire.raw_member(&b, "removed", fmt.tprint(step.removed))
			wire.str_member(&b, "diff", step.diff)
			write_ids(&b, step.was, step.left)
		case .Ran:
			wire.raw_member(&b, "exit", fmt.tprint(step.exit_code))
			fallthrough
		case .Asked:
			wire.raw_member(&b, "ms", fmt.tprint(int(time.duration_milliseconds(step.took))))
		}
		strings.write_byte(&b, '}')
		delete(step.what)
		delete(step.diff)
	}
	if seat.unlisted > 0 {
		wire.comma(&b)
		// The files among them are named, for whoever asks what was edited.
		fmt.sbprintf(&b, `{{"kind":"more","count":%d,"wrote":[`, seat.unlisted)
		for file in seat.wrote {
			wire.comma(&b)
			strings.write_byte(&b, '{')
			wire.str_member(&b, "what", file[0])
			write_ids(&b, file[1], file[2])
			strings.write_byte(&b, '}')
			delete(file[0])
		}
		strings.write_string(&b, "]}")
	}
	strings.write_byte(&b, ']')
	clear(&seat.steps)
	clear(&seat.wrote)
	seat.unlisted = 0
	return strings.to_string(b)
}

// line_diff is what became of a text, line by line: hunks, and how many lines
// came and went in all, `most` of them shown. What is no text has none of it.
@(private)
line_diff :: proc(old, new: string, most := DIFF_LINES) -> (diff: string, added, removed: int) {
	line_start :: proc(text: string, at: int) -> bool {
		return at == 0 || text[at - 1] == '\n'
	}
	lines_of :: proc(text: string) -> []string {
		if text == "" {
			return nil
		}
		return strings.split(strings.trim_suffix(text, "\n"), "\n", context.temp_allocator)
	}
	runtime.DEFAULT_TEMP_ALLOCATOR_TEMP_GUARD()

	// The lines both begin with, and both end with, are not looked at again.
	head := 0
	for head < min(len(old), len(new)) && old[head] == new[head] {
		head += 1
	}
	if !(head == len(old) && head == len(new)) {
		head = strings.last_index_byte(old[:head], '\n') + 1
	}
	tail := 0
	for tail < min(len(old), len(new)) - head && old[len(old) - 1 - tail] == new[len(new) - 1 - tail] {
		tail += 1
	}
	if tail > 0 && !(line_start(old, len(old) - tail) && line_start(new, len(new) - tail)) {
		at := strings.index_byte(old[len(old) - tail:], '\n')
		tail = tail - at - 1 if at >= 0 else 0
	}
	went, came := old[head:len(old) - tail], new[head:len(new) - tail]
	if strings.index_byte(went, 0) >= 0 || strings.index_byte(came, 0) >= 0 {
		return "", 0, 0
	}
	a, b := lines_of(went), lines_of(came)
	before, after := lines_of(old[:head]), lines_of(old[len(old) - tail:])
	before = before[max(len(before) - AROUND, 0):]
	after = after[:min(len(after), AROUND)]
	line := 1 + strings.count(old[:head], "\n") - len(before)

	Part :: struct {
		sign: u8,
		text: string,
	}
	parts := make([dynamic]Part, context.temp_allocator)
	for text in before {
		append(&parts, Part{' ', text})
	}
	i, j := 0, 0
	if len(a) > 0 && len(b) > 0 && len(a) * len(b) <= MATCHED {
		// longest[i][j] is the most lines a[i:] and b[j:] share in order.
		wide := len(b) + 1
		longest := make([]i32, (len(a) + 1) * wide, context.temp_allocator)
		#reverse for x, m in a {
			#reverse for y, n in b {
				longest[m * wide + n] = longest[(m + 1) * wide + n + 1] + 1 if x == y else max(longest[(m + 1) * wide + n], longest[m * wide + n + 1])
			}
		}
		for i < len(a) && j < len(b) {
			switch {
			case a[i] == b[j]:
				append(&parts, Part{' ', a[i]})
				i, j = i + 1, j + 1
			case longest[(i + 1) * wide + j] >= longest[i * wide + j + 1]:
				append(&parts, Part{'-', a[i]})
				i += 1
			case:
				append(&parts, Part{'+', b[j]})
				j += 1
			}
		}
	}
	for text in a[i:] {
		append(&parts, Part{'-', text})
	}
	for text in b[j:] {
		append(&parts, Part{'+', text})
	}
	for text in after {
		append(&parts, Part{' ', text})
	}

	made := strings.builder_make()
	left, right := line, line
	shown, listed := false, 0
	for part, at in parts {
		added += int(part.sign == '+')
		removed += int(part.sign == '-')
		near := false
		for other in parts[max(at - AROUND, 0):min(at + AROUND + 1, len(parts))] {
			near ||= other.sign != ' '
		}
		if near && listed < most {
			if !shown {
				fmt.sbprintf(&made, "@@ -%d +%d @@\n", left, right)
			}
			strings.write_byte(&made, part.sign)
			strings.write_string(&made, cut(strings.trim_suffix(part.text, "\r"), DIFF_COLUMNS))
			strings.write_byte(&made, '\n')
			listed += 1
		}
		shown = near
		left += int(part.sign != '+')
		right += int(part.sign != '-')
	}
	return strings.to_string(made), added, removed
}

// cut keeps at most so many bytes, and no part of a character.
@(private)
cut :: proc(text: string, most: int) -> string {
	if len(text) <= most {
		return text
	}
	end := most
	for end > 0 && !utf8.rune_start(text[end]) {
		end -= 1
	}
	return text[:end]
}
