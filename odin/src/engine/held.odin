package engine

import "../home"
import "../wire"
import "core:fmt"
import "core:strconv"
import "core:strings"
import "core:sync"

// What fills the window, for a person to look into: its parts, what is in each,
// and any of that whole, as the next request would carry it. Sizes are estimates.

Holding :: enum {
	Prompt,
	Tools,
	History,
}

Held :: struct {
	// Names it for held_text.
	id:           string,
	// What it is, and how it begins.
	label, about: string,
	tokens:       int,
}

// What the id of a file of rules begins with.
RULES :: "rules "

// held lists a part, the history as it went. The rest of its result is in the
// temp allocator. The prompt is known once the session is ready.
held :: proc(s: ^Session, of: Holding) -> []Held {
	context.allocator = context.temp_allocator
	sync.guard(&s.lock)
	found := make([dynamic]Held)
	entry :: proc(found: ^[dynamic]Held, id, label, text: string) {
		if text != "" {
			append(found, Held{id, label, strings.clone(first_line(text)), max(len(text) / 4, 1)})
		}
	}
	switch of {
	case .Prompt:
		system, kept := prompt_parts(s)
		entry(&found, "system", "instructions", system)
		entry(&found, "kept", "what is kept", kept)
		for file, i in home.rule_files(standing_rules(s)) {
			append(&found, Held{fmt.aprintf("%s%d", RULES, i), "rules", file.path, max(len(file.text) / 4, 1)})
		}
	case .Tools:
		for tool in offers(s) {
			append(&found, Held{fmt.aprintf("tool %s", tool.name), strings.clone(tool.name), strings.clone(first_line(tool.about)), (len(tool.about) + len(tool.schema)) / 4})
		}
	case .History:
		if s.floor > 0 {
			entry(&found, "gone", "put away", stub_text(s))
		}
		for m, i in s.messages {
			if !carried(s, i) {
				continue
			}
			label, text := "you", m.text
			switch m.role {
			case .User:
			case .Assistant:
				label = "answer"
				if len(m.calls) > 0 {
					label = fmt.aprintf("call %s", m.calls[0].name) if len(m.calls) == 1 else fmt.aprintf("%d calls", len(m.calls))
					if text == "" {
						text = call_text(m.calls[0])
					}
				}
			case .Tool:
				label = "result" if m.kept != .Blank else "dropped result"
			}
			about := strings.clone(first_line(text))
			if count := len(m.images); count > 0 {
				about = fmt.aprintf("%s · %d image%s", about, count, "" if count == 1 else "s")
			}
			append(&found, Held{fmt.aprint(m.seq), label, about, weight(m)})
		}
	}
	return found[:]
}

// held_text is one of them whole, in the temp allocator. false when the window
// no longer has it.
held_text :: proc(s: ^Session, id: string) -> (text: string, found: bool) {
	context.allocator = context.temp_allocator
	sync.guard(&s.lock)
	system, kept := prompt_parts(s)
	switch id {
	case "system":
		return strings.clone(system), system != ""
	case "kept":
		return strings.clone(kept), kept != ""
	case "gone":
		return stub_text(s) if s.floor > 0 else "", s.floor > 0
	}
	if name := strings.trim_prefix(id, "tool "); name != id {
		for tool in offers(s) {
			if tool.name == name {
				return strings.concatenate({tool.about, "\n\n", tool.schema}), true
			}
		}
		return
	}
	if number := strings.trim_prefix(id, RULES); number != id {
		files := home.rule_files(standing_rules(s))
		i := strconv.parse_int(number, 10) or_return
		if i < 0 || i >= len(files) {
			return
		}
		return files[i].text, true
	}
	seq := strconv.parse_int(id, 10) or_return
	for m, i in s.messages {
		if m.seq != seq || !carried(s, i) {
			continue
		}
		if m.kept == .Blank {
			return dropped_text(m), true
		}
		parts := make([dynamic]string)
		append(&parts, m.ahead, m.aside, m.text, m.onward)
		for call in m.calls {
			append(&parts, fmt.tprintf("%s:\n%s", call.name, call_text(call)))
		}
		for image in m.images {
			append(&parts, fmt.tprintf("[image %s]", image.file))
		}
		return strings.clone(joined(parts[:])), true
	}
	return
}

// prompt_parts is the prompt without what it says of what is kept, and that. A
// cell may have rewritten it, so that the two are one.
@(private)
prompt_parts :: proc(s: ^Session) -> (system, kept: string) {
	if s.index != "" && strings.has_suffix(s.system, s.index) {
		return strings.trim_right_space(s.system[:len(s.system) - len(s.index)]), s.index
	}
	return s.system, ""
}

// standing_rules are those the conversation runs under, or is to begin with.
@(private)
standing_rules :: proc(s: ^Session) -> string {
	return rules(s) if len(s.messages) > 0 else s.instructions
}

// call_text is the code of an evaluation, and of any other call its arguments.
@(private)
call_text :: proc(call: Tool_Call) -> string {
	arguments, _ := wire.parse(call.arguments, false, context.temp_allocator)
	run, define := wire.str(arguments, "run"), wire.str(arguments, "define")
	if call.name != EVAL.name || run == "" && define == "" {
		return call.arguments
	}
	return joined({define, run})
}
