package organism

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// What the operator agreed that a cell is to do. It is put to them in words that
// come from its cell.json alone, so that what they read is what the cell is held
// to: its parts, and the examples it has to meet. Those words are kept, and
// nc.cell_on refuses a cell.json that says anything else until it is agreed on
// anew. What a person turns on themselves needs no word of theirs.

@(private)
AGREED :: "Build it"
@(private)
OTHERWISE :: "Not like this"

// How long they have, in seconds.
@(private)
AGREE_LIMIT :: 3600

// want_cell is what /cell asks of the model. From here on the session turns on
// no cell of its own making that the operator did not agree to, until it has
// turned on one that they did.
want_cell :: proc(seat: ^Seat, what: string) -> (prompt: string) {
	sync.guard(&seat.lock)
	seat.agreeing = true
	return fmt.tprintf("Make a cell for this: %s\n\nGo by \"A cell the operator asks for\" in nc.help(\"cells\"): first write down what it is to do, and have me agree to it with nc.cell_agree. Only then write its code.", what)
}

// agree puts what a cell is to do to the operator, and keeps their yes.
@(private)
agree :: proc(e: ^Eval, name: string) -> (said, problem: string) {
	o := e.seat.organism
	words, before: string
	typed: bool
	{
		sync.guard(&o.lock)
		if !slice.contains(cell_names(o), name) {
			return "", fmt.aprintf("there is no cell %s in %s; nc.cell_make begins one", name, o.cells_folder)
		}
		c := read_cell(o, name)
		defer drop_cell(c)
		// Its code may be still to come.
		if c.problem != "" && len(c.missing) == 0 {
			return "", fmt.aprintf("%s: %s", name, c.problem)
		}
		words, before, typed = in_words(c), agreement(o, name), c.typed
	}
	if words == before {
		return fmt.aprintf("they agreed to %s as it is", name), ""
	}
	title := fmt.tprintf("Is this what the cell %s is to do?", name) if before == "" else fmt.tprintf("Is the cell %s to change like this?", name)
	answer: string
	if answer, problem = requested(e, .Ask, {title, compared(before, words), fmt.tprint(AGREE_LIMIT), AGREED, OTHERWISE}); problem != "" {
		return
	}
	defer delete(answer)
	switch answer {
	case AGREED:
		sync.guard(&o.lock)
		if problem = keep_agreement(o, name, words); problem != "" {
			return
		}
		return fmt.aprintf("they agreed. Write %s; nc.cell_on(\"%s\") holds the cell to its examples", "the bodies now" if typed else "each part, whose form nc.cell_on puts into the file where it is missing", name), ""
	case OTHERWISE:
		return fmt.aprintf("they want it otherwise. Write no code: end your turn by asking what is to be different, then change %s and ask again", "its declarations" if typed else "cell.json"), ""
	}
	return strings.clone("nobody answered. Write no code: end your turn with what the cell would do, and ask again once they are back"), ""
}

// disagreement says why the model may not turn a cell on yet.
@(private)
disagreement :: proc(seat: ^Seat, name: string) -> (problem: string) {
	o := seat.organism
	sync.guard(&o.lock)
	if !made(o, name) || bundled_named(name) != nil {
		return ""
	}
	before := agreement(o, name)
	if before == "" {
		sync.guard(&seat.lock)
		if seat.agreeing {
			return fmt.aprintf("%s: the operator has yet to agree to what it is to do: nc.cell_agree(\"%s\")", name, name)
		}
		return ""
	}
	c := read_cell(o, name)
	defer drop_cell(c)
	if c.problem != "" && len(c.missing) == 0 {
		// Turning it on says so.
		return ""
	}
	if words := in_words(c); words != before {
		return fmt.aprintf("%s: it is not what the operator agreed to. Put it back, or ask them with nc.cell_agree(\"%s\"). What differs has a + or a -:\n%s", name, name, compared(before, words))
	}
	return ""
}

// had_its_way is told of a cell that the model turned on.
@(private)
had_its_way :: proc(seat: ^Seat, name: string) {
	sync.guard(&seat.organism.lock)
	if agreement(seat.organism, name) != "" {
		sync.guard(&seat.lock)
		seat.agreeing = false
	}
}

// in_words is what a cell is to do as its operator reads it. Whatever they are
// to be asked about again when it changes has to be in it.
@(private)
in_words :: proc(c: ^Cell) -> string {
	b := strings.builder_make(context.temp_allocator)
	m := c.manifest
	fmt.sbprintf(&b, "%s\n", plain_line(c.about))
	section :: proc(b: ^strings.Builder, title: string, headed: ^bool) {
		if !headed^ {
			fmt.sbprintf(b, "\n%s\n", title)
			headed^ = true
		}
	}
	headed := false
	for &a in c.acts {
		if a.command != "" {
			section(&b, "You can type", &headed)
			fmt.sbprintf(&b, "  %s\n", usage_of(&a))
		}
	}
	for name in sorted_keys(wire.at(m, "commands")) {
		if c.typed {
			break
		}
		section(&b, "You can type", &headed)
		fmt.sbprintf(&b, "  /%s: %s\n", name, plain_line(wire.str(m, "commands", name)))
	}
	headed = false
	for tool in sorted_keys(wire.at(m, "tools")) {
		section(&b, "I can use", &headed)
		said := wire.at(m, "tools", tool)
		actions := wire.at(said, "actions")
		if actions == nil {
			fmt.sbprintf(&b, "  %s%s\n", tool, fields_in_words(wire.at(said, "parameters", "properties")))
		}
		for action in sorted_keys(actions) {
			fmt.sbprintf(&b, "  %s %s%s\n", tool, action, fields_in_words(wire.at(actions, action)))
		}
	}
	headed = false
	for p in c.parts {
		if does := event_in_words(p.name); does != "" {
			section(&b, "By itself", &headed)
			fmt.sbprintf(&b, "  %s\n", does)
		}
	}
	for name in sorted_keys(wire.at(m, "every")) {
		section(&b, "By itself", &headed)
		// Of a setting it is the name.
		length := wire.str(m, "every", name)
		fmt.sbprintf(&b, "  %s, every %s\n", name, length)
	}
	headed = false
	for key in sorted_keys(wire.at(m, "settings")) {
		section(&b, "You can set", &headed)
		secret := type_of(wire.at(m, "settings", key)) == "secret"
		must := wire.at(m, "settings", key, "required").(bool) or_else false
		fmt.sbprintf(&b, "  %s%s%s\n", key, ", a secret" if secret else "", ", which it needs" if must else "")
	}
	headed = false
	for x in c.examples {
		section(&b, "It is turned on only when", &headed)
		if x.name == ON_CALL {
			fmt.sbprintf(&b, "  before %s: ", x.told)
			if x.want == "" {
				strings.write_string(&b, "lets it run\n")
			} else {
				fmt.sbprintf(&b, "stops it with %q\n", x.want)
			}
			continue
		}
		fmt.sbprintf(&b, "  %s", x.told)
		switch {
		case x.wrong:
			fmt.sbprintf(&b, ": refuses with %q\n", x.want)
		case x.want == "":
			strings.write_string(&b, ": says nothing\n")
		case:
			fmt.sbprintf(&b, ": says %q\n", x.want)
		}
	}
	headed = false
	for name in unproven(c) {
		section(&b, "Nothing checks", &headed)
		fmt.sbprintf(&b, "  %s\n", name)
	}
	return strings.clone(strings.trim_space(strings.to_string(b)), context.temp_allocator)
}

// unproven names what no example can or does show, by itself or when called.
@(private)
unproven :: proc(c: ^Cell) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	for p in c.parts {
		if p.name == ON_START || p.name == ON_STOP || has_example(c, p.name) {
			continue
		}
		what := p.name
		switch {
		case p.act != nil && p.act.command != "":
			what = fmt.tprintf("/%s", p.act.command)
		case p.act != nil:
			what = strings.trim_space(fmt.tprintf("%s %s", p.tool, p.action))
		case p.tool != "":
			what = fmt.tprintf("%s %s", p.tool, p.action)
		case strings.has_prefix(p.name, TOOL_PREFIX):
			what = p.name[len(TOOL_PREFIX):]
		case strings.has_prefix(p.name, COMMAND_PREFIX):
			what = fmt.tprintf("/%s", p.name[len(COMMAND_PREFIX):])
		case strings.has_prefix(p.name, JOB_PREFIX):
			what = fmt.tprintf("%s, which goes by the clock", p.name[len(JOB_PREFIX):])
		case:
			what = event_in_words(p.name)
		}
		append(&found, what)
	}
	return found[:]
}

@(private)
event_in_words :: proc(name: string) -> string {
	switch name {
	case ON_RUN:
		return "runs all the time"
	case ON_CALL:
		return "looks at every tool call before it runs, and may stop it"
	case ON_PROMPT:
		return "changes what I am told I am"
	case ON_NEWS:
		return "tells me news as a turn goes on"
	case ON_TURN:
		return "hears of every turn that ends"
	}
	return ""
}

@(private)
plain_line :: proc(text: string) -> string {
	return one_line(text, max(int))
}

@(private)
fields_in_words :: proc(fields: wire.Value) -> string {
	names := sorted_keys(fields)
	return fmt.tprintf(" (%s)", strings.join(names, ", ", context.temp_allocator)) if len(names) > 0 else ""
}

// call_in_words is a call without its JSON where it is plain: weather watch, city Oslo.
@(private)
call_in_words :: proc(tool: string, call: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, tool)
	if action := wire.str(call, "action"); action != "" {
		fmt.sbprintf(&b, " %s", action)
	}
	fields, is_object := call.(json.Object)
	if !is_object && call != nil {
		fmt.sbprintf(&b, " %s", encoded(call))
	}
	for key in sorted_keys(fields) {
		if key == "action" {
			continue
		}
		fmt.sbprintf(&b, ", %s ", key)
		if text, is_text := fields[key].(string); is_text && text != "" && text == plain_line(text) {
			strings.write_string(&b, text)
		} else {
			wire.encode(&b, fields[key])
		}
	}
	return strings.to_string(b)
}

// compared is the words now, with a + before each line that was not there and,
// at the end, a - before each that is gone.
@(private)
compared :: proc(before, now: string) -> string {
	if before == "" {
		return now
	}
	b := strings.builder_make(context.temp_allocator)
	was, is := strings.split_lines(before, context.temp_allocator), strings.split_lines(now, context.temp_allocator)
	for line in is {
		fmt.sbprintf(&b, "%s%s\n", "  " if slice.contains(was, line) else "+ ", line)
	}
	for line in was {
		if !slice.contains(is, line) {
			fmt.sbprintf(&b, "- %s\n", line)
		}
	}
	return strings.trim_right_space(strings.to_string(b))
}

@(private)
agreed_file :: proc(o: ^Organism) -> string {
	return fmt.tprintf("%s/odin/cells.agreed", o.root)
}

// agreement is what was agreed on for a cell, or empty. The caller holds the lock.
@(private)
agreement :: proc(o: ^Organism, name: string) -> string {
	data, _ := os.read_entire_file(agreed_file(o), context.temp_allocator)
	kept, _ := wire.parse(string(data), false, context.temp_allocator)
	return wire.str(kept, name)
}

// keep_agreement keeps the words for a cell, or with none forgets those it has.
@(private)
keep_agreement :: proc(o: ^Organism, name, words: string) -> (problem: string) {
	data, _ := os.read_entire_file(agreed_file(o), context.temp_allocator)
	kept, _ := wire.parse(string(data), false, context.temp_allocator)
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	for other in sorted_keys(kept) {
		if other != name {
			wire.str_member(&b, other, wire.str(kept, other))
		}
	}
	if words != "" {
		wire.str_member(&b, name, words)
	}
	strings.write_string(&b, "}\n")
	return write_atomically(agreed_file(o), strings.to_string(b))
}
