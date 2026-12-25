package organism

import "../../sdk/nc"
import "../sys"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:time"

// Examples are what a cell's parts are to answer, as cell.json says it:
//
//   {"tool": "weather", "call": {"action": "now", "city": "Oslo"}, "answer": "Oslo"}
//   {"command": "weather", "args": "", "answer": "c"}
//   {"on": "call", "call": {"tool": "eval", "arguments": {"run": "x"}}, "answer": ""}
//
// answer is a text that the answer has in it, or "" for one that is empty. wrong
// in its place is a text of the problem that is to be told. Before a cell that is
// turned on takes the place of the one that runs, they are tried in their order
// with a copy of it: its own variables, an empty data folder and no session.

@(private)
Example :: struct {
	// The part it is for, by the name of its procedure.
	part:           string,
	// How the host calls that, and with what.
	name, argument: string,
	// For who reads that it failed.
	shown, want:    string,
	wrong:          bool,
}

// What one may take, and on_start before them.
@(private)
EXAMPLE_LIMIT :: 10 * time.Second

@(private)
examples_of :: proc(c: ^Cell) -> (examples: []Example, problem: string) {
	said := wire.at(c.manifest, "examples")
	if said == nil {
		return
	}
	list, is_list := said.(json.Array)
	if !is_list {
		return nil, strings.clone("examples in cell.json must be a list")
	}
	found := make([dynamic]Example)
	for each, i in list {
		at := fmt.tprintf("examples[%d] in cell.json", i)
		x: Example
		call := wire.at(each, "call")
		tool, command, on := wire.str(each, "tool"), wire.str(each, "command"), wire.str(each, "on")
		switch {
		case tool != "" && command == "" && on == "":
			x.name, x.argument = fmt.aprintf("%s%s", TOOL_PREFIX, tool), encoded(call if call != nil else wire.Value(json.Object{}))
			if !slice.contains(c.names, x.name) {
				return nil, fmt.aprintf("%s: there is no tool %s", at, tool)
			}
			if why := unfit(c, tool, x.argument); why != "" {
				return nil, fmt.aprintf("%s: %s", at, why)
			}
			for p in c.parts {
				if p.name == x.name || p.tool == tool && p.action == wire.str(call, "action") {
					x.part = p.name
				}
			}
			x.shown = fmt.aprintf("%s %s", tool, x.argument)
		case command != "" && tool == "" && on == "":
			x.name, x.argument = fmt.aprintf("%s%s", COMMAND_PREFIX, command), strings.clone(wire.str(each, "args"))
			if !slice.contains(c.names, x.name) {
				return nil, fmt.aprintf("%s: there is no command %s", at, command)
			}
			x.part, x.shown = x.name, strings.trim_right_space(fmt.aprintf("/%s %s", command, x.argument))
		case on == "call" && tool == "" && command == "":
			if !slice.contains(c.names, ON_CALL) {
				return nil, fmt.aprintf("%s: the cell is not on call", at)
			}
			// The part is given the arguments as the text they come in.
			whole := make(json.Object, context.temp_allocator)
			arguments := wire.at(call, "arguments")
			text, is_text := arguments.(string)
			whole["tool"], whole["arguments"] = wire.str(call, "tool"), text if is_text else encoded(arguments if arguments != nil else wire.Value(json.Object{}))
			x.part, x.name, x.argument = ON_CALL, ON_CALL, encoded(whole)
			x.shown = fmt.aprintf("on call %s", x.argument)
		case:
			return nil, fmt.aprintf("%s needs one of tool, command, or \"on\": \"call\"", at)
		}
		answer, has_answer := wire.at(each, "answer").(string)
		wrong, has_wrong := wire.at(each, "wrong").(string)
		if has_answer == has_wrong || has_wrong && on != "" {
			return nil, fmt.aprintf("%s needs answer, a text%s", at, ", or wrong, a text of the problem, and not both" if on == "" else "")
		}
		x.want, x.wrong = strings.clone(wrong if has_wrong else answer), has_wrong
		append(&found, x)
	}
	return found[:], ""
}

@(private)
encoded :: proc(value: wire.Value) -> string {
	b := strings.builder_make()
	wire.encode(&b, value)
	return strings.to_string(b)
}

@(private)
has_example :: proc(c: ^Cell, part: string) -> bool {
	for x in c.examples {
		if x.part == part {
			return true
		}
	}
	return false
}

// without_example names the parts whose answer no example says.
@(private)
without_example :: proc(c: ^Cell) -> string {
	b := strings.builder_make(context.temp_allocator)
	for p in c.parts {
		if p.tool == "" && !strings.has_prefix(p.name, TOOL_PREFIX) && !strings.has_prefix(p.name, COMMAND_PREFIX) && p.name != ON_CALL || has_example(c, p.name) {
			continue
		}
		fmt.sbprintf(&b, "%s%s", ", " if strings.builder_len(b) > 0 else "", p.name)
	}
	return strings.to_string(b)
}

// tried says which examples the cell does not meet. Its library is built.
@(private)
tried :: proc(o: ^Organism, c: ^Cell) -> (problem: string) {
	if len(c.examples) == 0 {
		return ""
	}
	folder, err := os.make_directory_temp(o.cache, "examples-*", context.temp_allocator)
	if err != nil {
		return fmt.aprintf("no folder to try the examples in: %v", err)
	}
	folder = sys.slashes(folder)
	defer os.remove_all(folder)
	// Read anew: this one ends, and what the organism goes on with is untouched. It
	// is never freed, as a thread of the cell's may still lead into it.
	copied := read_cell(o, c.name)
	if copied.problem != "" {
		return copied.problem
	}
	copied.tried_in = strings.clone(folder)
	if problem = ready(o, copied); problem != "" {
		return
	}
	copied.seat = sit(o, folder, {request = alone})
	defer let_down(copied)
	if said, ok := called(copied.seat, copied.module, copied, "examples", "", EXAMPLE_LIMIT); !ok {
		return fmt.aprintf("it could not start to try its examples: %s", said)
	}
	b := strings.builder_make(context.temp_allocator)
	failed := 0
	for x in copied.examples {
		said, ok := called(copied.seat, copied.module, copied, x.name, x.argument, EXAMPLE_LIMIT)
		how: string
		switch {
		case !ok:
			how = fmt.tprintf("it failed: %s", said)
		case x.name == ON_CALL:
			if meets(said, x.want) {
				continue
			}
			how = fmt.tprintf("it answered %q", said) if said != "" else "it let the call run"
		case:
			// The SDK puts a mark before the answer: whether it is a problem.
			was_wrong := strings.has_prefix(said, "-")
			said = said[min(1, len(said)):]
			if was_wrong == x.wrong && (meets(said, x.want) || x.wrong && x.want == "") {
				continue
			}
			how = fmt.tprintf("%s %q", "it answered with the problem" if was_wrong else "it answered", strings.cut(said, 0, 400))
		}
		failed += 1
		fmt.sbprintf(&b, "\n%s\n  is to %s %q, and %s", x.shown, "be wrong with" if x.wrong else "answer", x.want, how)
	}
	if failed == 0 {
		return ""
	}
	return fmt.aprintf("%d of its %d examples in cell.json are not met:%s", failed, len(copied.examples), strings.to_string(b))
}

@(private)
meets :: proc(said, want: string) -> bool {
	return strings.contains(said, want) if want != "" else said == ""
}

// alone answers what a cell asks of nodecode while its examples are tried: there
// is no session and nobody to ask, and what it would put up is not seen.
@(private)
alone :: proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
	#partial switch verb {
	case .Session, .Notice, .Row, .Ask, .Session_About, .Turn_About, .Channel_State, .Plan:
		return "", ""
	case .Sessions:
		return strings.clone("[]"), ""
	}
	return "", "an example runs apart from every session, and this needs one"
}
