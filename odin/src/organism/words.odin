package organism

import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:strconv"
import "core:strings"

// The words a person types behind a cell's command, read by what the procedure
// takes: what it needs in its order, and what may be left out as name=value. The
// last needs no name, and takes the rest of the line as it is if it is a text. A
// word may stand in quotes.

// is_placed says that one is known by its place in the line.
@(private)
is_placed :: proc(act: ^Act, i: int) -> bool {
	it := act.takes[i]
	return it.needed || i == len(act.takes) - 1 && (i == 0 || act.takes[i - 1].needed || is_rest(it))
}

// is_rest says that one takes the rest of the line.
@(private)
is_rest :: proc(it: Taken) -> bool {
	return type_of(it.schema) == "string" && it.schema["enum"] == nil && it.schema["pattern"] == nil
}

// act_for is the procedure that a line is for, the one with the most words of it,
// and what is behind those.
@(private)
act_for :: proc(c: ^Cell, command, line: string) -> (act: ^Act, rest: string) {
	most := -1
	for &a in c.acts {
		word, _, more := strings.partition(a.command, " ")
		if word != command {
			continue
		}
		behind, words := strings.trim_space(line), strings.fields(more, context.temp_allocator)
		fits := true
		for each in words {
			said, _, after := cut_word(behind)
			fits &&= strings.equal_fold(said, each)
			behind = after
		}
		if fits && len(words) > most && (len(a.takes) > 0 || behind == "") {
			act, rest, most = &a, behind, len(words)
		}
	}
	return
}

// spoken_to reads a line as a call of one of a command's procedures.
@(private)
spoken_to :: proc(c: ^Cell, command, line: string) -> (act: ^Act, arguments, problem: string) {
	rest: string
	if act, rest = act_for(c, command, line); act == nil {
		return nil, "", fmt.aprintf("there is no /%s %s\n%s", command, strings.trim_space(line), usage(c, command)) if strings.trim_space(line) != "" else usage(c, command)
	}
	given: json.Object
	if given, problem = spoken(act, rest); problem != "" {
		return nil, "", fmt.aprintf("%s\n%s", problem, usage_of(act))
	}
	return act, whole_call(act, given), ""
}

// spoken reads the words for what an act takes.
@(private)
spoken :: proc(act: ^Act, line: string) -> (given: json.Object, problem: string) {
	given = make(json.Object)
	rest := strings.trim_space(line)
	next := 0
	for rest != "" {
		for next < len(act.takes) && (!is_placed(act, next) || act.takes[next].name in given) {
			next += 1
		}
		raw, word, after := cut_word(rest)
		at := next
		named := false
		if name, is, value := strings.partition(raw, "="); is != "" {
			for it, i in act.takes {
				if strings.equal_fold(it.name, name) && (it.name not_in given) {
					at, named = i, true
					// The word is unquoted whole, or behind its =.
					_, word, _ = cut_word(value)
				}
			}
		}
		if at == len(act.takes) {
			return nil, fmt.aprintf("%q is more than it takes", rest)
		}
		it := act.takes[at]
		if !named && at == len(act.takes) - 1 {
			if is_rest(it) {
				given[it.name], rest = strings.clone(rest), ""
				continue
			}
			if type_of(it.schema) == "array" {
				list := make(json.Array)
				for rest != "" {
					_, word, rest = cut_word(rest)
					each: wire.Value
					if each, problem = as_word(wire.at(it.schema, "items"), word, it.name); problem != "" {
						return
					}
					append(&list, each)
				}
				given[it.name] = list
				continue
			}
		}
		if given[it.name], problem = as_word(it.schema, word, it.name); problem != "" {
			return
		}
		rest = after
	}
	for it in act.takes {
		value, there := given[it.name]
		if !there && it.needed {
			return nil, fmt.aprintf("%s is missing", it.name)
		}
		if there {
			if problem = amiss(it.schema, value, it.name); problem != "" {
				return
			}
		}
	}
	return
}

// cut_word is the first word of a line, as it is and without quotes, and the rest.
@(private)
cut_word :: proc(line: string) -> (raw, word, rest: string) {
	end := 0
	quote: u8
	for end < len(line) && (quote != 0 || line[end] != ' ' && line[end] != '\t' && line[end] != '\n') {
		c := line[end]
		opens := end == 0 || line[end - 1] == '='
		if quote != 0 && c == quote {
			quote = 0
		} else if quote == 0 && opens && (c == '"' || c == '\'') && strings.index_byte(line[end + 1:], c) >= 0 {
			quote = c
		}
		end += 1
	}
	raw, rest = line[:end], strings.trim_space(line[end:])
	word = raw
	if len(raw) > 1 && (raw[0] == '"' || raw[0] == '\'') && raw[len(raw) - 1] == raw[0] {
		word = raw[1:len(raw) - 1]
	}
	return
}

// as_word reads one word by the type it is for.
@(private)
as_word :: proc(schema: wire.Value, word, name: string) -> (value: wire.Value, problem: string) {
	kind: string
	switch type_of(schema) {
	case "integer":
		if n, ok := strconv.parse_i64_of_base(word, 10); ok {
			return n, ""
		}
		kind = "a whole number"
	case "number":
		if n, ok := strconv.parse_f64(word); ok {
			return n, ""
		}
		kind = "a number"
	case "boolean":
		switch strings.to_lower(word, context.temp_allocator) {
		case "on", "yes", "true":
			return true, ""
		case "off", "no", "false":
			return false, ""
		}
		kind = "on or off"
	case "array":
		list := make(json.Array)
		for each in strings.split(word, ",", context.temp_allocator) {
			item: wire.Value
			if item, problem = as_word(wire.at(schema, "items"), strings.trim_space(each), name); problem != "" {
				return
			}
			append(&list, item)
		}
		return list, ""
	case "string":
		options := wire.array(schema, "enum")
		for each in options {
			if strings.equal_fold(each.(string) or_else "", word) {
				return each, ""
			}
		}
		if len(options) == 0 && wire.str(schema, "pattern") == "" {
			return strings.clone(word), ""
		}
		if _, ok := wire.duration(word); ok && len(options) == 0 {
			return strings.clone(word), ""
		}
		kind = one_of(options) if len(options) > 0 else TIME_KIND
	case:
		ok: bool
		if value, ok = wire.parse(word); ok {
			return
		}
		kind = "JSON"
	}
	return nil, fmt.aprintf("%s must be %s, not %s", name, kind, word)
}

@(private)
TIME_KIND :: "a time such as 30s, 5m or 1h"

@(private)
one_of :: proc(options: []wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	for each, i in options {
		fmt.sbprintf(&b, "%s%s", " or " if i > 0 && i == len(options) - 1 else ", " if i > 0 else "", each.(string) or_else "")
	}
	return strings.to_string(b)
}

// whole_call is what the act's procedure is given: what was said, and for the
// rest what it says is usual.
@(private)
whole_call :: proc(act: ^Act, given: json.Object) -> string {
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	for it in act.takes {
		value, there := given[it.name]
		if _, is_null := value.(json.Null); !there || is_null {
			value = it.usual
		}
		if value != nil {
			wire.member(&b, it.name)
			wire.encode(&b, value)
		}
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b)
}

// takes_of is how what an act takes is typed: ID [WHY] [days=N].
@(private)
takes_of :: proc(act: ^Act) -> string {
	b := strings.builder_make(context.temp_allocator)
	for it, i in act.takes {
		type, options := type_of(it.schema), wire.array(it.schema, "enum")
		kind := strings.to_upper(it.name, context.temp_allocator)
		if len(options) > 0 {
			kind = strings.join(names_among(options), "|", context.temp_allocator)
		} else if type == "boolean" {
			kind = "on|off"
		}
		strings.write_string(&b, " " if i > 0 else "")
		switch {
		case it.needed:
			strings.write_string(&b, kind)
		case is_placed(act, i):
			fmt.sbprintf(&b, "[%s]", kind)
		case:
			switch {
			case type == "integer" || type == "number":
				kind = "N"
			case it.schema["pattern"] != nil:
				kind = "30s"
			case kind == strings.to_upper(it.name, context.temp_allocator):
				kind = "…"
			}
			fmt.sbprintf(&b, "[%s=%s]", it.name, kind)
		}
	}
	return strings.to_string(b)
}

@(private)
names_among :: proc(options: []wire.Value) -> []string {
	names := make([]string, len(options), context.temp_allocator)
	for each, i in options {
		names[i] = each.(string) or_else ""
	}
	return names
}

@(private)
usage_of :: proc(act: ^Act) -> string {
	takes := takes_of(act)
	return fmt.tprintf("/%s%s%s: %s", act.command, " " if takes != "" else "", takes, first_sentence(act.about))
}

// usage is a line for each thing that a command does.
@(private)
usage :: proc(c: ^Cell, command: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for &a in c.acts {
		if word, _, _ := strings.partition(a.command, " "); word == command {
			fmt.sbprintln(&b, usage_of(&a))
		}
	}
	return strings.trim_right_space(strings.to_string(b))
}

// words_of is what a client offers behind a command: the first words of what it
// does, and how the whole is typed.
@(private)
words_of :: proc(c: ^Cell, command: string) -> (hint: string, words: [][2]string) {
	b := strings.builder_make()
	found := make([dynamic][2]string)
	for &a in c.acts {
		word, _, more := strings.partition(a.command, " ")
		if word != command {
			continue
		}
		typed := strings.trim_space(fmt.tprintf("%s %s", more, takes_of(&a)))
		if typed != "" {
			fmt.sbprintf(&b, "%s%s", " | " if strings.builder_len(b) > 0 else "", typed)
		}
		if more != "" {
			append(&found, [2]string{strings.clone(more), strings.clone(first_sentence(a.about))})
		} else if len(a.takes) == 1 {
			// The one word it takes may be of a few.
			for each in names_among(wire.array(a.takes[0].schema, "enum")) {
				append(&found, [2]string{strings.clone(each), ""})
			}
		}
	}
	return strings.to_string(b), found[:]
}
