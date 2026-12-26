package gateway

import "../channel"
import "../home"
import "../organism"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"

// What a setting is made of: each type with how the config has it and how what a
// person typed gets there.

@(private)
Setting_Type :: enum {
	text,
	toggle,
	choice,
	number,
	list,
	// Never told: only whether there is one.
	secret,
	// PROVIDER/MODEL.
	model,
	// An object, or a list of other things than words: for the file alone.
	file,
}

@(private, rodata)
SETTING_TYPES := [Setting_Type]struct {
	// Reads what the config has of one, where that is not its value as text.
	look:  proc(s: ^Setting, h: home.Home, path: []string, value: wire.Value),
	// Writes what was typed as the config's value, or says why it is none.
	write: proc(b: ^strings.Builder, s: Setting, text: string) -> (problem: string),
	// Or saves it all by itself; no text is the default back.
	save:  proc(h: home.Home, root: string, section: Section, s: Setting, text: string) -> (problem: string),
} {
	.text   = {write = write_text},
	.toggle = {write = write_toggle},
	.choice = {look = look_at_choice, write = write_choice},
	.number = {write = write_number},
	.list   = {write = write_list},
	.secret = {look = look_at_secret, save = save_secret},
	.model  = {look = look_at_model, save = save_model},
	.file   = {look = look_at_file, save = refuse_file},
}

@(private)
write_text :: proc(b: ^strings.Builder, _: Setting, text: string) -> (problem: string) {
	wire.quote(b, text)
	return
}

@(private)
write_toggle :: proc(b: ^strings.Builder, s: Setting, text: string) -> (problem: string) {
	if text != "true" && text != "false" {
		return fmt.tprintf("%s is true or false", s.id)
	}
	strings.write_string(b, text)
	return
}

@(private)
write_choice :: proc(b: ^strings.Builder, s: Setting, text: string) -> (problem: string) {
	if !slice.contains(s.options, text) {
		return fmt.tprintf("%s is one of %s", s.label, strings.join(s.options, ", ", context.temp_allocator))
	}
	return write_text(b, s, text)
}

@(private)
write_number :: proc(b: ^strings.Builder, s: Setting, text: string) -> (problem: string) {
	if n, whole := strconv.parse_int(text, 10); whole {
		if s.schema == nil && n < s.least {
			return fmt.tprintf("%s must be at least %d", s.label, s.least)
		}
		fmt.sbprint(b, n)
	} else if x, ok := strconv.parse_f64(text); ok && organism.type_of(s.schema) == "number" {
		fmt.sbprint(b, x)
	} else {
		return "Enter a whole number; nothing was saved."
	}
	return
}

@(private)
write_list :: proc(b: ^strings.Builder, _: Setting, text: string) -> (problem: string) {
	words := strings.fields_proc(text, proc(r: rune) -> bool {return r == ',' || strings.is_space(r)}, context.temp_allocator)
	if len(words) == 0 {
		return
	}
	strings.write_byte(b, '[')
	for word in words {
		wire.comma(b)
		wire.quote(b, word)
	}
	strings.write_byte(b, ']')
	return
}

@(private)
look_at_choice :: proc(s: ^Setting, h: home.Home, path: []string, value: wire.Value) {
	s.set = value != nil
	s.value = text_of(value) if s.set else s.usual
	if s.options == nil {
		// The rungs a model has are its own.
		model := wire.at(h.config, ..path[:len(path) - 1])
		p, _ := home.described(h, wire.str(model, "provider"), wire.str(model, "model"))
		if p.id != "" {
			s.options = home.ladder(p)
		}
	}
}

@(private)
look_at_secret :: proc(s: ^Setting, h: home.Home, path: []string, _: wire.Value) {
	section, key := wire.at(h.config, ..path[:len(path) - 1]), path[len(path) - 1]
	s.set = wire.str(section, fmt.tprintf("%s_file", key)) != "" || wire.str(section, fmt.tprintf("%s_env", key)) != ""
	if variable := wire.str(s.schema, "env"); s.set || variable != "" && os.get_env(variable, context.temp_allocator) != "" {
		s.value = "set"
	}
}

@(private)
save_secret :: proc(h: home.Home, root: string, section: Section, s: Setting, text: string) -> (problem: string) {
	path := path_of(s)
	key := path[len(path) - 1]
	if text == "" {
		return home.save(h, home.CONFIG, {path = {"cells", section.cell, fmt.tprintf("%s_file", key)}}, {path = {"cells", section.cell, fmt.tprintf("%s_env", key)}})
	}
	if strings.contains_any(text, " \t\r\n") {
		return "a secret is one word"
	}
	return keep_secret(h, channel.folder_of(root, context.temp_allocator) if section.channel else fmt.tprintf("%s/odin/secrets", root), section.cell, key, text)
}

@(private)
look_at_model :: proc(s: ^Setting, _: home.Home, _: []string, value: wire.Value) {
	provider, model := wire.str(value, "provider"), wire.str(value, "model")
	if s.set = provider != "" && model != ""; s.set {
		s.value = fmt.tprintf("%s/%s", provider, model)
	}
}

@(private)
save_model :: proc(h: home.Home, _: string, _: Section, s: Setting, text: string) -> (problem: string) {
	path := path_of(s)
	if text == "" {
		return home.save(h, home.CONFIG, {path = path})
	}
	provider, _, model := strings.partition(text, "/")
	if provider == "" || model == "" {
		return "name it as PROVIDER/MODEL"
	}
	if _, problem = home.described(h, provider, model); problem != "" {
		return
	}
	member :: proc(path: []string, name: string) -> []string {
		return slice.concatenate([][]string{path, {name}}, context.temp_allocator)
	}
	// How hard the last one was to think says nothing about this one.
	return home.save(h, home.CONFIG, {member(path, "provider"), wire.quoted(provider)}, {member(path, "model"), wire.quoted(model)}, {path = member(path, "effort")})
}

@(private)
look_at_file :: proc(s: ^Setting, _: home.Home, _: []string, value: wire.Value) {
	s.set = value != nil
	s.value = "in config.jsonc" if s.set else ""
}

@(private)
refuse_file :: proc(h: home.Home, _: string, _: Section, s: Setting, _: string) -> (problem: string) {
	return fmt.tprintf("%s is for the file itself: %s", s.id, home.path(h, home.CONFIG, context.temp_allocator))
}
