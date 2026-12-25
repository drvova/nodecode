package organism

import "../channel"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"

@(private)
is_channel :: proc(c: ^Cell) -> bool {
	return wire.at(c.manifest, "channel").(bool) or_else false
}

// access_text is the access settings of a channel as the config has them now,
// once they read as rules.
@(private)
access_text :: proc(o: ^Organism, c: ^Cell, running := false) -> (text, problem: string) {
	config: wire.Value
	if config, problem = settings_file(o, running); problem != "" {
		return
	}
	section := wire.at(config, "cells", c.name)
	if _, problem = channel.access(section); problem != "" {
		return "", fmt.aprintf("cells.%s in config.jsonc: %s", c.name, problem)
	}
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	for key in channel.KEYS {
		if value, found := wire.given(section, key); found {
			wire.member(&b, key)
			wire.encode(&b, value)
		}
	}
	strings.write_byte(&b, '}')
	return strings.to_string(b), ""
}

// Secret is one that a channel asks its operator for.
Secret :: struct {
	key, about: string,
}

// Form is what a person must do and give to join a chat.
Form :: struct {
	// {folder} in the cell.json stands for the cell's.
	steps:   string,
	secrets: []Secret,
}

// channels is the names of those that are here, and of those that could be.
channels :: proc(o: ^Organism) -> []string {
	sync.guard(&o.lock)
	names := make([dynamic]string)
	for name in cell_names(o) {
		c := read_cell(o, name)
		defer drop_cell(c)
		if is_channel(c) {
			append(&names, strings.clone(name))
		}
	}
	for b in BUNDLED {
		if b.channel && !slice.contains(names[:], b.name) {
			append(&names, b.name)
		}
	}
	slice.sort(names[:])
	return names[:]
}

// channel_form puts a channel's folder in place, off until its settings are
// there, and answers what it needs.
channel_form :: proc(o: ^Organism, name: string) -> (form: Form, problem: string) {
	sync.guard(&o.lock)
	folder := fmt.tprintf("%s/%s", o.cells_folder, name)
	if problem = bring(o, name); problem != "" {
		return
	}
	c := read_cell(o, name)
	defer drop_cell(c)
	if c.manifest == nil || !is_channel(c) {
		return {}, fmt.aprintf("%s is no channel: there is no cell of that name whose cell.json says \"channel\": true", name)
	}
	secrets := make([dynamic]Secret)
	settings := wire.at(c.manifest, "settings")
	// In the order of their need, which the steps tell of, not of the alphabet.
	for each in wire.array(c.manifest, "setup", "asks") {
		key := each.(string) or_else ""
		if type_of(wire.at(settings, key)) != "secret" {
			return {}, fmt.aprintf("the cell.json of %s: setup.asks names %q, which is no secret among its settings", name, key)
		}
		append(&secrets, Secret{strings.clone(key), strings.clone(wire.str(settings, key, "doc"))})
	}
	steps, _ := strings.replace_all(wire.str(c.manifest, "setup", "steps"), "{folder}", folder, context.temp_allocator)
	return {strings.clone(steps), secrets[:]}, ""
}
