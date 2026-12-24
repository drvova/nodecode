package organism

import "../channel"
import "../vcs"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// The channels that come with the program. Their source is written among the
// cells when one is set up, and is from then on a cell like any other, but for a
// mark with its digest: while that holds, a newer program brings the newer one.

@(private)
Bundled :: struct {
	name:  string,
	files: []runtime.Load_Directory_File,
}

@(private)
BUNDLED := [?]Bundled {
	{"discord", #load_directory("../../cells/discord")},
	{"slack", #load_directory("../../cells/slack")},
	{"telegram", #load_directory("../../cells/telegram")},
}

@(private)
BUNDLED_MARK :: ".bundled"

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
		if !slice.contains(names[:], b.name) {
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
	for b in BUNDLED {
		if b.name == name && !os.exists(folder) {
			if problem = write_bundled(b, folder); problem == "" {
				problem = set_off(o, name, true)
			}
			if problem != "" {
				return
			}
			c := read_cell(o, name)
			c.state = .Off
			put_cell(o, c)
		}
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

@(private)
write_bundled :: proc(b: Bundled, folder: string) -> (problem: string) {
	if err := os.make_directory(folder); err != nil && !os.is_directory(folder) {
		return fmt.aprintf("%s cannot be made: %v", folder, err)
	}
	entries, _ := os.read_all_directory_by_path(folder, context.temp_allocator)
	for entry in entries {
		stays := entry.name == ".git"
		for file in shipped(b) {
			stays ||= file.name == entry.name
		}
		if !stays {
			os.remove_all(entry.fullpath)
		}
	}
	for file in shipped(b) {
		if problem = write_atomically(fmt.tprintf("%s/%s", folder, file.name), string(file.data)); problem != "" {
			return
		}
	}
	digest: string
	if digest, _, problem = digest_of(folder); problem != "" {
		return
	}
	if problem = write_atomically(fmt.tprintf("%s/%s", folder, BUNDLED_MARK), fmt.tprintf("%s\n%s\n", digest, whole_of(b))); problem == "" {
		// A failure costs the cell's history, and nothing else.
		vcs.commit(folder, "as it comes with nodecode")
	}
	return
}

@(private)
shipped :: proc(b: Bundled) -> []runtime.Load_Directory_File {
	files := make([dynamic]runtime.Load_Directory_File, context.temp_allocator)
	for file in b.files {
		if !strings.has_suffix(file.name, "_test.odin") {
			append(&files, file)
		}
	}
	return files[:]
}

// whole_of names what the program has of one.
@(private)
whole_of :: proc(b: Bundled) -> string {
	all := strings.builder_make(context.temp_allocator)
	for file in shipped(b) {
		fmt.sbprintf(&all, "%s\x00%d\x00%s", file.name, len(file.data), string(file.data))
	}
	return string(hex.encode(hash.hash_string(.SHA256, strings.to_string(all), context.temp_allocator), context.temp_allocator))
}

// renew_bundled brings those a person did not edit up to this program. The
// caller holds the lock.
@(private)
renew_bundled :: proc(o: ^Organism) -> (warning: string) {
	for b in BUNDLED {
		folder := fmt.tprintf("%s/%s", o.cells_folder, b.name)
		data, err := os.read_entire_file(fmt.tprintf("%s/%s", folder, BUNDLED_MARK), context.temp_allocator)
		if err != nil {
			continue
		}
		lines := strings.split_lines(string(data), context.temp_allocator)
		if len(lines) < 2 || lines[1] == whole_of(b) {
			continue
		}
		if now, _, _ := digest_of(folder); now != lines[0] {
			continue
		}
		if problem := write_bundled(b, folder); problem != "" {
			warning = fmt.aprintf("the cell %s is not brought up to date: %s", b.name, problem)
		}
	}
	return
}
