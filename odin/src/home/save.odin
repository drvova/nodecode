package home

import "../wire"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:sys/posix"

// What sign-in and /models write of the files shared with the Lisp build.

@(private)
save_lock: sync.Mutex

Change :: struct {
	path:  []string,
	// JSON; empty takes the member out.
	value: string,
}

CONFIG :: "config.jsonc"
AUTH :: "auth.json"

// save changes members of a settings file and nothing else in it, all of them
// or none.
save :: proc(home: Home, name: string, changes: ..Change) -> (problem: string) {
	sync.guard(&save_lock)
	file := path(home, name, context.temp_allocator)
	text := ""
	if os.exists(file) {
		data, err := os.read_entire_file(file, context.temp_allocator)
		if err != nil {
			return fmt.aprintf("%s cannot be read: %v", file, err)
		}
		text = string(data)
	}
	for change in changes {
		ok: bool
		if change.value == "" {
			text, ok = wire.remove(text, ..change.path, allocator = context.temp_allocator)
		} else {
			text, ok = wire.set(text, change.value, ..change.path, allocator = context.temp_allocator)
		}
		if !ok {
			return fmt.aprintf("%s is not written: %s cannot be set in it", file, strings.join(change.path, ".", context.temp_allocator))
		}
	}
	if whole, ok := wire.parse(text, name == CONFIG, context.temp_allocator); !ok || !wire.is_object(whole) {
		return fmt.aprintf("%s is not written: it is not a JSON object", file)
	}
	return write_private(file, text)
}

// choose_default makes a model the one new sessions run on.
choose_default :: proc(home: Home, provider, model: string) -> (problem: string) {
	return save(home, CONFIG, {{"general", "default_model", "provider"}, quoted(provider)}, {{"general", "default_model", "model"}, quoted(model)})
}

quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, text)
	return strings.to_string(b)
}

// write_private replaces a file whole, for its owner's eyes only. Where a link
// stands, it is the file it leads to.
@(private)
write_private :: proc(file, text: string) -> (problem: string) {
	target := file
	if whole := posix.realpath(strings.clone_to_cstring(file, context.temp_allocator), nil); whole != nil {
		target = strings.clone(string(whole), context.temp_allocator)
		posix.free(rawptr(whole))
	}
	if folder := target[:max(0, strings.last_index_byte(target, '/'))]; !os.is_directory(folder) {
		if err := os.make_directory_all(folder, {.Read_User, .Write_User, .Execute_User}); err != nil {
			return fmt.aprintf("%s cannot be made: %v", folder, err)
		}
	}
	@(static)
	count: int
	beside := fmt.tprintf("%s.%d-%d.tmp", target, os.get_pid(), sync.atomic_add(&count, 1))
	err := os.write_entire_file(beside, text, {.Read_User, .Write_User})
	if err == nil {
		err = os.rename(beside, target)
	}
	if err != nil {
		os.remove(beside)
		return fmt.aprintf("%s cannot be written: %v", file, err)
	}
	return ""
}
