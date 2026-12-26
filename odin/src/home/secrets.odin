package home

import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// Secret is a key or a token that nodecode holds, under the name a person knows.
Secret :: struct {
	name, value: string,
}

// Those that go on being bought anew push the oldest out.
MOST_SECRETS :: 200

@(private)
noted_lock: sync.Mutex
@(private)
noted: [dynamic]Secret
@(private)
noted_count: int

// note_secret keeps in mind, for as long as the process lives, what the model
// is not to read.
note_secret :: proc(name, value: string) {
	value := value
	value = strings.trim_space(value)
	if value == "" || value == NO_KEY {
		return
	}
	sync.guard(&noted_lock)
	for s in noted {
		if s.value == value {
			return
		}
	}
	context.allocator = runtime.heap_allocator()
	if noted == nil {
		noted = make([dynamic]Secret)
	}
	if len(noted) == MOST_SECRETS {
		delete(noted[0].name)
		delete(noted[0].value)
		ordered_remove(&noted, 0)
	}
	append(&noted, Secret{strings.clone(name), strings.clone(value)})
	sync.atomic_add(&noted_count, 1)
}

// secrets_moved is another number once there is one more.
secrets_moved :: proc() -> int {
	return sync.atomic_load(&noted_count)
}

// noted_secrets is the temp allocator's.
noted_secrets :: proc() -> []Secret {
	context.allocator = context.temp_allocator
	sync.guard(&noted_lock)
	found := slice.clone(noted[:])
	for &s in found {
		s = {strings.clone(s.name), strings.clone(s.value)}
	}
	return found
}

// note_secrets takes in the keys of a home's files, those not in use too.
note_secrets :: proc(home: Home) {
	for id, entry in wire.object(home.auth, "api_keys") {
		note_secret(key_name(id), wire.str(entry, "key"))
	}
	for id, accounts in wire.object(home.auth, "other_keys") {
		for _, entry in wire.object(accounts) {
			note_secret(key_name(id), wire.str(entry, "key"))
		}
	}
	for id, entry in wire.object(home.config, "providers") {
		if key := wire.str(entry, "api_key"); !strings.has_prefix(key, "!") {
			note_secret(key_name(id), key)
		}
	}
	for id in listed_secrets(home) {
		data, _ := os.read_entire_file(path(home, fmt.tprintf("secrets/providers.%s.api_key", id), context.temp_allocator), context.temp_allocator)
		line, _, _ := strings.partition(string(data), "\n")
		note_secret(key_name(id), line)
	}
}
