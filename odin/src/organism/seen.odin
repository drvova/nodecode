package organism

import "../sys"
import "core:crypto/hash"
import "core:fmt"
import "core:strings"
import "core:sync"

// What a session's code last saw in the files it read whole or wrote, so that
// it does not overwrite what somebody else put there since. The code of a cell
// has no part in it: the model did not see what that read.

@(private = "file")
SEEN_FILES :: 500
// Of a longer file only the digest is kept, and of one past the second nothing.
@(private = "file")
SEEN_TEXT :: 256_000
@(private = "file")
SEEN_BYTES :: 16_000_000
@(private = "file")
CHANGED_LINES :: 40

@(private)
Seen :: struct {
	digest: [32]byte,
	text:   string,
	whole:  bool,
	// Counts up with each use of any.
	used:   int,
}

// file_key is a file by what the system takes for the same one.
@(private = "file")
file_key :: proc(path: string) -> string {
	whole, there := sys.real_path(path)
	if !there {
		whole = path
	}
	when ODIN_OS == .Windows {
		return strings.to_lower(whole, context.temp_allocator)
	} else {
		return whole
	}
}

@(private = "file")
forget_seen :: proc(seat: ^Seat, key: string) {
	if old, there := seat.seen[key]; there {
		name, _ := delete_key(&seat.seen, key)
		delete(name)
		delete(old.text)
	}
}

// saw notes what a file holds as the session knows it now.
@(private)
saw :: proc(e: ^Eval, path, text: string) {
	if e.cell != nil {
		return
	}
	key := file_key(path)
	now := Seen{whole = len(text) <= SEEN_TEXT}
	hash.hash_string_to_buffer(.SHA256, text, now.digest[:])
	seat := e.seat
	sync.guard(&seat.lock)
	forget_seen(seat, key)
	if len(text) > SEEN_BYTES {
		return
	}
	if len(seat.seen) >= SEEN_FILES {
		oldest: string
		for other, s in seat.seen {
			if oldest == "" || s.used < seat.seen[oldest].used {
				oldest = other
			}
		}
		forget_seen(seat, oldest)
	}
	if now.whole {
		now.text = strings.clone(text)
	}
	seat.looks += 1
	now.used = seat.looks
	seat.seen[strings.clone(key)] = now
}

// changed_unseen is why a file must not be replaced yet: it holds something that
// the session has not seen, which this tells and which counts as seen from now on.
@(private)
changed_unseen :: proc(e: ^Eval, path, target, now: string) -> (why: string) {
	if e.cell != nil || len(now) > SEEN_BYTES {
		return ""
	}
	before: string
	known: bool
	{
		digest: [32]byte
		hash.hash_string_to_buffer(.SHA256, now, digest[:])
		sync.guard(&e.seat.lock)
		seen, there := e.seat.seen[file_key(target)]
		if !there || seen.digest == digest {
			return ""
		}
		before, known = strings.clone(seen.text, context.temp_allocator), seen.whole
	}
	saw(e, target, now)
	diff: string
	added, removed: int
	if known && len(now) <= SEEN_TEXT {
		diff, added, removed = line_diff(before, now, CHANGED_LINES)
	}
	defer delete(diff)
	if diff == "" {
		return fmt.tprintf("%s changed since you last saw it, so it was not written. Write it again to replace it, or edit the new text.", path)
	}
	return fmt.tprintf("%s changed since you last saw it (+%d -%d), so it was not written. What changed:\n%sWrite it again to replace it, or edit the new text.", path, added, removed, diff)
}

// forget_all_seen begins anew. The caller holds the seat's lock.
@(private)
forget_all_seen :: proc(seat: ^Seat) {
	for key, s in seat.seen {
		delete(key)
		delete(s.text)
	}
	clear(&seat.seen)
}
