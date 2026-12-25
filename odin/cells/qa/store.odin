package qa

import "core:crypto"
import "core:encoding/hex"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"
import "nodecode:files"
import "nodecode:wire"

// The cell's three files, in its own folder. Each procedure is for who holds the
// lock, and answers in memory of the caller's.

// Window is since when is counted, when the last page went, or when counting
// began, and the nonce of the page to come.
Window :: struct {
	since: string,
	sent:  i64,
	nonce: string,
}

// Count is what is kept of a turn: no id, no text of a prompt, an answer or a failure.
Count :: struct {
	stage, ended: string,
	rounds:       []Round,
	calls:        []Call,
}

Round :: struct {
	provider, model:           string,
	input, output, cache_read: int,
}

Call :: struct {
	tool:         string,
	milliseconds: int,
	failed:       bool,
}

Note :: struct {
	id, at, session, provider, model: string,
	tool, symptom, note:              string,
	pushed:                           bool,
}

MOST_NOTES :: 200
NOTE_LENGTH :: 280
// A collector that takes nothing for a year must not fill the disk: past this
// no more turns are counted until a page went.
MOST_COUNTED :: 16 * 1024 * 1024

path_of :: proc(name: string) -> string {
	return fmt.tprintf("%s/%s", folder, name)
}

read_window :: proc() -> (w: Window, there: bool) {
	data, err := os.read_entire_file(path_of("window.json"), context.allocator)
	if err != nil || json.unmarshal(data, &w) != nil {
		return
	}
	return w, w.since != "" && w.nonce != ""
}

// opened is the window, which begins now when there is none.
opened :: proc() -> Window {
	w, there := read_window()
	if !there {
		forget_counts()
		w = {stamp(), time.time_to_unix(time.now()), fresh_nonce()}
		write_window(w)
	}
	return w
}

write_window :: proc(w: Window) {
	write_whole("window.json", w)
}

forget_counts :: proc() {
	if folder != "" {
		os.remove(path_of("window.json"))
		os.remove(path_of("turns.jsonl"))
	}
}

count_of :: proc(turn: wire.Value) -> Count {
	rounds := make([dynamic]Round)
	for r in wire.array(turn, "rounds") {
		append(&rounds, Round{public_name(wire.str(r, "provider")), public_name(wire.str(r, "model")), wire.integer(r, "input"), wire.integer(r, "output"), wire.integer(r, "cache_read")})
	}
	calls := make([dynamic]Call)
	for c in wire.array(turn, "calls") {
		append(&calls, Call{public_name(wire.str(c, "tool")), wire.integer(c, "milliseconds"), wire.at(c, "failed").(bool) or_else false})
	}
	return {wire.str(turn, "stage"), wire.str(turn, "ended"), rounds[:], calls[:]}
}

add_count :: proc(c: Count) {
	path := path_of("turns.jsonl")
	line, err := json.marshal(c)
	if info, stat_err := os.stat(path, context.temp_allocator); err != nil || stat_err == nil && info.size > MOST_COUNTED {
		return
	}
	file, open_err := os.open(path, {.Write, .Create, .Append}, {.Read_User, .Write_User})
	if open_err == nil {
		// The newline goes first, so that a line a crash cut short harms no other.
		os.write_string(file, strings.concatenate({"\n", string(line)}))
		os.close(file)
	}
}

// read_counts is the turns counted, and how many lines they are among.
read_counts :: proc() -> (counted: []Count, lines: int) {
	data, _ := os.read_entire_file(path_of("turns.jsonl"), context.allocator)
	found := make([dynamic]Count)
	rest := string(data)
	for line in strings.split_lines_iterator(&rest) {
		lines += 1
		c: Count
		if line != "" && json.unmarshal_string(line, &c) == nil {
			append(&found, c)
		}
	}
	return found[:], lines
}

// drop_counts takes the first lines out.
drop_counts :: proc(lines: int) {
	data, _ := os.read_entire_file(path_of("turns.jsonl"), context.allocator)
	all := strings.split_lines(string(data))
	write_text("turns.jsonl", strings.join(all[min(lines, len(all)):], "\n"))
}

// read_notes is every note, the newest first.
read_notes :: proc() -> (notes: []Note) {
	if data, err := os.read_entire_file(path_of("notes.json"), context.allocator); err == nil {
		json.unmarshal(data, &notes)
	}
	return
}

noted_since :: proc(since: string) -> []Note {
	found := make([dynamic]Note)
	for n in read_notes() {
		if since < n.at {
			append(&found, n)
		}
	}
	return found[:]
}

add_note :: proc(n: Note) {
	n := n
	n.id = fresh_nonce()
	all := make([dynamic]Note)
	append(&all, n)
	append(&all, ..read_notes())
	write_notes(all[:min(len(all), MOST_NOTES)])
}

write_notes :: proc(notes: []Note) {
	write_whole("notes.json", notes)
}

write_whole :: proc(name: string, value: any) {
	if data, err := json.marshal(value); err == nil {
		write_text(name, string(data))
	}
}

write_text :: proc(name, text: string) {
	fresh := fmt.tprintf("%s.new", path_of(name))
	if folder != "" && os.write_entire_file(fresh, transmute([]byte)text) == nil {
		files.replace(fresh, path_of(name))
	}
}

// stamp is now, as the log writes its times.
stamp :: proc() -> string {
	now := time.now()
	text, _ := time.time_to_rfc3339(now, 0, false, context.temp_allocator)
	return fmt.aprintf("%s.%03dZ", strings.trim_suffix(text, "Z"), time.time_to_unix_nano(now) / 1_000_000 % 1000)
}

// fresh_nonce is all the identity a page has.
fresh_nonce :: proc() -> string {
	bytes: [16]byte
	crypto.rand_bytes(bytes[:])
	return string(hex.encode(bytes[:]))
}
