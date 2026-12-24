package adopt

import "../history"
import "../store"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:time"

// Other agents' conversations, as prompts and answers with their own times.
// They come in two forms: a file of JSON lines, one to a message or one to a
// session, and a database with a table of sessions and one of messages. Names
// of members and columns are matched, and a store that has none of them is said
// not to be read.
//
// What tools did is left out, since nothing here did it, and so is a prompt
// that was never answered.

@(private)
MOST_LINES :: 20000
@(private)
SESSION_BUDGET :: 200

@(private)
Conversation :: struct {
	using origin:      Origin,
	id, title, folder: string,
	exchanges:         []history.Exchange,
	// Prompts nobody answered.
	dropped:           int,
}

@(private)
Said :: struct {
	role, text: string,
	at:         f64,
}

@(private)
read_conversations :: proc(source: ^Source, budget: int) {
	Stored :: struct {
		path: string,
		at:   time.Time,
	}
	all := make([dynamic]Stored)
	left := 4000
	look :: proc(source: ^Source, all: ^[dynamic]Stored, folder: string, depth: int, left: ^int) {
		if depth > DEEPEST + 2 || left^ <= 0 {
			return
		}
		files, folders := entries(folder)
		for name in files {
			left^ -= 1
			if is_database(name) || strings.has_suffix(name, ".jsonl") {
				path := fmt.aprintf("%s/%s", folder, name)
				append(all, Stored{path, changed(path)})
			}
		}
		for name in folders {
			if !is_skipped(source, name) {
				look(source, all, fmt.aprintf("%s/%s", folder, name), depth + 1, left)
			}
		}
	}
	for root in source.roots {
		if os.is_directory(root) {
			look(source, &all, root, 0, &left)
		}
	}
	slice.stable_sort_by(all[:], proc(a, b: Stored) -> bool {return time.diff(b.at, a.at) > 0})
	for stored in all {
		room := budget - len(source.conversations)
		if room <= 0 {
			return
		}
		origin := Origin{source.name, from_root(source, stored.path)}
		if is_database(stored.path) {
			if problem := read_database(source, stored.path, origin, room); problem != "" {
				append(&source.notes, fmt.aprintf("%s: %s", origin.at, problem))
			}
		} else {
			read_lines(source, stored.path, origin, room)
		}
	}
}

@(private)
is_database :: proc(name: string) -> bool {
	return strings.has_suffix(name, ".db") || strings.has_suffix(name, ".sqlite") || strings.has_suffix(name, ".sqlite3")
}

// seconds reads a time: since 1970, in milliseconds when it is too large for
// seconds, or written out.
@(private)
seconds :: proc(value: wire.Value) -> f64 {
	if n, ok := number(value); ok {
		return n / 1000 if n > 1e11 else n
	}
	return seconds_of(wire.str(value))
}

@(private)
seconds_of :: proc(text: string) -> f64 {
	if n, ok := strconv.parse_f64(text); ok {
		return n / 1000 if n > 1e11 else n
	}
	if at, read := time.rfc3339_to_time_utc(text); read > 0 {
		return f64(time.to_unix_nanoseconds(at)) / 1e9
	}
	return 0
}

@(private)
stamp :: proc(at: f64) -> string {
	if at <= 0 {
		return ""
	}
	when_said := time.unix(i64(at), i64((at - f64(i64(at))) * 1e9))
	year, month, date := time.date(when_said)
	hour, minute, second, nanos := time.precise_clock_from_time(when_said)
	return fmt.aprintf("%04d-%02d-%02dT%02d:%02d:%02d.%03dZ", year, int(month), date, hour, minute, second, nanos / 1_000_000)
}

// said_in is what a person saw of a message: a text, or the texts among its
// parts. What a tool was given or gave back is not among them.
@(private)
said_in :: proc(value: wire.Value) -> string {
	if text := strings.trim_space(wire.str(value)); text != "" {
		if text[0] == '[' && strings.contains(text, `"type"`) {
			if parts, ok := wire.parse(text); ok && len(wire.array(parts)) > 0 {
				return said_in(parts)
			}
		}
		return text
	}
	if wire.is_object(value) {
		index := index_of(value)
		if text := first(index, "text"); text != "" {
			return text
		}
		return said_in(index["content"] if "content" in index else index["parts"])
	}
	texts := make([dynamic]string)
	for part in wire.array(value) {
		text := wire.str(part)
		if text == "" && slice.contains([]string{"", "text", "input_text", "output_text"}, wire.str(part, "type")) {
			text = first(index_of(part), "text", "content", "inputtext")
		}
		if strings.trim_space(text) != "" {
			append(&texts, text)
		}
	}
	return strings.join(texts[:], "\n")
}

// What an agent puts in the person's place.
@(private)
NOT_TYPED := []string{"<environment_context>", "<user_instructions>", "<command-", "<local-command-", "<system-reminder>", "# AGENTS.md instructions for", "[Note:"}

// converse folds messages into exchanges: what the person said up to an answer,
// and all that was answered before they said more.
@(private)
converse :: proc(source: ^Source, origin: Origin, id, title, folder, model: string, messages: []Said) {
	talk := Conversation {
		origin = origin,
		id     = session_id(source.name, id),
		title  = strings.clone(title),
		folder = strings.clone(folder),
	}
	exchanges := make([dynamic]history.Exchange)
	asked, answered: [dynamic]string
	asked_at, answered_at, last: f64
	settle :: proc(talk: ^Conversation, exchanges: ^[dynamic]history.Exchange, asked, answered: ^[dynamic]string, asked_at, answered_at: ^f64, last: f64, model: string) {
		if len(asked) > 0 && len(answered) > 0 {
			began := asked_at^ if asked_at^ > 0 else last
			append(exchanges, history.Exchange{strings.join(asked[:], "\n\n"), strings.join(answered[:], "\n\n"), strings.clone(model), stamp(began), stamp(max(began, answered_at^))})
		} else if len(asked) > 0 {
			talk.dropped += 1
		}
		clear(asked)
		clear(answered)
		asked_at^, answered_at^ = 0, 0
	}
	for m in messages {
		last = max(last, m.at)
		switch {
		case m.text == "":
		case m.role == "user":
			typed := true
			for mark in NOT_TYPED {
				typed &&= !strings.has_prefix(m.text, mark)
			}
			if !typed {
				continue
			}
			if len(answered) > 0 {
				settle(&talk, &exchanges, &asked, &answered, &asked_at, &answered_at, last, model)
			}
			append(&asked, m.text)
			asked_at = m.at if asked_at == 0 else asked_at
		case m.role == "assistant" && len(asked) > 0:
			append(&answered, m.text)
			answered_at = max(answered_at, m.at)
		}
	}
	settle(&talk, &exchanges, &asked, &answered, &asked_at, &answered_at, last, model)
	talk.exchanges = exchanges[:]
	if len(exchanges) > 0 {
		append(&source.conversations, talk)
	}
}

// session_id is the id a conversation has here, the same each time it is read.
@(private)
session_id :: proc(name, id: string) -> string {
	b := strings.builder_make()
	strings.write_string(&b, "s-")
	for c in fmt.tprintf("%s-%s", base_of(name), id) {
		switch c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '_':
			strings.write_rune(&b, c)
		case:
			strings.write_byte(&b, '-')
		}
	}
	text := strings.to_string(b)
	return text[:min(len(text), 64)]
}

// message_of is what one line says. Its message may be a member of it.
@(private)
message_of :: proc(line: wire.Value) -> (m: Said) {
	index := index_of(line)
	inner: Index
	for name in ([]string{"message", "payload", "msg", "data"}) {
		if wire.is_object(index[name]) {
			inner = index_of(index[name])
			break
		}
	}
	for one in ([]Index{index, inner}) {
		if m.role == "" {
			m.role = first(one, "role")
			if kind := first(one, "type"); m.role == "" && (kind == "user" || kind == "assistant") {
				m.role = kind
			}
		}
		for name in ([]string{"timestamp", "at", "time", "createdat"}) {
			if m.at == 0 {
				m.at = seconds(one[name])
			}
		}
	}
	for one in ([]Index{inner, index}) {
		for name in ([]string{"content", "text", "parts", "message"}) {
			if m.text == "" && name in one {
				m.text = strings.clone(said_in(one[name]))
			}
		}
	}
	return
}

@(private)
read_lines :: proc(source: ^Source, path: string, origin: Origin, budget: int) {
	reading, scratch: virtual.Arena
	defer virtual.arena_destroy(&reading)
	defer virtual.arena_destroy(&scratch)
	data, err := os.read_entire_file(path, virtual.arena_allocator(&reading))
	if err != nil {
		append(&source.notes, fmt.aprintf("%s cannot be read: %v", origin.at, err))
		return
	}
	keep, brief := context.allocator, virtual.arena_allocator(&scratch)
	messages := make([dynamic]Said)
	id, folder, model: string
	count, sessions := 0, 0
	rest := string(data)
	for raw in strings.split_lines_iterator(&rest) {
		if count += 1; count > MOST_LINES {
			append(&source.notes, fmt.aprintf("%s is read up to line %d", origin.at, MOST_LINES))
			break
		}
		context.allocator = brief
		defer free_all(brief)
		// A live one may end in the middle of a line.
		line, ok := wire.parse(raw)
		if !ok || !wire.is_object(line) {
			continue
		}
		if side, _ := wire.at(line, "isSidechain").(bool); side {
			// A helper's, under its parent's id.
			continue
		}
		if meta, _ := wire.at(line, "isMeta").(bool); meta {
			continue
		}
		index := index_of(line)
		if listed := wire.array(index["messages"]); listed != nil {
			whole := make([]Said, len(listed))
			for message, i in listed {
				whole[i] = message_of(message)
			}
			name := first(index, "id", "sessionid")
			title, cwd, ran := first(index, "title"), first(index, "cwd"), first(index, "model")
			context.allocator = keep
			sessions += 1
			converse(source, origin, name if name != "" else fmt.tprintf("%s-%d", base_of(path), sessions), title, cwd, ran, whole)
			if sessions >= budget {
				return
			}
			continue
		}
		m := message_of(line)
		inner := index_of(index["message"] if wire.is_object(index["message"]) else index["payload"])
		context.allocator = keep
		m.role = strings.clone(m.role)
		m.text = strings.clone(m.text)
		append(&messages, m)
		if id == "" {
			// Codex names the session in what its first line holds.
			id = strings.clone(first(index, "sessionid") if first(index, "type") != "session_meta" else first(inner, "id"))
		}
		if folder == "" {
			folder = strings.clone(first(index, "cwd") if first(index, "cwd") != "" else first(inner, "cwd"))
		}
		if said := first(inner, "model"); said != "" && said != model {
			model = strings.clone(said)
		}
	}
	if len(messages) > 0 {
		stem := base_of(path)
		converse(source, origin, id if id != "" else stem[:len(stem) - len(".jsonl")], "", folder, model, messages[:])
	}
}

@(private)
column_with :: proc(columns: []string, word: string) -> string {
	for column in columns {
		if strings.contains(folded_key(column), word) {
			return column
		}
	}
	return ""
}

@(private)
read_database :: proc(source: ^Source, path: string, origin: Origin, budget: int) -> (problem: string) {
	db: ^store.Store
	if db, problem = store.look(path); problem != "" {
		return
	}
	defer store.close(db)
	tables: []string
	if tables, problem = tables_of(db); problem != "" {
		return
	}
	sessions, messages := column_named(tables, "sessions", "session"), column_named(tables, "messages", "message")
	if sessions == "" || messages == "" {
		// Nearly every agent keeps other databases beside that of its conversations.
		return ""
	}
	columns_of :: proc(db: ^store.Store, table: string) -> []string {
		found, _ := store.rows(db, fmt.tprintf("pragma table_info(%s)", quoted_name(table)))
		names := make([]string, len(found))
		for row, i in found {
			names[i] = row[1]
		}
		return names
	}
	of, in_message := columns_of(db, sessions), columns_of(db, messages)
	id := column_named(of, "id", "sessionid")
	started := column_named(of, "startedat", "createdat", "created", "time", "timestamp")
	started = started if started != "" else column_with(of, "created")
	reference := column_with(in_message, "session")
	role := column_named(in_message, "role", "sender", "kind", "type")
	content := column_named(in_message, "content", "text", "body", "parts", "data")
	at := column_named(in_message, "timestamp", "createdat", "created", "time", "at")
	at = at if at != "" else column_with(in_message, "created")
	if id == "" || reference == "" || role == "" || content == "" {
		return "its conversations are in a form that is not read"
	}
	found: [][]string
	found, problem = store.rows(db, fmt.tprintf("select %s, %s, %s, %s from %s order by %s desc",
		quoted_name(id), quoted_name(column_named(of, "title", "summary", "name")), quoted_name(column_named(of, "model", "modelid")),
		quoted_name(column_named(of, "cwd", "directory", "path", "workdir")), quoted_name(sessions), quoted_name(started if started != "" else id)))
	if problem != "" {
		return
	}
	before := len(source.conversations)
	for row in found {
		if len(source.conversations) - before >= budget {
			break
		}
		order := quoted_name(at) if at != "" else "rowid"
		lines: [][]string
		if lines, problem = store.rows(db, fmt.tprintf("select %s, %s, %s from %s where %s = ? order by %s, rowid", quoted_name(role), quoted_name(content), quoted_name(at), quoted_name(messages), quoted_name(reference), order), row[0]); problem != "" {
			return
		}
		said := make([]Said, len(lines))
		for line, i in lines {
			said[i] = {strings.to_lower(line[0]), said_in(json.String(line[1])), seconds_of(line[2])}
		}
		model := row[2]
		if strings.has_prefix(model, "{") {
			value, _ := wire.parse(model)
			model = first(index_of(value), "id", "modelid", "model")
		}
		converse(source, origin, row[0], row[1], row[3], model, said)
	}
	return ""
}
