package organism

import "../../sdk/nc"
import "../knowledge"
import "../sys"
import "../git"
import "../wire"
import "core:fmt"
import "core:odin/tokenizer"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// The manual's topics, for what is too long to stand in every request.
@(private)
MANUAL := [?][2]string{{"cells", #load("cells.md", string)}}

// requested carries out one of nc's verbs, on the code's own thread.
@(private)
requested :: proc(e: ^Eval, verb: nc.Verb, arguments: []string) -> (text, problem: string) {
	seat, o := e.seat, e.seat.organism
	forked: bool
	{
		sync.guard(&seat.lock)
		forked = seat.forked
	}
	#partial switch verb {
	case .Fork, .Forget, .Cell_Make, .Cell_Port, .Cell_Agree, .Cell_On, .Cell_Off, .Rollback:
		if forked {
			return "", "this is a fork, which cannot fork, nor change what is kept but by a memory or a skill. Say in your answer what should be done"
		}
	}
	arguments := arguments
	#partial switch verb {
	case .Hear, .Outgoing, .Delivered, .Channel_State:
		if e.cell == nil || !is_channel(e.cell) {
			return "", "only a channel speaks for a chat"
		}
		if verb == .Hear {
			// As the config is at this message. Without the lock: the cell may be being turned off.
			rules: string
			if rules, problem = access_text(o, e.cell, true); problem != "" {
				return
			}
			joined := make([dynamic]string, 0, len(arguments) + 1, context.temp_allocator)
			append(&joined, rules)
			append(&joined, ..arguments)
			arguments = joined[:]
		}
	case .Session_Begin, .Session_Prompt, .Session_Stop:
		if e.cell == nil {
			return "", "only a cell begins, prompts and stops sessions; for the task at hand there is nc.fork"
		}
	case .Submit:
		if e.cell != nil && is_channel(e.cell) {
			return "", "a channel's cell hands over what it hears with nc.hear, which goes by the access settings"
		}
	}
	if verb == .Plan {
		if forked {
			// The plan on the screen is the session's.
			return "", ""
		}
		arguments = did_plan(e, arguments)
	}
	switch verb {
	case .Ask, .Fork, .Submit, .Session, .Notice, .Row, .Hear, .Outgoing, .Delivered, .Channel_State, .Session_Begin, .Session_Prompt, .Session_Stop, .Session_About, .Sessions, .Turn_About, .Session_Files, .Plan:
		memory: Memory
		{
			sync.guard(&seat.lock)
			if memory = seat.memory; memory.request == nil {
				return "", "there is no session behind this"
			}
			seat.requests += 1
		}
		waits := verb == .Ask || verb == .Fork
		if waits {
			sync.atomic_store(&e.waiting, true)
		}
		began := time.tick_now()
		text, problem = memory.request(memory.data, e.cell.name if e.cell != nil else "", verb, arguments, &e.cancel)
		if waits {
			sync.atomic_store(&e.waiting, false)
		}
		if verb == .Ask {
			did(e, {kind = .Asked, what = fmt.tprintf("%s · %s", one_line(arguments[0], DIFF_COLUMNS / 2), text if text != "" else "no answer"), took = time.tick_since(began)})
		}
		sync.guard(&seat.lock)
		seat.requests -= 1
		return
	case .Setting:
		cell, _, key := strings.partition(arguments[0], ".")
		if key == "" {
			if e.cell == nil {
				return "", "outside a cell a setting is named CELL.KEY"
			}
			// Without the lock: a cell asks this as it is being turned on or off.
			return setting(o, e.cell, cell, true)
		}
		sync.guard(&o.lock)
		c := cell_named(o, cell)
		if c == nil {
			return "", fmt.aprintf("there is no cell %s", cell)
		}
		if type_of(wire.at(c.manifest, "settings", key)) == "secret" {
			return "", fmt.aprintf("%s.%s is a secret, which only %s itself reads", cell, key, cell)
		}
		return setting(o, c, key, true)
	case .Settings:
		if e.cell == nil {
			return "", "only a cell has settings of its own"
		}
		return resolved_settings(o, e.cell, true)
	case .Http:
		return fetched(e, arguments[0], arguments[1], arguments[2], strconv.parse_int(arguments[3], 10) or_else 60, headers_of(arguments[4:]))
	case .Socket_Open:
		return open_socket(e, arguments[0], strconv.parse_int(arguments[1], 10) or_else 120, headers_of(arguments[2:]))
	case .Socket_Next:
		return heard(e.cell, arguments[0]), ""
	case .Socket_Send:
		return sent(e.cell, arguments[0], arguments[1]), ""
	case .Socket_Close:
		if s := socket(e.cell, arguments[0]); s != nil {
			end_socket(e.cell, s)
			let_go(e.cell, s)
		}
		return
	case .Release:
		sync.guard(&e.lock)
		#reverse for each, i in e.owned {
			if raw_data(each) == raw_data(arguments[0]) {
				unordered_remove(&e.owned, i)
				delete(each)
				break
			}
		}
		return
	case .Data:
		if e.cell == nil {
			return "", "only a cell has a folder of its own; keep state with nc.state_set"
		}
		return strings.clone(e.cell.tried_in) if e.cell.tried_in != "" else data_of(o, e.cell.name), ""
	case .Remember, .Skill:
		return remember(seat, {
			name = arguments[0], about = arguments[1], body = arguments[2], label = arguments[3],
			kind = .Memory if verb == .Remember else .Skill, type = arguments[4],
			project = project_of(seat.folder) if arguments[5] != "" else "",
		})
	case .Forget:
		said, ok := forget(seat, arguments[0])
		return said, "" if ok else said
	case .Index:
		return index_text(seat, arguments[0]), ""
	case .Help:
		return help(seat, arguments[0])
	case .Cells:
		return cells_text(o), ""
	case .Cell_Make:
		return cell_make(o, arguments[0], arguments[1])
	case .Cell_Port:
		return cell_port(o, resolved(seat, arguments[0]), arguments[1])
	case .Cell_On:
		if problem = disagreement(seat, arguments[0]); problem != "" {
			return
		}
		if text, problem = cell_on(o, arguments[0]); problem == "" {
			had_its_way(seat, arguments[0])
		}
		return
	case .Cell_Agree:
		return agree(e, arguments[0])
	case .Cell_Off:
		return cell_off(o, arguments[0])
	case .Generations:
		return generations_text(o), ""
	case .Rollback:
		number, _ := strconv.parse_int(arguments[0], 10)
		return rollback(o, number)
	}
	return "", "nodecode has no such verb"
}

// project_of is the repository a folder is in, or the folder itself.
project_of :: proc(folder: string) -> string {
	at := folder
	for len(at) > 1 {
		if git := fmt.tprintf("%s/.git", at); os.exists(git) {
			// A worktree that nodecode made is of the project it was made for.
			if strings.contains(at, "/odin/worktrees/") {
				text, _ := os.read_entire_file(git, context.temp_allocator)
				if whole, inside, _ := strings.partition(strings.trim_prefix(string(text), "gitdir: "), "/.git/worktrees/"); inside != "" {
					return whole
				}
			}
			return at
		}
		at = at[:max(strings.last_index_byte(at, '/'), 0)]
	}
	return folder
}

// entries is everything kept that a session in the folder may read. The caller
// holds the lock.
@(private)
entries :: proc(o: ^Organism, folder: string) -> []knowledge.Entry {
	context.allocator = context.temp_allocator
	all := slice.clone_to_dynamic(knowledge.read(o.memory))
	// A cell's folder may hold skills, which are there while it is on.
	for c in o.cells {
		if c.state == .On {
			knowledge.read_topic(&all, c.folder, c.name)
		}
	}
	project := project_of(folder)
	seen := make([dynamic]knowledge.Entry)
	for entry in all {
		if entry.project == "" || entry.project == project {
			append(&seen, entry)
		}
	}
	files, _ := read_layer(o)
	for file in files {
		path := fmt.aprintf("%s/%s.odin", o.layer, file.name)
		written: time.Time
		if info, err := os.stat(path, context.allocator); err == nil {
			written = info.modification_time
		}
		append(&seen, knowledge.Entry{name = file.name, about = signature(file.text), kind = .Definition, body = file.text, path = path, label = "layer", written = written})
	}
	return seen[:]
}

// index is what a conversation of the seat begins with, and which of what is
// gone it knows of.
index :: proc(seat: ^Seat) -> string {
	o := seat.organism
	sync.guard(&o.lock)
	config, _ := settings_file(o)
	return knowledge.index(entries(o, seat.folder), o.ledger, knowledge.settings_of(config))
}

// gone_count moves when an index given before may name what is not there now.
gone_count :: proc(o: ^Organism) -> int {
	return sync.atomic_load(&o.gone)
}

index_text :: proc(seat: ^Seat, text: string) -> string {
	o := seat.organism
	sync.guard(&o.lock)
	config, _ := settings_file(o)
	return knowledge.search(entries(o, seat.folder), text, o.ledger, knowledge.settings_of(config))
}

// kept is what forget can take out, the names in order.
kept :: proc(seat: ^Seat) -> []knowledge.Entry {
	o := seat.organism
	sync.guard(&o.lock)
	found := slice.clone(entries(o, seat.folder), context.temp_allocator)
	slice.sort_by(found, proc(a, b: knowledge.Entry) -> bool {return a.name < b.name})
	return found
}

// help reads one of what is kept, or a topic of the manual.
help :: proc(seat: ^Seat, name: string) -> (text, problem: string) {
	for topic in MANUAL {
		if topic[0] == name {
			return strings.clone(topic[1]), ""
		}
	}
	o := seat.organism
	sync.guard(&o.lock)
	for entry in entries(o, seat.folder) {
		if entry.name != name {
			continue
		}
		knowledge.note_use(o.ledger, "view", "", name)
		if entry.kind == .Definition {
			return fmt.aprintf("%s, in %s\n%s", name, entry.path, strings.clone(entry.body)), ""
		}
		return knowledge.whole(entry), ""
	}
	if name == knowledge.SCOUT {
		return knowledge.whole(knowledge.scout()), ""
	}
	return "", fmt.aprintf("nothing kept is named %q; nc.index(text) looks for it, and the manual has: cells", name)
}

// role is the skill of that name that a fork goes by. It is the caller's.
role :: proc(seat: ^Seat, name: string) -> (skill: knowledge.Entry, problem: string) {
	o := seat.organism
	sync.guard(&o.lock)
	names := make([dynamic]string, context.temp_allocator)
	for entry in entries(o, seat.folder) {
		if entry.kind != .Skill {
			continue
		}
		if entry.name == name {
			knowledge.note_use(o.ledger, "view", "", name)
			return entry, ""
		}
		append(&names, entry.name)
	}
	if name == knowledge.SCOUT {
		context.allocator = context.temp_allocator
		return knowledge.scout(), ""
	}
	if !slice.contains(names[:], knowledge.SCOUT) {
		append(&names, knowledge.SCOUT)
	}
	return {}, fmt.aprintf("no skill is named %q; there are: %s", name, strings.join(names[:], ", ", context.temp_allocator))
}

@(private)
remember :: proc(seat: ^Seat, entry: knowledge.Entry) -> (said, problem: string) {
	o := seat.organism
	switch {
	case !knowledge.is_name(entry.name):
		return "", fmt.aprintf("%q cannot name it: small letters, digits, - and _, at most 64", entry.name)
	case !knowledge.is_name(entry.label):
		return "", fmt.aprintf("%q cannot name a topic: small letters, digits, - and _, at most 64", entry.label)
	case strings.trim_space(entry.about) == "":
		return "", "it needs a sentence: that is what you will find it by"
	case entry.kind == .Memory && !slice.contains(knowledge.KINDS, entry.type):
		return "", fmt.aprintf("a memory is one of %s, not %q", strings.join(knowledge.KINDS, ", ", context.temp_allocator), entry.type)
	case entry.kind == .Skill && strings.trim_space(entry.body) == "":
		return "", "a skill needs its steps"
	}
	for topic in MANUAL {
		if topic[0] == entry.name {
			return "", fmt.aprintf("%s is a topic of the manual; choose another name", entry.name)
		}
	}
	entry := entry
	sync.guard(&o.lock)
	folder := fmt.tprintf("%s/%s", o.memory, entry.label)
	path := fmt.tprintf("%s/%s.md", folder, entry.name)
	moved_from := ""
	// Whatever the project: two of a name would be one to who asks for it.
	for other in knowledge.read(o.memory) {
		if other.name != entry.name {
			continue
		}
		if !ours(o, other.path) {
			return "", fmt.aprintf("%s is kept in %s, which is not nodecode's to write", entry.name, other.path)
		}
		if entry.kind == .Skill {
			// A person writes these into the file; nothing here says them anew.
			entry.model, entry.effort = other.model, other.effort
		}
		if other.label == entry.label {
			path = other.path
		} else {
			moved_from = other.path
		}
	}
	for other in entries(o, seat.folder) {
		if other.name == entry.name && (other.kind == .Definition || !ours(o, other.path)) {
			return "", fmt.aprintf("%s is already the name of %s; choose another", entry.name, other.path)
		}
	}
	if err := sys.make_folders(folder); err != nil {
		return "", fmt.aprintf("%s cannot be made: %v", folder, err)
	}
	if problem = write_atomically(path, knowledge.text(entry)); problem != "" {
		return
	}
	if moved_from != "" {
		os.remove(moved_from)
	}
	knowledge.note_use(o.ledger, "keep", "", entry.name)
	warning := git.commit(o.memory, fmt.tprintf("keep %s", entry.name))
	return fmt.aprintf("kept %s in %s%s", entry.name, path, with_line(warning)), ""
}

// ours says whether a file is the memory's own, and not reached through a link
// to a folder of somebody else's.
@(private)
ours :: proc(o: ^Organism, path: string) -> bool {
	whole := sys.real_path(path) or_return
	root := sys.real_path(o.memory) or_return
	return strings.has_prefix(whole, fmt.tprintf("%s/", root))
}

// forget takes a definition, a memory or a skill out.
forget :: proc(seat: ^Seat, name: string) -> (said: string, ok: bool) {
	o := seat.organism
	{
		sync.guard(&o.lock)
		said, ok = forgotten(o, seat, name)
		if ok {
			sync.atomic_add(&o.gone, 1)
		}
	}
	if ok {
		tell(o)
	}
	return
}

@(private)
forgotten :: proc(o: ^Organism, seat: ^Seat, name: string) -> (said: string, ok: bool) {
	found: knowledge.Entry
	for entry in entries(o, seat.folder) {
		if entry.name == name {
			found = entry
		}
	}
	switch {
	case name == "":
		return strings.clone("forget takes the name of what is kept; index lists them"), false
	case found.name == "":
		return fmt.aprintf("nothing named %s is kept", name), false
	case found.kind == .Definition:
		return forget_definition(o, name)
	case !ours(o, found.path):
		return fmt.aprintf("%s is kept in %s, which is not nodecode's to delete", name, found.path), false
	}
	if err := os.remove(found.path); err != nil {
		return fmt.aprintf("%s cannot be removed: %v", found.path, err), false
	}
	knowledge.note_use(o.ledger, "forget", "", name)
	warning := git.commit(o.memory, fmt.tprintf("forget %s", name))
	return fmt.aprintf("forgot %s; git in %s still has it%s", name, o.memory, with_line(warning)), true
}

// note_calls records which kept definitions a piece of code uses.
@(private)
note_calls :: proc(o: ^Organism, source: string) {
	used := make([dynamic]string, context.temp_allocator)
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "", quiet)
	for token := tokenizer.scan(&t); token.kind != .EOF; token = tokenizer.scan(&t) {
		if token.kind == .Ident && slice.contains(o.names, token.text) && !slice.contains(used[:], token.text) {
			append(&used, token.text)
		}
	}
	if len(used) > 0 {
		knowledge.note_use(o.ledger, "call", "", ..used[:])
	}
}
