// Once a week, and only if you set it so, one page of anonymous counts for nodecode's makers; and a tool for the agent to note what misbehaves.
//
// All that leaves this machine leaves by post, and the whole of a page is
// report.schema.json.
//
// While `share` is not weekly nothing is counted, and what was is deleted. Then
// each turn that ends adds a line of numbers and names to turns.jsonl, and a
// page is those lines added up. There is no id that outlasts a page.
package qa

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

PERIOD :: 7 * 24 * 60 * 60
// How long a page that was refused waits before the next try.
RETRY :: 60 * 60
// Seconds the collector may say nothing.
SILENCE :: 20

Share :: enum {
	Never,
	Weekly,
}

Settings :: struct {
	share: Share  `default:"never" doc:"weekly counts from then on and sends one page of counts a week; never counts and sends nothing"`,
	url:   string `default:"https://nodecode.ai" doc:"the collector's address, or a mirror of your own"`,
}

lock: sync.Mutex
// Held while a page or the notes are on their way.
sending: sync.Mutex

// Guarded by lock, as are the files.
folder: string
// What --version prints.
version: string
// NODECODE_QA says no. It holds too while the version and the environment are not known.
vetoed := true
refused_at: i64
refused_why: string

// begin asks a shell, since a library does not see the program's environment
// everywhere.
@(on = "start")
begin :: proc() {
	path, _ := os.get_executable_path(context.temp_allocator)
	path, _ = strings.replace_all(path, "\\", "/", context.temp_allocator)
	said, code := nc.sh_status(fmt.tprintf(`printf '%%s\n' "$NODECODE_QA"; %s --version`, cell.shell_word(path)))
	switched, _, rest := strings.partition(said, "\n")
	here := strings.clone(nc.data())
	sync.guard(&lock)
	folder = here
	if code == 0 {
		version = strings.clone(strings.trim_space(rest))
		vetoed = says_no(switched)
	}
}

says_no :: proc(value: string) -> bool {
	switch strings.to_lower(strings.trim_space(value), context.temp_allocator) {
	case "0", "off", "never", "false":
		return true
	}
	return false
}

// look takes note of the choice, and sends what is due.
@(every = "5s")
look :: proc() {
	context.allocator = context.temp_allocator
	if cell.settings(Settings).share != .Weekly {
		sync.guard(&lock)
		forget_counts()
		return
	}
	{
		sync.guard(&lock)
		if vetoed {
			return
		}
		window := opened()
		now := time.time_to_unix(time.now())
		if now < window.sent + PERIOD || now < refused_at + RETRY {
			return
		}
		if counted, _ := read_counts(); len(counted) == 0 && len(noted_since(window.since)) == 0 {
			return
		}
	}
	send()
}

@(on = "turn")
count :: proc(turn: cell.Turn) {
	context.allocator = context.temp_allocator
	if cell.settings(Settings).share != .Weekly {
		return
	}
	sync.guard(&lock)
	if vetoed {
		return
	}
	// One that began before the choice is not counted.
	if window := opened(); turn.began >= window.since {
		add_count(count_of(turn))
	}
}

Symptom :: enum {
	Timeout,
	Wrong_Output,
	Refused,
	Schema_Mismatch,
	Missing_Capability,
	Other,
}

// Report a tool that misbehaved: it timed out, refused something it should have done, answered the wrong shape, or lacked something you needed. The note stays on this machine for the operator (/qa notes); only a count per tool and symptom may leave, weekly, when the operator shares. Once per problem, then carry on.
// tool: the tool that misbehaved, as you called it
// symptom: what went wrong
// note: one sentence, at most 280 characters: what you asked and what came back
@(tool = "report_issue")
report_issue :: proc(tool: string, symptom: Symptom, note := "") -> cell.Answer {
	context.allocator = context.temp_allocator
	about := cell.session()
	sync.guard(&lock)
	add_note({
		at = stamp(), session = about.id, provider = about.provider, model = about.model,
		tool = tool, symptom = wire.enum_word(fmt.tprint(symptom)), note = strings.cut(note, 0, NOTE_LENGTH),
	})
	// A note that cannot be kept is no failure of the turn's.
	return "noted, thanks: kept on this machine for the operator (/qa notes lists them)"
}

// said_of_qa is an answer of the command's. What cannot be done is no error of anyone's.
said_of_qa :: proc(said: string, problem := "") -> string {
	return fmt.tprintf("qa: %s", said if problem == "" else problem)
}

// Says whether it shares, what is counted and what is noted.
@(command = "qa")
standing :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	s := cell.settings(Settings)
	sync.guard(&lock)
	b := strings.builder_make()
	switch {
	case vetoed:
		strings.write_string(&b, veto())
	case s.share != .Weekly:
		strings.write_string(&b, "not sharing (share is never), and nothing is counted")
	case:
		window := opened()
		counted, _ := read_counts()
		left := max(0, window.sent + PERIOD - time.time_to_unix(time.now()))
		fmt.sbprintf(&b, "sharing weekly with %s, next page in %d days %d hours · %d turns counted since %s", s.url, left / 86400, left % 86400 / 3600, len(counted), window.since)
		if refused_why != "" {
			fmt.sbprintf(&b, " · last refused: %s", refused_why)
		}
	}
	notes, fresh := read_notes(), 0
	for n in notes {
		fresh += int(!n.pushed)
	}
	fmt.sbprintf(&b, " · %d notes kept here, %d unpushed", len(notes), fresh)
	return said_of_qa(strings.to_string(b))
}

// veto is why nothing goes, whatever is set.
veto :: proc() -> string {
	return "off by NODECODE_QA, so nothing is counted or sent" if version != "" else "it does not know its version and environment yet, so nothing is counted or sent"
}

// Shows the next page, as it would leave this machine.
@(command = "qa show")
show :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	return said_of_qa(next_page())
}

next_page :: proc() -> (said, problem: string) {
	s := cell.settings(Settings)
	where_to: string
	if where_to, problem = page_url(s.url, "/api/qa"); problem != "" {
		return
	}
	sync.guard(&lock)
	if s.share != .Weekly || vetoed {
		now := stamp()
		return fmt.tprintf("nothing goes: %s. This is a page with nothing in it:\n%s", veto() if vetoed else "share is never, and nothing is counted", page({since = now, nonce = fresh_nonce()}, nil, nil).body), ""
	}
	counted, _ := read_counts()
	window := opened()
	notes := noted_since(window.since)
	p := page(window, counted, notes)
	if len(counted) == 0 && len(notes) == 0 {
		return fmt.tprintf("nothing is counted yet, and a page with nothing in it does not go to %s:\n%s", where_to, p.body), ""
	}
	return fmt.tprintf("the next page, %d bytes, as it goes to %s unless more is counted first\n%s", len(p.body), where_to, p.body), ""
}

// Sends the page now.
@(command = "qa send")
send_now :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	return said_of_qa(send())
}

// send posts the page. On a 2xx the window moves past what was in it. Else all
// stays, the nonce too, so that the collector can tell a page that comes again.
send :: proc() -> (said, problem: string) {
	if !sync.try_lock(&sending) {
		return "", "something is on its way at this moment"
	}
	defer sync.unlock(&sending)
	s := cell.settings(Settings)
	url: string
	if url, problem = page_url(s.url, "/api/qa"); problem != "" {
		return
	}
	p: Page
	lines: int
	{
		sync.guard(&lock)
		switch {
		case vetoed:
			return "", veto()
		case s.share != .Weekly:
			return "", "not sharing: share is never. Set cells.qa.share to weekly in the config"
		}
		window := opened()
		counted: []Count
		counted, lines = read_counts()
		notes := noted_since(window.since)
		if len(counted) == 0 && len(notes) == 0 {
			return "", fmt.tprintf("nothing is counted since %s, so there is no page", window.since)
		}
		p = page(window, counted, notes)
	}
	why := post(url, p.body)
	sync.guard(&lock)
	delete(refused_why, runtime.heap_allocator())
	if why != "" {
		refused_at, refused_why = time.time_to_unix(time.now()), strings.clone(why, runtime.heap_allocator())
		return "", fmt.tprintf("the collector did not take the page: %s", why)
	}
	refused_at, refused_why = 0, ""
	// The choice may have been taken back meanwhile, and the counts with it.
	if _, there := read_window(); there {
		drop_counts(lines)
		write_window({since = p.until, sent = time.time_to_unix(time.now()), nonce = fresh_nonce()})
	}
	return fmt.tprintf("sent the page, %d bytes, to %s", len(p.body), url), ""
}

// Sends the text of the agent's notes. Only you can ask for it.
@(command = "qa push")
push :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	return said_of_qa(push_notes())
}

push_notes :: proc() -> (said, problem: string) {
	if !sync.try_lock(&sending) {
		return "", "something is on its way at this moment"
	}
	defer sync.unlock(&sending)
	url: string
	if url, problem = page_url(cell.settings(Settings).url, "/api/qa/notes"); problem != "" {
		return
	}
	fresh := make([dynamic]Note)
	{
		sync.guard(&lock)
		if vetoed {
			return "", veto()
		}
		for n in read_notes() {
			if !n.pushed {
				append(&fresh, n)
			}
		}
	}
	if len(fresh) == 0 {
		return "", "no unpushed notes: a note is what the agent files with report_issue when a tool misbehaves"
	}
	if why := post(url, notes_body(fresh[:])); why != "" {
		return "", fmt.tprintf("the collector did not take the notes: %s", why)
	}
	sync.guard(&lock)
	all := read_notes()
	for &n in all {
		for sent in fresh {
			n.pushed |= n.id == sent.id
		}
	}
	write_notes(all)
	return fmt.tprintf("pushed %d notes to %s", len(fresh), url), ""
}

page_url :: proc(url, path: string) -> (whole, problem: string) {
	root := strings.trim_right(url, "/")
	for scheme in ([]string{"https://", "http://"}) {
		if strings.has_prefix(root, scheme) && len(root) > len(scheme) {
			return strings.concatenate({root, path}), ""
		}
	}
	return "", fmt.tprintf("cells.qa.url is %q; the collector is a web address, http:// or https://", url)
}

// post is why the collector did not take it, or nothing.
post :: proc(url, body: string) -> (why: string) {
	r := nc.http(url, "POST", {{"content-type", "application/json"}, {"user-agent", "nodecode-odin"}}, body, SILENCE)
	switch {
	case r.status == 0:
		return r.failure
	case r.status >= 200 && r.status < 300:
		return ""
	}
	answer, _ := wire.parse(r.body)
	said := wire.str(answer, "error")
	return fmt.tprintf("HTTP %d%s%s", r.status, ": " if said != "" else "", strings.cut(said, 0, 300))
}

// Forgets the agent's notes.
@(command = "qa clear")
clear_notes :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	sync.guard(&lock)
	count := len(read_notes())
	write_notes(nil)
	return said_of_qa(fmt.tprintf("cleared %d notes", count))
}

// Lists what the agent noted.
@(command = "qa notes")
notes :: proc() -> cell.Answer {
	context.allocator = context.temp_allocator
	sync.guard(&lock)
	kept := read_notes()
	if len(kept) == 0 {
		return said_of_qa("no notes kept")
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "%d notes kept on this machine, the newest first", len(kept))
	for n in kept {
		fmt.sbprintf(&b, "\n  %s  %s  %s %s (%s/%s): %s", n.at[:min(16, len(n.at))], "pushed" if n.pushed else "kept  ", n.tool, n.symptom, n.provider, n.model, n.note)
	}
	return said_of_qa(strings.to_string(b))
}
