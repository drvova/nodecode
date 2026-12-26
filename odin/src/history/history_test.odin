package history

import "../engine"
import "../snapshot"
import "../store"
import "../wire"
import "core:crypto/legacy/sha1"
import "core:encoding/hex"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:testing"
import "core:time"

// say records a turn as the engine would: a prompt, a call with its result, an answer.
@(private = "file")
say :: proc(t: ^testing.T, s: ^Session, prompt: string) {
	record_all(t, s, {role = .User, text = prompt})
	call := engine.Message{role = .Assistant}
	append(&call.calls, engine.Tool_Call{id = "c", name = "eval", arguments = fmt.aprintf(`{{"run":"look(\"%s\")"}}`, prompt)})
	append(&call.thinking, engine.Thinking{text = "secret thought", signature = "sig"})
	record_all(t, s, call, {role = .Tool, call_id = "c", text = fmt.aprintf("result of %s", prompt)})
	record_all(t, s, {role = .Assistant, text = fmt.aprintf("answer to %s", prompt), usage = {input = 7, output = 2}})
	_, problem := finish(s, .Completed, "")
	testing.expect_value(t, problem, "")
}

@(private = "file")
record_all :: proc(t: ^testing.T, s: ^Session, messages: ..engine.Message) {
	for m in messages {
		_, problem := wrote(s, m)
		testing.expect_value(t, problem, "")
	}
}

// line is what the session shows: its prompts and its state's `k`.
@(private = "file")
line :: proc(t: ^testing.T, s: ^Session) -> string {
	c := new(engine.Session)
	state, problem := load(s, c)
	testing.expect_value(t, problem, "")
	b := strings.builder_make()
	for m in c.messages {
		if m.role == .User {
			fmt.sbprintf(&b, "%s ", m.text)
		}
	}
	fmt.sbprintf(&b, "k=%s", state["k"])
	return strings.to_string(b)
}

@(private = "file")
fresh :: proc(t: ^testing.T, path := "") -> (log: ^store.Store, s: ^Session) {
	log_problem: string
	log, log_problem = store.open(path)
	testing.expect_value(t, log_problem, "")
	s = begin(log, "/w")
	s.conversation = new(engine.Session)
	return
}

@(test)
undo_redo_and_forks_follow_the_head :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)

	_, _, problem := undo(s)
	testing.expect_value(t, problem, "there is nothing to undo")
	entries, _ := list(log, "", 9)
	testing.expect_value(t, len(entries), 0)

	say(t, s, "one")
	set_state(s, "k", "1")
	say(t, s, "two")
	set_state(s, "k", "2")
	testing.expect_value(t, line(t, s), "one two k=2")

	prompt: string
	_, prompt, problem = undo(s)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, prompt, "two")
	testing.expect_value(t, line(t, s), "one k=1")

	// A fork sees what was there when it was made, whatever its parent does next.
	child: ^Session
	child, problem = fork(s)
	testing.expect_value(t, problem, "")
	set_state(s, "k", "after the fork")
	_, problem = redo(s)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, s), "one two k=2")
	_, problem = redo(s)
	testing.expect_value(t, problem, "there is nothing to redo")
	child.conversation = new(engine.Session)
	say(t, child, "other")
	testing.expect_value(t, line(t, child), "one other k=1")

	// Reopened, both stand where they stood.
	child, problem = open(log, child.id)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, child), "one other k=1")
	_, _, problem = undo(child)
	_, _, problem = undo(child)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, child), "k=")

	// The branch that was left can still be reached by its number.
	_, _, problem = undo(s)
	say(t, s, "three")
	all, _ := turns(s)
	testing.expect_value(t, len(all), 3)
	testing.expect_value(t, all[2].parent, 1)
	testing.expect(t, !all[1].shown && all[2].head)
	_, problem = go_to(s, all[1].id)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, s), "one two k=2")

	testing.expect_value(t, rename(s, "a name"), "")
	entries, problem = list(log, "/w", 9)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(entries), 2)
	testing.expect_value(t, entries[0].title, "a name")
	testing.expect_value(t, entries[1].title, "other")
	pinned: bool
	pinned, problem = pin(child)
	testing.expect(t, pinned && problem == "")
	entries, _ = list(log, "/w", 9)
	// A pin is no use of the session: the order stays.
	testing.expect(t, entries[0].title == "a name" && !entries[0].pinned && entries[1].pinned)
	pinned, _ = pin(child)
	testing.expect(t, !pinned)
	_, _, _, problem = missed(s)
	testing.expect(t, problem != "", "it went well")
	rename(s, "")
	entries, _ = list(log, "/w", 9)
	testing.expect_value(t, entries[0].title, "one")
	entries, _ = list(log, "/elsewhere", 9)
	testing.expect_value(t, len(entries), 0)
}

@(test)
files_stay_where_the_conversation_left_them :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-history-*", context.allocator)
	defer os.remove_all(root)
	folder := fmt.tprintf("%s/work", root)
	os.make_directory(folder)
	log, s := fresh(t)
	defer store.close(log)
	s.folder = folder
	use_copies(s, root, nil)
	testing.expect(t, s.has_copies, s.why_not)

	// Each turn writes its name in one file, and makes another.
	write :: proc(t: ^testing.T, s: ^Session, prompt: string) {
		record_all(t, s, {role = .User, text = prompt})
		assert(os.write_entire_file(fmt.tprintf("%s/shared", s.folder), prompt) == nil)
		assert(os.write_entire_file(fmt.tprintf("%s/%s", s.folder, prompt), prompt) == nil)
		record_all(t, s, {role = .Assistant, text = "done"})
		_, problem := finish(s, .Completed, "")
		testing.expect_value(t, problem, "")
	}
	stands :: proc(t: ^testing.T, s: ^Session, conversation, shared, files: string, loc := #caller_location) {
		data, _ := os.read_entire_file(fmt.tprintf("%s/shared", s.folder), context.allocator)
		testing.expect_value(t, string(data), shared, loc)
		there := strings.builder_make()
		for name in ([]string{"one", "two", "three", "four"}) {
			if os.exists(fmt.tprintf("%s/%s", s.folder, name)) {
				fmt.sbprintf(&there, "%s ", name)
			}
		}
		testing.expect_value(t, strings.to_string(there), files, loc)
		testing.expect_value(t, line(t, s), fmt.tprintf("%sk=", conversation), loc)
	}
	silent :: proc(t: ^testing.T, move: Move, loc := #caller_location) {
		testing.expect(t, len(move.restored) == 0 && len(move.left_alone) == 0, fmt.tprint(move), loc = loc)
	}
	NOT_ITS :: "files were not touched: they were not as this turn left them"

	write(t, s, "one")
	write(t, s, "two")
	write(t, s, "three")
	all, _ := turns(s)
	move, problem := go_to(s, all[0].id, false)
	testing.expect_value(t, problem, "")
	silent(t, move)
	stands(t, s, "one ", "three", "one two three ")

	// The files are of turns after it: neither undo nor redo has any to put back.
	move, _, problem = undo(s)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, move.note, NOT_ITS)
	silent(t, move)
	stands(t, s, "", "three", "one two three ")
	move, problem = redo(s)
	silent(t, move)
	testing.expect_value(t, move.note, "")
	stands(t, s, "one ", "three", "one two three ")

	// So it is when the session is opened again. A turn from there takes back its own.
	copies := s.copies
	again :: proc(t: ^testing.T, s: ^Session, copies: snapshot.Folder) -> ^Session {
		opened, problem := open(s.log, s.id)
		testing.expect_value(t, problem, "")
		opened.copies, opened.has_copies, opened.conversation = copies, true, new(engine.Session)
		return opened
	}
	s = again(t, s, copies)
	write(t, s, "four")
	stands(t, s, "one four ", "four", "one two three four ")
	s = again(t, s, copies)
	move, _, problem = undo(s)
	testing.expect_value(t, len(move.restored), 2)
	testing.expect_value(t, len(move.left_alone), 0)
	stands(t, s, "one ", "three", "one two three ")
	move, problem = redo(s)
	testing.expect_value(t, len(move.restored), 2)
	stands(t, s, "one four ", "four", "one two three four ")

	// A move with the files goes by what each turn began on, not by what was said.
	all, _ = turns(s)
	move, problem = go_to(s, all[1].id)
	testing.expect_value(t, len(move.left_alone), 0)
	stands(t, s, "one two ", "two", "one two ")
	move, problem = go_to(s, all[3].id)
	testing.expect_value(t, len(move.left_alone), 0)
	stands(t, s, "one four ", "four", "one two three four ")

	// They can be fetched to where the conversation is, and a fork knows where they are.
	go_to(s, "", false)
	go_to(s, all[0].id)
	stands(t, s, "one ", "one", "one ")
	go_to(s, all[2].id, false)
	child, _ := fork(s)
	set_state(child, "other", "1")
	child = again(t, child, copies)
	move, _, problem = undo(child)
	testing.expect_value(t, move.note, NOT_ITS)
	stands(t, child, "one two ", "one", "one ")

	// Where the head and the files are already is no move that redo would go back from.
	go_to(s, all[2].id)
	undo(s)
	go_to(s, all[1].id)
	_, problem = redo(s)
	testing.expect_value(t, problem, "")
	stands(t, s, "one two three ", "three", "one two three ")
	s.has_copies, s.why_not = false, "off"
	move, _, problem = undo(s)
	testing.expect_value(t, move.note, "files were not touched: off")
	stands(t, s, "one two ", "three", "one two three ")
}

@(test)
what_no_step_tells_of_is_found_after_the_turn :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-history-*", context.allocator)
	defer os.remove_all(root)
	put :: proc(s: ^Session, name, text: string) {
		assert(os.write_entire_file(fmt.tprintf("%s/%s", s.folder, name), text) == nil)
	}
	id :: proc(text: string) -> string {
		digest: [20]byte
		c: sha1.Context
		sha1.init(&c)
		sha1.update(&c, transmute([]byte)fmt.tprintf("blob %d\x00%s", len(text), text))
		sha1.final(&c, digest[:])
		return string(hex.encode(digest[:]))
	}
	log, s := fresh(t)
	defer store.close(log)
	s.folder = fmt.tprintf("%s/work", root)
	os.make_directory(s.folder)
	use_copies(s, root, nil)
	put(s, ".gitignore", "*.log\n")
	put(s, "a name.txt", "one\r\ntwo\r\nthree\r\n")
	put(s, "gone", "it was\n")
	put(s, "formatted", "x\n")
	turn :: proc(t: ^testing.T, s: ^Session, steps: string, change: proc(s: ^Session), ending := engine.Ending.Completed) -> (told: []wire.Value) {
		record_all(t, s, {role = .User, text = "go"})
		change(s)
		call := engine.Message{role = .Assistant}
		append(&call.calls, engine.Tool_Call{id = "c", name = "eval", arguments = "{}"})
		record_all(t, s, call, {role = .Tool, call_id = "c", text = "done", steps = steps})
		finish(s, ending, "")
		before, _ := shown(s, 0)
		find_changes(s, nil)
		after, _ := shown(s, 0)
		if len(after) == len(before) {
			return nil
		}
		// It comes behind the end.
		testing.expect(t, before[len(before) - 1].kind == COMPLETED || before[len(before) - 1].kind == CANCELLED)
		last := after[len(after) - 1]
		testing.expect_value(t, last.kind, CHANGED)
		about, _ := wire.parse(last.payload)
		return wire.array(about, "steps")
	}

	steps := fmt.tprintf(`[{{"kind":"edited","what":"./edited","left":"%s"}},{{"kind":"edited","what":%s,"left":"%s"}},{{"kind":"more","count":1,"wrote":[{{"what":"beyond","left":"%s"}}]}}]`, id("mine\n"), wire.quoted(fmt.tprintf("%s/formatted", s.folder)), id("y\n"), id("far\n"))
	told := turn(t, s, steps, proc(s: ^Session) {
		put(s, "edited", "mine\n")
		put(s, "beyond", "far\n")
		put(s, "formatted", "  y\n")
		put(s, "a name.txt", "one\r\n2\r\nthree\r\n")
		put(s, "made", "\x00\x01")
		put(s, "seen.log", "ignored")
		put(s, "large", strings.repeat("0123456789abcde\n", 1 << 16 + 1))
		os.remove(fmt.tprintf("%s/gone", s.folder))
	}, .Cancelled)
	said := strings.builder_make()
	for step in told {
		fmt.sbprintf(&said, "%s %s +%d -%d %s|", wire.str(step, "kind"), wire.str(step, "what"), wire.integer(step, "added"), wire.integer(step, "removed"), wire.str(step, "diff"))
	}
	testing.expect_value(t, strings.to_string(said), "edited a name.txt +1 -1 @@ -1 +1 @@\n one\n-two\n+2\n three\n|edited formatted +1 -1 @@ -1 +1 @@\n-x\n+  y\n|deleted gone +0 -1 @@ -1 +0 @@\n-it was\n|created large +0 -0 |created made +0 -0 |")
	testing.expect_value(t, line(t, s), "go k=")
	p, _ := preview(log, s.id)
	testing.expect_value(t, len(p.files), 7)

	// What only the steps did has no event.
	none := turn(t, s, fmt.tprintf(`[{{"kind":"edited","what":"edited","left":"%s"}}]`, id("more\n")), proc(s: ^Session) {
		put(s, "edited", "more\n")
	})
	testing.expect_value(t, len(none), 0)

	// Many are counted, and named for who asks which were written.
	told = turn(t, s, "", proc(s: ^Session) {
		for i in 0 ..< 40 {
			put(s, fmt.tprintf("n%02d", i), strings.repeat("line\n", 90))
		}
	})
	testing.expect_value(t, len(told), LISTED_FILES + 1)
	testing.expect_value(t, wire.integer(told[0], "added"), 90)
	testing.expect_value(t, strings.count(wire.str(told[0], "diff"), "\n"), LISTED_LINES + 1)
	testing.expect_value(t, wire.integer(told[LISTED_FILES], "count"), 8)
	testing.expect_value(t, len(written(wire.parse(fmt.tprintf(`{{"steps":%s}}`, `[{"kind":"more","wrote":[{"what":"a"}]}]`)) or_else nil)), 1)

	// No copies, and no event. Nor is one waited for longer than it may take.
	s.has_copies = false
	testing.expect_value(t, len(turn(t, s, "", proc(s: ^Session) {put(s, "edited", "anew")})), 0)
	stop := true
	s.has_copies = true
	record_all(t, s, {role = .User, text = "go"})
	put(s, "edited", "again")
	finish(s, .Completed, "")
	last := last_seq(s)
	find_changes(s, &stop)
	testing.expect_value(t, last_seq(s), last)
}

@(test)
a_preview_tells_where_a_session_stands :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	edit := proc(t: ^testing.T, s: ^Session, prompt, steps: string) {
		record_all(t, s, {role = .User, text = prompt})
		call := engine.Message{role = .Assistant}
		append(&call.calls, engine.Tool_Call{id = "c", name = "eval", arguments = "{}"})
		record_all(t, s, call, {role = .Tool, call_id = "c", text = "done", steps = steps})
	}
	edit(t, s, "one", `[{"kind":"created","what":"a.odin","added":3},{"kind":"read","what":"b.odin"}]`)
	record_all(t, s, {role = .Assistant, text = "made it"})
	finish(s, .Completed, "")
	edit(t, s, "two", `[{"kind":"edited","what":"a.odin","added":1,"removed":2}]`)
	entries, _ := list(log, "", 9)
	testing.expect(t, entries[0].open)

	finish(s, .Failed, "the line was cut")
	entries, _ = list(log, "", 9)
	testing.expect_value(t, entries[0].ended, FAILED)
	again, _, _, wrong := missed(s)
	testing.expect(t, again == "two" && wrong == "", wrong)
	p, problem := preview(log, s.id)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, p.turns, 2)
	testing.expect_value(t, p.prompt, "two")
	testing.expect_value(t, p.answer, "")
	testing.expect_value(t, p.problem, "the line was cut")
	testing.expect_value(t, len(p.files), 1)
	testing.expect_value(t, p.files[0], Changed_File{"a.odin", 4, 2})

	// What was undone is not told of.
	undo(s)
	p, _ = preview(log, s.id)
	testing.expect_value(t, p.answer, "made it")
	testing.expect_value(t, p.files[0].added, 3)
}

@(test)
a_conversation_comes_back_as_it_was :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	folder, _ := os.make_directory_temp("", "nodecode-history-*", context.allocator)
	defer os.remove_all(folder)
	path := fmt.tprintf("%s/history.db", folder)
	log, s := fresh(t, path)
	s.conversation.provider.id, s.conversation.provider.model = "p", "m"
	say(t, s, "one")
	too_long(s, 5000)
	evicted(s, 6)

	// A crash: two calls, one result, no ending.
	record_all(t, s, {role = .User, text = "two", instructions = "RULES", aside = "news"})
	cut := engine.Message{role = .Assistant, prefix = "pre", usage = {1, 2, 3, 4}}
	append(&cut.calls, engine.Tool_Call{id = "a", name = "eval", arguments = "{}", signature = "g"}, engine.Tool_Call{id = "b", name = "eval", arguments = "{}"})
	append(&cut.thinking, engine.Thinking{redacted = "r", id = "rs"})
	image := engine.Image{"/i.png", "image/png"}
	record_all(t, s, cut, {role = .Tool, call_id = "a", text = "done", images = {image}})
	store.close(log)

	problem: string
	log, problem = store.open(path)
	testing.expect_value(t, problem, "")
	defer store.close(log)
	s, problem = open(log, s.id)
	testing.expect_value(t, problem, "")
	testing.expect(t, s.turn != "")
	_, _, undo_problem := undo(s)
	testing.expect(t, undo_problem != "", "an open turn was undone")

	c := engine.Session{provider = {id = "p", model = "m", window = 9000}}
	_, problem = load(s, &c)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, c.provider.window, 5000)
	testing.expect_value(t, c.floor, 6)
	note_side_call(s, "title", "p", "m", {input = 5, output = 1})
	total, _ := spent(s)
	testing.expect_value(t, total, engine.Usage{13, 5, 3, 4})
	testing.expect_value(t, len(c.messages), 8)
	testing.expect_value(t, c.messages[1].thinking[0].signature, "sig")
	testing.expect_value(t, c.messages[4].instructions, "RULES")
	testing.expect_value(t, c.messages[4].aside, "news")
	testing.expect_value(t, c.messages[5].usage, cut.usage)
	testing.expect_value(t, c.messages[5].prefix, "pre")
	testing.expect_value(t, c.messages[5].thinking[0].redacted, "r")
	testing.expect_value(t, c.messages[5].thinking[0].id, "rs")
	testing.expect_value(t, c.messages[5].calls[0].signature, "g")
	testing.expect_value(t, c.messages[6].text, "done")
	testing.expect_value(t, c.messages[6].images[0], image)
	testing.expect_value(t, c.messages[7].call_id, "b")
	testing.expect_value(t, c.messages[7].text, INTERRUPTED)

	// Prompts that waited are there to run, but for the one taken back.
	for name in ([]string{"t-A", "t-B"}) {
		testing.expect_value(t, queue(s, {{turn = name, command = "c", target = {model = "n"}}, name, {image}, "what git has"}), "")
	}
	testing.expect_value(t, withdraw(s, "t-A"), "")
	waiting, _ := queued(s)
	testing.expect_value(t, len(waiting), 1)
	testing.expect_value(t, waiting[0].origin, Origin{turn = "t-B", command = "c", target = {model = "n"}})
	testing.expect_value(t, waiting[0].text, "t-B")
	testing.expect_value(t, waiting[0].images[0], image)
	testing.expect_value(t, waiting[0].facts, "what git has")
	left, _ := unfinished(log)
	testing.expect_value(t, len(left), 1)

	// A client that read the first turn is sent the rest, until the head moves.
	testing.expect(t, can_resume(s, 7) && !can_resume(s, 0) && !can_resume(s, 9999))
	since, _ := shown(s, 7)
	testing.expect_value(t, since[0].kind, STARTED)
	testing.expect_value(t, since[0].text, "two")

	// Taken up too often, it is ended instead.
	for _ in 0 ..< MAX_RESUMES {
		note(s, RESUMED, "")
	}
	ending, reason := resume(s, {})
	testing.expect_value(t, ending, engine.Ending.Failed)
	testing.expect(t, strings.contains(reason, "cut off 4 times"), reason)
	testing.expect_value(t, s.turn, "")
}

@(test)
recall_reads_what_the_window_lost :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	say(t, s, "one")
	say(t, s, "two")
	undo(s)
	child, _ := fork(s)
	child.conversation = new(engine.Session)
	say(t, s, "after the fork")

	found, problem := recall(child, "answer to", 0, 20)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, strings.count(found, "\n"), 2)
	testing.expect(t, strings.index(found, "to one") < strings.index(found, "to two"))
	// As the call reads, not as JSON has it.
	found, _ = recall(s, `look("one")`, 0, 20)
	testing.expect_value(t, strings.count(found, " call "), 1)
	found, _ = recall(s, "secret", 0, 20)
	testing.expect_value(t, found, "nothing found")
	found, _ = recall(s, "", 6, 2)
	testing.expect_value(t, strings.count(found, "\n"), 2)
	testing.expect(t, strings.has_prefix(found, "seq 4 "), found)

	found, _ = search(child, "answer FORK", 20)
	testing.expect(t, strings.contains(found, s.id) && strings.count(found, "\n") == 1, found)
	_, problem = search(s, "  ", 20)
	testing.expect(t, problem != "")

	said: []Mention
	said, problem = mentions(log, "TO answer")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(said), 1)
	testing.expect_value(t, said[0].session, s.id)
	testing.expect_value(t, said[0].count, 3)
	testing.expect(t, strings.contains(said[0].text, "after the fork"), said[0].text)
	// A person's % is a sign like any other, and what code printed was not said.
	for words in ([]string{"%", "a_swer", "result of", " "}) {
		said, _ = mentions(log, words)
		testing.expect_value(t, len(said), 0)
	}
	found, _ = entry(s, 5)
	testing.expect_value(t, found, "result of one")
	_, problem = entry(s, 9999)
	testing.expect(t, problem != "")
}

@(test)
a_choice_of_model_and_an_edit_come_back :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	pick, before := Target{"p", "m", "low"}, Target{"p", "first", "high"}
	testing.expect_value(t, select(s, {"p", "m", ""}, before), "")
	// An effort alone is no other model.
	testing.expect_value(t, select(s, pick, {"p", "m", ""}), "")
	testing.expect_value(t, earlier_model(s), before)
	entries, _ := list(log, "", 9)
	testing.expect_value(t, len(entries), 0)
	// creation, choice, then prompt 3, call 4 and 5, result 6, answer 7.
	say(t, s, "one")
	say(t, s, "two")
	_, problem := edited(s, {{4}, "it was dull"})
	testing.expect_value(t, problem, "")

	child, _ := fork(s)
	testing.expect_value(t, picked(child), pick)
	{
		back, _ := open(log, s.id)
		c := new(engine.Session)
		_, problem = load(back, c)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, picked(back), pick)
		testing.expect_value(t, earlier_model(back), before)
		kept := make([dynamic]engine.Kept)
		for m in c.messages {
			append(&kept, m.kept)
		}
		testing.expect_value(t, len(kept), 8)
		testing.expect(t, kept[0] == .Whole && kept[1] == .Gone && kept[2] == .Gone && kept[3] == .Whole, fmt.tprint(kept[:]))
		testing.expect(t, strings.contains(c.messages[4].ahead, "it was dull"), c.messages[4].ahead)
	}
	// An undo takes the edit back, and not the choice.
	undo(s)
	c := new(engine.Session)
	load(s, c)
	testing.expect_value(t, c.messages[1].kept, engine.Kept.Whole)
	testing.expect_value(t, picked(s), pick)
}

@(test)
results_that_made_room_are_still_out_after_a_restart :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	// Creation, prompt 2, call 3 and 4, result 5, answer 6; then prompt 7.
	say(t, s, strings.repeat("long", 1100))
	say(t, s, "two")
	c := new(engine.Session)
	load(s, c)
	count, _, problem := engine.evict_results(c)
	testing.expect(t, count == 1 && problem == "", problem)
	engine.ready(c)
	before, _ := engine.beside(c, "why?")

	back, _ := open(log, s.id)
	again := new(engine.Session)
	load(back, again)
	engine.ready(again)
	after, _ := engine.beside(again, "why?")
	testing.expect_value(t, fmt.tprint(after.messages), fmt.tprint(before.messages))
	testing.expect(t, strings.contains(after.messages[2].text, "left your context to make room; nc.recall_entry(5)"), after.messages[2].text)
	whole, _ := entry(back, 5)
	testing.expect(t, strings.has_prefix(whole, "result of longlong"), whole)
	// It was made in the turn that is undone.
	undo(back)
	load(back, again)
	testing.expect_value(t, again.messages[2].kept, engine.Kept.Whole)
}

@(test)
an_answer_in_parts_comes_back_whole :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	say(t, s, "one")
	record_all(t, s, {role = .User, text = "two"}, {role = .Assistant, text = "half ", onward = "Go on."})
	turn := s.turn

	// Cut off there, the turn is not over.
	back, _ := open(log, s.id)
	c := new(engine.Session)
	_, problem := load(back, c)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, back.turn, turn)
	testing.expect_value(t, c.messages[len(c.messages) - 1].onward, "Go on.")

	record_all(t, s, {role = .Assistant, text = "done"})
	finish(s, .Completed, "")
	o, _ := outcome(log, turn)
	testing.expect_value(t, o.answer, "half done")
	p, _ := preview(log, s.id)
	testing.expect_value(t, p.answer, "half done")
	testing.expect_value(t, p.turns, 2)
	all, _ := turns(s)
	testing.expect_value(t, len(all), 2)
	_, prompt, _ := undo(s)
	testing.expect_value(t, prompt, "two")
	testing.expect_value(t, line(t, s), "one k=")
}

@(test)
spending_sums_what_was_asked_since :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	record_all(t, s, {role = .User, text = "one"}, {role = .Assistant, text = "1", provider = "p", model = "m", usage = {input = 7, output = 2}, first = 3 * time.Millisecond})
	_, problem := finish(s, .Completed, "")
	testing.expect_value(t, problem, "")
	record_all(t, s, {role = .User, text = "two"}, {role = .Assistant, text = "2", provider = "p", model = "m", usage = {input = 5, output = 1}, first = time.Millisecond})
	_, problem = finish(s, .Failed, "it broke")
	testing.expect_value(t, problem, "it broke")
	// Of another program: no provider was asked for it here.
	say(t, s, "brought over")

	sums: Spending
	sums, problem = spending(log, "")
	testing.expect_value(t, problem, "")
	if testing.expect_value(t, len(sums.calls), 1) && testing.expect_value(t, len(sums.turns), 1) {
		testing.expect_value(t, sums.calls[0].count, 2)
		testing.expect_value(t, sums.calls[0].usage, engine.Usage{input = 12, output = 3})
		testing.expect_value(t, sums.turns[0].count, 2)
		testing.expect_value(t, sums.turns[0].failed, 1)
	}
	testing.expect(t, slice.equal(sums.firsts, []int{1, 3}))
	sums, problem = spending(log, "9999")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(sums.calls) + len(sums.turns) + len(sums.firsts), 0)
}

@(test)
a_fork_spends_for_its_parent :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	answer := engine.Message{role = .Assistant, text = "1", provider = "p", model = "m", usage = {input = 7}}
	record_all(t, s, {role = .User, text = "one"}, answer)
	_, problem := finish(s, .Completed, "")
	testing.expect_value(t, problem, "")
	own: ^Session
	own, problem = fork(s)
	testing.expect_value(t, problem, "")
	helper: ^Session
	helper, problem = branch(s)
	testing.expect_value(t, problem, "")
	for other in ([]^Session{own, helper}) {
		load(other, new(engine.Session))
		record_all(t, other, {role = .User, text = "two"}, answer)
	}
	testing.expect_value(t, payer(own), own.id)
	testing.expect_value(t, payer(helper), s.id)
	asked :: proc(log: ^store.Store, of: string) -> (count: int) {
		sums, _ := calls(log, "", of)
		for c in sums {
			count += c.count
		}
		return
	}
	testing.expect_value(t, asked(log, s.id), 2)
	testing.expect_value(t, asked(log, own.id), 1)
	testing.expect_value(t, asked(log, ""), 3)
	// So do its turns, once they ended.
	_, problem = finish(helper, .Failed, "it broke")
	testing.expect_value(t, problem, "it broke")
	whole, one: Spending
	whole, problem = spending(log, "", s.id)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(whole.calls), 2)
	testing.expect_value(t, len(whole.turns), 2)
	one, problem = spending(log, "", own.id)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(one.calls), 1)
	testing.expect_value(t, len(one.turns), 0)
}

@(test)
a_day_ends_where_the_next_begins :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	asked :: proc(s: ^Session, at, model: string, kind := ANSWER, provider := "p") -> store.Event {
		return {session = s.id, kind = kind, at = at, payload = strings.concatenate({`{"provider":"`, provider, `","model":"`, model, `","usage":{"input":5}}`})}
	}
	events := []store.Event {
		asked(s, "2026-03-27T22:59:59.999Z", "before"),
		asked(s, "2026-03-28T23:00:00.001Z", "m"),
		asked(s, "2026-03-29T21:59:59.999Z", "m"),
		asked(s, "2026-03-29T21:59:59.999Z", "n", SIDE_CALL),
		asked(s, "2026-03-29T22:00:00.001Z", "m"),
		asked(s, "2026-03-30T01:00:00.000Z", "foreign", provider = ""),
	}
	_, problem := store.append_events(log, events)
	testing.expect_value(t, problem, "")

	// Three days of Berlin, of which summer time cuts the second short.
	days: [][]Calls
	days, problem = daily(log, {"2026-03-27T23:00:00", "2026-03-28T23:00:00", "2026-03-29T22:00:00"})
	testing.expect_value(t, problem, "")
	if testing.expect_value(t, len(days), 3) && testing.expect_value(t, len(days[1]), 2) && testing.expect_value(t, len(days[2]), 1) {
		testing.expect_value(t, len(days[0]), 0)
		testing.expect_value(t, days[1][0], Calls{provider = "p", model = "m", count = 2, usage = {input = 10}})
		testing.expect_value(t, days[1][1].model, "n")
		testing.expect_value(t, days[2][0].count, 1)
	}

	models: []Used
	models, problem = used(log)
	testing.expect_value(t, problem, "")
	if testing.expect_value(t, len(models), 2) {
		testing.expect_value(t, models[1], Used{"p", "m", "2026-03-29T22:00:00.001Z"})
	}
}

@(test)
a_blank_branch_has_none_of_the_conversation :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	say(t, s, "one")
	child, problem := branch(s, blank = true)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, child), "k=")
	child.conversation = new(engine.Session)
	say(t, child, "alone")
	child, _ = open(log, child.id)
	testing.expect(t, child.parent == s.id && is_fork(child.id))
	testing.expect_value(t, line(t, child), "alone k=")
}

@(test)
a_word_left_is_told_once_and_again_after_an_undo :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	say(t, s, "one")
	testing.expect_value(t, leave_word(s, `it "moved"`), "")
	words, problem := unheard(s)
	testing.expect(t, problem == "" && len(words) == 1 && words[0] == `it "moved"`, problem)
	record_all(t, s, {role = .User, text = "two", aside = "<harness>\nit \"moved\"\n</harness>"})
	finish(s, .Completed, "")
	words, _ = unheard(s)
	testing.expect_value(t, len(words), 0)
	_, _, problem = undo(s)
	testing.expect_value(t, problem, "")
	words, _ = unheard(s)
	testing.expect_value(t, len(words), 1)
	// Nor does a fork hear what was left to its parent.
	child, _ := fork(s)
	words, _ = unheard(child)
	testing.expect_value(t, len(words), 0)
}

@(test)
an_errand_goes_on_from_the_last_finished_turn :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	// Of a session that nothing was said in, it is blank.
	child, problem := send_off(s)
	testing.expect_value(t, problem, "")
	testing.expect(t, child.parent == "" && child.errand == s.id && !is_fork(child.id))
	child.conversation = new(engine.Session)
	say(t, child, "alone")
	say(t, s, "one")
	record_all(t, s, {role = .User, text = "still at it"})
	child, problem = send_off(s)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, line(t, child), "one k=")
	child.conversation = new(engine.Session)
	say(t, child, "fix it")
	child, _ = open(log, child.id)
	testing.expect(t, child.errand == s.id && child.parent == s.id && payer(child) == s.id && payer(s) == s.id)
	// What works for it spends for its sender too.
	helper: ^Session
	helper, problem = branch(child)
	testing.expect_value(t, payer(helper), s.id)

	testing.expect_value(t, errand_begun(s, child.id, "fix it"), "")
	testing.expect_value(t, errand_over(s, child.id, {task = "fix it", outcome = .Failed, reason = "no key"}, "", {{path = "a"}, {path = "b"}}), "")
	listed, _ := errands(s)
	testing.expect(t, len(listed) == 1 && listed[0].outcome == .Failed && listed[0].id == child.id && listed[0].ended != {})
	words, _ := unheard(s)
	testing.expect(t, len(words) == 1 && words[0] == `The errand "fix it" failed (no key); it changed a, b.`, fmt.tprint(words))
	e, known := errand_of(child)
	testing.expect(t, known && e.task == "fix it")
}

@(test)
what_turns_did_to_a_file_is_found_by_its_path :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	log, s := fresh(t)
	defer store.close(log)
	turned :: proc(t: ^testing.T, s: ^Session, steps, beside: string) {
		turn := new_turn()
		about := fmt.tprintf(`{{"parent-turn-id":"%s"}}`, s.head) if s.head != "" else "{}"
		_, problem := store.append_events(s.log, []store.Event{{session = s.id, turn = turn, kind = STARTED, text = "go", payload = about}, {session = s.id, turn = turn, kind = RESULT, payload = fmt.tprintf(`{{"steps":[%s]}}`, steps)}, {session = s.id, turn = turn, kind = CHANGED, payload = fmt.tprintf(`{{"steps":[%s]}}`, beside)}})
		testing.expect_value(t, problem, "")
		s.head, s.files = turn, turn
	}
	turned(t, s, `{"kind":"edited","what":"a","was":"1","left":"2"},{"kind":"edited","what":"a","was":"2","left":"3"},{"kind":"edited","what":"f","was":"2","left":"3"}`, `{"kind":"edited","what":"f","was":"1","left":"4"}`)
	turned(t, s, `{"kind":"edited","what":"/w/a","was":"3","left":"5"}`, `{"kind":"deleted","what":"gone","was":"1","left":""}`)
	found, problem := traces(s, "/w")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, fmt.tprint(found["a"][:]), `[["1", "3"], ["3", "5"]]`)
	// What a command did after a step wrote it is one with that.
	testing.expect_value(t, fmt.tprint(found["f"][:]), `[["1", "4"]]`)
	testing.expect_value(t, fmt.tprint(found["gone"][:]), `[["1", ""]]`)
	testing.expect_value(t, len(found), 3)
}
