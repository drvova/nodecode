package tui

import "../history"
import "../home"
import "core:fmt"
import "core:hash"
import "core:os"
import "core:strings"
import "core:time"

// What is written and not sent outlasts the shell: a file of the session's in
// odin/drafts of the home, which is taken away as the draft comes back.

@(private)
LARGEST_DRAFT :: 256 * 1024
@(private)
DRAFT_WAIT :: 2 * time.Second
@(private)
DRAFT_KEPT :: 30 * 24 * time.Hour
// More than this comes back folded, as if it had been pasted.
@(private)
DRAFT_OPEN :: 16 * 1024

// Draft_File is that of the session the shell is in.
@(private)
Draft_File :: struct {
	// When the file was written, as far as this shell wrote or read it. Another
	// time is another shell's draft, which is not taken away.
	at:      time.Time,
	// The composer as it was last looked at, and when it became so; zero once that
	// is written.
	seen:    u64,
	changed: time.Tick,
	// The composer had other words when the session was entered: the file stays.
	left:    bool,
	failed:  bool,
}

// draft_file is where a session's draft goes, or nothing where there is to be none.
@(private)
draft_file :: proc(app: ^App) -> string {
	if app.ephemeral || !history.is_id(app.session) {
		return ""
	}
	return home.path(app.home, fmt.tprintf("odin/drafts/%s.md", app.session), context.temp_allocator)
}

// save_draft has the file say what the composer does.
@(private)
save_draft :: proc(app: ^App) {
	f := &app.draft_file
	f.changed = {}
	file := draft_file(app)
	if file == "" || f.left {
		return
	}
	text := app.draft if app.at_prompt > 0 else unfolded(&app.editor)
	if strings.trim_space(text) == "" {
		drop_draft(app)
		return
	}
	if len(text) > LARGEST_DRAFT {
		return
	}
	if problem := home.write_private(file, text); problem != "" {
		if !f.failed {
			notice(app, fmt.tprintf("the draft is not kept: %s", problem), bad = true)
		}
		f.failed = true
		return
	}
	f.at, _ = os.modification_time_by_path(file)
}

// drop_draft takes the file away, if it is this shell's.
@(private)
drop_draft :: proc(app: ^App) {
	file := draft_file(app)
	if file == "" || app.draft_file.at == {} {
		return
	}
	if at, err := os.modification_time_by_path(file); err == nil && at == app.draft_file.at {
		os.remove(file)
	}
	// The same text again, as when it could not be sent, is to be written again.
	app.draft_file.at, app.draft_file.seen = {}, 0
}

// find_draft puts back what the session that was entered has a file of.
@(private)
find_draft :: proc(app: ^App) {
	f := &app.draft_file
	f^ = {failed = f.failed}
	file := draft_file(app)
	if file == "" {
		return
	}
	info, missing := os.stat(file, context.temp_allocator)
	if missing != nil || info.size > LARGEST_DRAFT {
		return
	}
	data, err := os.read_entire_file(file, context.temp_allocator)
	if err != nil {
		return
	}
	text := string(data)
	if len(app.editor.text) > 0 {
		f.left = unfolded(&app.editor) != text
		f.at = {} if f.left else info.modification_time
		return
	}
	f.at = info.modification_time
	drop_draft(app)
	images := 0
	for i in 1 ..= 99 {
		// Their chips stand for nothing now.
		gone: bool
		text, gone = strings.remove_all(text, fmt.tprintf("[Image #%d]", i), context.temp_allocator)
		images += 1 if gone else 0
	}
	if strings.trim_space(text) == "" {
		return
	}
	if len(text) > DRAFT_OPEN {
		paste(&app.editor, text)
	} else {
		insert(&app.editor, text)
	}
	forget_past(&app.editor)
	changed(app)
	but := fmt.tprintf(", but for %d picture%s", images, "" if images == 1 else "s") if images > 0 else ""
	notice(app, fmt.tprintf("your draft is back%s", but))
}

// pulse_draft writes the draft once nothing was typed for a while. left is how
// long until then, or less than nothing.
@(private)
pulse_draft :: proc(app: ^App, now: time.Tick) -> (left: time.Duration) {
	f := &app.draft_file
	if seen := hash.fnv64a(app.editor.text[:]); seen != f.seen {
		f.seen, f.changed = seen, now
	}
	if f.changed == {} {
		return -1
	}
	if left = DRAFT_WAIT - time.tick_diff(f.changed, now); left <= 0 {
		save_draft(app)
		return -1
	}
	return
}

// sweep_drafts takes away those that nobody came back for.
@(private)
sweep_drafts :: proc(h: home.Home) {
	entries, _ := os.read_all_directory_by_path(home.path(h, "odin/drafts", context.temp_allocator), context.temp_allocator)
	for entry in entries {
		if entry.type == .Regular && time.since(entry.modification_time) > DRAFT_KEPT {
			os.remove(entry.fullpath)
		}
	}
}
