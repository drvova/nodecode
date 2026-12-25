package tui

import "../client"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "core:time"

@(test)
a_draft_outlasts_the_shell :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	context.allocator = context.temp_allocator
	root, err := os.make_directory_temp("", "nodecode-drafts-*", context.temp_allocator)
	testing.expect(t, err == nil)
	defer os.remove_all(root)
	shell :: proc(root, session: string) -> ^App {
		app := new(App)
		app.home.root, app.session = root, session
		return app
	}
	file := fmt.tprintf("%s/odin/drafts/s-one.md", root)

	// Each comes back as it was, and its file goes.
	big := strings.repeat("line of a paste\n", 100 * 1024 / 16)
	for text in ([]string{"half a thought", "!rm x", " !not a command", "/undo", "two\nlines ", big}) {
		app := shell(root, "s-one")
		if len(text) > 1000 {
			paste(&app.editor, text)
		} else {
			set_text(&app.editor, text)
		}
		save_draft(app)
		info, _ := os.stat(file, context.temp_allocator)
		testing.expect(t, ODIN_OS == .Windows || info.mode == {.Read_User, .Write_User})
		next := shell(root, "s-one")
		find_draft(next)
		testing.expect(t, unfolded(&next.editor) == text && next.editor.at == len(next.editor.text))
		testing.expect_value(t, next.toast, "your draft is back")
		testing.expect(t, !os.exists(file) && next.dialog.kind == .None)
	}

	app := shell(root, "s-one")
	set_text(&app.editor, "look at [Image #1] and [Image #2]")
	save_draft(app)
	next := shell(root, "s-one")
	find_draft(next)
	testing.expect_value(t, next.toast, "your draft is back, but for 2 pictures")
	testing.expect_value(t, said(&next.editor), "look at  and ")

	// What was typed already is not written over, nor is the file.
	save_draft(app)
	next = shell(root, "s-one")
	set_text(&next.editor, "other")
	find_draft(next)
	save_draft(next)
	testing.expect_value(t, said(&next.editor), "other")
	kept, _ := os.read_entire_file(file, context.temp_allocator)
	testing.expect_value(t, string(kept), "look at [Image #1] and [Image #2]")

	// Another shell's newer one is not taken away; its own is.
	later := time.time_add(time.now(), time.Minute)
	testing.expect(t, os.change_times(file, later, later) == nil)
	empty(&app.editor)
	save_draft(app)
	testing.expect(t, os.exists(file))
	set_text(&app.editor, "mine")
	save_draft(app)
	empty(&app.editor)
	save_draft(app)
	testing.expect(t, !os.exists(file))

	// One that could not be sent is the same as before it went, and is written again.
	long_since := time.tick_add(time.tick_now(), -time.Minute)
	set_text(&app.editor, "a prompt")
	pulse_draft(app, long_since)
	pulse_draft(app, time.tick_now())
	testing.expect(t, os.exists(file))
	drop_draft(app)
	testing.expect(t, !os.exists(file))
	pulse_draft(app, long_since)
	pulse_draft(app, time.tick_now())
	testing.expect(t, os.exists(file))
	empty(&app.editor)
	save_draft(app)
	pulse_draft(app, long_since)
	testing.expect_value(t, pulse_draft(app, time.tick_now()), -1)
	testing.expect_value(t, pulse_draft(app, time.tick_now()), -1)

	// Too much, a session kept in memory only, and an id that is a path.
	set_text(&app.editor, strings.repeat("x", 300 * 1024))
	save_draft(app)
	testing.expect(t, !os.exists(file))
	set_text(&app.editor, "x")
	app.ephemeral = true
	save_draft(app)
	testing.expect(t, !os.exists(file))
	app.ephemeral = false
	app.session = "../../s-out"
	save_draft(app)
	testing.expect(t, !os.exists(fmt.tprintf("%s/s-out.md", root)))

	// A month later nobody comes back for it.
	app.session = "s-one"
	save_draft(app)
	sweep_drafts(app.home)
	testing.expect(t, os.exists(file))
	long_ago := time.time_add(time.now(), -31 * 24 * time.Hour)
	testing.expect(t, os.change_times(file, long_ago, long_ago) == nil)
	sweep_drafts(app.home)
	testing.expect(t, !os.exists(file))
}

@(test)
a_slash_says_nothing_when_nobody_is_there :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.link = new(client.Link)
	app.link.lost = true
	send(app, .Commands, "list_commands")
	testing.expect_value(t, app.toast, "")
	send(app, .Sessions, "list_sessions")
	testing.expect(t, app.toast != "")
}
