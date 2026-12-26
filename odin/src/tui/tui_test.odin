package tui

import "../client"
import "../commands"
import "../organism"
import "../programs"
import "../sys"
import "../wire"
import "core:encoding/base64"
import "core:fmt"
import "core:mem/virtual"
import "core:os"
import "core:slice"
import "core:strings"
import "core:testing"
import "core:time"

@(private)
reads :: proc(t: ^testing.T, text: string, wanted: Input, over := false, loc := #caller_location) {
	input, used := read_input(text, over)
	testing.expect_value(t, used, len(text), loc)
	testing.expectf(t, input == wanted, "%q is %v", text, input, loc = loc)
}

@(test)
keys_are_told_however_the_terminal_says_them :: proc(t: ^testing.T) {
	reads(t, "a", Key{code = .Rune, r = 'a'})
	reads(t, "é", Key{code = .Rune, r = 'é'})
	reads(t, "\r", Key{code = .Enter})
	reads(t, "\x03", Key{.Rune, 'c', {.Ctrl}})
	reads(t, "\x1b\r", Key{code = .Enter, mods = {.Alt}})
	reads(t, "\x1b[A", Key{code = .Up})
	reads(t, "\x1bOA", Key{code = .Up})
	reads(t, "\x1b[1;5D", Key{code = .Left, mods = {.Ctrl}})
	reads(t, "\x1b[5~", Key{code = .Page_Up})
	reads(t, "\x1b[13;2u", Key{code = .Enter, mods = {.Shift}})
	reads(t, "\x1b[27;2;13~", Key{code = .Enter, mods = {.Shift}})
	reads(t, "\x1b[<0;6;5M", Mouse{.Press, 5, 4})
	reads(t, "\x1b[<65;1;1M", Mouse{.Wheel_Down, 0, 0})
	reads(t, "\x1b[<35;6;5M", Mouse{.Move, 5, 4})
	reads(t, "\x1b[<66;1;1M", nil)
	reads(t, "\x1b[200~two\nlines\x1b[201~", Paste("two\nlines"))
	reads(t, "\x1b]11;rgb:ffff/0000/8080\x1b\\", Ground(Color{255, 0, 128, true}))
	// Begun, and nothing yet. Only an escape that nothing follows is the key.
	for text in ([]string{"\x1b", "\x1b[", "\x1b[1;5", "\xc3", "\x1b[200~half", "\x1b]11;rgb:"}) {
		_, used := read_input(text, false)
		testing.expectf(t, used == 0, "%q took %d", text, used)
	}
	reads(t, "\x1b", Key{code = .Escape}, over = true)
}

@(test)
a_chord_reads_back_as_it_is_written :: proc(t: ^testing.T) {
	for about in ACTIONS {
		rest := about.chords
		for text in strings.split_iterator(&rest, " ") {
			key, ok := parse_chord(text)
			testing.expect(t, ok, text)
			testing.expect_value(t, chord_of(key), text)
		}
	}
	key, _ := parse_chord("Ctrl+Shift+C")
	pressed, _ := read_input("\x1b[99;6u", true)
	testing.expect_value(t, normal(pressed.(Key)), key)
	for text in ([]string{"", "hyper+a", "f13", "word"}) {
		_, ok := parse_chord(text)
		testing.expect(t, !ok, text)
	}
}

@(test)
the_composer_edits_whole_signs_and_pastes :: proc(t: ^testing.T) {
	e: Editor
	defer close_editor(&e)
	press :: proc(e: ^Editor, code: Code, mods: bit_set[Mod] = {}, r: rune = 0) {
		edit(e, {code, r, mods})
	}
	insert(&e, "one two👨‍👩‍👧")
	press(&e, .Backspace)
	testing.expect_value(t, said(&e), "one two")
	press(&e, .Rune, {.Ctrl}, 'w')
	testing.expect_value(t, said(&e), "one ")
	insert(&e, "\nnext\tline")
	press(&e, .Home)
	testing.expect_value(t, e.at, len("one \n"))
	press(&e, .Rune, {.Ctrl}, 'k')
	testing.expect_value(t, said(&e), "one \n")

	set_text(&e, "see ")
	long := strings.repeat("line\n", 20, context.temp_allocator)
	paste(&e, long)
	testing.expect_value(t, said(&e), "see [Paste #1 · 20 lines]")
	insert(&e, " ok")
	text, _ := whole(&e)
	testing.expect_value(t, text, fmt.tprintf("see %s ok", long))
	set_text(&e, "see [Paste #1 · 20 lines]")
	press(&e, .Left)
	testing.expect_value(t, e.at, len("see "))
	press(&e, .Delete)
	testing.expect_value(t, said(&e), "see ")

	// A file that was picked goes whole, and nothing ahead of it with it.
	add_file(&e, "@src/a.odin")
	press(&e, .Rune, {.Ctrl}, 'w')
	testing.expect_value(t, said(&e), "see ")
	insert(&e, "@src/a.odin ")
	press(&e, .Backspace)
	press(&e, .Backspace)
	testing.expect_value(t, said(&e), "see ")
	// Another's name that begins as it does is text.
	insert(&e, "@src/a.odin2")
	press(&e, .Left)
	testing.expect_value(t, e.at, len("see @src/a.odin"))
}

@(test)
the_cursor_keeps_its_column_across_rows :: proc(t: ^testing.T) {
	e: Editor
	defer close_editor(&e)
	set_text(&e, "alpha beta gamma\nxy")
	rows := flow(said(&e), 11)
	testing.expect_value(t, len(rows), 3)
	testing.expect_value(t, said(&e)[rows[1].from:rows[1].to], "gamma")
	testing.expect(t, up_or_down(&e, 11, -1))
	testing.expect_value(t, e.at, len("alpha beta ga"))
	testing.expect(t, up_or_down(&e, 11, -1))
	testing.expect_value(t, e.at, 2)
	testing.expect(t, !up_or_down(&e, 11, -1))
}

@(test)
a_draft_takes_back_and_puts_back :: proc(t: ^testing.T) {
	e: Editor
	defer close_editor(&e)
	press :: proc(e: ^Editor, keys: string, mods: bit_set[Mod] = {}) {
		for r in keys {
			edit(e, {.Rune, r, mods})
		}
	}
	is :: proc(t: ^testing.T, e: ^Editor, text: string, at: int, loc := #caller_location) {
		testing.expect_value(t, said(e), text, loc)
		testing.expect_value(t, e.at, at, loc)
	}
	press(&e, "one two thrxx")
	press(&e, "hh", {.Ctrl})
	press(&e, "ee")
	press(&e, "z", {.Ctrl})
	is(t, &e, "one two thr", 11)
	press(&e, "z", {.Ctrl})
	is(t, &e, "one two thrxx", 13)
	press(&e, "z", {.Ctrl})
	is(t, &e, "", 0)
	press(&e, "z", {.Ctrl})
	is(t, &e, "", 0)

	// Erased on both sides of the cursor.
	press(&e, "abcdef")
	e.at = 3
	press(&e, "hdhd", {.Ctrl})
	is(t, &e, "af", 1)
	press(&e, "z", {.Ctrl})
	is(t, &e, "abcdef", 3)
	// Typed elsewhere is another step.
	press(&e, "x")
	e.at = 0
	press(&e, "y")
	press(&e, "z", {.Ctrl})
	is(t, &e, "abcxdef", 0)
	e.at = 3
	press(&e, "tz", {.Ctrl})
	is(t, &e, "abcxdef", 3)
	e.at = 0
	press(&e, "u", {.Alt})
	is(t, &e, "ABCXDEF", 7)
	press(&e, "z", {.Ctrl})
	is(t, &e, "abcxdef", 0)

	// A chip that comes back is one, each time.
	set_text(&e, "")
	long := strings.repeat("line\n", 20, context.temp_allocator)
	paste(&e, long)
	press(&e, "wyy", {.Ctrl})
	testing.expect_value(t, len(chips(&e)), 2)
	text, _ := whole(&e)
	testing.expect_value(t, text, strings.trim_space(strings.concatenate({long, long}, context.temp_allocator)))
	press(&e, "zzz", {.Ctrl})
	testing.expect_value(t, len(chips(&e)), 1)
	paste_picture(&e, {"image/png", strings.clone("AAAA")})
	press(&e, "h", {.Ctrl})
	_, pictures := whole(&e)
	testing.expect_value(t, len(pictures), 0)
	press(&e, "z", {.Ctrl})
	_, pictures = whole(&e)
	testing.expect_value(t, len(pictures), 1)
	press(&e, "w", {.Ctrl})
	empty(&e)
	press(&e, "zy", {.Ctrl})
	is(t, &e, "", 0)

	for _ in 0 ..< MAX_CHANGES + 5 {
		insert(&e, "a")
	}
	for _ in 0 ..< MAX_CHANGES + 5 {
		press(&e, "z", {.Ctrl})
	}
	is(t, &e, "aaaaa", 5)
}

@(test)
a_click_goes_beside_a_chip :: proc(t: ^testing.T) {
	e: Editor
	defer close_editor(&e)
	insert(&e, "ab 世界 ")
	paste_picture(&e, {"image/png", strings.clone("AAAA")})
	insert(&e, " cd\nlast")
	is :: proc(t: ^testing.T, e: ^Editor, width, row, column: int, before: string, loc := #caller_location) {
		point(e, width, row, column)
		testing.expect_value(t, said(e)[:e.at], before, loc)
	}
	is(t, &e, 40, 0, 1, "a")
	is(t, &e, 40, 0, 4, "ab ")
	is(t, &e, 40, 0, 12, "ab 世界 ")
	is(t, &e, 40, 0, 13, "ab 世界 [Image #1]")
	is(t, &e, 40, 0, 17, "ab 世界 [Image #1]")
	is(t, &e, 40, 0, 39, "ab 世界 [Image #1] cd")
	is(t, &e, 40, 1, 2, "ab 世界 [Image #1] cd\nla")
	is(t, &e, 40, 9, 0, "ab 世界 [Image #1] cd\n")
	// In every width, and up and down as well.
	for width in 4 ..< 20 {
		rows := flow(said(&e), width)
		for row in 0 ..< len(rows) {
			for column in 0 ..< width {
				for by in -1 ..= 1 {
					point(&e, width, row, column)
					if by != 0 {
						up_or_down(&e, width, by)
					}
					from, to := chip_around(&e, e.at)
					testing.expectf(t, from == to, "%d of %d, %d is in a chip", column, width, row)
				}
			}
		}
		e.at = 0
		for i := 0; up_or_down(&e, width, 1); i += 1 {
			if !testing.expect(t, i < 20, "it stays where it is") {
				break
			}
		}
	}
}

@(test)
a_pasted_path_is_the_image_there :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	folder, _ := os.make_directory_temp("", "nodecode-tui-*", context.temp_allocator)
	defer os.remove_all(folder)
	folder = sys.slashes(folder)
	image := strings.concatenate({folder, "/a shot's.png"})
	other := strings.concatenate({folder, "/b.png"})
	big := strings.concatenate({folder, "/big.gif"})
	PNG :: "\x89PNG\r\n\x1a\nrest"
	testing.expect(t, os.write_entire_file(image, PNG) == nil)
	testing.expect(t, os.write_entire_file(other, "words") == nil)
	testing.expect(t, os.write_entire_file(big, strings.concatenate({"GIF8", strings.repeat("x", organism.MAX_IMAGE)})) == nil)

	ways := make([dynamic]string)
	append(&ways, image, fmt.tprintf("%s \r\n", image), fmt.tprintf(`"%s"`, image))
	when ODIN_OS == .Windows {
		append(&ways, fmt.tprintf("file:///%s/a%%20shot's.png", folder))
	} else {
		append(&ways, fmt.tprintf(`%s/a\ shot\'s.png`, folder), fmt.tprintf(`'%s/a shot'\''s.png'`, folder))
		append(&ways, fmt.tprintf("file://%s/a%%20shot's.png", folder), fmt.tprintf("file://localhost%s/a%%20shot's.png", folder))
	}
	for way in ways {
		picture, name, problem := pasted_picture(way)
		testing.expect_value(t, picture, client.Picture{"image/png", base64.encode(transmute([]byte)string(PNG))})
		testing.expect_value(t, name, "a shot's.png")
		testing.expect_value(t, problem, "")
	}
	for way in ([]string{other, folder, "a shot's.png", "", "'", fmt.tprintf("see %s", image), fmt.tprintf("%s\n%s", image, image), fmt.tprintf(`"%s" "%s"`, image, image)}) {
		picture, _, problem := pasted_picture(way)
		testing.expect(t, picture.media == "" && problem == "", way)
	}
	_, name, problem := pasted_picture(big)
	testing.expect_value(t, name, "big.gif")
	testing.expect(t, strings.contains(problem, "at most"), problem)
}

@(private)
shown :: proc(lines: []Line) -> string {
	b := strings.builder_make(context.temp_allocator)
	for line in lines {
		fmt.sbprintln(&b, strings.trim_right_space(plain_text(line)))
	}
	return strings.to_string(b)
}

@(test)
markdown_shows_without_its_marks :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p, _ := palette_named({}, DEFAULT_THEME, {})
	is :: proc(t: ^testing.T, p: ^Palette, text, wanted: string, width := 40, loc := #caller_location) {
		testing.expect_value(t, shown(markdown(text, width, p)), wanted, loc)
	}
	is(t, &p, "# Top\nwords **bold** and `co*de*`\non", " Top\n\n words bold and co*de*\n on\n")
	is(t, &p, "snake_case_name * 2 * 3 [a](b_c) [b_c](b_c) ~~x~~", " snake_case_name * 2 * 3 a (b_c) b_c x\n", 60)
	is(t, &p, "- one\n    - two\n\n      its own\n\n- [x] done\nstill\n\n3. three\n3. four\n\nend", " • one\n   ◦ two\n     its own\n • [x] done\n       still\n\n 3. three\n 4. four\n\n end\n")
	is(t, &p, "- one two three four", " • one two\n   three four\n", 14)
	is(t, &p, "a\n```c\nif (x) {\n\n\ty\n}\n```\nb", " a\n\n┌ c\n│ if (x) {\n│\n│     y\n│ }\n└\n\n b\n")
	// It is still being written.
	is(t, &p, "```\nopen", "┌\n│ open\n└\n")
	is(t, &p, "> quoted\n>\n> - on\n> > in", " ▏ quoted\n ▏\n ▏ • on\n ▏\n ▏ ▏ in\n")
	is(t, &p, "| a | b |\n|---|--:|\n| long | `x|y` |", " a    │   b\n ─────┼────\n long │ x|y\n")
	is(t, &p, "| a | bee |\n|---|---|\n| one | two three |", " a   │ bee\n ────┼───────\n one │ two\n     │ three\n", 14)
	// Too narrow for the words, a row is a record.
	is(t, &p, "| a | bee |\n|---|---|\n| one | two three |\n| x | y |", " a    one\n bee  two\n      three\n ──────────\n a    x\n bee  y\n", 12)
}

// Pressed again before the host answered the press before, the level goes on
// from what was pressed last.
@(test)
a_late_answer_does_not_put_an_effort_back :: proc(t: ^testing.T) {
	app := new(App, context.temp_allocator)
	context.allocator = context.temp_allocator
	app.session, app.effort = strings.clone("s"), strings.clone("low")
	old, _ := wire.parse(`{"target":{"effort":"off"}}`, false, context.temp_allocator)
	app.waiting["c"] = {kind = .Line, session = "s", text = "/effort low"}
	on_state(app, old)
	testing.expect_value(t, app.effort, "low")
	delete_key(&app.waiting, "c")
	on_state(app, old)
	testing.expect_value(t, app.effort, "off")
}

// The state after a turn may come behind the key that opened it.
@(test)
what_can_be_evicted_is_said_again_as_the_state_comes :: proc(t: ^testing.T) {
	app := new(App, context.temp_allocator)
	context.allocator = context.temp_allocator
	open_dialog(app, .Evict)
	results := &app.dialog.items[len(app.dialog.items) - 1]
	testing.expect_value(t, results.about, "none is large enough to be worth it")
	state, _ := wire.parse(`{"context":{"old_results":2700}}`, false, context.temp_allocator)
	on_state(app, state)
	testing.expect_value(t, results.about, "about 2.7k tokens")
}

// What a command answers may show others: those stand out from what they do.
@(test)
a_command_in_an_answer_stands_out :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	quiet, strong := Style{}, Style{bold = true}
	spans := said_spans("none yet\n\n/x add NAME   adds one\n/x alone", quiet, strong)
	testing.expect_value(t, plain_text({spans = spans}), "none yet\n\n/x add NAME   adds one\n/x alone")
	for span in spans {
		testing.expect_value(t, span.style == strong, span.text == "/x add NAME")
	}
}

// It cannot be taken for a line of its own, and a selection has none of what moves it in.
@(test)
a_long_line_of_code_goes_on_further_in :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	lines := wrap_code(one("  return first(one, two, three)", {}), 22, one("7 ", {}), one("  ", {}))
	testing.expect_value(t, len(lines), 2)
	testing.expect_value(t, plain_text(lines[0]), "7   return first(one,")
	testing.expect_value(t, plain_text(lines[1]), "      two, three)")
	testing.expect(t, lines[0].gutter == 2 && lines[1].gutter == 6 && lines[1].soft)
}

@(test)
a_mistyped_command_names_the_one_that_is_close :: proc(t: ^testing.T) {
	offered := []Suggestion{{text = "/themes"}, {text = "/sessions", alias = "/resume"}, {text = "/tree"}}
	testing.expect_value(t, near_command(offered, "/theme dark"), "/themes")
	testing.expect_value(t, near_command(offered, "/resme"), "/resume")
	testing.expect_value(t, near_command(offered, "/deploy"), "")
	testing.expect_value(t, near_command(offered, "/x"), "")
}

// A bare slash is not to overwhelm; what it leaves out is one word away.
@(test)
a_slash_shows_a_few_commands_and_finds_them_all :: proc(t: ^testing.T) {
	commands := []Suggestion{
		{text = "/clear", alias = "/new", about = "Start a fresh session"},
		{text = "/undo", about = "Rewind the last turn"},
		{text = "/evict", about = "Take old turns out of the context"},
		{text = "/usage", about = "What the tokens cost"},
	}
	e: Editor
	f: Files
	w: Words
	defer delete(e.text)
	set_text(&e, "/")
	bare := suggest(&e, commands, &f, &w, "")
	testing.expect(t, len(bare.list) == 3 && bare.others == 1 && !bare.guessed)
	for look in ([][2]string{{"/new", "/clear"}, {"/evi", "/evict"}, {"/Cost", "/usage"}}) {
		set_text(&e, look[0])
		found := suggest(&e, commands, &f, &w, "")
		testing.expect(t, len(found.list) == 1 && found.list[0].text == look[1], look[0])
		// What was only guessed at does not run on Enter.
		testing.expect_value(t, found.guessed, look[1] == "/usage")
	}
}

@(test)
what_a_command_takes_is_suggested :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	app := new(App)
	defer free(app)
	context.allocator = context.temp_allocator
	for text in ([]string{"/models", "/cells", "/btw", "/export", "/errand"}) {
		append(&app.commands, Suggestion{text = text})
	}
	append(&app.commands, Suggestion{text = "/think", alias = "/effort"}, Suggestion{text = "/weather", about = "The weather of a town"}, Suggestion{text = "/fix", about = "Mend it", hint = "ISSUE", written = true})
	app.keys = read_keys({root = "/nowhere"})
	app.efforts = {"off", "low", "high"}
	// Which are offered for a line, and what stands behind the one that is taken.
	of :: proc(app: ^App, line: string) -> string {
		set_text(&app.editor, line)
		changed(app)
		names := make([dynamic]string)
		for item in suggestions(app).list {
			append(&names, item.text)
		}
		return strings.join(names[:], " ")
	}
	testing.expect_value(t, of(app, "/effort h"), "high")
	testing.expect_value(t, of(app, "/effort "), "default off low high")
	testing.expect_value(t, of(app, "/effort high"), "")
	testing.expect_value(t, of(app, "/btw x"), "")
	testing.expect_value(t, of(app, "/rollback "), "")
	testing.expect_value(t, of(app, "/errand s"), "stop")

	models, _ := wire.parse(`{"models":[{"provider":"a","model":"x-song"},{"provider":"b","model":"claude-sonnet"},{"provider":"c","model":"sonar"},{"provider":"s","model":"ops"},{"provider":"d","model":"other"}]}`)
	app.words = {command = "/models", opening = 7}
	take_words(&app.words, "6", models)
	testing.expect_value(t, len(app.words.list), 0)
	take_words(&app.words, "7", models)
	testing.expect_value(t, of(app, "/models son"), "c/sonar a/x-song b/claude-sonnet")
	testing.expect_value(t, of(app, "/models sop"), "s/ops")
	testing.expect_value(t, of(app, "/models c/sonar "), "here")
	testing.expect_value(t, of(app, "/models a b c"), "")
	app.words.command = "/cells"
	testing.expect_value(t, of(app, "/cells guard "), "on off remove")
	set_text(&app.editor, "/cells guard on")
	app.editor.at = len("/cells guard ")
	testing.expect_value(t, len(suggestions(app).list), 0)

	testing.expect_value(t, hint_of("/fix ", app.commands[:]), "ISSUE")
	testing.expect_value(t, hint_of("/weather ", app.commands[:]), "The weather of a town")
	testing.expect_value(t, hint_of("/fix 3", app.commands[:]), "")
	testing.expect_value(t, hint_of("/models ", app.commands[:]), "")

	// Enter sends the line as it is until an arrow was pressed; Tab takes the first.
	of(app, "/effort ")
	on_key(app, {code = .Down})
	testing.expect(t, app.picked && app.chosen == 0)
	on_key(app, {code = .Down})
	on_key(app, {code = .Enter})
	testing.expect_value(t, said(&app.editor), "/effort off")
	of(app, "/effort l")
	on_key(app, {code = .Tab})
	testing.expect_value(t, said(&app.editor), "/effort low")
}

@(test)
paths_with_a_blank_are_quoted :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	folder, err := os.make_directory_temp("", "nodecode-paths-*", context.temp_allocator)
	testing.expect(t, err == nil)
	defer os.remove_all(folder)
	os.make_directory(fmt.tprintf("%s/my notes", folder))
	_ = os.write_entire_file(fmt.tprintf("%s/my file.md", folder), "x")
	_ = os.write_entire_file(fmt.tprintf("%s/my notes/a.md", folder), "x")
	found := paths_like("my", folder)
	testing.expect(t, len(found) == 2 && found[0].text == `"my file.md"` && found[1].text == `"my notes/` && found[1].opens)
	found = paths_like(`"my notes/`, folder)
	testing.expect(t, len(found) == 1 && found[0].text == `"my notes/a.md"`)
}

@(test)
the_guide_has_each_command_and_key_once :: proc(t: ^testing.T) {
	app := new(App)
	defer free(app)
	context.allocator = context.temp_allocator
	placed: [Action]int
	for part in GUIDE {
		for row in part.rows {
			if action, there := row.action.?; there {
				placed[action] += 1
			}
		}
	}
	for times, action in placed {
		testing.expectf(t, times == 1, "%v is in the guide %d times", action, times)
	}
	for name in commands.Name {
		if !is_only_here(name) {
			continue
		}
		command := Suggestion{text = fmt.tprintf("/%s", commands.name_of(name)), about = commands.slash_about(name)}
		_, known := place_of(command.text)
		testing.expectf(t, known, "%s is not in the guide", command.text)
		append(&app.commands, command)
	}
	append(&app.commands, Suggestion{text = "/weather", about = "What a cell tells"})

	find, _ := parse_chord("ctrl+l")
	app.keys.actions[.Find] = {find}
	offer_guide(app)
	rows := 0
	for item in app.dialog.items {
		if item.label == "/find" {
			rows += 1
			testing.expect_value(t, item.aside, "Ctrl+L")
			testing.expect_value(t, item.group, "Look and find")
		}
		testing.expect(t, item.label != "Ctrl+L")
	}
	testing.expect_value(t, rows, 1)
	last := app.dialog.items[len(app.dialog.items) - 1]
	testing.expect_value(t, last.label, "/weather")
	testing.expect_value(t, last.group, "From cells")
}

@(test)
lines_break_between_words_and_never_through_a_sign :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	lines := wrap(one("aa bb 漢字漢字漢字", {}), 6)
	testing.expect_value(t, shown(lines), "aa bb\n漢字漢\n字漢字\n")
	testing.expect(t, lines[1].soft && !lines[1].glued && lines[2].soft && lines[2].glued)
	for line in lines {
		testing.expect(t, spans_width(line.spans) <= 6)
	}
	testing.expect_value(t, tabs("a\tb\n\x1b[31mred\x1b[0m\r\n10%\r20%"), "a       b\nred\n20%")
	testing.expect_value(t, fitted("a long title", 7), "a long…")
}

@(test)
only_what_changed_is_written :: proc(t: ^testing.T) {
	s: Screen
	defer {
		delete(s.cells)
		delete(s.there)
		strings.builder_destroy(&s.out)
	}
	s.cursor_x = -1
	resize(&s, 20, 2)
	clear_screen(&s, {})
	put(&s, 0, 0, "count 1 \x1b[2Jof 2", {})
	first := strings.clone(flush(&s), context.temp_allocator)
	testing.expect(t, strings.contains(first, "count 1 [2Jof 2"), first)
	strings.builder_reset(&s.out)
	clear_screen(&s, {})
	put(&s, 0, 0, "count 3 \x1b[2Jof 2", {})
	second := flush(&s)
	testing.expect(t, strings.contains(second, "\x1b[1;7H") && !strings.contains(second, "count"), second)
}

@(test)
work_folds_when_it_is_over :: proc(t: ^testing.T) {
	tr: Transcript
	defer {
		for row in tr.rows {
			discard(row)
		}
		delete(tr.rows)
	}
	tr.palette, _ = palette_named({}, DEFAULT_THEME, {})
	hear :: proc(tr: ^Transcript, kind: type_of(client.Event{}.kind), text: string, call := "") {
		take(tr, {kind = kind, turn = "t", text = text, call = call, name = "eval"})
	}
	lines :: proc(tr: ^Transcript, running: bool) -> string {
		b := strings.builder_make(context.temp_allocator)
		placed, _ := lay_out(tr, 60, running)
		for part in placed {
			strings.write_string(&b, strings.trim_space(shown(part.lines)))
			strings.write_byte(&b, '|')
		}
		return strings.to_string(b)
	}
	hear(&tr, .Asked, "do")
	// Some providers use an id again.
	hear(&tr, .Call, `{"run":"// First\none()"}`, "c1")
	hear(&tr, .Result, "1", "c1")
	hear(&tr, .Call, `{"run":"// Second\ntwo()"}`, "c1")
	testing.expect_value(t, lines(&tr, true), "▌\n▌ do\n▌|│ ✓ First\n│ one()\n│\n│ 1|│ ● Second running\n│ two()|")
	hear(&tr, .Result, "2", "c1")
	hear(&tr, .Text, "half an ans")
	hear(&tr, .Voided, "")
	hear(&tr, .Text, "all of ")
	hear(&tr, .Text, "it")
	testing.expect_value(t, lines(&tr, true), "▌\n▌ do\n▌|│ ✓ First\n│ one()\n│\n│ 1|│ ✓ Second\n│ two()\n│\n│ 2|all of it|")
	hear(&tr, .Answer, "all of it.")
	hear(&tr, .Completed, "")
	testing.expect_value(t, len(tr.rows), 4)
	// What changed a file stays when the rest is folded.
	take(&tr, {kind = .Call, turn = "t", name = "eval", call = "c2", text = `{"run":"nc.edit(a, b, c)"}`})
	take(&tr, {kind = .Result, turn = "t", call = "c2", text = "printed\nERROR: why", failed = true, steps = `[{"kind":"read","what":"a"},{"kind":"edited","what":"a","added":1,"removed":1,"diff":"@@ -7 +7 @@\n-is one\n+is two\n"},{"kind":"failed","what":""}]`})
	shows := lines(&tr, false)
	for part in ([]string{
		"▸ 3 steps · 1 read · 1 edit · 1 failed: why|all of it.|✓ Read a\n",
		"\n│ ✓ Edited a +1 −1\n│   7 − is one\n│   7 + is two\n",
		"\n│ ✕ Code failed\n│\n│ printed\n│ ERROR: why",
	}) {
		testing.expectf(t, strings.contains(shows, part), "%s in %s", part, shows)
	}
	testing.expect_value(t, tr.rows[1].result, "1")
	tr.developer = true
	testing.expect(t, strings.contains(lines(&tr, false), "two()"))
}

@(test)
what_is_left_behind_is_plain :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	tr: Transcript
	row :: proc(tr: ^Transcript, kind: Row_Kind, text: string) {
		made := new(Row)
		made.kind = kind
		strings.write_string(&made.text, text)
		append(&tr.rows, made)
	}
	testing.expect_value(t, parting(&tr, 60, 30), "")
	row(&tr, .User, "first")
	row(&tr, .Answer, "of the first")
	row(&tr, .User, "one\ntwo\nthree\nfour")
	testing.expect_value(t, parting(&tr, 60, 30), "\n> one\n  two\n  three\n  …\n\n")
	// What a model writes tells the terminal nothing.
	row(&tr, .Answer, "a\x1b]0;b\ac\u009bd and **bold**")
	testing.expect_value(t, parting(&tr, 60, 30), "\n> one\n  two\n  three\n  …\n\n acd and \x1b[0;1mbold\x1b[0m\n\n")
	row(&tr, .Answer, strings.repeat("line\n\n", 50))
	testing.expect_value(t, strings.count(parting(&tr, 60, 30), "\n"), 7 + 1 + 20)
}

@(test)
a_plan_goes_when_it_is_over_or_left :: proc(t: ^testing.T) {
	tr: Transcript
	defer {
		for row in tr.rows {
			discard(row)
		}
		delete(tr.rows)
		forget_plan(&tr)
		delete(tr.plan.steps)
	}
	told :: proc(tr: ^Transcript, steps: string) {
		take(tr, {kind = .Plan, steps = steps})
	}
	prompt :: proc(tr: ^Transcript) {
		take(tr, {kind = .Asked, turn = "t", text = "do"})
	}
	// How far a plan has come is nothing without one.
	told(&tr, `[{"kind":"plan","done":3}]`)
	testing.expect(t, !tr.plan.shown && tr.plan.done == 0)
	told(&tr, `[{"kind":"plan","what":"dig\nsow","done":0}]`)
	told(&tr, `[{"kind":"plan","done":1}]`)
	testing.expect(t, tr.plan.shown && tr.plan.done == 1 && len(tr.plan.steps) == 2)
	prompt(&tr)
	testing.expect(t, tr.plan.shown)
	prompt(&tr)
	testing.expect(t, !tr.plan.shown && len(tr.plan.steps) == 2)
	told(&tr, `[{"kind":"plan","done":9}]`)
	testing.expect(t, tr.plan.shown && tr.plan.done == 2)
	prompt(&tr)
	testing.expect(t, !tr.plan.shown && len(tr.plan.steps) == 0)
}

@(test)
the_plan_over_the_prompt_keeps_to_its_room :: proc(t: ^testing.T) {
	app := new(App, context.temp_allocator)
	defer delete(app.plan.steps)
	for text in ([]string{"dig", "sow", "water", "wait", "reap"}) {
		append(&app.plan.steps, text)
	}
	app.plan.done, app.plan.shown = 1, true
	is :: proc(t: ^testing.T, app: ^App, height: int, wanted: string, loc := #caller_location) {
		app.screen.height = height
		testing.expect_value(t, shown(todo_lines(app, 40)), wanted, loc)
	}
	is(t, app, 30, " Plan · 1 of 5 done\n ✓ dig\n ▸ sow\n ○ water\n ○ wait\n ○ reap\n")
	is(t, app, 12, " Plan · 1 of 5 done\n ✓ dig\n ▸ sow\n   … 3 more\n")
	is(t, app, 6, " Plan · 1 of 5 done\n ▸ sow\n")
	app.plan.done = 5
	is(t, app, 9, " Plan · 5 of 5 done\n ✓ wait\n ✓ reap\n")
}

@(test)
comments_on_changes_name_their_lines :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	row :: proc(kind: Row_Kind, text: string, steps: ..Step) -> ^Row {
		made := new(Row)
		made.kind = kind
		strings.write_string(&made.text, text)
		append(&made.steps, ..steps)
		return made
	}
	v: Review
	defer virtual.arena_destroy(&v.memory)
	read_review(&v, {
		row(.User, "first"),
		row(.Call, "", Step{kind = .Created, what = "b.odin", added = 90, diff = "@@ -1 +1 @@\n+one\n"}),
		row(.User, "second"),
		row(.Call, "", Step{kind = .Read, what = "c.odin"}, Step{kind = .Edited, what = "a.odin", added = 1, removed = 1, diff = "@@ -7 +7 @@\n six\n-\told\n+\tnew\n"}),
	})
	testing.expect_value(t, len(v.files), 2)
	testing.expect_value(t, tally(&v, false), Tally{files = 1, added = 1, removed = 1})
	testing.expect_value(t, tally(&v, true), Tally{files = 2, added = 91, removed = 1})
	// What the log did not keep is owned up to.
	testing.expect(t, strings.has_prefix(v.lines[3].text, "89 more changed lines"))
	// The last turn is what is in view first, and its headings are passed over.
	testing.expect(t, stand_on_line(&v, 0, 1) && v.lines[v.chosen].kind == .File && v.lines[v.chosen].file == 1)
	testing.expect_value(t, review_draft(&v), "")
	for &line in v.lines {
		if line.code.sign == '-' {
			line.note = "keep this"
		}
	}
	v.lines[0].note = "split it"
	testing.expect_value(t, review_draft(&v), "My comments on your changes:\n- b.odin: split it\n- a.odin:8 (removed) `old`: keep this")
}

@(test)
what_a_turn_changed_besides_is_one_line_until_it_is_opened :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	tr: Transcript
	tr.palette, _ = palette_named({}, DEFAULT_THEME, {})
	take(&tr, {kind = .Asked, turn = "t", text = "go", at = "2026-01-01T00:00:00Z"})
	take(&tr, {kind = .Call, turn = "t", call = "c", name = "eval", text = "{}", at = "2026-01-01T00:00:00Z"})
	take(&tr, {kind = .Result, turn = "t", call = "c", past = true, at = "2026-01-01T00:00:01Z", steps = `[{"kind":"edited","what":"a","added":1,"diff":"@@ -1 +1 @@\n+x\n"}]`})
	take(&tr, {kind = .Cancelled, turn = "t", at = "2026-01-01T00:00:02Z"})
	testing.expect(t, ended_early(&tr))
	take(&tr, {kind = .Changed, turn = "t", steps = `[{"kind":"edited","what":"b c","added":1,"removed":1,"diff":"@@ -1 +1 @@\n-old\n+new\n"},{"kind":"deleted","what":"d","removed":1,"diff":"@@ -1 +0 @@\n-x\n"},{"kind":"more","count":8}]`})
	testing.expect(t, ended_early(&tr))
	placed, _ := lay_out(&tr, 60, false)
	last := placed[len(placed) - 1]
	testing.expect_value(t, shown(last.lines), " ▸ 10 more files changed during this turn\n")
	last.row.turned = true
	placed, _ = lay_out(&tr, 60, false)
	said := shown(placed[len(placed) - 1].lines)
	for part in ([]string{" ▾ 10 more files", "   changed during this turn, not by an edit\n", "Edited b c +1 −1", "− old", "+ new", "Deleted d −1", "… and 8 more"}) {
		testing.expect(t, strings.contains(said, part), said)
	}
	v: Review
	defer virtual.arena_destroy(&v.memory)
	read_review(&v, tr.rows[:])
	testing.expect_value(t, len(v.files), 3)
	testing.expect_value(t, v.lines[len(v.lines) - 1].text, "8 more files changed during this turn, not by an edit")
	testing.expect(t, slice.any_of_proc(v.lines, proc(line: Review_Line) -> bool {return line.text == "deleted · changed during this turn, not by an edit"}))
}

@(test)
words_are_found_across_the_breaks_of_a_line :: proc(t: ^testing.T) {
	app := new(App)
	defer {
		for row in app.rows {
			discard(row)
		}
		delete(app.rows)
		delete(app.view.found)
		empty(&app.dialog.look)
		close_editor(&app.dialog.look)
		free(app)
	}
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	take(&app.transcript, {kind = .Asked, turn = "t", text = "The quick brown Fox, a fox"})
	take(&app.transcript, {kind = .Answer, turn = "t", text = "Ünïcode and a_word_too_long_for_its_line"})
	places :: proc(app: ^App, look: string, width: int) -> int {
		set_text(&app.dialog.look, look)
		seek(app, width)
		return len(app.view.found)
	}
	for width in ([]int{12, 17, 80}) {
		testing.expect_value(t, places(app, "FOX", width), 2)
		testing.expect_value(t, places(app, "quick brown fox", width), 1)
		testing.expect_value(t, places(app, "ünïcode AND", width), 1)
		testing.expect_value(t, places(app, "long_for_its_line", width), 1)
		testing.expect_value(t, places(app, "a fox ünï", width), 0)
	}
	testing.expect_value(t, places(app, "", 80), 0)
	// Only the other viewport has what a call printed.
	take(&app.transcript, {kind = .Call, turn = "t", name = "eval", call = "c", text = `{"run":"// Look\none()"}`})
	take(&app.transcript, {kind = .Result, turn = "t", call = "c", text = "a zebra, a zebra"})
	take(&app.transcript, {kind = .Completed, turn = "t"})
	app.view.width = 60
	for known in ([]struct {
		look:          string,
		found, folded: int,
	}{{"zebra", 0, 2}, {"fox", 2, 0}, {"nowhere", 0, 0}}) {
		set_text(&app.dialog.look, known.look)
		find_anew(app)
		testing.expect_value(t, app.view.folded, known.folded)
		testing.expect_value(t, len(app.view.found), known.found)
		testing.expect(t, !app.developer)
	}
	testing.expect_value(t, not_there("Find", 0, "Ctrl+O", 60), "Find · not there")
	testing.expect_value(t, not_there("Find", 2, "Ctrl+O", 60), "Find · not there · 2 in outputs · Ctrl+O shows them")
	testing.expect_value(t, not_there("Find", 2, "Ctrl+O", 45), "not there · 2 in outputs · Ctrl+O shows them")
	testing.expect_value(t, not_there("Find", 2, "Ctrl+O", 36), "not there · 2 in outputs · Ctrl+O")
	testing.expect_value(t, not_there("Find", 2, "", 60), "Find · not there · 2 in outputs")
}

@(test)
a_failure_says_why_in_short :: proc(t: ^testing.T) {
	for known in ([][2]string{
		{"ERROR: run.odin(2:9) panic: on purpose", "panic: on purpose"},
		{"ERROR of its own\nERROR, not run: thing is missing\nIts definitions were not kept.", "not run: thing is missing"},
		{"ERROR, nothing ran and nothing was kept:\nrun.odin(1:10) Error: Undeclared name: nope\n\tnc.print(nope)\n\t         ^~~^", "Undeclared name: nope"},
		{"ERROR: Traceback (most recent call last):\n  File \"a.py\", line 1\n    raise ValueError(\"Error: x\")\nValueError: x\nIts definitions were not kept.", "ValueError: x"},
		{"ERROR: it gave:\n\tnothing", "it gave"},
		{"[stopped]", ""},
	}) {
		testing.expect_value(t, why_of(known[0]), known[1])
	}
	tr: Transcript
	tr.palette, _ = palette_named({}, DEFAULT_THEME, {})
	work := Work{calls = 6, failed = 1, why = "5 is out of range 0..<1"}
	work.did[.Read] = 5
	for known in ([]struct {
		width: int,
		said:  string,
	}{
		{80, " ▸ 6 steps · 5 reads · 1 failed: 5 is out of range 0..<1…"},
		{50, " ▸ 6 steps · 5 reads · 1 failed: 5 is out of ra…"},
		{40, " ▸ 6 steps · 5 reads · 1 failed…"},
		{25, " ▸ 6 steps · 1 failed…"},
	}) {
		said := plain_text(fold_line(&tr, work, false, true, known.width)[0])
		testing.expect_value(t, said, known.said)
		testing.expect(t, width_of(said) < known.width)
	}
	testing.expect_value(t, plain_text(fold_line(&tr, work, true, false, 80)[0]), " ▾ 6 steps · 5 reads · 1 failed")
}

@(test)
what_came_below_is_counted_by_rows :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	app.keys.actions[.Scroll_End] = {{code = .End}}
	last :: proc(app: ^App, width: int) -> string {
		resize(&app.screen, width + 1, 6)
		clear(&app.view.regions)
		draw_transcript(app, 0, 0, width, 6)
		b := strings.builder_make()
		for column in 0 ..< width {
			cell := &app.screen.cells[5 * app.screen.width + column]
			strings.write_string(&b, string(cell.glyph[:cell.len]))
		}
		_, _, said := strings.partition(strings.to_string(b), " ↓ ")
		return strings.trim_space(said)
	}
	hear :: proc(app: ^App, kind: type_of(client.Event{}.kind), text: string, turn := "u") {
		take(&app.transcript, {kind = kind, turn = turn, text = text, call = "c", name = "eval"})
	}
	hear(app, .Asked, "do", "t")
	hear(app, .Answer, strings.repeat("全角\n\n", 20), "t")
	app.follow = true
	testing.expect_value(t, last(app, 60), "")
	scroll(app, -4)
	testing.expect_value(t, last(app, 60), "below · End")
	hear(app, .Text, "half")
	testing.expect_value(t, last(app, 60), "1 new · End")
	hear(app, .Text, strings.repeat("\n\nmore", 9))
	testing.expect_value(t, last(app, 60), "1 new · End")
	hear(app, .Answer, "all of it")
	hear(app, .Call, `{"run":"one()"}`)
	hear(app, .Result, "1")
	add(&app.transcript, .Closed, "u", "")
	testing.expect_value(t, last(app, 60), "2 new · End")
	testing.expect_value(t, last(app, 30), "2 new")
	insert(&app.editor, "x")
	// The key is the draft's then.
	testing.expect_value(t, last(app, 60), "2 new")
	app.view.selected = true
	testing.expect_value(t, last(app, 60), "")
	app.view.selected = false
	last(app, 60)
	on_mouse(app, {kind = .Press, x = 58, y = 5})
	testing.expect(t, app.follow)
	testing.expect_value(t, last(app, 60), "")
	scroll(app, -4)
	testing.expect_value(t, last(app, 60), "below")
}

@(test)
an_answer_knows_its_headings_and_its_code :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p, _ := palette_named({}, DEFAULT_THEME, {})
	row := new(Row)
	row.kind = .Answer
	lines := markdown("# A `b`\nx\n## C\ny\n### D\nz\n## E\nw\n  ```sh\n  a\n  \tb\n  ```\n# #\nend", 40, &p)
	at :: proc(row: ^Row, lines: []Line, text: string) -> string {
		for line, i in lines {
			if strings.trim_space(plain_text(line)) == text {
				said := make([dynamic]string)
				for heading in headings_at({{row = row, lines = lines, y = 5}}, 5 + i) {
					append(&said, heading.title)
				}
				return strings.join(said[:], "/")
			}
		}
		return "not there"
	}
	testing.expect_value(t, at(row, lines, "x"), "A b")
	testing.expect_value(t, at(row, lines, "z"), "A b/C/D")
	testing.expect_value(t, at(row, lines, "w"), "A b/E")
	for line in lines {
		if line.source != "" {
			testing.expect_value(t, line.source, "a\n\tb")
		}
	}
}

@(test)
an_answer_is_commented_on_by_its_lines :: proc(t: ^testing.T) {
	v := new(Review)
	defer free(v)
	defer virtual.arena_destroy(&v.memory)
	v.of = .Answer
	lines := make([dynamic]Review_Line, context.temp_allocator)
	read_answer(v, &lines, "One\ntwo\n\n| a | b |\n|---|---|\n| c | d |\n~~~~sh\n# not a heading\n~~~\n~~~~\nlast")
	v.lines = lines[:]
	said := make([dynamic]string, context.temp_allocator)
	for line in v.lines {
		append(&said, fmt.tprintf("%s%s%s", "^" if line.apart else "", "=" if line.literal else "", line.text))
	}
	testing.expect_value(t, strings.join(said[:], "/", context.temp_allocator), "One/two/^| a | b |/| c | d |/^=# not a heading/=~~~/^last")
	v.lines[1].note = "no"
	testing.expect_value(t, review_draft(v), "My comments on your answer:\n- \"two\": no")
}

@(test)
what_was_gathered_for_a_prompt_is_one_line_until_it_is_opened :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	tr: Transcript
	tr.palette, _ = palette_named({}, DEFAULT_THEME, {})
	take(&tr, {kind = .Asked, turn = "t", text = "/commit now", facts = "branch: \"main\"\nchanged:"})
	placed, _ := lay_out(&tr, 60, false)
	testing.expect_value(t, shown(placed[0].lines), "▌\n▌ /commit now\n▌ ▸ sent with what git has here\n▌\n")
	testing.expect(t, opens(placed[0]))
	placed[0].row.turned = true
	placed, _ = lay_out(&tr, 60, false)
	testing.expect_value(t, shown(placed[0].lines), "▌\n▌ /commit now\n▌ ▾ sent with what git has here\n▌   branch: \"main\"\n▌   changed:\n▌\n")
	take(&tr, {kind = .Asked, turn = "u", text = "go"})
	placed, _ = lay_out(&tr, 60, false)
	testing.expect(t, !opens(placed[len(placed) - 1]))
}

@(test)
what_git_has_is_read_beside_and_read_again :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-review-*", context.allocator)
	defer os.remove_all(root)
	folder := fmt.tprintf("%s/work", root)
	os.make_directory(folder)
	put :: proc(folder, name, text: string) {
		assert(os.write_entire_file(fmt.tprintf("%s/%s", folder, name), text) == nil)
	}
	git :: proc(folder: string, args: ..string) {
		argv := make([dynamic]string)
		append(&argv, "git", "-C", folder, "-c", "user.name=t", "-c", "user.email=t@t", "-c", "commit.gpgsign=false")
		append(&argv, ..args)
		r := programs.run({argv = argv[:]})
		assert(r.exit_code == 0, r.output)
	}
	settled :: proc(t: ^testing.T, app: ^App, loc := #caller_location) -> string {
		v := app.dialog.review
		for since := time.tick_now(); v.reading != nil && time.tick_since(since) < 30 * time.Second; {
			settle_reading(v)
			time.sleep(time.Millisecond)
		}
		testing.expect(t, v.reading == nil, "it was not read", loc = loc)
		return seen(app)
	}
	seen :: proc(app: ^App) -> string {
		v := app.dialog.review
		b := strings.builder_make()
		for line, i in v.lines {
			if in_review(v, line) {
				strings.write_string(&b, "›" if i == v.chosen else "")
				strings.write_string(&b, strings.trim_left(shown(line_rows(app, i, line, 90)), "\n"))
			}
		}
		return strings.to_string(b)
	}
	stand_at :: proc(app: ^App, text: string) {
		v := app.dialog.review
		for line, i in v.lines {
			if in_review(v, line) && (line.text == text || line.code.text == text) {
				v.chosen = i
			}
		}
	}
	note :: proc(app: ^App, text: string) {
		review_key(app, {code = .Enter})
		insert(&app.dialog.look, text)
		review_key(app, {code = .Enter})
	}
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	app.where_ = folder

	open_review(app)
	testing.expect_value(t, app.toast, "nothing was changed in this session; /review . shows what git has")
	open_review(app, name = ".")
	testing.expect_value(t, seen(app), "›reading the changes ...\n")
	testing.expect_value(t, settled(t, app), "›/review . needs a git repository\n")
	// There is nothing to say a word on, wherever one goes.
	review_key(app, {code = .Enter})
	for _ in 0 ..< 3 {
		review_key(app, {code = .Down})
		review_key(app, {code = .Tab})
	}
	testing.expect(t, app.dialog.review.git && !app.dialog.review.writing)
	close_dialog(app)
	testing.expect_value(t, said(&app.editor), "")

	git(folder, "init", "-q", "-b", "main")
	put(folder, "a.txt", "one\ntwo\nthree\n")
	put(folder, "go.sum", "1\n")
	git(folder, "add", "-A")
	git(folder, "commit", "-qm", "first")
	add(&app.transcript, .User, "u1", "do it")
	take(&app.transcript, {kind = .Call, turn = "u1", call = "1", name = "eval", text = `{}`})
	take(&app.transcript, {kind = .Result, turn = "u1", call = "1", steps = `[{"kind":"edited","what":"s.txt","added":1,"removed":1,"diff":"@@ -1 +1 @@\n-old\n+new\n"}]`})
	open_review(app)
	v := app.dialog.review
	testing.expect(t, v.reading == nil && !v.git, "git was asked unasked")
	stand_at(app, "new")
	note(app, "of the session")
	review_scope(app, UNCOMMITTED)
	testing.expect_value(t, settled(t, app), "›nothing is changed\n")
	testing.expect_value(t, v.read_last.title, "uncommitted · 0 files")

	put(folder, "a.txt", "one\n2\nthree\n")
	put(folder, "go.sum", "2\n")
	put(folder, "new name", "\x1b[2Jx\n")
	review_key(app, READ_AGAIN)
	testing.expect_value(t, settled(t, app), "›a.txt +1 −1\n     1   one\n     2 − two\n     2 + 2\n     3   three\n▸ go.sum +1 −1  lock file\nnew name +1  new file\n     1 + ␛[2Jx\n")
	testing.expect_value(t, v.read_last.title, "uncommitted · 3 files · +3 −2")
	testing.expect_value(t, tally(v, false).files, 1)
	arrange_review(v, 120, 58)
	stand_at(app, "2")
	note(app, "why")
	stand_at(app, "go.sum")
	review_key(app, {code = .Enter})
	testing.expect(t, strings.contains(seen(app), "▾ go.sum +1 −1  lock file\n     1 − 1\n     1 + 2\n"), seen(app))
	note(app, "a file")
	stand_at(app, "two")
	note(app, "gone soon")
	// While one is written nothing moves under it.
	stand_at(app, "three")
	review_key(app, READ_AGAIN)
	review_key(app, {code = .Enter})
	put(folder, "a.txt", "zero\none\n2\ntwo\nthree\n")
	review_key(app, {code = .Escape})
	review_key(app, READ_AGAIN)
	said_now := settled(t, app)
	testing.expect(t, strings.contains(said_now, "     3 + 2\n     ✎  why\n"), said_now)
	arrange_review(v, 40, 0)
	testing.expect(t, strings.contains(seen(app), "     1 + zero\n     2   one\n     3 + 2\n     ✎  why\n     4   two\n›     5   three\n"), seen(app))
	close_dialog(app)
	testing.expect_value(t, said(&app.editor), "My comments on your changes:\n- s.txt:1 `new`: of the session\n\nMy comments on the changes (uncommitted):\n- a.txt:3 `2`: why\n- go.sum: a file\n- a.txt:2 (removed) `two`: gone soon")

	open_review(app, name = "nope")
	testing.expect_value(t, settled(t, app), "›there is no branch or commit nope\n")
	close_dialog(app)
	app.where_ = "/not/here"
	open_review(app, name = ".")
	testing.expect_value(t, settled(t, app), "›/review reads files on this machine only, and /not/here is not here\n")
	close_dialog(app)
}

@(test)
an_answer_the_output_limit_cut_is_one :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	defer free(app)
	defer discard_all(app)
	for event in ([]client.Event{
		{kind = .Asked, turn = "u1", text = "tell"},
		{kind = .Answer, turn = "u1", text = "First.\n"},
		{kind = .Answer, turn = "u1", text = "The quick ", goes_on = true},
		{kind = .Note, turn = "u1", text = "cut at the output limit; going on"},
		{kind = .Thinking, turn = "u1", text = "hm"},
		{kind = .Answer, turn = "u1", text = "brown", thinking = "hm", goes_on = true},
		{kind = .Answer, turn = "u1", text = "\nfox.\n"},
	}) {
		take(&app.transcript, event)
	}
	rows := app.rows[:]
	testing.expect_value(t, answer_at(rows, len(rows) - 1), "The quick brown\nfox.")
	testing.expect_value(t, answer_at(rows, 1), "First.")
	open_annotate(app)
	v := app.dialog.review
	testing.expect(t, len(v.files) == 1 && len(v.lines) == 2 && v.lines[0].text == "The quick brown" && v.lines[1].text == "fox.")
	close_dialog(app)
}

@(test)
answers_before_the_last_are_commented_on_together :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	defer free(app)
	defer discard_all(app)
	for word in ([]string{"one", "two", "three"}) {
		add(&app.transcript, .User, word, fmt.tprintf("prompt %s", word))
		add(&app.transcript, .Answer, word, "looking")
		add(&app.transcript, .Answer, word, fmt.tprintf("answer %s\nmore", word))
	}
	open_annotate(app)
	v := app.dialog.review
	standing :: proc(t: ^testing.T, v: ^Review, at: int, text: string, loc := #caller_location) {
		testing.expect_value(t, v.at, at, loc)
		testing.expect_value(t, v.lines[v.chosen].text, text, loc)
	}
	note :: proc(app: ^App, text: string) {
		review_key(app, {code = .Enter})
		insert(&app.dialog.look, text)
		// While it is written they go through it.
		review_key(app, {code = .Left})
		review_key(app, {code = .Enter})
	}
	standing(t, v, 2, "answer three")
	review_key(app, {code = .Right})
	standing(t, v, 2, "answer three")
	note(app, "good")
	standing(t, v, 2, "answer three")
	testing.expect_value(t, review_draft(v), "My comments on your answer:\n- \"answer three\": good")
	for _ in 0 ..< 3 {
		review_key(app, {code = .Left})
	}
	standing(t, v, 0, "answer one")
	review_key(app, {code = .End})
	standing(t, v, 0, "more")
	note(app, "less")
	close_dialog(app)
	testing.expect_value(t, said(&app.editor), "My comments on your answers.\n\nYour answer to \"prompt one\":\n- \"more\": less\n\nYour answer to \"prompt three\":\n- \"answer three\": good")
	close_editor(&app.editor)
}

@(test)
the_answers_of_a_long_session_open_at_once :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	defer discard_all(app)
	TURNS, LINES :: 600, 40
	answer := strings.repeat("a line of it\n", LINES)
	for i in 0 ..< TURNS {
		add(&app.transcript, .User, fmt.tprint(i), "go on")
		add(&app.transcript, .Answer, fmt.tprint(i), answer)
	}
	open_annotate(app)
	v := app.dialog.review
	testing.expect_value(t, len(v.lines), TURNS * LINES)
	// Not once more for each answer.
	room := uint(len(v.lines) * size_of(Review_Line) * 4)
	testing.expect(t, v.memory.total_used < room, fmt.tprintf("%d MB for what fits in %d", v.memory.total_used >> 20, room >> 20))
	close_dialog(app)
}

@(test)
a_text_file_is_commented_on_and_nothing_else_is_opened :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	root, _ := os.make_directory_temp("", "nodecode-annotate-*", context.allocator)
	defer os.remove_all(root)
	put :: proc(root, name, text: string) {
		assert(os.write_entire_file(fmt.tprintf("%s/%s", root, name), text) == nil)
	}
	put(root, "a b.md", "one\r\n\x1b[31mred\x1b[0m \x07\u009b\n\tthree")
	put(root, "a.png", "\x89PNG\x00")
	put(root, "latin", "caf\xe9")
	put(root, "big.log", strings.repeat("x", 2 << 20))
	put(root, "long", strings.repeat("\n", 20_001))
	put(root, "most", strings.repeat("\n", 20_000))
	put(root, "empty", "")
	for c in ([][2]string{
		{"a.png", "a.png is not text"},
		{"latin", "latin is not text"},
		{"big.log", "big.log is too large to annotate (1 MB at most)"},
		{"long", "long is too large to annotate (20,000 lines at most)"},
		{"x.md", "there is no x.md"},
		{"empty", "empty is empty"},
		{".", ". is a folder"},
		{"most", ""},
		{fmt.tprintf("%s/a b.md", root), ""},
	}) {
		v: Review
		testing.expect_value(t, read_file(&v, root, c[0]), c[1])
		virtual.arena_destroy(&v.memory)
	}
	v := new(Review)
	defer virtual.arena_destroy(&v.memory)
	v.of, v.whole = .Text_File, true
	testing.expect_value(t, read_file(v, root, "a b.md"), "")
	testing.expect_value(t, len(v.lines), 3)
	testing.expect_value(t, v.lines[0].code.text, "one")
	app := new(App)
	app.dialog.review = v
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	testing.expect_value(t, shown(line_rows(app, 1, v.lines[1], 60)), "     2   ␛[31mred␛[0m ␇�\n")
	v.lines[2].note = "why"
	testing.expect_value(t, review_draft(v), "My comments on a b.md:\n- a b.md:3 `three`: why")
	put(root, "a b.md", "zero\none")
	testing.expect_value(t, review_draft(v), "My comments on a b.md:\n- a b.md:3 `three`: why\na b.md has changed since I read it: find the lines by their text.")
	os.remove(fmt.tprintf("%s/a b.md", root))
	testing.expect(t, strings.has_suffix(review_draft(v), "\na b.md is gone since I read it."))
}

@(private)
discard_all :: proc(app: ^App) {
	for row in app.rows {
		discard(row)
	}
	delete(app.rows)
}

@(test)
what_is_on_the_screen_has_names :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for count in ([]int{0, 1, 26, 27, 200, 5000}) {
		names := tag_names(count)
		testing.expect_value(t, len(names), min(count, 234))
		for name, i in names {
			for other in names[:i] {
				testing.expectf(t, !strings.has_prefix(name, other) && !strings.has_prefix(other, name), "%s and %s of %d", name, other, count)
			}
		}
	}
	for address in ([]string{"file:///tmp/a.desktop", "javascript:alert(1)", "https://a b", "https://a\x1b]0;b", "-x", ""}) {
		testing.expect(t, opened_by(address, afar = false) == nil, address)
	}
	testing.expect(t, opened_by("https://example.com", afar = true) == nil)
}

@(test)
a_changed_line_keeps_its_code_colours_and_marks_what_changed :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for name in theme_names({}) {
		p, _ := palette_named({}, name, {})
		lines := diff_lines("@@ -7 +7 @@\n six\n-\tif a\t== \"é\" { // one\n+\tif a\t== \"ü\" { // two\n@@ -20 +20 @@\n-x\n")
		testing.expect_value(t, lines[3].sign, 0)
		testing.expect_value(t, lines[3].number, 11)
		for line in lines[1:3] {
			made := lay_diff_line(line, &p, 80, "odin")
			testing.expect_value(t, len(made), 1)
			testing.expect(t, made[0].bg.set)
			marked := strings.builder_make()
			keyword := false
			for span in made[0].spans {
				ground := span.style.bg if span.style.bg.set else made[0].bg
				testing.expectf(t, contrast(span.style.fg, ground) >= READABLE || strings.trim_space(span.text) == "", "%q in %s", span.text, name)
				if span.style.bg.set {
					strings.write_string(&marked, span.text)
				}
				keyword |= strings.contains(span.text, "if") && span.style.fg != p[.Foreground].fg
			}
			testing.expect(t, keyword || p[.Keyword].fg == p[.Foreground].fg, name)
			testing.expect_value(t, strings.to_string(marked), "éone" if line.sign == '-' else "ütwo")
		}
	}
}

@(test)
a_diff_has_two_sides_where_there_is_room_or_as_it_is_asked_for :: proc(t: ^testing.T) {
	testing.expect_value(t, side_of(.Auto, 112), 0)
	testing.expect_value(t, side_of(.Auto, 113), 55)
	testing.expect_value(t, side_of(.Side_By_Side, 63), 30)
	testing.expect_value(t, side_of(.Side_By_Side, 62), 0)
	testing.expect_value(t, side_of(.Stacked, 300), 0)

	context.allocator = context.temp_allocator
	step := Step{kind = .Edited, what = "a.odin", added = 4, removed = 3, diff = "@@ -6 +6 @@\n six\n-a one\n-gone\n+a two\n same\n+new\n@@ -20 +20 @@\n-x\n+y\n+z\n"}
	lines := diff_lines(step.diff)
	p, _ := palette_named({}, DEFAULT_THEME, {})
	shown := strings.builder_make()
	for pair in pair_up(lines) {
		for row in lay_pair(lines, pair, &p, 14, "odin", 2) {
			for span in row.spans {
				strings.write_string(&shown, span.text)
			}
			strings.write_string(&shown, "|\n")
		}
	}
	testing.expect_value(t, strings.to_string(shown), ` 6   six          6   six      |
 7 − a one        7 + a two    |
 8 − gone                      |
 9   same         8   same     |
                  9 + new      |
 ⋮   10 unchanged lines|
20 − x           20 + y        |
                 21 + z        |
`)

	// The lines of a review go row by row, and back, with what was said of them.
	call := Row{kind = .Call, steps = make([dynamic]Step)}
	append(&call.steps, step)
	v: Review
	defer virtual.arena_destroy(&v.memory)
	read_review(&v, {&call})
	said :: proc(v: ^Review) -> string {
		b := strings.builder_make()
		for line in v.lines[2:] {
			strings.write_string(&b, line.code.text if line.kind == .Code else "...")
			strings.write_byte(&b, ' ')
		}
		return strings.to_string(b)
	}
	STACKED :: "six a one gone a two same new ... x y z "
	testing.expect_value(t, said(&v), STACKED)
	v.chosen = 5
	v.lines[5].note = "why"
	arrange_review(&v, 100, 48)
	testing.expect_value(t, said(&v), "six a one a two gone same new ... x y z ")
	testing.expect_value(t, v.chosen, 4)
	testing.expect_value(t, v.lines[4].note, "why")
	testing.expect(t, beside_last(&v, 4) && !beside_last(&v, 5))
	arrange_review(&v, 100, 0)
	testing.expect_value(t, said(&v), STACKED)
	testing.expect_value(t, v.chosen, 5)
}

@(test)
what_a_turn_and_a_session_cost_is_told_where_it_is_known :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	told :: proc(costs: ..Maybe(f64)) -> string {
		tr: Transcript
		take(&tr, {kind = .Asked, turn = "t", text = "go", at = "2026-01-01T10:00:00Z"})
		for cost in costs {
			take(&tr, {kind = .Answer, turn = "t", text = "hm", tokens = 500, dollars = cost})
		}
		take(&tr, {kind = .Completed, turn = "t", at = "2026-01-01T10:00:09Z"})
		last := tr.rows[len(tr.rows) - 1]
		lay_row(&tr, last, 80)
		b := strings.builder_make()
		for span in last.lines[0].spans {
			strings.write_string(&b, span.text)
		}
		_, _, text := strings.partition(strings.to_string(b), "tokens")
		return text
	}
	testing.expect_value(t, told(0.25, 0.17), " · ~$0.42")
	testing.expect_value(t, told(0.004), " · ~$0.004")
	testing.expect_value(t, told(0.25, nil), "")
	testing.expect_value(t, told(0.0), "")

	testing.expect_value(t, spend_told({dollars = 1.234, calls = 3}), "~$1.23")
	testing.expect_value(t, spend_told({dollars = 1.234, calls = 3, unpriced = 1}), "~$1.23+")
	testing.expect_value(t, spend_told({input = 1000, output = 500, calls = 3, unpriced = 3}), "1.5k tokens used")
	testing.expect_value(t, spend_told({}), "")
}

@(test)
diffs_can_be_blue_and_orange_in_every_theme :: proc(t: ^testing.T) {
	DIFFS :: bit_set[Tone]{.Added, .Removed}
	for name in theme_names({}) {
		usual, _ := palette_named({}, name, {})
		p, _ := palette_named({}, name, {}, true)
		for tone in Tone {
			testing.expectf(t, (p[tone] != usual[tone]) == (tone in DIFFS), "%v of %s", tone, name)
		}
		for tone in DIFFS {
			testing.expectf(t, contrast(p[tone].fg, p[.Canvas].bg) >= READABLE && contrast(p[tone].fg, p[.Raised].bg) >= READABLE, "%v of %s", tone, name)
		}
		testing.expect(t, p[.Added].fg.b > p[.Added].fg.r && p[.Removed].fg.r > p[.Removed].fg.b, name)
	}
}

@(test)
every_colour_of_the_default_theme_can_be_read :: proc(t: ^testing.T) {
	for ground in ([]Color{{}, {0, 0, 0, true}, {255, 255, 255, true}}) {
		p, known := palette_named({}, DEFAULT_THEME, ground)
		testing.expect(t, known)
		under := p[.Background].bg if p[.Background].bg.set else ground
		for tone in ([]Tone{.Foreground, .Muted, .Danger, .Success, .Tool, .Comment, .Link, .Inline_Strong, .Heading, .Subheading, .Inline_Code, .List_Mark, .Address}) {
			if under.set {
				testing.expectf(t, contrast(p[tone].fg, under) >= 3, "%v on %v", tone, under)
			}
		}
	}
}

@(test)
a_mermaid_block_is_drawn_or_left_as_it_is :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	p, _ := palette_named({}, DEFAULT_THEME, {})
	laid :: proc(p: ^Palette, source: string, width := 80, end := "\n```") -> string {
		return shown(markdown(strings.concatenate({"```mermaid\n", source, end}), width, p))
	}
	flow := "flowchart TD\n  %% why\n  A[Start] --> B{Valid?}\n  B -->|yes| C(Save)\n  B -- no --> A; style A fill:#f00"
	testing.expect_value(t, laid(&p, flow), `   ┌───────┐
   │ Start │
   └─┬─────┘
     │   ▲
     │   │
     │  no
     │   │
     ▼   │
 ╱───────┴╲
 │ Valid? │
 ╲────┬───╱
      │
     yes
      │
      ▼
  ╭──────╮
  │ Save │
  ╰──────╯
`)
	chain := "graph LR\nA[One] --> B[日本] ==> C & D"
	testing.expect_value(t, laid(&p, chain), `                     ┌───┐
          ┌──────┐┏━►│ C │
 ┌─────┐  │ 日本 ├┛  └───┘
 │ One ├─►│      ├━┓
 └─────┘  └──────┘ ┃ ┌───┐
                   ┗►│ D │
                     └───┘
`)
	testing.expect_value(t, laid(&p, chain, 24), `    ┌─────┐
    │ One │
    └──┬──┘
       │
       ▼
   ┌──────┐
   │ 日本 │
   └─┬──┬─┘
   ┏━┛  ┗━┓
   ▼      ▼
 ┌───┐  ┌───┐
 │ C │  │ D │
 └───┘  └───┘
`)
	talk := "sequenceDiagram\nparticipant U as User\nU->>+S: Ask\nalt known\nS-->>-U: Answer\nelse\nS-xU: No\nend\nNote over U,S: Done"
	testing.expect_value(t, laid(&p, talk), `   ┌──────┐   ┌───┐
   │ User │   │ S │
   └───┬──┘   └─┬─┘
       │  Ask   │
       ├───────►│
 ┌─ alt known ──┼───┐
 │     │ Answer ┃   │
 │     │◄┄┄┄┄┄┄┄┤   │
 ├┄ else ┄┄┄┄┄┄┄┼┄┄┄┤
 │     │   No   │   │
 │     │x───────┤   │
 └─────┼────────┼───┘
     ┌────────────┐
     │    Done    │
     └────────────┘
       │        │
`)

	// What is not understood in full, has no room or goes on is the code it was.
	for source in ([]string {
		"pie\n\"a\": 1",
		"graph TD",
		"graph TD\nA --> B\nsubgraph x\nC\nend",
		"graph TD\nA --> A",
		"graph TD\nA --> B C",
		"graph TD\nA --o B",
		"graph TD\nA ---oB",
		"graph TD\nA[a <b>c</b>] --> B",
		"graph TD\nA[#quot;] --> B",
		"graph TD\nA[open --> B",
		"sequenceDiagram\nA->>B",
		"sequenceDiagram\nloop x\nA->>B: y",
		"sequenceDiagram\nrect rgb(0,0,0)\nA->>B: y\nend",
		"sequenceDiagram\nA->>B: y\ndeactivate B",
	}) {
		first, _, _ := strings.partition(source, "\n")
		testing.expectf(t, strings.contains(laid(&p, source), first), "%q was drawn", source)
	}
	testing.expect(t, strings.contains(laid(&p, flow, end = ""), "flowchart TD"))
	testing.expect(t, strings.contains(laid(&p, flow, 11), "flowch"))

	// However it is cut or spoilt, and in any room, it ends and stays within it.
	for source in ([]string{flow, chain, talk}) {
		for mark in ([]string{"", "\"", "[", "&", "-", "\n", "|", "日", "end\n", ":", "A --> B\n"}) {
			for at in 0 ..= len(source) {
				if at < len(source) && source[at] & 0xc0 == 0x80 {
					continue
				}
				width := 16 + at % 60
				spoilt := strings.concatenate({source[:at], mark, source[at + (at < len(source) && source[at] < 0x80 ? 1 : 0):]})
				for line in markdown(strings.concatenate({"```mermaid\n", spoilt, "\n```"}), width, &p) {
					testing.expect(t, spans_width(line.spans) <= width)
				}
			}
			free_all(context.temp_allocator)
			p, _ = palette_named({}, DEFAULT_THEME, {})
		}
	}
	many := strings.builder_make()
	strings.write_string(&many, "graph LR\n")
	for i in 0 ..< 5000 {
		fmt.sbprintf(&many, "n%d --> n%d\n", i, i * 7 % 60)
	}
	testing.expect(t, strings.contains(laid(&p, strings.to_string(many)), "graph LR"))
}

@(test)
the_chosen_item_is_said_whole :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	d := &app.dialog
	d.kind = .Cells
	offer(d, "a", "a", "one two three four five six seven")
	offer(d, "b", "b", "short")
	offer(d, "c", "c", "one two three four five six seven eight nine")
	is :: proc(t: ^testing.T, app: ^App, wanted: []string, rest: int, loc := #caller_location) {
		rows, _, spare := dialog_rows(app, {0, 1, 2}, 33)
		testing.expect_value(t, len(rows), len(wanted), loc)
		testing.expect_value(t, spare, rest, loc)
		for row, i in rows[:min(len(rows), len(wanted))] {
			testing.expect_value(t, row.about, wanted[i], loc)
		}
	}
	last := d.items[2].about
	is(t, app, {"one two three four five", "six seven", "short", last}, 0)
	// The box is as high wherever one stands.
	d.at = 1
	is(t, app, {d.items[0].about, "short", last}, 1)
	// What went wrong is always said whole.
	d.items[0].bad = true
	is(t, app, {"one two three four five", "six seven", "short", last}, 1)
}

@(test)
the_models_used_last_come_first :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	d := &app.dialog
	d.kind = .Models
	add :: proc(d: ^Dialog, provider, model, used: string) {
		item := offer(d, fmt.tprintf("%s/%s", provider, model), model, "")
		item.group, item.used, item.aside = strings.clone(provider), strings.clone(used), strings.clone("  200k   $3.00 in  $15.00 out")
	}
	add(d, "a", "never", "")
	for i in 1 ..= 6 {
		add(d, "a" if i < 4 else "b", fmt.tprint(i), fmt.tprintf("2026-01-0%dT00:00:00.000Z", i))
	}
	d.items[2].here = true
	keep_last_used(d)
	testing.expect(t, slice.equal(fitting(d), []int{6, 5, 4, 3, 2, 0, 1}), fmt.tprint(fitting(d)))
	stand_on_here(d)
	testing.expect_value(t, d.at, 4)
	testing.expect(t, slice.equal(providers_of(d), []string{"a", "b"}))
	rows, _, _ := dialog_rows(app, fitting(d), 80)
	// Their heading, and a row of rest before the others.
	testing.expect_value(t, len(rows), 9)
	testing.expect(t, rows[0].n < 0 && rows[6].n < 0 && rows[7].n == 5)

	// The time and what is known of it, the time alone, or neither: the name is kept.
	latest := d.items[6]
	aside, _ := aside_of(d, latest, 80)
	testing.expect(t, strings.has_prefix(aside, "used ") && strings.has_suffix(aside, "ago  200k   $3.00 in  $15.00 out"), aside)
	aside, _ = aside_of(d, latest, 36)
	testing.expect(t, strings.has_prefix(aside, "used ") && strings.has_suffix(aside, "ago"), aside)
	latest.label = "a-model-with-a-long-name-1"
	aside, _ = aside_of(d, latest, 36)
	testing.expect_value(t, aside, "")
	latest.label = "a-model-with-a-longer-name-of-many-words"
	aside, _ = aside_of(d, latest, 72)
	testing.expect(t, strings.has_suffix(aside, "ago"), aside)

	// One provider's, and what is looked for, are as they were.
	d.tab = 1
	testing.expect(t, slice.equal(fitting(d), []int{0, 1, 2, 3}))
	aside, _ = aside_of(d, d.items[2], 80)
	testing.expect_value(t, aside, d.items[2].aside)
	d.tab = 0
	insert(&d.look, "b/")
	testing.expect(t, slice.equal(fitting(d), []int{4, 5, 6}))
}

@(test)
an_answer_beside_stays_within_its_dialog :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	d := &app.dialog
	d.kind, d.loading, d.id, d.title = .Beside, true, strings.clone("one"), strings.repeat("what goes on here ", 40)
	// What was asked before, and closed, answers late.
	beside_answered(app, "none", "late")
	testing.expect(t, d.loading && d.detail == "")
	for width in ([]int{24, 40, 100}) {
		d.loading = true
		beside_answered(app, "one", "It is **done**.\n\n```odin\nx := 1\n```\n\n- one two three four five six seven")
		testing.expect(t, !d.loading && !d.bad)
		told := beside_told(app, width, 12, true)
		testing.expect_value(t, len(told), 5)
		testing.expect(t, strings.has_suffix(plain_text(told[3]), "…"), plain_text(told[3]))
		for lines in ([][]Line{told, beside_lines(app, width)}) {
			for line in lines {
				testing.expectf(t, spans_width(line.spans) <= width, "%d: %s", width, plain_text(line))
			}
		}
	}
}

@(test)
a_draft_stays_with_its_session :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	go :: proc(app: ^App, to: string) {
		change_draft(app, to)
		keep(&app.session, to)
	}
	go(app, "a")
	pasted := strings.repeat("line\n", PASTE_LINES + 1)
	paste(&app.editor, pasted)
	paste_picture(&app.editor, {media = "image/png", data = strings.clone("data")})
	shown := strings.clone(said(&app.editor))
	go(app, "b")
	testing.expect_value(t, said(&app.editor), "")

	// What is refused late goes where it was asked, and over nothing.
	testing.expect(t, give_back(app, "b", "for b"))
	testing.expect(t, !give_back(app, "a", "for a"))
	testing.expect(t, give_back(app, "c", "for c"))

	// A past prompt that is only looked at is no draft.
	append(&app.prompts, strings.clone("past"))
	recall(app, 1)
	testing.expect_value(t, said(&app.editor), "past")
	go(app, "a")
	testing.expect_value(t, said(&app.editor), shown)
	text, pictures := whole(&app.editor)
	testing.expect(t, strings.has_prefix(text, strings.trim_space(pasted)) && len(pictures) == 1, text)
	go(app, "c")
	testing.expect_value(t, said(&app.editor), "for c")
	go(app, "b")
	testing.expect_value(t, said(&app.editor), "for b")
	testing.expect_value(t, len(app.drafts), 2)
}

@(test)
what_was_meant_for_a_session_that_did_not_begin_is_not_sent :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.session, app.begins = strings.clone("a"), strings.clone("command")
	for text in ([]string{"first", "second"}) {
		insert(&app.editor, text)
		submit(app)
		testing.expect_value(t, said(&app.editor), "")
	}
	testing.expect_value(t, len(app.held), 2)
	release(app, begun = false)
	// One is the draft again, and Up has the other.
	testing.expect_value(t, said(&app.editor), "first")
	testing.expect(t, len(app.prompts) == 1 && app.prompts[0] == "second")
	testing.expect(t, len(app.held) == 0 && app.begins == "" && len(app.waiting) == 0)
}

@(test)
a_move_in_the_tree_says_what_it_leaves :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	d := &app.dialog
	fill :: proc(app: ^App, rest: string) {
		close_dialog(app)
		app.dialog.kind = .Tree
		// 1 has 2 and 4 after it; the session stands at 5, by way of 4.
		response, _ := wire.parse(fmt.tprintf(`{{"turns":[
			{{"number":1,"parent":0,"prompt":"one","shown":true}},{{"number":2,"parent":1,"prompt":"two"}},{{"number":3,"parent":2,"prompt":"three"}},
			{{"number":4,"parent":1,"prompt":"four","shown":true}},{{"number":5,"parent":4,"prompt":"five","shown":true,"head":true}}]%s}}`, rest))
		fill_dialog(app, .Turns, response)
	}
	fill(app, "")
	for leaves, number in ([]int{3, 2, 2, 2, 1, 0}) {
		testing.expect_value(t, d.items[number].leaves, leaves)
	}
	testing.expect_value(t, d.at, 5)
	d.at = 3
	dialog_choose(app)
	testing.expect_value(t, d.kind, Dialog_Kind.Move)
	testing.expect_value(t, d.title, "Leaves 2 turns, which the tree keeps")
	testing.expect_value(t, len(d.items), 2)
	testing.expect_value(t, d.items[0].value, "3")
	testing.expect_value(t, d.items[1].value, "3 talk")

	// What cannot be done is not offered, and the reason is told.
	fill(app, `,"no_files":"it is off"`)
	d.at = 4
	dialog_choose(app)
	testing.expect_value(t, d.title, "Leaves 1 turn, which the tree keeps")
	testing.expect_value(t, len(d.items), 1)
	testing.expect_value(t, d.items[0].value, "4 talk")
	testing.expect_value(t, d.items[0].about, "files cannot go along: it is off")
}

// screen_rows is what the screen has, without what ends a row in blanks.
@(private = "file")
screen_rows :: proc(app: ^App) -> []string {
	rows := make([]string, app.screen.height)
	for &row, y in rows {
		b := strings.builder_make()
		for &cell in app.screen.cells[y * app.screen.width:][:app.screen.width] {
			strings.write_string(&b, string(cell.glyph[:cell.len]) if cell.len > 0 else "")
		}
		row = strings.trim_right_space(strings.to_string(b))
	}
	return rows
}

@(private = "file")
row_with :: proc(rows: []string, words: string) -> int {
	for row, y in rows {
		if strings.contains(row, words) {
			return y
		}
	}
	return -1
}

@(test)
forks_fold_behind_the_session_they_are_of :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	app.session, app.where_, app.lost = "s-z", "/w", true
	d := &app.dialog
	d.kind, d.loading = .Sessions, true
	list :: proc(more := 0) -> wire.Value {
		b := strings.builder_make()
		entry :: proc(b: ^strings.Builder, id, title, rest: string) {
			wire.comma(b)
			fmt.sbprintf(b, `{{"id":"%s","title":"%s","working_directory":"/w","updated_at":"2026-01-01T00:00:00Z","state":"done"%s}}`, id, title, rest)
		}
		strings.write_string(&b, `{"sessions":[`)
		entry(&b, "s-z", "last one", "")
		for i in 1 ..= 3 + more {
			entry(&b, fmt.tprintf("s-fork-%d", i), fmt.tprintf("fork %d: look", i), `,"parent":"s-a","apart":true`)
		}
		entry(&b, "s-fork-lost", "fork 1: orphan", `,"parent":"s-gone","apart":true`)
		entry(&b, "s-b", "branch", `,"parent":"s-a"`)
		entry(&b, "s-a", "parent of them", "")
		strings.write_string(&b, "]}")
		parsed, _ := wire.parse(strings.to_string(b))
		return parsed
	}
	names :: proc(app: ^App) -> string {
		said := make([dynamic]string)
		for n in fitting(&app.dialog) {
			append(&said, app.dialog.items[n].label)
		}
		return strings.join(said[:], ", ")
	}
	fill_dialog(app, .Sessions, list())
	folded := "last one, fork 1: orphan, branch, parent of them"
	testing.expect_value(t, names(app), folded)
	testing.expect_value(t, d.at, 0)
	d.at = 3
	for width in ([]int{60, 120}) {
		resize(&app.screen, width, 30)
		draw(app)
		rows := screen_rows(app)
		testing.expect(t, row_with(rows, "All 4") >= 0 && row_with(rows, "fork 2") < 0, strings.join(rows, "\n"))
		at := row_with(rows, "✓ parent of them")
		testing.expect(t, at >= 0 && strings.contains(rows[at], "+3 forks"), strings.join(rows, "\n"))
	}
	// Right shows them, also in the next reading of the list; from one of them
	// Left goes back to the session they are of.
	dialog_key(app, {code = .Right})
	open := "last one, fork 1: orphan, branch, parent of them, fork 1: look, fork 2: look, fork 3: look"
	testing.expect_value(t, names(app), open)
	testing.expect_value(t, d.at, 3)
	fill_dialog(app, .Sessions, list())
	testing.expect_value(t, names(app), open)
	draw(app)
	testing.expect(t, row_with(screen_rows(app), "All 7") >= 0)
	d.at = 5
	dialog_key(app, {code = .Left})
	testing.expect_value(t, names(app), folded)
	testing.expect_value(t, d.at, 3)
	// A search finds them folded or not.
	dialog_type(app, "2:")
	testing.expect_value(t, names(app), "fork 2: look")
	empty(&d.look)
	d.at = 0
	// So many are not all shown, but for a search.
	fill_dialog(app, .Sessions, list(59))
	d.at = 3
	dialog_key(app, {code = .Right})
	testing.expect(t, strings.has_suffix(names(app), "fork 50: look, and 12 more"))
	d.at = 0
	dialog_move(app, -1)
	testing.expect_value(t, d.items[fitting(d)[d.at]].label, "fork 50: look")
	dialog_type(app, "62:")
	testing.expect_value(t, names(app), "fork 62: look")
}

@(test)
work_beside_a_session_has_a_row_that_leads_there :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	app.session, app.parent, app.fork_of = "s-fork-1", "s-a", strings.repeat("what it is a fork of ", 9)
	take_leads(app, `[{"text":"1 · find the callers · reading src/a.go","opens":"s-1","seconds":100},
		{"text":"2 · 全角全角全角全角全角全角全角全角全角全角全角全角全角全角全角全角全角全角全角 · done","opens":"s-2"}]`)
	testing.expect(t, timed(app))
	for width in ([]int{60, 120}) {
		resize(&app.screen, width, 24)
		draw(app)
		rows := screen_rows(app)
		testing.expect(t, strings.has_prefix(rows[0], "  a fork of what it is") && width_of(rows[0]) < width, rows[0])
		at := row_with(rows, "find the callers")
		testing.expect_value(t, rows[at], "  1 · find the callers · reading src/a.go · 1m 40s")
		testing.expect(t, strings.has_prefix(rows[at + 1], "  2 · 全角") && width_of(rows[at + 1]) < width, rows[at + 1])
		found := [3]bool{}
		for r in app.view.regions {
			#partial switch r.target {
			case .Parent:
				found[2] = r.y == 0
			case .Lead:
				found[r.n] = r.y == at + r.n
			}
		}
		testing.expect_value(t, found, [3]bool{true, true, true})
	}
	take_leads(app, "")
	draw(app)
	testing.expect(t, row_with(screen_rows(app), "find the callers") < 0 && !timed(app))
}

@(test)
what_came_of_an_errand_is_a_line_that_opens :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	app := new(App)
	app.palette, _ = palette_named({}, DEFAULT_THEME, {})
	app.session, app.busy = "s-a", true
	hear :: proc(app: ^App, kind: client.Kind, text: string) {
		take(&app.transcript, {kind = kind, turn = "t", text = text})
	}
	hear(app, .Asked, "go on")
	hear(app, .Text, "half of an ")
	task := "fix the typo in the README and in all of the other files"
	take(&app.transcript, {kind = .Errand, turn = "t", name = fmt.tprintf("Errand done · %s · 2 files", task), text = "It is **fixed** now.", steps = `["README.md","docs/a.md"]`})
	hear(app, .Text, "answer")
	hear(app, .Answer, "half of an answer")
	// It came while an answer was written, which is still one.
	testing.expect_value(t, len(app.rows), 3)
	testing.expect_value(t, app.rows[1].kind, Row_Kind.Errand)
	testing.expect_value(t, strings.to_string(app.rows[2].text), "half of an answer")
	for width in ([]int{60, 120}) {
		app.rows[1].turned = false
		resize(&app.screen, width, 30)
		draw(app)
		rows := screen_rows(app)
		at := row_with(rows, "▸ Errand done · fix the typo in the README")
		testing.expect(t, at >= 0 && width_of(rows[at]) < width && row_with(rows, "fixed") < 0 && row_with(rows, "docs/a.md") < 0, strings.join(rows, "\n"))
		app.view.width = width
		open_row(app, at)
		draw(app)
		rows = screen_rows(app)
		testing.expect(t, row_with(rows, "▾ Errand done") >= 0 && row_with(rows, "It is fixed now.") >= 0 && row_with(rows, "◇ docs/a.md") >= 0, strings.join(rows, "\n"))
	}
}

@(test)
what_a_cell_command_takes_comes_with_it :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	app := new(App)
	defer free(app)
	context.allocator = context.temp_allocator
	app.keys = read_keys({root = "/nowhere"})
	of :: proc(app: ^App, line: string) -> string {
		set_text(&app.editor, line)
		changed(app)
		names := make([dynamic]string)
		for item in suggestions(app).list {
			append(&names, item.text)
		}
		return strings.join(names[:], " ")
	}
	offered, _ := wire.parse(`[{"name":"jobs","description":"d","hint":"add NAME | stop ID","words":[{"word":"add","description":"Adds"},{"word":"stop","description":"Stops"}]}]`)
	take_commands(app, wire.array(offered))
	testing.expect_value(t, hint_of("/jobs ", app.commands[:]), "add NAME | stop ID")
	testing.expect_value(t, of(app, "/jobs "), "add stop")
	testing.expect_value(t, of(app, "/jobs s"), "stop")
	testing.expect_value(t, of(app, "/jobs stop "), "")
}

@(test)
every_row_of_a_table_has_what_it_is_called_for :: proc(t: ^testing.T) {
	for own, kind in DIALOGS {
		testing.expectf(t, (own.takes != {}) == (own.fill != nil), "%v asks for something and does not take it, or the other way round", kind)
		testing.expectf(t, own.draw == nil || own.keys != nil && own.typed != nil && own.move != nil && own.click != nil, "%v is a page of its own and leaves keys or the mouse to a list", kind)
		testing.expectf(t, own.lines == nil && own.text == nil || own.hints != nil && own.move != nil, "%v has no list, and does not say how it is gone through", kind)
	}
	for own, kind in SETTING_KINDS {
		testing.expectf(t, own.act != nil, "Enter does nothing on a %v", kind)
	}
}
