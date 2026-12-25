package tui

import "../home"
import "../proc_run"
import "../sys"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"

// The draft in an editor of the person's own, which has the terminal meanwhile.

// Whether one has it: a Ctrl-C is then for the editor. Read atomically.
@(private)
outside: bool

@(private)
write_outside :: proc(app: ^App) {
	editor := ""
	for name in ([]string{"VISUAL", "EDITOR"}) {
		if editor == "" {
			editor = strings.trim_space(os.get_env(name, context.temp_allocator))
		}
	}
	if editor == "" {
		notice(app, "set VISUAL or EDITOR to the editor to write in, and start again", bad = true)
		return
	}
	// In the home and not where every account can look.
	folder := home.path(app.home, "odin", context.temp_allocator)
	path := fmt.tprintf("%s/prompt-%d.md", folder, os.get_pid())
	draft, _ := whole(&app.editor)
	draft = strings.clone(draft, context.temp_allocator)
	err := sys.make_folders(folder, {.Read_User, .Write_User, .Execute_User})
	if err == nil {
		err = os.write_entire_file(path, fmt.tprintf("%s\n", draft) if draft != "" else "", {.Read_User, .Write_User})
	}
	defer os.remove(path)
	if err != nil {
		notice(app, fmt.tprintf("%s cannot be written: %v", path, err), bad = true)
		return
	}

	sys.on_signal({.Interrupt}, proc "c" () {
		if !sync.atomic_load(&outside) {
			context = runtime.default_context()
			sys.give_terminal_back()
			sys.exit(130)
		}
	})
	sync.atomic_store(&outside, true)
	sys.give_terminal_back()
	// As git calls one: the variable may have arguments of its own.
	code, started := proc_run.attend({"sh", "-c", fmt.tprintf(`%s "$@"`, editor), "sh", path}, app.folder)
	sync.atomic_store(&outside, false)
	if problem := take_terminal(); problem != "" {
		app.fatal, app.quit = strings.clone(problem), true
		return
	}
	resize(&app.screen, app.screen.width, app.screen.height)
	keep(&app.said_title, "")

	data, unread := os.read_entire_file(path, context.temp_allocator)
	text, _ := strings.replace_all(string(data), "\r\n", "\n", context.temp_allocator)
	text = strings.trim_right_space(text)
	switch {
	case !started:
		notice(app, "there is no sh to start the editor with", bad = true)
	case code != 0:
		notice(app, fmt.tprintf("the editor ended with %d; the draft is as it was", code), bad = true)
	case unread != nil:
		notice(app, fmt.tprintf("%s cannot be read: %v", path, unread), bad = true)
	case text == draft:
		notice(app, "the editor left the draft as it was; one with a window of its own must wait, as `code --wait` does")
	case:
		// The images it still names stay; its pastes are in the text now.
		set_text(&app.editor, "")
		insert(&app.editor, text)
		changed(app)
		app.quiet = true
	}
}
