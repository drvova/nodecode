package tui

import "../home"
import "../proc_run"
import "../sys"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"

// Programs that have the terminal meanwhile: the draft's editor, and the sign-in.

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

	// As git calls one: the variable may have arguments of its own.
	code, started, back := run_outside(app, {"sh", "-c", fmt.tprintf(`%s "$@"`, editor), "sh", path})
	if !back {
		return
	}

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
		app.editor.at = len(app.editor.text)
		insert(&app.editor, text, over = app.editor.at)
		changed(app)
		app.quiet = true
	}
}

// run_outside gives a program the terminal, and takes it again when it ends.
// back is false when that failed, which ends this one too. What `pauses` stays
// to be read when it ends badly.
@(private)
run_outside :: proc(app: ^App, argv: []string, pauses := false) -> (code: int, started, back: bool) {
	sys.on_signal({.Interrupt}, proc "c" () {
		if !sync.atomic_load(&outside) {
			context = runtime.default_context()
			sys.give_terminal_back()
			sys.exit(130)
		}
	})
	sync.atomic_store(&outside, true)
	sys.give_terminal_back()
	code, started = proc_run.attend(argv, app.folder)
	if pauses && started && code != 0 {
		fmt.print("\nEnter goes back to nodecode. ")
		line: [256]byte
		os.read(os.stdin, line[:])
	}
	sync.atomic_store(&outside, false)
	if problem := take_terminal(); problem != "" {
		app.fatal, app.quit = strings.clone(problem), true
		return code, started, false
	}
	resize(&app.screen, app.screen.width, app.screen.height)
	keep(&app.said_title, "")
	return code, started, true
}

// own_command is this program with arguments, for the home that is open.
@(private)
own_command :: proc(app: ^App, words: ..string) -> []string {
	self, _ := sys.own_program()
	argv := make([dynamic]string, context.temp_allocator)
	append(&argv, self)
	if own := home.name_of(app.home.root); own != "" {
		append(&argv, "-p", own)
	}
	append(&argv, ..words)
	return argv[:]
}

// sign_in is `nodecode-odin login`, which shows a page and waits for a browser: to
// nodecode.ai, or to a provider that makes keys that way.
@(private)
sign_in :: proc(app: ^App, provider := "") {
	argv := own_command(app, "login") if provider == "" else own_command(app, "login", provider)
	code, started, back := run_outside(app, argv, pauses = true)
	switch {
	case !back:
		return
	case !started:
		notice(app, "the sign-in cannot be started; run nodecode-odin login", bad = true)
	case code != 0:
		notice(app, "not signed in", bad = true)
	case:
		send(app, .Login, "reread_logins", text = provider)
		if provider != "" && app.model == "" {
			open_dialog(app, .Models)
			set_text(&app.dialog.look, fmt.tprintf("%s/", provider))
		}
	}
	// It may have named the model to begin with.
	send(app, .State, "get_state")
}
