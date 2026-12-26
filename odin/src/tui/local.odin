package tui

import "../programs"
import "../sys"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:unicode/utf8"

@(private)
KEPT_LINES :: 2000
@(private)
KEPT_WIDTH :: 2000

// Local is a command that runs on the person's machine, beside the session.
Local :: struct {
	argv:            []string,
	// What the view calls it.
	command, folder: string,
	stop:            bool,

	// Guards the rest.
	lock:            sync.Mutex,
	lines:           [dynamic]string,
	// Lines that had to go.
	dropped:         int,
	// The last line, whose end has not come, and how much of it was left out.
	open:            strings.Builder,
	over:            int,
	ended:           bool,
	how:             programs.Result,
	// The view is closed: whoever is last to look frees it.
	closed:          bool,
}

run_local :: proc(argv: []string, folder, command: string) -> ^Local {
	l := new(Local)
	l.command, l.folder = strings.clone(command), strings.clone(folder)
	l.argv = make([]string, len(argv))
	for word, i in argv {
		l.argv[i] = strings.clone(word)
	}
	sys.apart(l, proc(l: ^Local) {
		how := programs.run({argv = l.argv, directory = l.folder, cancel = &l.stop, on_output = on_output, data = l})
		free_all(context.temp_allocator)
		closed: bool
		{
			sync.guard(&l.lock)
			if strings.builder_len(l.open) > 0 {
				end_line(l)
			}
			l.how, l.ended = how, true
			closed = l.closed
		}
		if closed {
			forget_local(l)
		} else {
			nudge()
		}
	})
	return l
}

@(private)
on_output :: proc(data: rawptr, piece: []byte) {
	l := (^Local)(data)
	{
		sync.guard(&l.lock)
		for c in piece {
			if c == '\n' {
				end_line(l)
			} else if strings.builder_len(l.open) < KEPT_WIDTH * 4 {
				strings.write_byte(&l.open, c)
			} else {
				l.over += 1
			}
		}
	}
	free_all(context.temp_allocator)
	nudge()
}

// end_line keeps the line that is open. The caller holds the lock.
@(private)
end_line :: proc(l: ^Local) {
	text := tabs(strings.to_string(l.open))
	over := l.over
	if runes := utf8.rune_count(text); runes > KEPT_WIDTH {
		text = strings.cut(text, 0, KEPT_WIDTH)
		over += runes - KEPT_WIDTH
	}
	append(&l.lines, fmt.aprintf("%s … %d more", text, over) if over > 0 else strings.clone(text))
	strings.builder_reset(&l.open)
	l.over = 0
	if len(l.lines) > KEPT_LINES {
		delete(l.lines[0])
		ordered_remove(&l.lines, 0)
		l.dropped += 1
	}
}

// close_local stops the command when it still runs.
close_local :: proc(l: ^Local) {
	ended: bool
	{
		sync.guard(&l.lock)
		sync.atomic_store(&l.stop, true)
		l.closed, ended = true, l.ended
	}
	if ended {
		forget_local(l)
	}
}

@(private)
forget_local :: proc(l: ^Local) {
	for line in l.lines {
		delete(line)
	}
	delete(l.lines)
	strings.builder_destroy(&l.open)
	delete(l.how.output)
	for word in l.argv {
		delete(word)
	}
	delete(l.argv)
	delete(l.command)
	delete(l.folder)
	free(l)
}

// local_state is how it stands, in a word or two. The caller holds the lock.
local_state :: proc(l: ^Local) -> string {
	switch {
	case !l.ended:
		return "running"
	case l.how.ending == .Cancelled:
		return "stopped"
	case l.how.ending != .Exited:
		return "it could not be started"
	}
	return fmt.tprintf("exit %d", l.how.exit_code)
}

// local_draft is the command and what it said, to send with a question.
local_draft :: proc(l: ^Local) -> string {
	b := strings.builder_make(context.temp_allocator)
	sync.guard(&l.lock)
	fmt.sbprintfln(&b, "$ %s", l.command)
	if l.dropped > 0 {
		fmt.sbprintfln(&b, "[the %d lines before these were not kept]", l.dropped)
	}
	for line in l.lines {
		fmt.sbprintln(&b, line)
	}
	if l.how.exit_code != 0 {
		fmt.sbprintfln(&b, "[exit %d]", l.how.exit_code)
	}
	return strings.to_string(b)
}

@(private)
local_title :: proc(app: ^App) -> string {
	return fmt.tprintf("! %s · %s", app.dialog.local.command, local_state(app.dialog.local))
}

@(private)
local_lines :: proc(app: ^App) -> []string {
	return app.dialog.local.lines[:]
}

@(private)
local_key :: proc(app: ^App, key: Key) -> bool {
	if key == FORGET {
		sync.atomic_store(&app.dialog.local.stop, true)
	}
	return true
}

// keep_local puts what it printed in the composer, once it has ended.
@(private)
keep_local :: proc(app: ^App) {
	l := app.dialog.local
	sync.lock(&l.lock)
	ended := l.ended
	sync.unlock(&l.lock)
	if ended {
		draft := local_draft(l)
		close_dialog(app)
		paste(&app.editor, draft)
		changed(app)
	}
}

@(private)
local_hints :: proc(app: ^App, _: bool, hints: ^[dynamic]Hint) {
	append(hints, hint({code = .Enter}, "to the composer") if app.dialog.local.ended else hint(FORGET, "stop"), hint({code = .Escape}, "close"))
}
