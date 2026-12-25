package tui

import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:time"

// /execs shows what the session's code runs, or how it ended: a list, and one
// of them at a time with what it prints as it prints it.

// How often an open view asks how things stand.
@(private)
EXEC_PULSE :: 250 * time.Millisecond
// An answer that takes longer went with the organism that owed it.
@(private)
EXEC_PATIENCE :: 3 * time.Second

// Exec_View is one of them as last heard.
@(private)
Exec_View :: struct {
	id:             int,
	code, state:    string,
	running:        bool,
	// What it printed, and why it failed, which is the last `why` of them.
	lines:          []string,
	why:            int,
	// How many lines there were in all, and how many came before these.
	count, hidden:  int,
	arena:          runtime.Arena,
}

@(private)
ask_execs :: proc(app: ^App, opening := false) {
	d := &app.dialog
	d.loading, d.asked = true, time.tick_now()
	id := d.exec.id if d.exec != nil else 0
	send(app, .Execs, "list_execs", raw = fmt.tprintf(`"exec_id":%d`, id), text = "open" if opening else "")
}

// pulse_execs keeps an open view as things are. It answers when to come again,
// or -1.
@(private)
pulse_execs :: proc(app: ^App, now: time.Tick) -> time.Duration {
	d := &app.dialog
	if d.kind != .Execs && (d.kind != .Exec || !d.exec.running) || app.lost {
		return -1
	}
	left := (EXEC_PATIENCE if d.loading else EXEC_PULSE) - time.tick_diff(d.asked, now)
	if left > 0 {
		return left
	}
	ask_execs(app)
	return EXEC_PULSE
}

@(private)
open_exec :: proc(app: ^App, id: int) {
	close_dialog(app)
	d := &app.dialog
	d.kind = .Exec
	d.exec = new(Exec_View)
	d.exec.id, d.exec.state, d.exec.running = id, "reading", true
	_ = runtime.arena_init(&d.exec.arena, 0, runtime.heap_allocator())
	ask_execs(app)
}

@(private)
close_exec :: proc(x: ^Exec_View) {
	runtime.arena_destroy(&x.arena)
	free(x)
}

@(private)
fill_execs :: proc(app: ^App, opening: bool, response: wire.Value) {
	d := &app.dialog
	list := wire.array(response, "execs")
	if opening && d.kind == .None {
		switch len(list) {
		case 0:
			notice(app, "no exec has run here yet")
			return
		case 1:
			open_exec(app, wire.integer(list[0], "exec_id"))
			return
		}
		open_dialog(app, .Execs)
	}
	#partial switch d.kind {
	case .Execs:
		d.loading = false
		stood := strings.clone(d.items[d.at].value, context.temp_allocator) if d.at < len(d.items) else ""
		clear_items(d)
		for entry, i in list {
			id := fmt.tprint(wire.integer(entry, "exec_id"))
			offer(d, id, wire.str(entry, "title"), fmt.tprintf("exec %s · %s", id, wire.str(entry, "state")), here = wire.at(entry, "running").(bool) or_else false)
			if id == stood {
				d.at = i
			}
		}
	case .Exec:
		d.loading = false
		for entry in list {
			if wire.integer(entry, "exec_id") == d.exec.id && wire.str(entry, "code") != "" {
				fill_exec(d, entry)
				return
			}
		}
		if d.exec.running {
			// The organism that ran it is gone, or it is one too many ends ago.
			d.exec.running, d.exec.state = false, "no longer known"
		}
	}
}

@(private)
fill_exec :: proc(d: ^Dialog, entry: wire.Value) {
	x := d.exec
	had := x.count
	runtime.arena_free_all(&x.arena)
	context.allocator = runtime.arena_allocator(&x.arena)
	x.code, x.state = strings.clone(wire.str(entry, "code")), strings.clone(wire.str(entry, "state"))
	x.running = wire.at(entry, "running").(bool) or_else false
	x.count, x.hidden = wire.integer(entry, "lines"), wire.integer(entry, "hidden")
	lines := make([dynamic]string)
	if output := wire.str(entry, "output"); output != "" {
		for text in strings.split(output, "\n", context.temp_allocator) {
			append(&lines, strings.clone(tabs(text)))
		}
	}
	printed := len(lines)
	if failure := strings.trim_space(wire.str(entry, "failure")); failure != "" {
		for text, i in strings.split(failure, "\n", context.temp_allocator) {
			append(&lines, fmt.aprintf("%s%s", "error: " if i == 0 else "", tabs(text)))
		}
	}
	x.lines, x.why = lines[:], len(lines) - printed
	if d.top > 0 {
		// Who reads further up stays where they are.
		d.top += max(x.count - had, 0)
	}
}

// exec_told is the head of the view: how it stands, and its code.
@(private)
exec_told :: proc(app: ^App, width: int) -> (beside: string, told: []Line) {
	MOST :: 8
	context.allocator = context.temp_allocator
	x := app.dialog.exec
	beside = x.state
	if x.count > 0 {
		beside = fmt.tprintf("%s · %d line%s", beside, x.count, "" if x.count == 1 else "s")
	}
	if x.hidden > 0 {
		beside = fmt.tprintf("%s · +%d hidden", beside, x.hidden)
	}
	lines := make([dynamic]Line)
	comment := false
	if x.code != "" {
		for text in strings.split(tabs(x.code, 4), "\n") {
			append(&lines, ..wrap(colored(text, "odin", &app.palette, &comment), width))
		}
	}
	if over := len(lines) - MOST; over > 0 {
		resize_dynamic_array(&lines, MOST)
		lines[MOST - 1] = {spans = one(fmt.tprintf("+%d lines", over + 1), app.palette[.Muted])}
	}
	append(&lines, Line{})
	return beside, lines[:]
}

// stop_exec interrupts the one in view, or the one the list stands on.
@(private)
stop_exec :: proc(app: ^App) {
	d := &app.dialog
	id: string
	if d.kind == .Exec && d.exec.running {
		id = fmt.tprint(d.exec.id)
	} else if d.kind == .Execs && d.at < len(d.items) && d.items[d.at].here {
		id = d.items[d.at].value
	} else {
		return
	}
	send(app, .Stop_Exec, "interrupt_exec", raw = fmt.tprintf(`"exec_id":%s`, id))
	notice(app, fmt.tprintf("Interrupt requested (exec %s)", id))
}
