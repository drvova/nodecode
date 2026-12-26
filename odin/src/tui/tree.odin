package tui

import "../gateway"
import "../wire"
import "core:fmt"
import "core:strings"
import "core:time"

// /tree: every turn of the session as a tree, and what a move to one takes along.

// The lead of a turn in the tree is the time in so many bytes, then its marks.
@(private)
TREE_CLOCK :: 7

@(private)
fill_tree :: proc(app: ^App, _: Asked, response: wire.Value, _: string) -> bool {
	d := &app.dialog
	clear_items(d)
	turns := wire.array(response, "turns")
	// Where a branch begins, and whether a turn is one's last.
	MARKS :: 5
	start := offer(d, "0", "The start", "")
	start.lead = fmt.aprintf("%*s", TREE_CLOCK + MARKS, "")
	at_start := true
	depths, follows := make([]int, len(turns) + 1, context.temp_allocator), make([]bool, len(turns) + 1, context.temp_allocator)
	lines, line_length := 0, 0
	clock, first: string
	for turn in turns {
		number, parent := wire.integer(turn, "number"), wire.integer(turn, "parent")
		// The first after a turn goes on in its line; the others branch off it.
		branches := follows[parent]
		follows[parent] = true
		depths[number] = min(depths[parent] + (1 if branches else 0), 12)
		head, shown := wire.at(turn, "head").(bool) or_else false, wire.at(turn, "shown").(bool) or_else false
		at_start &= !head
		state := wire.str(turn, "state")
		marks := strings.builder_make(context.temp_allocator)
		for _ in 0 ..< depths[number] - (1 if branches else 0) {
			strings.write_string(&marks, "  ")
		}
		strings.write_string(&marks, "╰─" if branches && depths[number] > 0 else "")
		strings.write_string(&marks, "◉" if head else "●" if shown && state == "completed" else "◦")
		for width_of(strings.to_string(marks)) < (1 if head else MARKS) {
			strings.write_byte(&marks, ' ')
		}
		item := offer(d, fmt.tprint(number), wire.str(turn, "prompt"), "", here = head)
		// First how much of the shown line it has in it.
		item.leaves = d.items[parent].leaves + int(shown)
		line_length += int(shown)
		_, _, at := strings.partition(gateway.local_time(wire.str(turn, "at")), " ")
		item.lead = fmt.aprintf("%5s  %s", at if at != clock else "", strings.to_string(marks))
		first = at if first == "" else first
		clock = at
		calls := wire.integer(turn, "calls")
		took := time.Duration(wire.integer(turn, "took_ms")) * time.Millisecond
		said := fmt.tprintf("%d call%s", calls, "" if calls == 1 else "s") if calls > 0 else ""
		item.aside = fmt.aprintf("%s  %-9s%8s", state if state != "completed" else "", said, span_of(took) if state != "" else "running")
	}
	for i in 1 ..= len(turns) {
		lines += 0 if follows[i] else 1
	}
	delete(d.beside)
	d.beside = fmt.aprintf("%d turn%s · %d line%s · %s → %s", len(turns), "" if len(turns) == 1 else "s", lines, "" if lines == 1 else "s", first, clock) if len(turns) > 0 else ""
	d.items[0].here = at_start
	for &item in d.items {
		item.leaves = line_length - item.leaves
	}
	keep(&d.no_files, wire.str(response, "no_files"))
	stand_on_here(d)
	for item, i in d.items {
		if item.value == d.id {
			d.at = i
		}
	}
	return true
}

@(private)
tree_ahead :: proc(app: ^App, item: Item, _: int, spans: ^[dynamic]Span) {
	p := &app.palette
	append(spans, Span{item.lead[:TREE_CLOCK], {fg = p[.Muted].fg}}, Span{item.lead[TREE_CLOCK:], {fg = p[.Accent].fg}}, Span{"  ", {}})
}

@(private)
tree_before :: proc(app: ^App, item: Item, spans: ^[dynamic]Span) {
	if item.here {
		append(spans, Span{"HEAD ", {fg = app.palette[.Accent].fg, bold = true}})
	}
}

@(private)
choose_turn :: proc(app: ^App) {
	d := &app.dialog
	if item := stood_item(d); item != nil && !item.here {
		ask_move(app, strings.clone(item.value, context.temp_allocator), item.leaves, strings.clone(d.no_files, context.temp_allocator))
	} else if value, ok := take_item(app); ok {
		// It goes on from where it stands already.
		line(app, fmt.tprintf("/tree %s talk", value))
	}
}

// ask_move asks what goes along to a turn, and says what stays behind.
@(private)
ask_move :: proc(app: ^App, turn: string, leaves: int, no_files: string) {
	close_dialog(app)
	d := &app.dialog
	d.kind, d.id = .Move, strings.clone(turn)
	d.beside = fmt.aprintf("to turn %s", turn) if turn != "0" else strings.clone("to the start")
	d.title = fmt.aprintf("Leaves %d turn%s, which the tree keeps", leaves, "" if leaves == 1 else "s") if leaves > 0 else strings.clone("Leaves no turn behind")
	if no_files == "" {
		offer(d, turn, "Conversation and files", "files go along, to how that turn left them")
	}
	offer(d, fmt.tprintf("%s talk", turn), "Conversation only", "files stay as they are now" if no_files == "" else fmt.tprintf("files cannot go along: %s", no_files))
}

@(private)
told_move :: proc(app: ^App, width, rows: int, roomy: bool) -> []Line {
	d := &app.dialog
	told := make([dynamic]Line)
	append(&told, ..wrap(one(d.title, {fg = app.palette[.Foreground].fg}), width))
	if roomy {
		append(&told, Line{})
	}
	return told[:min(len(told), max(rows - len(d.items), 1))]
}

@(private)
back_to_tree :: proc(app: ^App) {
	turn := strings.clone(app.dialog.id, context.temp_allocator)
	open_dialog(app, .Tree)
	keep(&app.dialog.id, turn)
}
