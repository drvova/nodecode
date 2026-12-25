package tui

import "../proc_run"
import "../sys"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:unicode"

// Tags are for hands that stay on the keys: each thing on the screen that a
// click acts on gets a letter or two, and typing them does what the click would.

// Tag names one thing. The names are given once, when the tags are asked for:
// what comes to the screen later has none, so none changes under the fingers.
@(private)
Tag :: struct {
	name:  string,
	thing: Thing,
}

// Thing is what a tag stands for: a region, a row of the transcript that opens,
// or an address. It is known again by its last three after the screen moved.
@(private)
Thing :: struct {
	region: Region,
	x, y:   int,
	target: Target,
	// A region's own number, or a row's line in the transcript.
	n:      int,
	link:   int,
}

// The home row first.
@(private, rodata)
LETTERS := "asdfghjklqwertyuiopzxcvbnm"
@(private)
HOME_ROW :: 9

// tag_names are as many names as asked for, none the beginning of another.
@(private)
tag_names :: proc(count: int) -> []string {
	names := make([dynamic]string)
	if count <= len(LETTERS) {
		for i in 0 ..< count {
			append(&names, strings.clone(LETTERS[i:i + 1]))
		}
		return names[:]
	}
	for i in 0 ..< min(count, len(LETTERS) * HOME_ROW) {
		append(&names, fmt.aprintf("%c%c", LETTERS[i % HOME_ROW], LETTERS[i / HOME_ROW]))
	}
	return names[:]
}

@(private)
region_at :: proc(v: ^View, x, y: int) -> int {
	#reverse for r, i in v.regions {
		if x >= r.x && x < r.x + r.width && y >= r.y && y < r.y + r.height {
			return i
		}
	}
	return -1
}

// things are what a click would act on in what was drawn last, but for the
// scroll bar and what has its key beside it. Each is where its words begin.
@(private)
things :: proc(app: ^App) -> []Thing {
	s, v := &app.screen, &app.view
	found := make([dynamic]Thing, context.temp_allocator)
	for r, i in v.regions {
		#partial switch r.target {
		case .Models, .Effort, .Gateway, .Copy, .Recent, .Question, .Fact, .Plan, .Changed:
		case .Pinned:
			if r.width == 1 {
				// A mark on the scroll bar.
				continue
			}
		case:
			continue
		}
		at := Thing{region = r, target = r.target, n = r.n}
		for y in r.y ..< r.y + r.height {
			if x := words_at(s, r.x, r.x + r.width, y); x >= 0 && region_at(v, x, y) == i {
				at.x, at.y = x, y
				// Of the plan's rows one is enough, and a file's row goes before
				// the heading that opens the same.
				same := false
				for &known in found {
					if known.target == r.target && (known.n == r.n || r.target == .Plan) {
						same = true
						known = at if r.target == .Changed else known
					}
				}
				if !same {
					append(&found, at)
				}
				break
			}
		}
	}
	placed, _ := placed_all(app, v.width)
	for part in placed {
		if !opens(part) {
			continue
		}
		for _, i in part.lines {
			y := v.y + part.y + i - v.first
			if y < v.y || y >= v.y + v.height {
				continue
			}
			if x := words_at(s, v.x, v.x + v.width, y); x >= 0 {
				if region_at(v, x, y) < 0 {
					append(&found, Thing{x = x, y = y, n = part.y})
				}
				break
			}
		}
	}
	for y in 0 ..< s.height {
		for x in 0 ..< s.width {
			link := s.cells[y * s.width + x].style.link
			known := link == 0
			for thing in found {
				known |= thing.link == link && link != 0
			}
			if !known {
				append(&found, Thing{x = x, y = y, link = link})
			}
		}
	}
	return found[:]
}

@(private)
blank :: proc(cell: ^Cell) -> bool {
	return cell.width == 1 && (cell.len == 0 || cell.glyph[0] == ' ')
}

// words_at is the first column of a row that has more than an edge, or -1.
@(private)
words_at :: proc(s: ^Screen, from, to, y: int) -> int {
	if y < 0 || y >= s.height {
		return -1
	}
	for x in max(from, 0) ..< min(to, s.width) {
		cell := &s.cells[y * s.width + x]
		if !blank(cell) && string(cell.glyph[:cell.len]) != "▌" {
			return x
		}
	}
	return -1
}

// open_tags names all there is on the screen, nearest the composer first.
@(private)
open_tags :: proc(app: ^App) {
	// What was typed just before may not be on it yet.
	draw(app)
	found := things(app)
	if app.dialog.kind != .None || len(found) == 0 {
		notice(app, "nothing here to open", bad = true)
		return
	}
	slice.sort_by(found, proc(a, b: Thing) -> bool {
		return a.y > b.y || a.y == b.y && a.x < b.x
	})
	names := tag_names(len(found))
	for name, i in names {
		append(&app.tags, Tag{name, found[i]})
	}
	delete(names)
	// The text stands still meanwhile, or it would run away under a tag.
	app.followed, app.follow = app.follow, false
}

@(private)
close_tags :: proc(app: ^App) {
	for tag in app.tags {
		delete(tag.name)
	}
	clear(&app.tags)
	keep(&app.tag_typed, "")
	app.follow = app.followed
}

// tag_key takes a letter of a name. Any other key only takes the tags away.
@(private)
tag_key :: proc(app: ^App, key: Key) {
	if key.code != .Rune || key.mods != {} && key.mods != {.Shift} {
		close_tags(app)
		return
	}
	typed := fmt.tprintf("%s%c", app.tag_typed, unicode.to_lower(key.r))
	for tag in app.tags {
		if tag.name != typed {
			if strings.has_prefix(tag.name, typed) {
				keep(&app.tag_typed, typed)
				return
			}
			continue
		}
		wanted := tag.thing
		close_tags(app)
		// Found again without the tags over it, and before the end is gone to.
		app.follow = false
		draw(app)
		shown := things(app)
		app.follow = app.followed
		for thing in shown {
			if thing.target == wanted.target && thing.n == wanted.n && thing.link == wanted.link {
				act(app, thing)
				break
			}
		}
		return
	}
	close_tags(app)
}

@(private)
act :: proc(app: ^App, thing: Thing) {
	switch {
	case thing.link != 0:
		go_to(app, links[thing.link - 1])
	case thing.target != .None:
		on_click(app, thing.region, {kind = .Press, x = thing.x, y = thing.y})
	case:
		open_row(app, thing.n)
	}
}

// opened_by is the command that shows an address, nil where it is only copied:
// from afar, where a browser would come up on the wrong screen, and any file,
// which the desktop may run. A model wrote the address.
@(private)
opened_by :: proc(address: string, afar: bool) -> []string {
	if afar || link_to(address) == 0 || strings.has_prefix(address, "file:") {
		return nil
	}
	return sys.browser(address)
}

@(private)
go_to :: proc(app: ^App, address: string) {
	afar := os.get_env("SSH_CONNECTION", context.temp_allocator) != "" || os.get_env("SSH_TTY", context.temp_allocator) != ""
	if opener := opened_by(address, afar); opener != nil {
		nowhere := sys.nowhere()
		defer sys.close(nowhere)
		if proc_run.detach(opener, app.folder, nowhere, nowhere, nowhere) {
			notice(app, "opened in the browser")
			return
		}
	}
	path := strings.trim_prefix(address, "file://")
	copy_text(path)
	notice(app, "copied the path" if len(path) < len(address) else "copied the address")
}

// draw_tags puts the names over the finished screen: ahead of what they stand
// for or behind it where that is free, else on its first letters.
@(private)
draw_tags :: proc(app: ^App) {
	s, p := &app.screen, &app.palette
	shown := things(app)
	taken := make([dynamic]Region, context.temp_allocator)
	free :: proc(s: ^Screen, taken: []Region, x, y, wide: int) -> bool {
		if x < 0 || x + wide > s.width {
			return false
		}
		for at in x ..< x + wide {
			if !blank(&s.cells[y * s.width + at]) {
				return false
			}
		}
		for r in taken {
			if r.y == y && x < r.x + r.width && r.x < x + wide {
				return false
			}
		}
		return true
	}
	for tag in app.tags {
		if !strings.has_prefix(tag.name, app.tag_typed) {
			continue
		}
		for thing in shown {
			if thing.target != tag.thing.target || thing.n != tag.thing.n || thing.link != tag.thing.link {
				continue
			}
			// Without colours only brackets tell it from the words.
			text := fmt.tprintf("[%s]" if s.profile == .None else " %s ", tag.name)
			wide := len(text)
			end := thing.x
			for end < s.width && (s.cells[thing.y * s.width + end].style.link == thing.link if thing.link != 0 else !free(s, nil, end, thing.y, min(2, s.width - end))) {
				end += 1
			}
			x := thing.x
			switch {
			case free(s, taken[:], thing.x - wide, thing.y, wide):
				x -= wide
			case free(s, taken[:], end + 1, thing.y, wide):
				x = end + 1
			case:
				for r in taken {
					if r.y == thing.y && x < r.x + r.width && r.x < x + wide {
						x = r.x + r.width
					}
				}
				x = min(x, s.width - wide)
			}
			style := Style{fg = p[.Canvas].bg, bg = p[.Accent].fg, bold = true}
			put(s, x, thing.y, text, style)
			append(&taken, Region{x = x, y = thing.y, width = wide})
			break
		}
	}
}
