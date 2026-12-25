package tui

import "core:fmt"
import "core:slice"
import "core:strings"
import "core:unicode"
import "core:unicode/utf8"

// A mermaid flowchart or sequence diagram, drawn with box characters. The rule
// is all or nothing: a statement that is not understood in full, or a drawing
// that has no room, leaves the source to be shown as the code it is. Only what
// styles the picture is passed over.
//
// The source is a model's, so every count has a limit, and with it the time.

@(private = "file")
MAX_SOURCE :: 16 * 1024
@(private = "file")
MAX_NODES :: 60
@(private = "file")
MAX_EDGES :: 100
@(private = "file")
MAX_SPOTS :: 600
@(private = "file")
MAX_EVENTS :: 200
@(private = "file")
MAX_ROWS :: 300
// Where the words in a box are broken.
@(private = "file")
BOX_ROOM :: 28

// diagram draws a finished mermaid block, each line after `head`. It says no,
// and adds nothing, where the source should be shown.
@(private)
diagram :: proc(lines: ^[dynamic]Line, source: []string, head: []Span, width: int, p: ^Palette) -> bool {
	kept := context.allocator
	context.allocator = context.temp_allocator
	c := drawn(source, width - 1 - spans_width(head), p) or_return
	context.allocator = kept

	first := len(lines)
	pieces := make([dynamic]Piece, context.temp_allocator)
	for y in 0 ..< c.height {
		clear(&pieces)
		used := 0
		for x := 0; x < c.width; x += 1 {
			cell := c.cells[y * c.width + x]
			text := glyph_of(cell)
			append(&pieces, Piece{text if text != "" else " ", cell.style, 1})
			if text != "" {
				used = len(pieces)
			}
			if cell.wide {
				x += 1
			}
		}
		// The way round an edge that needed none leaves rows empty at the top.
		if used == 0 && len(lines) == first {
			continue
		}
		spans := joined(head, pieces[:used])
		if len(lines) == first && spans_width(spans) + len(COPY) + 2 > width {
			// What copies it has a row of its own.
			append(lines, Line{})
		}
		append(lines, Line{spans = spans, gutter = spans_width(head)})
	}
	return true
}

@(private = "file")
drawn :: proc(source: []string, room: int, p: ^Palette) -> (c: Canvas, ok: bool) {
	size := 0
	said := make([dynamic]string)
	for line in source {
		size += len(line) + 1
		text := strings.trim_space(line)
		if text != "" && !strings.has_prefix(text, "%%") {
			append(&said, text)
		}
	}
	if size > MAX_SOURCE || len(said) == 0 || room < 8 {
		return
	}
	if strings.trim_right(said[0], "; ") == "sequenceDiagram" {
		s := read_sequence(said[1:]) or_return
		for limit in ([]int{44, 28, 18}) {
			if c, ok = draw_sequence(&s, room, limit, p); ok {
				return
			}
		}
		return
	}
	f := read_flow(said[:]) or_return
	if f.across {
		if c, ok = draw_flow(&f, true, room, p); ok {
			return
		}
	}
	return draw_flow(&f, false, room, p)
}

// ---- The canvas

@(private = "file")
Side :: enum u8 {
	Up,
	Right,
	Down,
	Left,
}
@(private = "file")
Sides :: bit_set[Side;u8]
@(private = "file")
Stroke :: enum u8 {
	Plain,
	Dotted,
	Thick,
}

// Cell is a glyph, or the lines that leave it to its sides.
@(private = "file")
Cell :: struct {
	glyph:  string,
	sides:  Sides,
	stroke: Stroke,
	// Its glyph takes the next cell too.
	wide:   bool,
	style:  Style,
}

@(private = "file")
Canvas :: struct {
	width, height: int,
	cells:         []Cell,
	// Of what runs, what is said, and the arrows' heads.
	line, word:    Style,
	tip:           Style,
}

@(private = "file")
canvas :: proc(width, height: int, p: ^Palette) -> Canvas {
	return {width, height, make([]Cell, width * height), {fg = p[.Muted].fg}, {fg = p[.Foreground].fg}, {fg = p[.Accent].fg}}
}

@(private = "file")
glyph_of :: proc(cell: Cell) -> string {
	@(static, rodata)
	plain := [16]string{"", "│", "─", "└", "│", "│", "┌", "├", "─", "┘", "─", "┴", "┐", "┤", "┬", "┼"}
	@(static, rodata)
	thick := [16]string{"", "┃", "━", "┗", "┃", "┃", "┏", "┣", "━", "┛", "━", "┻", "┓", "┫", "┳", "╋"}
	if cell.glyph != "" {
		return cell.glyph
	}
	switch cell.stroke {
	case .Thick:
		return thick[transmute(u8)cell.sides]
	case .Dotted:
		if cell.sides == {.Up, .Down} {
			return "┆"
		}
		if cell.sides == {.Left, .Right} {
			return "┄"
		}
	case .Plain:
	}
	return plain[transmute(u8)cell.sides]
}

@(private = "file")
cell_at :: proc(c: ^Canvas, x, y: int) -> ^Cell {
	@(static) outside: Cell
	if x < 0 || y < 0 || x >= c.width || y >= c.height {
		outside = {}
		return &outside
	}
	return &c.cells[y * c.width + x]
}

// join adds lines to what a cell has.
@(private = "file")
join :: proc(c: ^Canvas, x, y: int, sides: Sides, stroke := Stroke.Plain) {
	cell := cell_at(c, x, y)
	cell.stroke = stroke if cell.sides == {} || cell.stroke == stroke else .Plain
	cell.sides += sides
	cell.style = c.line
}

@(private = "file")
put :: proc(c: ^Canvas, x, y: int, text: string, style: Style) {
	at := x
	it := glyphs(text)
	for glyph, wide in next_glyph(&it) {
		cell_at(c, at, y)^ = {glyph = glyph, wide = wide > 1, style = style}
		if wide > 1 {
			cell_at(c, at + 1, y)^ = {}
		}
		at += wide
	}
}

@(private = "file")
Shape :: enum {
	Square,
	Round,
	// What asks: its corners are cut.
	Cut,
}

@(private = "file")
draw_box :: proc(c: ^Canvas, x, y, width, height: int, words: []string, shape: Shape) {
	corners := [Shape][4]string {
		.Square = {"┌", "┐", "└", "┘"},
		.Round  = {"╭", "╮", "╰", "╯"},
		.Cut    = {"╱", "╲", "╲", "╱"},
	}
	for j in 0 ..< height {
		for i in 0 ..< width {
			cell_at(c, x + i, y + j)^ = {}
			if j == 0 || j == height - 1 {
				join(c, x + i, y + j, {.Left, .Right})
			} else if i == 0 || i == width - 1 {
				join(c, x + i, y + j, {.Up, .Down})
			}
		}
	}
	for corner, i in corners[shape] {
		put(c, x + (width - 1) * (i % 2), y + (height - 1) * (i / 2), corner, c.line)
	}
	top := y + (height - len(words)) / 2
	for text, i in words {
		put(c, x + (width - width_of(text)) / 2, top + i, text, c.word)
	}
}

// broken is a text on lines of a width, and how wide they are.
@(private = "file")
broken :: proc(text: string, limit: int) -> (words: []string, width: int) {
	made := make([dynamic]string)
	for line in wrap(one(text, {}), limit) {
		append(&made, strings.trim_space(plain_text(line)))
		width = max(width, width_of(made[len(made) - 1]))
	}
	return made[:], width
}

// label_of is the words of a label. It says no to what would show as something
// else: markup, entities, icons and formulas.
@(private = "file")
label_of :: proc(raw: string) -> (text: string, ok: bool) {
	text = strings.trim_space(raw)
	if len(text) >= 2 && text[0] == '"' && text[len(text) - 1] == '"' {
		text = strings.trim_space(text[1:len(text) - 1])
	}
	for mark in ([]string{"<br/>", "<br />", "<br>", "\\n"}) {
		text, _ = strings.replace_all(text, mark, "\n")
	}
	if strings.contains_any(text, "\"`") || strings.contains(text, "$$") || strings.contains(text, "fa:") {
		return
	}
	for i in 0 ..< len(text) {
		next := text[i + 1] if i + 1 < len(text) else 0
		switch text[i] {
		case '<':
			if next == '/' || unicode.is_alpha(rune(next)) {
				return
			}
		case '#', '&':
			end := i + 1
			for end < len(text) && (text[end] == '#' || unicode.is_alpha(rune(text[end])) || unicode.is_digit(rune(text[end]))) {
				end += 1
			}
			if end > i + 1 && end < len(text) && text[end] == ';' {
				return
			}
		}
	}
	return text, true
}

// ---- Flowcharts

@(private = "file")
Node :: struct {
	id, label: string,
	shape:     Shape,
}

@(private = "file")
Edge :: struct {
	from, to:       int,
	label:          string,
	stroke:         Stroke,
	// The ends that have an arrow head.
	tail, head:     bool,
}

@(private = "file")
Flow :: struct {
	// Left to right, or right to left.
	across: bool,
	nodes:  [dynamic]Node,
	// They all lead down, or to the right: of a chart that goes the other way
	// the ends are changed.
	edges:  [dynamic]Edge,
}

@(private = "file")
read_flow :: proc(said: []string) -> (f: Flow, ok: bool) {
	r := Reader{said[0]}
	kind := word(&r)
	if kind != "graph" && kind != "flowchart" {
		return
	}
	space(&r)
	back := false
	switch word(&r) {
	case "", "TD", "TB":
	case "BT":
		back = true
	case "LR":
		f.across = true
	case "RL":
		f.across, back = true, true
	case:
		return
	}
	space(&r)
	if r.text != "" && r.text[0] != ';' {
		return
	}
	for line, i in said {
		if i > 0 {
			r = {line}
		}
		for {
			r.text = strings.trim_left(r.text, "; ")
			if r.text == "" {
				break
			}
			read_statement(&r, &f) or_return
			space(&r)
			if r.text != "" && r.text[0] != ';' {
				return
			}
		}
	}
	if back {
		for &e in f.edges {
			turn(&e)
		}
	}
	return f, len(f.nodes) > 0
}

@(private = "file")
turn :: proc(e: ^Edge) {
	e.from, e.to = e.to, e.from
	e.tail, e.head = e.head, e.tail
}

// Reader is what is left of a line.
@(private = "file")
Reader :: struct {
	text: string,
}

@(private = "file")
space :: proc(r: ^Reader) {
	r.text = strings.trim_left_space(r.text)
}

@(private = "file")
take :: proc(r: ^Reader, mark: string) -> bool {
	if !strings.has_prefix(r.text, mark) {
		return false
	}
	r.text = r.text[len(mark):]
	return true
}

// word takes a name. A dash is in it only between two of its letters.
@(private = "file")
word :: proc(r: ^Reader) -> string {
	size := 0
	for size < len(r.text) {
		letter, wide := utf8.decode_rune(r.text[size:])
		if letter == '-' && size > 0 {
			next, _ := utf8.decode_rune(r.text[size + 1:])
			if !unicode.is_letter(next) && !unicode.is_digit(next) {
				break
			}
		} else if letter == utf8.RUNE_ERROR || letter != '_' && !unicode.is_letter(letter) && !unicode.is_digit(letter) {
			break
		}
		size += wide
	}
	defer r.text = r.text[size:]
	return r.text[:size]
}

@(private = "file")
read_statement :: proc(r: ^Reader, f: ^Flow) -> bool {
	ahead := r^
	switch word(&ahead) {
	case "style", "classDef", "class", "linkStyle":
		// Only how it looks.
		end := strings.index_byte(r.text, ';')
		r.text = r.text[end:] if end >= 0 else ""
		return true
	case "subgraph", "end", "click", "direction":
		return false
	}
	left := read_nodes(r, f) or_return
	for {
		space(r)
		if r.text == "" || r.text[0] == ';' {
			return true
		}
		e := read_edge(r) or_return
		space(r)
		right := read_nodes(r, f) or_return
		for from in left {
			for to in right {
				// One that leads to itself has no place in the drawing.
				if from == to || len(f.edges) == MAX_EDGES {
					return false
				}
				e.from, e.to = from, to
				append(&f.edges, e)
			}
		}
		left = right
	}
}

@(private = "file")
read_nodes :: proc(r: ^Reader, f: ^Flow) -> (nodes: []int, ok: bool) {
	made := make([dynamic]int)
	for {
		n := read_node(r, f) or_return
		if slice.contains(made[:], n) {
			return
		}
		append(&made, n)
		space(r)
		if !take(r, "&") {
			return made[:], true
		}
		space(r)
	}
}

@(private = "file")
read_node :: proc(r: ^Reader, f: ^Flow) -> (at: int, ok: bool) {
	id := word(r)
	if id == "" || id == "end" {
		return
	}
	at = -1
	for n, i in f.nodes {
		if n.id == id {
			at = i
		}
	}
	if at < 0 {
		if len(f.nodes) == MAX_NODES {
			return
		}
		at = len(f.nodes)
		append(&f.nodes, Node{id, id, .Square})
	}
	Mark :: struct {
		open, close: string,
		shape:       Shape,
	}
	// One that begins with another comes before it.
	marks := []Mark {
		{"(((", ")))", .Round}, {"((", "))", .Round}, {"([", "])", .Round}, {"(", ")", .Round},
		{"[[", "]]", .Square}, {"[(", ")]", .Round}, {"[/", "/]", .Square}, {"[\\", "\\]", .Square}, {"[", "]", .Square},
		{"{{", "}}", .Cut}, {"{", "}", .Cut}, {">", "]", .Square},
	}
	for m in marks {
		if !take(r, m.open) {
			continue
		}
		space(r)
		size: int
		if strings.has_prefix(r.text, "\"") {
			size = strings.index_byte(r.text[1:], '"') + 2
			if size < 2 {
				return
			}
		} else {
			size = strings.index(r.text, m.close)
			if size < 0 || strings.contains_any(r.text[:size], "[](){}\"|") {
				return
			}
		}
		f.nodes[at].label = label_of(r.text[:size]) or_return
		f.nodes[at].shape = m.shape
		r.text = r.text[size:]
		space(r)
		if !take(r, m.close) {
			return
		}
		break
	}
	if take(r, ":::") && word(r) == "" {
		return
	}
	return at, true
}

// read_edge takes `-->`, `---`, `-.->`, `-.-`, `==>`, `===`, of any length, with
// a `<` before, and its label within it or in bars after it.
@(private = "file")
read_edge :: proc(r: ^Reader) -> (e: Edge, ok: bool) {
	e.tail = take(r, "<")
	mark := "=" if strings.has_prefix(r.text, "=") else "-"
	dotted := strings.has_prefix(r.text, "-.")
	e.stroke = .Dotted if dotted else .Thick if mark == "=" else .Plain
	// It is whole, or only the beginning of one with a label.
	stem :: proc(r: ^Reader, mark: string, dotted: bool) -> (whole, head, ok: bool) {
		if dotted {
			take(r, "-")
			dots := len(r.text) - len(strings.trim_left(r.text, "."))
			r.text = r.text[dots:]
			whole = take(r, "-")
			head = whole && take(r, ">")
			return whole, head, dots > 0
		}
		size := len(r.text) - len(strings.trim_left(r.text, mark))
		r.text = r.text[size:]
		head = size >= 2 && take(r, ">")
		return head || size >= 3, head, size >= 2
	}
	whole: bool
	whole, e.head = stem(r, mark, dotted) or_return
	// A circle or a cross at the end is another kind of edge.
	if !e.head && (strings.has_prefix(r.text, "o") || strings.has_prefix(r.text, "x")) {
		return
	}
	if !whole {
		size := strings.index(r.text, ".-" if dotted else "==" if mark == "=" else "--")
		if size < 0 {
			return
		}
		e.label = label_of(r.text[:size]) or_return
		r.text = r.text[size:]
		whole, e.head = stem(r, mark, dotted) or_return
		if !whole || e.label == "" || !e.head && (strings.has_prefix(r.text, "o") || strings.has_prefix(r.text, "x")) {
			return
		}
	}
	space(r)
	if take(r, "|") {
		size := strings.index_byte(r.text, '|')
		if size < 0 || e.label != "" {
			return
		}
		e.label = label_of(r.text[:size]) or_return
		r.text = r.text[size + 1:]
	}
	e.label, _ = strings.replace_all(e.label, "\n", " ")
	return e, e.head || !e.tail
}

// Spot is a place in a layer: a node's box, an edge's label, or where an edge
// goes by. `at` and `size` run along the layer, `from` and `depth` across it.
@(private = "file")
Spot :: struct {
	node, edge:              int,
	label:                   bool,
	words:                   []string,
	order, at, size:         int,
	from, depth:             int,
	above, below:            [dynamic]int,
}

// Hop is an edge's way from a layer to the next: along `exit`, over on a track
// of its own, and on along `entry`.
@(private = "file")
Hop :: struct {
	edge, upper, lower: int,
	exit, entry, track: int,
}

// draw_flow has the nodes in layers, so that every edge leads to a later one.
// One that closes a circle is laid the other way, with its head where it began.
// No two edges share a line: each has its own port on a box, its own track
// between layers, and a port is never in line with another edge's on the side
// across. So where two lines meet they only cross.
@(private = "file")
draw_flow :: proc(f: ^Flow, across: bool, room: int, p: ^Palette) -> (c: Canvas, ok: bool) {
	edges := slice.clone(f.edges[:])
	rank := ranks(len(f.nodes), edges)

	spots := make([dynamic]Spot)
	hops := make([dynamic]Hop)
	depth := slice.max(rank) + 1
	layers := make([][dynamic]int, depth)
	stand :: proc(spots: ^[dynamic]Spot, layer: ^[dynamic]int, spot: Spot) -> int {
		spot := spot
		spot.order = len(layer)
		append(spots, spot)
		append(layer, len(spots) - 1)
		return len(spots) - 1
	}
	for n, i in f.nodes {
		words, width := broken(n.label, BOX_ROOM)
		stand(&spots, &layers[rank[i]], {node = i, edge = -1, words = words, size = len(words) if across else width + 2, depth = (width if across else len(words) - 2) + 4})
	}
	for e, i in edges {
		last := e.from
		for l in rank[e.from] + 1 ..= rank[e.to] {
			next := e.to
			if l < rank[e.to] {
				if len(spots) == MAX_SPOTS {
					return
				}
				spot := Spot{node = -1, edge = i, size = 3}
				if e.label != "" && l == rank[e.from] + 1 {
					width := width_of(e.label)
					spot.label = true
					spot.size = 3 if across else max(width, 3)
					spot.depth = width + 2 if across else 1
				}
				next = stand(&spots, &layers[l], spot)
			}
			append(&hops, Hop{edge = i, upper = last, lower = next})
			append(&spots[last].below, len(hops) - 1)
			append(&spots[next].above, len(hops) - 1)
			last = next
		}
	}
	for &s in spots {
		if s.node >= 0 {
			// Room for its ports, with some to give way.
			each := 1 if across else 2
			s.size = max(s.size, each * len(s.below), each * (2 * len(s.above) - 1)) + 2
		}
	}

	arrange(spots[:], hops[:], layers)
	extent := place(spots[:], hops[:], layers, across, room) or_return

	// Channels between the layers, and with them where each layer begins.
	along := 0
	for layer, l in layers {
		deepest := 0
		for i in layer {
			deepest = max(deepest, spots[i].depth)
		}
		for i in layer {
			s := &spots[i]
			s.from = along + ((deepest - s.depth) / 2 if s.node >= 0 || s.label else 0)
		}
		along += deepest
		if l + 1 == len(layers) {
			break
		}
		lead, tracks, tail := channel(spots[:], hops[:], edges, layer[:], extent, across) or_return
		for i in layer {
			for h in spots[i].below {
				hops[h].track += along + lead
			}
		}
		along += lead + max(tracks, 1) + tail
	}

	if across && along > room || !across && along > MAX_ROWS || across && extent > MAX_ROWS {
		return
	}
	c = canvas(along if across else extent, extent if across else along, p)
	for s in spots {
		if s.node >= 0 {
			x, y, w, h := s.at, s.from, s.size, s.depth
			if across {
				x, y, w, h = y, x, h, w
			}
			draw_box(&c, x, y, w, h, s.words, f.nodes[s.node].shape)
		}
	}
	for h in hops {
		draw_hop(&c, h, edges[h.edge], spots[h.upper], spots[h.lower], across) or_return
	}
	for s in spots {
		if s.label {
			text := edges[s.edge].label
			port := hops[s.above[0]].entry
			if across {
				put(&c, s.from + 1, port, text, c.word)
			} else {
				width := width_of(text)
				put(&c, clamp(port - width / 2, s.at, s.at + s.size - width), s.from, text, c.word)
			}
		}
	}
	return c, true
}

// ranks is the layer of each node. It turns the edges that lead back.
@(private = "file")
ranks :: proc(count: int, edges: []Edge) -> []int {
	Mark :: enum u8 {
		New,
		Open,
		Done,
	}
	walk :: proc(n: int, edges: []Edge, marks: []Mark, back: []bool) {
		marks[n] = .Open
		for e, i in edges {
			if e.from == n {
				#partial switch marks[e.to] {
				case .New:
					walk(e.to, edges, marks, back)
				case .Open:
					back[i] = true
				}
			}
		}
		marks[n] = .Done
	}
	marks, back, entered := make([]Mark, count), make([]bool, len(edges)), make([]bool, count)
	for e in edges {
		entered[e.to] = true
	}
	for roots in ([]bool{true, false}) {
		for n in 0 ..< count {
			if marks[n] == .New && (!entered[n] || !roots) {
				walk(n, edges, marks, back)
			}
		}
	}
	for &e, i in edges {
		if back[i] {
			turn(&e)
		}
	}
	// A label takes a layer between, and what stands beside it moves along.
	step := make([]int, count)
	slice.fill(step, 1)
	slice.fill(entered, false)
	for e in edges {
		entered[e.to] = true
		if e.label != "" {
			step[e.from] = 2
		}
	}
	rank := make([]int, count)
	for _ in 0 ..< count {
		for e in edges {
			rank[e.to] = max(rank[e.to], rank[e.from] + step[e.from])
		}
	}
	// What nothing leads to stands just before what it leads to.
	for n in 0 ..< count {
		nearest := max(int)
		for e in edges {
			if e.from == n {
				nearest = min(nearest, rank[e.to] - step[n])
			}
		}
		if !entered[n] && nearest != max(int) {
			rank[n] = nearest
		}
	}
	return rank
}

// arrange orders the layers so that few edges cross: each by the middle of what
// it is joined to, down and up again, and the best of it is kept.
@(private = "file")
arrange :: proc(spots: []Spot, hops: []Hop, layers: [][dynamic]int) {
	crossings :: proc(spots: []Spot, hops: []Hop, layers: [][dynamic]int) -> (count: int) {
		here := make([dynamic]Hop)
		for layer in layers {
			clear(&here)
			for i in layer {
				for h in spots[i].below {
					append(&here, hops[h])
				}
			}
			for a, i in here {
				for b in here[i + 1:] {
					if (spots[a.upper].order - spots[b.upper].order) * (spots[a.lower].order - spots[b.lower].order) < 0 {
						count += 1
					}
				}
			}
		}
		return
	}
	Weighed :: struct {
		spot:   int,
		middle: f32,
	}
	best := make([]int, len(spots))
	fewest := max(int)
	for round in 0 ..< 9 {
		if round > 0 {
			down := round % 2 == 1
			for n in 0 ..< len(layers) {
				layer := layers[n if down else len(layers) - 1 - n][:]
				weighed := make([]Weighed, len(layer))
				for i, at in layer {
					s := spots[i]
					joined_to := s.above[:] if down else s.below[:]
					sum := 0
					for h in joined_to {
						sum += spots[hops[h].upper if down else hops[h].lower].order
					}
					weighed[at] = {i, f32(sum) / f32(len(joined_to)) if len(joined_to) > 0 else f32(s.order)}
				}
				slice.stable_sort_by(weighed, proc(a, b: Weighed) -> bool {return a.middle < b.middle})
				for w, at in weighed {
					layer[at] = w.spot
					spots[w.spot].order = at
				}
			}
		}
		if count := crossings(spots, hops, layers); count < fewest {
			fewest = count
			for s, i in spots {
				best[i] = s.order
			}
		}
		if fewest == 0 {
			break
		}
	}
	for layer in layers {
		copied := slice.clone(layer[:])
		for i in copied {
			layer[best[i]] = i
			spots[i].order = best[i]
		}
	}
}

// place gives every spot its place along its layer, in line with what it is
// joined to as far as its neighbours let it. `extent` is what they all take.
@(private = "file")
place :: proc(spots: []Spot, hops: []Hop, layers: [][dynamic]int, across: bool, room: int) -> (extent: int, ok: bool) {
	gap :: proc(a, b: Spot, across: bool) -> int {
		return 2 if !across else 1 if a.node >= 0 && b.node >= 0 else 0
	}
	packed := make([]int, len(layers))
	for layer, l in layers {
		for i, at in layer {
			packed[l] += spots[i].size + (gap(spots[layer[at - 1]], spots[i], across) if at > 0 else 0)
		}
	}
	limit := slice.max(packed)
	if !across {
		if limit > room {
			return
		}
		limit = room
	}
	for layer, l in layers {
		at := (limit - packed[l]) / 2
		for i, n in layer {
			at += gap(spots[layer[n - 1]], spots[i], across) if n > 0 else 0
			spots[i].at = at
			at += spots[i].size
		}
	}
	// A run of spots that stand as close as they may, moved as one.
	Run :: struct {
		sum:   f32,
		count: int,
	}
	runs := make([dynamic]Run)
	for round in 0 ..< 10 {
		down := round % 2 == 0
		for n in 0 ..< len(layers) {
			l := n if down else len(layers) - 1 - n
			layer := layers[l][:]
			clear(&runs)
			offset := 0
			for i, at in layer {
				s := spots[i]
				if at > 0 {
					offset += spots[layer[at - 1]].size + gap(spots[layer[at - 1]], s, across)
				}
				joined_to := s.above[:] if down else s.below[:]
				wanted := f32(s.at)
				if len(joined_to) > 0 {
					sum := 0
					for h in joined_to {
						other := spots[hops[h].upper if down else hops[h].lower]
						sum += other.at + other.size / 2
					}
					wanted = f32(sum) / f32(len(joined_to)) - f32(s.size / 2)
				}
				append(&runs, Run{wanted - f32(offset), 1})
				for len(runs) > 1 {
					last, before := runs[len(runs) - 1], runs[len(runs) - 2]
					if before.sum / f32(before.count) <= last.sum / f32(last.count) {
						break
					}
					pop(&runs)
					runs[len(runs) - 1] = {before.sum + last.sum, before.count + last.count}
				}
			}
			at, last := 0, 0
			offset = 0
			for run in runs {
				start := clamp(int(run.sum / f32(run.count) + 0.5), 0, limit - packed[l])
				for _ in 0 ..< run.count {
					s := &spots[layer[at]]
					if at > 0 {
						offset += spots[last].size + gap(spots[last], s^, across)
					}
					s.at = start + offset
					last = layer[at]
					at += 1
				}
			}
		}
	}
	first := max(int)
	for s in spots {
		first = min(first, s.at)
	}
	for &s in spots {
		s.at -= first
		extent = max(extent, s.at + s.size)
	}
	return extent, true
}

// channel gives the edges that leave a layer their ports and their tracks, and
// says how many rows they take, with those for the arrow heads at both ends.
@(private = "file")
channel :: proc(spots: []Spot, hops: []Hop, edges: []Edge, layer: []int, extent: int, across: bool) -> (lead, tracks, tail: int, ok: bool) {
	Way :: struct {
		hop: int,
		by:  int,
	}
	in_order :: proc(a, b: Way) -> bool {return a.by < b.by}
	// Which edge leaves, and which one enters, on a column. One more than its hop.
	leaves, enters := make([]int, extent), make([]int, extent)
	here := make([dynamic]int)
	for i in layer {
		s := spots[i]
		ways := make([]Way, len(s.below))
		for h, n in s.below {
			ways[n] = {h, spots[hops[h].lower].at * 2 + spots[hops[h].lower].size}
		}
		slice.stable_sort_by(ways, in_order)
		for way, n in ways {
			h := &hops[way.hop]
			h.exit = s.at + 1 + (2 * n + 1) * (s.size - 2) / (2 * len(ways)) if s.node >= 0 else hops[s.above[0]].entry
			leaves[h.exit] = way.hop + 1
			append(&here, way.hop)
			if s.node >= 0 && edges[h.edge].tail {
				lead = 1
			}
			if spots[h.lower].node >= 0 && edges[h.edge].head {
				tail = 1
			}
		}
	}

	inside :: proc(s: Spot) -> (first, last: int) {
		edge := 1 if s.node >= 0 else 0
		return s.at + edge, s.at + s.size - 1 - edge
	}
	apart := 1 if across else 2
	open :: proc(at, hop, apart: int, leaves, enters: []int) -> bool {
		if leaves[at] != 0 && leaves[at] != hop + 1 {
			return false
		}
		for near in max(at - apart + 1, 0) ..< min(at + apart, len(enters)) {
			if enters[near] != 0 {
				return false
			}
		}
		return true
	}
	// First those that can go straight on.
	left := make([dynamic]Way)
	for h in here {
		first, last := inside(spots[hops[h].lower])
		if at := hops[h].exit; at >= first && at <= last && open(at, h, apart, leaves, enters) {
			hops[h].entry = at
			enters[at] = h + 1
		} else {
			append(&left, Way{h, at})
		}
	}
	slice.stable_sort_by(left[:], in_order)
	for way in left {
		s := spots[hops[way.hop].lower]
		first, last := inside(s)
		// It stands among the others that enter as their ways are ordered.
		before := 0
		for h in s.above {
			if hops[h].exit < way.by {
				before += 1
			}
		}
		wanted := first + (2 * before + 1) * (last - first + 1) / (2 * len(s.above))
		found := false
		search: for by in 0 ..= last - first {
			for at in ([2]int{wanted - by, wanted + by}) {
				if at >= first && at <= last && open(at, way.hop, apart, leaves, enters) {
					hops[way.hop].entry = at
					enters[at] = way.hop + 1
					found = true
					break search
				}
			}
		}
		if !found {
			return
		}
	}

	// The outer of those that go the same way keep clear of the inner ones.
	turns := make([dynamic]Way)
	for h in here {
		if hop := hops[h]; hop.entry != hop.exit {
			append(&turns, Way{h, -hop.exit if hop.entry > hop.exit else hop.exit - extent * 2})
		}
	}
	slice.stable_sort_by(turns[:], in_order)
	for way, n in turns {
		a := &hops[way.hop]
		a.track = 0
		again: for {
			for other in turns[:n] {
				b := hops[other.hop]
				if a.track == b.track && min(a.exit, a.entry) <= max(b.exit, b.entry) + 1 && min(b.exit, b.entry) <= max(a.exit, a.entry) + 1 {
					a.track += 1
					continue again
				}
			}
			break
		}
		tracks = max(tracks, a.track + 1)
	}
	return lead, tracks, tail, true
}

// draw_hop says no if its line would run into another's but to cross it.
@(private = "file")
draw_hop :: proc(c: ^Canvas, h: Hop, e: Edge, upper, lower: Spot, across: bool) -> bool {
	Pen :: struct {
		c:      ^Canvas,
		stroke: Stroke,
		across: bool,
	}
	// Along and at, as if it went down: across, it is turned.
	straight :: proc(sides: Sides) -> bool {
		return sides == {.Up, .Down} || sides == {.Left, .Right}
	}
	turned :: proc(sides: Sides, across: bool) -> (made: Sides) {
		if !across {
			return sides
		}
		to := [Side]Side {
			.Up    = .Left,
			.Down  = .Right,
			.Left  = .Up,
			.Right = .Down,
		}
		for side in sides {
			made += {to[side]}
		}
		return
	}
	mark :: proc(pen: Pen, at, along: int, sides: Sides) -> bool {
		x, y := (along if pen.across else at), (at if pen.across else along)
		way := turned(sides, pen.across)
		if cell := cell_at(pen.c, x, y); cell.glyph != "" || cell.sides != {} && !(straight(cell.sides) && straight(way) && cell.sides != way) {
			return false
		}
		join(pen.c, x, y, way, pen.stroke)
		return true
	}
	head :: proc(pen: Pen, at, along: int, glyph: string) -> bool {
		x, y := (along if pen.across else at), (at if pen.across else along)
		cell := cell_at(pen.c, x, y)
		if cell.glyph != "" || card(cell.sides) != 2 {
			return false
		}
		cell.glyph, cell.style = glyph, pen.c.tip
		return true
	}
	port :: proc(pen: Pen, at, along: int, side: Side) {
		x, y := (along if pen.across else at), (at if pen.across else along)
		join(pen.c, x, y, turned({side}, pen.across))
	}

	pen := Pen{c, e.stroke, across}
	from := upper.from + upper.depth if upper.node >= 0 || upper.label else upper.from
	to := lower.from
	if h.exit == h.entry {
		for along in from ..< to {
			mark(pen, h.exit, along, {.Up, .Down}) or_return
		}
	} else {
		for along in from ..< h.track {
			mark(pen, h.exit, along, {.Up, .Down}) or_return
		}
		right := h.entry > h.exit
		mark(pen, h.exit, h.track, {.Up, .Right if right else .Left}) or_return
		for at in min(h.exit, h.entry) + 1 ..< max(h.exit, h.entry) {
			mark(pen, at, h.track, {.Left, .Right}) or_return
		}
		mark(pen, h.entry, h.track, {.Down, .Left if right else .Right}) or_return
		for along in h.track + 1 ..< to {
			mark(pen, h.entry, along, {.Up, .Down}) or_return
		}
	}
	if upper.node >= 0 {
		if e.tail {
			head(pen, h.exit, from, "◄" if across else "▲") or_return
		} else {
			port(pen, h.exit, from - 1, .Down)
		}
	}
	if lower.node >= 0 {
		if e.head {
			head(pen, h.entry, to - 1, "►" if across else "▼") or_return
		} else {
			port(pen, h.entry, to, .Up)
		}
	}
	return true
}

// ---- Sequence diagrams

@(private = "file")
Event_Kind :: enum {
	Message,
	Note,
	// A frame begins, has another part, ends.
	Open,
	Part,
	Close,
	Active,
	Idle,
}

@(private = "file")
Event :: struct {
	kind:     Event_Kind,
	// A message's ends. A note is over all from the one to the other, or beside
	// `from`.
	from, to: int,
	beside:   int,
	text:     string,
	dotted:   bool,
	// What is at the end of its line, or nothing.
	head:     string,
	// How many frames it is in.
	inner:    int,
}

@(private = "file")
Sequence :: struct {
	people: [dynamic]Node,
	events: [dynamic]Event,
	frames: int,
}

@(private = "file")
read_sequence :: proc(said: []string) -> (s: Sequence, ok: bool) {
	person :: proc(s: ^Sequence, id: string) -> (at: int, ok: bool) {
		name := strings.trim_space(id)
		if name == "" || strings.contains_any(name, "-<>:,;+\"@{}#") {
			return
		}
		for n, i in s.people {
			if n.id == name {
				return i, true
			}
		}
		append(&s.people, Node{name, name, .Square})
		return len(s.people) - 1, true
	}
	numbered := false
	number := 0
	open := make([dynamic]string)
	for line in said {
		if len(s.events) > MAX_EVENTS || len(s.people) > MAX_NODES {
			return
		}
		statement := strings.trim_space(strings.trim_right(line, ";"))
		// It ends a statement, and what follows is another.
		if strings.contains(statement, ";") {
			return
		}
		first, _, rest := strings.partition(statement, " ")
		rest = strings.trim_space(rest)
		switch first {
		case "participant", "actor":
			id, as, name := strings.partition(rest, " as ")
			known := len(s.people)
			at := person(&s, id) or_return
			// Named once it has spoken, it would stand elsewhere.
			if at < known && as != "" {
				return
			}
			if as != "" {
				s.people[at].label = label_of(name) or_return
			}
			if first == "actor" {
				s.people[at].shape = .Round
			}
			continue
		case "autonumber":
			if rest != "" {
				return
			}
			numbered = true
			continue
		case "activate", "deactivate":
			at := person(&s, rest) or_return
			append(&s.events, Event{kind = .Active if first == "activate" else .Idle, from = at})
			continue
		case "loop", "alt", "opt", "par", "critical", "break":
			text := label_of(statement) or_return
			append(&s.events, Event{kind = .Open, text = text, inner = len(open)})
			append(&open, first)
			s.frames = max(s.frames, len(open))
			continue
		case "else", "and", "option":
			of := "alt" if first == "else" else "par" if first == "and" else "critical"
			if len(open) == 0 || open[len(open) - 1] != of {
				return
			}
			text := label_of(statement) or_return
			append(&s.events, Event{kind = .Part, text = text, inner = len(open) - 1})
			continue
		case "end":
			if len(open) == 0 || rest != "" {
				return
			}
			pop(&open)
			append(&s.events, Event{kind = .Close, inner = len(open)})
			continue
		case "Note", "note":
			place, colon, text := strings.partition(rest, ":")
			if colon == "" {
				return
			}
			e := Event{kind = .Note, inner = len(open)}
			e.text = label_of(text) or_return
			switch {
			case strings.has_prefix(place, "left of "):
				e.beside = -1
				e.from = person(&s, place[len("left of "):]) or_return
			case strings.has_prefix(place, "right of "):
				e.beside = 1
				e.from = person(&s, place[len("right of "):]) or_return
			case strings.has_prefix(place, "over "):
				id, comma, other := strings.partition(place[len("over "):], ",")
				e.from = person(&s, id) or_return
				e.to = e.from
				if comma != "" {
					e.to = person(&s, other) or_return
				}
				e.from, e.to = min(e.from, e.to), max(e.from, e.to)
			case:
				return
			}
			append(&s.events, e)
			continue
		}
		ends, colon, text := strings.partition(statement, ":")
		dash := strings.index_byte(ends, '-')
		if colon == "" || dash < 0 {
			return
		}
		e := Event{kind = .Message, inner = len(open)}
		e.text = label_of(text) or_return
		e.from = person(&s, ends[:dash]) or_return
		r := Reader{ends[dash:]}
		take(&r, "-")
		e.dotted = take(&r, "-")
		switch {
		case take(&r, ">>"):
			e.head = "►"
		case take(&r, ">"):
		case take(&r, "x"):
			e.head = "x"
		case take(&r, ")"):
			e.head = ">"
		case:
			return
		}
		active, idle := take(&r, "+"), take(&r, "-")
		e.to = person(&s, r.text) or_return
		if numbered {
			number += 1
			e.text = strings.trim_space(fmt.tprintf("%d. %s", number, e.text))
		}
		append(&s.events, e)
		if active {
			append(&s.events, Event{kind = .Active, from = e.to})
		}
		if idle {
			append(&s.events, Event{kind = .Idle, from = e.from})
		}
	}
	return s, len(open) == 0 && len(s.people) > 0
}

// draw_sequence has a column for each who takes part, as far apart as what is
// said between them needs with its lines broken at a limit.
@(private = "file")
draw_sequence :: proc(s: ^Sequence, room, limit: int, p: ^Palette) -> (c: Canvas, ok: bool) {
	Said :: struct {
		words: []string,
		width: int,
	}
	names, said := make([]Said, len(s.people)), make([]Said, len(s.events))
	// How far the lines beside each have to be, to its left and its right.
	left, right := make([]int, len(s.people)), make([]int, len(s.people))
	tallest := 0
	for n, i in s.people {
		names[i].words, names[i].width = broken(n.label, min(limit, BOX_ROOM))
		tallest = max(tallest, len(names[i].words) + 2)
		left[i] = (names[i].width + 4) / 2 + 1
		right[i] = left[i]
	}
	rows := tallest + 1
	for e, i in s.events {
		if e.text != "" {
			said[i].words, said[i].width = broken(e.text, limit)
		}
		width := said[i].width
		#partial switch e.kind {
		case .Message:
			rows += len(said[i].words) + (2 if e.from == e.to else 1)
			if e.from == e.to {
				right[e.from] = max(right[e.from], width + 2, 5)
			}
		case .Note:
			rows += len(said[i].words) + 2
			switch {
			case e.beside < 0:
				left[e.from] = max(left[e.from], width + 6)
			case e.beside > 0:
				right[e.from] = max(right[e.from], width + 6)
			case e.from == e.to:
				left[e.from] = max(left[e.from], (width + 4) / 2 + 1)
				right[e.from] = max(right[e.from], (width + 4) / 2 + 1)
			}
		case .Open, .Part, .Close:
			rows += 1
			if len(said[i].words) > 1 {
				return
			}
		}
	}
	if rows > MAX_ROWS {
		return
	}

	margin := 2 * s.frames
	column := make([]int, len(s.people))
	for i in 0 ..< len(column) {
		column[i] = margin + left[i] - 1
		if i > 0 {
			boxes := (names[i - 1].width + 4) / 2 + (names[i].width + 4) / 2 + 2
			column[i] = column[i - 1] + max(left[i], right[i - 1], boxes)
		}
		for e, n in s.events {
			a, b := min(e.from, e.to), max(e.from, e.to)
			if b != i || a == b {
				continue
			}
			if e.kind == .Message {
				column[i] = max(column[i], column[a] + max(said[n].width + 3, 4))
			} else if e.kind == .Note && e.beside == 0 {
				column[i] = max(column[i], column[a] + said[n].width)
			}
		}
	}
	width := column[len(column) - 1] + right[len(right) - 1] + margin
	for e, i in s.events {
		if e.kind == .Open || e.kind == .Part {
			width = max(width, 4 * e.inner + said[i].width + 6)
		}
	}
	if width > room {
		return
	}

	c = canvas(width, rows, p)
	active := make([]int, len(s.people))
	y := tallest
	// lives goes on with every one's line, and the frames' edges.
	lives :: proc(c: ^Canvas, y, rows, frames: int, column, active: []int) {
		for row in y ..< y + rows {
			for x, i in column {
				join(c, x, row, {.Up, .Down}, .Thick if active[i] > 0 else .Plain)
			}
			for n in 0 ..< frames {
				join(c, 2 * n, row, {.Up, .Down})
				join(c, c.width - 1 - 2 * n, row, {.Up, .Down})
			}
		}
	}
	// spoken is words with a blank on either side.
	spoken :: proc(c: ^Canvas, x, y: int, text: string) {
		if text != "" {
			put(c, x - 1, y, " ", c.word)
			put(c, x, y, text, c.word)
			put(c, x + width_of(text), y, " ", c.word)
		}
	}
	for n, i in s.people {
		wide := names[i].width + 4
		high := len(names[i].words) + 2
		draw_box(&c, column[i] - wide / 2, tallest - high, wide, high, names[i].words, n.shape)
		join(&c, column[i], tallest - 1, {.Down})
	}
	for e, i in s.events {
		words := said[i].words
		switch e.kind {
		case .Active:
			active[e.from] += 1
		case .Idle:
			if active[e.from] == 0 {
				return
			}
			active[e.from] -= 1
		case .Open, .Part, .Close:
			lives(&c, y, 1, e.inner, column, active)
			first, last := 2 * e.inner, c.width - 1 - 2 * e.inner
			down, up := e.kind != .Close, e.kind != .Open
			sides := (Sides{.Down} if down else {}) + (Sides{.Up} if up else {})
			join(&c, first, y, sides + {.Right})
			join(&c, last, y, sides + {.Left})
			for x in first + 1 ..< last {
				join(&c, x, y, {.Left, .Right}, .Dotted if e.kind == .Part else .Plain)
			}
			if len(words) > 0 {
				spoken(&c, first + 3, y, words[0])
			}
			y += 1
		case .Note:
			lives(&c, y, len(words) + 2, e.inner, column, active)
			wide := said[i].width + 4
			x := column[e.from] + 2
			if e.beside < 0 {
				x = column[e.from] - 1 - wide
			} else if e.beside == 0 && e.from == e.to {
				x = column[e.from] - wide / 2
			} else if e.beside == 0 {
				x = column[e.from] - 2
				wide = column[e.to] - column[e.from] + 5
			}
			draw_box(&c, x, y, wide, len(words) + 2, words, .Square)
			y += len(words) + 2
		case .Message:
			stroke := Stroke.Dotted if e.dotted else .Plain
			if e.from == e.to {
				x := column[e.from]
				lives(&c, y, len(words) + 2, e.inner, column, active)
				for text, n in words {
					spoken(&c, x + 2, y + n, text)
				}
				y += len(words)
				join(&c, x, y, {.Right})
				join(&c, x, y + 1, {.Right} if e.head == "" else {})
				for at in x + 1 ..< x + 3 {
					join(&c, at, y, {.Left, .Right}, stroke)
					join(&c, at, y + 1, {.Left, .Right}, stroke)
				}
				join(&c, x + 3, y, {.Left, .Down})
				join(&c, x + 3, y + 1, {.Left, .Up})
				if e.head != "" {
					put(&c, x + 1, y + 1, "◄" if e.head == "►" else "<" if e.head == ">" else e.head, c.tip)
				}
				y += 2
				continue
			}
			lives(&c, y, len(words) + 1, e.inner, column, active)
			from, to := column[e.from], column[e.to]
			a, b := min(from, to), max(from, to)
			for text, n in words {
				spoken(&c, a + (b - a - width_of(text) + 1) / 2, y + n, text)
			}
			y += len(words)
			join(&c, from, y, {.Right if to > from else .Left})
			for x in a + 1 ..< b {
				join(&c, x, y, {.Left, .Right}, stroke)
			}
			if e.head == "" {
				join(&c, to, y, {.Left if to > from else .Right})
			} else if to > from {
				put(&c, to - 1, y, e.head, c.tip)
			} else {
				put(&c, to + 1, y, "◄" if e.head == "►" else "<" if e.head == ">" else e.head, c.tip)
			}
			y += 1
		}
	}
	lives(&c, y, 1, 0, column, active)
	return c, true
}
