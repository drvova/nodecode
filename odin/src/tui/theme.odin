package tui

import "../client"
import "../home"
import "../wire"
import "core:fmt"
import "core:math"
import "core:os"
import "core:strconv"
import "core:strings"

// Tone is what a colour is for. A theme says what each looks like.
Tone :: enum {
	Background,
	Foreground,
	Title,
	Session_Title,
	Chrome,
	Muted,
	Success,
	User,
	Tool,
	Thought,
	System,
	Danger,
	Warning,
	Warn,
	Link,
	User_Block,
	System_Block,
	Error_Block,
	Selection,
	Composer,
	Composer_Steer,
	Dialog_Accent,
	Panel_Lift,
	Key_Chip,
	Toast,
	Track,
	Thumb,
	Keyword,
	Quoted,
	Type,
	Function,
	Number,
	Comment,
	Punctuation,
	Added,
	Removed,
	// What a file's changes stand on, and in them what came, what went and the
	// words that differ.
	Card,
	Card_Added,
	Card_Removed,
	Word_Added,
	Word_Removed,
	// An answer's, solved from the accent: see answer_tones.
	Inline_Strong,
	Chip,
	List_Mark,
	Heading,
	Heading_Band,
	Title_Band,
	Subheading,
	Inline_Code,
	Code_Path,
	Code_Quiet,
	Bar,
	Rule,
	Slab,
	// What a chosen tab stands on.
	Tab,
	// A sheet's own, its rail of pages, what is stood on in it, its chips, and
	// what goes back.
	Sheet,
	Sheet_Rail,
	Sheet_Focus,
	Sheet_Chip,
	Sheet_Restart,
	Sheet_Undone,
	Sheet_Ask,
	// The ground words are read on, where the background is the terminal's too.
	Canvas,
	// What stands out, a frame's rule, and the band over the prompt.
	Accent,
	Border,
	Band,
}

Palette :: [Tone]Style

@(private)
Tone_Source :: struct {
	fg, bg:           [3]int,
	// The theme's keys for each, the first that it has.
	fg_keys, bg_keys: string,
	bold:             bool,
}

NO :: [3]int{-1, -1, -1}

// The Lisp shell's palette and the keys it reads, for the tones this one has.
@(private)
TONES := [Tone]Tone_Source{
	.Background     = {NO, {28, 31, 38}, "", "background-void background", false},
	.Foreground     = {{235, 238, 244}, NO, "foreground", "", false},
	.Title          = {{242, 244, 248}, NO, "primary foreground", "", true},
	.Session_Title  = {{246, 192, 117}, NO, "accent1 syntax-keyword foreground", "", false},
	.Chrome         = {{210, 214, 222}, NO, "secondary foreground", "", false},
	.Muted          = {{142, 150, 164}, NO, "tertiary secondary", "", false},
	.Success        = {{130, 214, 176}, NO, "success syntax-builtin accent4", "", false},
	.User           = {{132, 178, 255}, NO, "user-input accent2", "", false},
	.Tool           = {{228, 184, 96}, NO, "syntax-string accent1 info", "", false},
	.Thought        = {{96, 140, 228}, NO, "", "", false},
	.System         = {{178, 184, 196}, NO, "secondary foreground", "", false},
	.Danger         = {{255, 126, 126}, NO, "error", "", false},
	.Warning        = {{255, 206, 115}, NO, "info syntax-type accent1", "", false},
	.Warn           = {{253, 186, 116}, NO, "info accent1", "", false},
	.Link           = {{110, 168, 255}, NO, "link", "", false},
	.User_Block     = {{235, 238, 244}, {61, 65, 74}, "foreground user-input", "background-input background-inset background-surface", false},
	.System_Block   = {{178, 184, 196}, {35, 39, 48}, "secondary foreground", "background-inset background-surface", false},
	.Error_Block    = {{255, 126, 126}, {76, 42, 41}, "error", "", false},
	.Selection      = {{242, 244, 248}, {58, 63, 76}, "foreground user-input", "background-selected background-hover", false},
	.Composer       = {{235, 238, 244}, {61, 65, 74}, "foreground user-input", "background-input background-inset background-surface", false},
	.Composer_Steer = {{235, 238, 244}, {69, 58, 46}, "user-input foreground", "background-selected background-input background-surface", false},
	.Dialog_Accent  = {{235, 238, 244}, NO, "user-input foreground", "", false},
	.Panel_Lift     = {NO, {78, 82, 91}, "", "", false},
	.Key_Chip       = {{242, 244, 248}, {87, 91, 100}, "primary foreground", "background-floating background-elevated background-active", false},
	.Toast          = {{210, 214, 222}, {45, 49, 58}, "secondary foreground", "", false},
	.Track          = {NO, {35, 39, 48}, "", "background-surface background-track", false},
	.Thumb          = {{142, 150, 164}, {58, 63, 76}, "tertiary secondary", "background-thumb background-selected background-hover", false},
	.Keyword        = {{71, 208, 177}, NO, "syntax-keyword", "", true},
	.Quoted         = {{110, 168, 255}, NO, "syntax-string", "", false},
	.Type           = {{90, 175, 255}, NO, "syntax-type", "", false},
	.Function       = {{232, 236, 244}, NO, "syntax-function", "", false},
	.Number         = {{255, 198, 93}, NO, "syntax-number", "", false},
	.Comment        = {{134, 145, 160}, NO, "syntax-comment", "", false},
	.Punctuation    = {{112, 123, 139}, NO, "syntax-punctuation", "", false},
	.Added          = {{130, 214, 176}, NO, "success syntax-builtin accent4", "", false},
	.Removed        = {{255, 126, 126}, NO, "error", "", false},
	.Card           = {NO, NO, "", "", false},
	.Card_Added     = {NO, NO, "", "", false},
	.Card_Removed   = {NO, NO, "", "", false},
	.Word_Added     = {NO, NO, "", "", false},
	.Word_Removed   = {NO, NO, "", "", false},
	.Inline_Strong  = {{253, 179, 118}, NO, "accent1 primary", "", true},
	.Chip           = {NO, NO, "", "", false},
	.List_Mark      = {NO, NO, "", "", false},
	.Heading        = {NO, NO, "", "", true},
	.Heading_Band   = {NO, NO, "", "", false},
	.Title_Band     = {NO, NO, "", "", false},
	.Subheading     = {NO, NO, "", "", true},
	.Inline_Code    = {NO, NO, "", "", false},
	.Code_Path      = {NO, NO, "", "", false},
	.Code_Quiet     = {NO, NO, "", "", false},
	.Bar            = {NO, NO, "", "", false},
	.Rule           = {NO, NO, "", "", false},
	.Slab           = {NO, NO, "", "", false},
	.Tab            = {{28, 31, 38}, {246, 192, 117}, "background-canvas background", "user-input accent2", false},
	.Sheet          = {{235, 238, 244}, {35, 39, 48}, "foreground", "background-surface background-inset background-input", false},
	.Sheet_Rail     = {{210, 214, 222}, {30, 33, 41}, "secondary foreground", "background-subtle background-chrome background-surface", false},
	.Sheet_Focus    = {{235, 238, 244}, {49, 54, 65}, "foreground", "background-active background-hover background-selected", false},
	.Sheet_Chip     = {{210, 214, 222}, {58, 63, 76}, "secondary foreground", "background-elevated background-badge background-active", false},
	.Sheet_Restart  = {{255, 206, 115}, NO, "info syntax-type accent1", "", false},
	.Sheet_Undone   = {{142, 150, 164}, NO, "dim tertiary secondary", "", false},
	.Sheet_Ask      = {{235, 238, 244}, {69, 58, 46}, "foreground", "background-selected background-active", false},
	.Canvas         = {NO, NO, "", "", false},
	.Accent         = {{0, 180, 255}, NO, "accent user-input accent2", "", false},
	.Border         = {{42, 48, 56}, NO, "border", "", false},
	.Band           = {{235, 238, 244}, {15, 18, 22}, "foreground", "status-line background-inset background-surface", false},
}

// The default one, and that of a light terminal.
DEFAULT_THEME :: "Titanium"
@(private)
LIGHT_THEME :: "Light"

// How the config says it: see gateway.own_sections.
@(private)
BLUE_ORANGE :: "blue_orange"

@(private)
THEMES := #load("themes.json", string)
@(private)
SHARED_THEMES := #load("../../../resources/config/themes/default.json", string)

@(private)
rgb :: proc(c: [3]int) -> Color {
	return {} if c == NO else {u8(c.r), u8(c.g), u8(c.b), true}
}

blend :: proc(over, under: Color, percent: int) -> Color {
	if !over.set {
		return under
	}
	if !under.set {
		return over
	}
	mix :: proc(a, b: u8, percent: int) -> u8 {
		return u8((int(a) * percent + int(b) * (100 - percent) + 50) / 100)
	}
	return {mix(over.r, under.r, percent), mix(over.g, under.g, percent), mix(over.b, under.b, percent), true}
}

// luminance is WCAG's, from 0 for black to 1 for white.
luminance :: proc(c: Color) -> f64 {
	linear :: proc(channel: u8) -> f64 {
		v := f64(channel) / 255
		return v / 12.92 if v <= 0.03928 else math.pow((v + 0.055) / 1.055, 2.4)
	}
	return 0.2126 * linear(c.r) + 0.7152 * linear(c.g) + 0.0722 * linear(c.b)
}

contrast :: proc(a, b: Color) -> f64 {
	la, lb := luminance(a), luminance(b)
	return (max(la, lb) + 0.05) / (min(la, lb) + 0.05)
}

// READABLE is the contrast WCAG asks of text.
READABLE :: 4.5

// legible lifts a colour toward another by as little as makes it readable on
// every one of the grounds.
legible :: proc(c: Color, toward: Color, grounds: ..Color) -> Color {
	next: for percent in 0 ..= 100 {
		lifted := blend(toward, c, percent)
		for ground in grounds {
			if ground.set && contrast(lifted, ground) < READABLE {
				continue next
			}
		}
		return lifted
	}
	return toward
}

@(private)
themes_of :: proc(text: string) -> []wire.Value {
	document, _ := wire.parse(text, true, context.temp_allocator)
	return wire.array(document, "themes")
}

@(private)
user_themes :: proc(h: home.Home) -> string {
	data, _ := os.read_entire_file(home.path(h, "themes.json", context.temp_allocator), context.temp_allocator)
	return string(data)
}

// theme_names is the themes that come along and then the person's own, each once.
theme_names :: proc(h: home.Home) -> []string {
	names := make([dynamic]string, context.temp_allocator)
	for text in ([]string{THEMES, SHARED_THEMES, user_themes(h)}) {
		next: for theme in themes_of(text) {
			name := wire.str(theme, "name")
			for known in names {
				if known == name {
					continue next
				}
			}
			if name != "" {
				append(&names, name)
			}
		}
	}
	return names[:]
}

// chosen_theme is the one /themes saved, else the configured one, else what
// suits the terminal's background, where it said one.
chosen_theme :: proc(h: home.Home, ground: Color) -> string {
	data, _ := os.read_entire_file(home.path(h, "theme-selection", context.temp_allocator), context.temp_allocator)
	if saved := strings.trim_space(string(data)); saved != "" {
		return saved
	}
	if name := wire.str(h.config, "general", "theme"); name != "" {
		return name
	}
	return LIGHT_THEME if ground.set && luminance(ground) >= 0.2 else DEFAULT_THEME
}

save_theme :: proc(h: home.Home, name: string) -> (problem: string) {
	file := home.path(h, "theme-selection", context.temp_allocator)
	if err := os.write_entire_file(file, transmute([]byte)name); err != nil {
		return fmt.tprintf("%s cannot be written: %v", file, err)
	}
	return ""
}

// palette_named is the palette of a theme: what the person's own file says of
// it over what the bundled one does. `ground` is the terminal's background,
// where it said one. A theme that leaves the background to the terminal paints
// its own after all where the two are not both dark or both light. blue_orange
// has what was added and removed in those, not in the theme's colours.
palette_named :: proc(h: home.Home, name: string, ground: Color, blue_orange := false) -> (p: Palette, ok: bool) {
	colors := make(map[string]Color, context.temp_allocator)
	transparent := false
	for text in ([]string{THEMES, SHARED_THEMES, user_themes(h)}) {
		for theme in themes_of(text) {
			if wire.str(theme, "name") != name {
				continue
			}
			ok = true
			if said, found := wire.at(theme, "transparent-background").(bool); found {
				transparent = said
			}
			for key, value in wire.object(theme, "colors") {
				if color := parse_color(value); color.set {
					colors[key] = color
				}
			}
		}
	}
	first :: proc(colors: map[string]Color, keys: string, otherwise: [3]int) -> Color {
		keys := keys
		for key in strings.split_iterator(&keys, " ") {
			if color, found := colors[key]; found {
				return color
			}
		}
		return rgb(otherwise)
	}
	for source, tone in TONES {
		p[tone] = {fg = first(colors, source.fg_keys, source.fg), bg = first(colors, source.bg_keys, source.bg), bold = source.bold}
	}

	// The hue across from the tools'.
	warm := p[.Tool].fg
	sum := int(min(warm.r, warm.g, warm.b)) + int(max(warm.r, warm.g, warm.b))
	p[.Thought].fg = {u8(sum - int(warm.r)), u8(sum - int(warm.g)), u8(sum - int(warm.b)), true}
	text, panel := p[.Foreground].fg, p[.Composer].bg
	p[.Toast].bg = blend(text, panel, 5)
	p[.Panel_Lift].bg = blend(text, panel, 10)
	p[.Error_Block].bg = blend(p[.Danger].fg, first(colors, "background-surface background-void", {24, 27, 34}), 18)
	p[.Error_Block].fg = legible(p[.Error_Block].fg, text, p[.Error_Block].bg)

	canvas := p[.Background].bg
	if transparent && (!ground.set || (luminance(ground) < 0.2) == (luminance(canvas) < 0.2)) {
		p[.Background].bg = {}
		if ground.set {
			canvas = ground
		}
	}
	for tone in ([]Tone{.Muted, .Danger, .Comment, .Chrome, .Tool, .Thought, .Success, .Warn, .Keyword, .Quoted, .Number, .Session_Title, .Accent}) {
		p[tone].fg = legible(p[tone].fg, text, canvas, panel, p[.Composer_Steer].bg, p[.Sheet].bg, p[.Sheet_Rail].bg, p[.Sheet_Focus].bg)
	}
	p[.Canvas].bg = canvas
	p[.Card] = {fg = text, bg = blend(text, canvas, 7)}
	came, went := p[.Success].fg, p[.Danger].fg
	if blue_orange {
		came, went = {70, 150, 255, true}, {240, 140, 40, true}
	}
	p[.Card_Added] = {fg = text, bg = blend(came, canvas, 17)}
	p[.Card_Removed] = {fg = text, bg = blend(went, canvas, 17)}
	p[.Word_Added] = {fg = text, bg = blend(came, canvas, 38)}
	p[.Word_Removed] = {fg = text, bg = blend(went, canvas, 38)}
	if blue_orange {
		p[.Added].fg = legible(came, text, canvas, panel, p[.Toast].bg, p[.Sheet].bg, p[.Sheet_Rail].bg, p[.Sheet_Focus].bg, p[.Card].bg, p[.Card_Added].bg)
		p[.Removed].fg = legible(went, text, canvas, panel, p[.Toast].bg, p[.Sheet].bg, p[.Sheet_Rail].bg, p[.Sheet_Focus].bg, p[.Card].bg, p[.Card_Removed].bg)
	}
	answer_tones(&p, canvas)
	// A theme may name them.
	for named in ([?]struct{tone: Tone, key: string}{{.Inline_Strong, "answer-strong"}, {.Heading, "answer-heading"}, {.Subheading, "answer-heading"}, {.Inline_Code, "answer-code"}, {.Code_Path, "answer-code"}, {.List_Mark, "answer-mark"}}) {
		if color, found := colors[named.key]; found {
			p[named.tone].fg = legible(color, text, canvas)
		}
	}
	return
}

// hsl_rgb: the hue is in degrees, the others from 0 to 1.
@(private)
hsl_rgb :: proc(hue, saturation, lightness: f64) -> Color {
	channel :: proc(hue, saturation, lightness, n: f64) -> u8 {
		k := math.mod(n + hue / 30, 12)
		return u8(clamp(math.floor(0.5 + 255 * (lightness - saturation * min(lightness, 1 - lightness) * max(-1, min(k - 3, 9 - k, 1)))), 0, 255))
	}
	return {channel(hue, saturation, lightness, 0), channel(hue, saturation, lightness, 8), channel(hue, saturation, lightness, 4), true}
}

@(private)
hue_of :: proc(c: Color) -> f64 {
	r, g, b := f64(c.r), f64(c.g), f64(c.b)
	most := max(r, g, b)
	d := most - min(r, g, b)
	if d == 0 {
		return 0
	}
	hue := 60 * (g - b) / d if most == r else 120 + 60 * (b - r) / d if most == g else 240 + 60 * (r - g) / d
	return math.mod(hue + 360, 360)
}

// standing is a hue at the lightness where it stands `target`:1 off the canvas,
// on the side away from it. One that cannot stand so far goes to the end.
@(private)
standing :: proc(hue, saturation, target: f64, canvas: Color) -> Color {
	lighter := luminance(canvas) < 0.2
	low, high := 0.0, 1.0
	for _ in 0 ..< 40 {
		middle := (low + high) / 2
		c := hsl_rgb(hue, saturation, middle)
		// On the other side of the canvas none is far enough, however far it is.
		far := lighter == (luminance(c) > luminance(canvas)) && contrast(c, canvas) >= target
		if lighter == far {
			high = middle
		} else {
			low = middle
		}
	}
	return hsl_rgb(hue, saturation, high if lighter else low)
}

// answer_tones solves the colours an answer adds, so that a light theme's stand
// as far off its paper as a dark one's off the dark. What an answer finds, its
// strong words and its lists' marks, is in the accent's hue. How it is laid out,
// headings and code and bars and rules, is in the hue across from it.
@(private)
answer_tones :: proc(p: ^Palette, canvas: Color) {
	accent := p[.Inline_Strong].fg
	warm := hue_of(accent)
	cool := math.mod(warm + 180, 360)
	p[.Inline_Strong].fg = standing(warm, 0.97, 10.5, canvas)
	p[.Chip].bg = standing(warm, 0.5, 1.55, canvas)
	p[.List_Mark].fg = standing(warm, 0.62, 5.6, canvas)
	p[.Heading].fg = standing(cool, 0.75, 13, canvas)
	p[.Heading_Band].bg = standing(cool, 0.45, 1.5, canvas)
	p[.Title_Band].bg = standing(cool, 0.5, 1.9, canvas)
	p[.Subheading].fg = standing(cool, 0.626, 10, canvas)
	p[.Code_Path].fg = p[.Subheading].fg
	p[.Inline_Code].fg = standing(cool, 0.52, 8, canvas)
	p[.Bar].fg = standing(cool, 0.4, 6, canvas)
	p[.Code_Quiet].fg = standing(cool, 0.3, 4.7, canvas)
	p[.Rule].fg = standing(cool, 0.24, 2.7, canvas)
	p[.Slab].bg = standing(cool, 0.16, 1.14, canvas)
	if contrast(p[.Link].fg, canvas) < READABLE {
		p[.Link].fg = standing(hue_of(p[.Link].fg), 0.7, 4.6, canvas)
	}
}

@(private)
parse_color :: proc(value: wire.Value) -> Color {
	if text, is_text := value.(string); is_text && len(text) == 7 && text[0] == '#' {
		number, ok := strconv.parse_uint(text[1:], 16)
		return {u8(number >> 16), u8(number >> 8), u8(number), ok}
	}
	parts := wire.array(value)
	if len(parts) != 3 {
		return {}
	}
	c: [3]int
	for part, i in parts {
		c[i] = clamp(wire.integer(part), 0, 255)
	}
	return rgb(c)
}

// detect_profile is what the environment says the terminal can show.
detect_profile :: proc(env := proc(name: string) -> string {return os.get_env(name, context.temp_allocator)}) -> Profile {
	has :: proc(text: string, words: ..string) -> bool {
		lower := strings.to_lower(text, context.temp_allocator)
		for word in words {
			if strings.contains(lower, word) {
				return true
			}
		}
		return false
	}
	term := env("TERM")
	switch {
	case env("NO_COLOR") != "":
		return .None
	case env("WT_SESSION") != "" || env("TERM_PROGRAM") != "" || has(env("COLORTERM"), "truecolor", "24bit", "direct"),
	     has(term, "truecolor", "24bit", "direct", "kitty", "ghostty", "wezterm", "alacritty", "foot", "konsole"):
		return .Truecolor
	case has(term, "256color"):
		return .Ansi256
	case has(term, "color", "ansi", "xterm", "screen"):
		return .Ansi
	}
	return .Ansi256
}

// draw_sample is a small conversation beside the themes, in the one stood on,
// which is the screen's own by then.
@(private)
draw_sample :: proc(app: ^App, left, y, width, height: int) {
	t := Transcript{palette = app.palette, look = app.look}
	defer {
		for row in t.rows {
			discard(row)
		}
		delete(t.rows)
	}
	told := [?]client.Event {
		{kind = .Asked, text = "Read == as one token"},
		{kind = .Call, call = "1", name = "eval", text = `{"run":"// Look at the lexer"}`},
		{kind = .Result, call = "1"},
		{kind = .Call, call = "2", name = "eval", text = `{"run":"// Run the tests"}`},
		{kind = .Result, call = "2", text = "ERROR: 1 of 12 failed", failed = true},
		{kind = .Call, call = "3", name = "eval", text = `{"run":""}`},
		{kind = .Result, call = "3", steps = `[{"kind":"edited","what":"src/lexer.odin","added":1,"removed":1,"diff":"@@ -7 +7 @@\n-\treturn .Assign\n+\treturn .Equal\n"}]`},
		{kind = .Answer, text = "`next` now looks **one sign ahead**:\n\n```odin\nif l.at < 2 { // too short\n\treturn \"none\"\n}\n```"},
	}
	for event in told {
		take(&t, event)
	}
	t.rows[1].unfolded = true
	fill(&app.screen, left, y, width, height, app.palette[.Canvas].bg)
	placed, _ := lay_out(&t, width - 4, false)
	for part in placed {
		for text_line, i in part.lines {
			if at := y + 1 + part.y + i; at < y + height {
				draw_line(app, text_line, left + 2, at, width - 4)
			}
		}
	}
}
