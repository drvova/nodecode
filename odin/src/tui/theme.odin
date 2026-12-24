package tui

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
	Strong,
	Link,
	Code,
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
	Thumb,
	Keyword,
	Quoted,
	Number,
	Comment,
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
	.Background     = {NO, {28, 31, 38}, "", "background-canvas background", false},
	.Foreground     = {{235, 238, 244}, NO, "foreground", "", false},
	.Title          = {{242, 244, 248}, NO, "primary foreground", "", true},
	.Session_Title  = {{246, 192, 117}, NO, "accent1 user-input", "", false},
	.Chrome         = {{210, 214, 222}, NO, "secondary foreground", "", false},
	.Muted          = {{142, 150, 164}, NO, "tertiary secondary", "", false},
	.Success        = {{130, 214, 176}, NO, "success syntax-builtin accent4", "", false},
	.User           = {{132, 178, 255}, NO, "user-input accent2", "", false},
	.Tool           = {{228, 184, 96}, NO, "syntax-string accent1 info", "", false},
	.Thought        = {{96, 140, 228}, NO, "", "", false},
	.System         = {{178, 184, 196}, NO, "secondary foreground", "", false},
	.Danger         = {{255, 126, 126}, NO, "error", "", false},
	.Warning        = {{255, 206, 115}, NO, "info syntax-type accent1", "", false},
	.Strong         = {{246, 192, 117}, NO, "accent1", "", true},
	.Link           = {{110, 168, 255}, NO, "", "", false},
	.Code           = {{127, 176, 215}, NO, "", "", false},
	.User_Block     = {{235, 238, 244}, {61, 65, 74}, "foreground user-input", "background-input background-inset background-surface", false},
	.System_Block   = {{178, 184, 196}, {35, 39, 48}, "secondary foreground", "background-inset background-surface", false},
	.Error_Block    = {{255, 126, 126}, {76, 42, 41}, "error", "", false},
	.Selection      = {{242, 244, 248}, {58, 63, 76}, "foreground user-input", "background-selected background-hover", false},
	.Composer       = {{235, 238, 244}, {61, 65, 74}, "foreground user-input", "background-input background-inset background-surface", false},
	.Composer_Steer = {{235, 238, 244}, {69, 58, 46}, "foreground user-input", "background-selected background-input background-surface", false},
	.Dialog_Accent  = {{235, 238, 244}, NO, "user-input foreground", "", false},
	.Panel_Lift     = {NO, {78, 82, 91}, "", "", false},
	.Key_Chip       = {{242, 244, 248}, {87, 91, 100}, "primary foreground", "background-floating background-elevated background-active", false},
	.Toast          = {{210, 214, 222}, {45, 49, 58}, "secondary foreground", "", false},
	.Thumb          = {NO, {58, 63, 76}, "", "background-thumb background-selected background-hover", false},
	.Keyword        = {{246, 192, 117}, NO, "syntax-keyword accent2", "", false},
	.Quoted         = {{130, 214, 176}, NO, "syntax-string accent1", "", false},
	.Number         = {{228, 184, 96}, NO, "syntax-number accent3", "", false},
	.Comment        = {{142, 150, 164}, NO, "syntax-comment tertiary", "", false},
}

DEFAULT_THEME :: "Tungstene"

@(private)
BUNDLED_THEMES := #load("../../../resources/config/themes/default.json", string)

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

// theme_names is the bundled themes and then the person's own, each once.
theme_names :: proc(h: home.Home) -> []string {
	names := make([dynamic]string, context.temp_allocator)
	for text in ([]string{BUNDLED_THEMES, user_themes(h)}) {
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

// chosen_theme is the one /themes saved, else the configured one.
chosen_theme :: proc(h: home.Home) -> string {
	data, _ := os.read_entire_file(home.path(h, "theme-selection", context.temp_allocator), context.temp_allocator)
	if saved := strings.trim_space(string(data)); saved != "" {
		return saved
	}
	if name := wire.str(h.config, "general", "theme"); name != "" {
		return name
	}
	return DEFAULT_THEME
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
// its own after all where the two are not both dark or both light.
palette_named :: proc(h: home.Home, name: string, ground: Color) -> (p: Palette, ok: bool) {
	colors := make(map[string]Color, context.temp_allocator)
	transparent := false
	for text in ([]string{BUNDLED_THEMES, user_themes(h)}) {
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
	for tone in ([]Tone{.Muted, .Danger, .Comment, .Chrome, .Tool, .Thought, .Success, .Strong, .Link, .Code, .Keyword, .Quoted, .Number, .Session_Title}) {
		p[tone].fg = legible(p[tone].fg, text, canvas, panel, p[.Composer_Steer].bg)
	}
	return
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
	case env("WT_SESSION") != "" || env("TERM_PROGRAM") != "" && env("TERM_PROGRAM") != "Apple_Terminal" || has(env("COLORTERM"), "truecolor", "24bit", "direct"),
	     has(term, "truecolor", "24bit", "direct", "kitty", "ghostty", "wezterm", "alacritty", "foot", "konsole", "iterm"):
		return .Truecolor
	case has(term, "256color"):
		return .Ansi256
	case has(term, "color", "ansi", "xterm", "screen"):
		return .Ansi
	}
	return .Ansi256
}
