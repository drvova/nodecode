package tui

import "../home"
import "../profiles"
import "core:fmt"
import "core:strings"
import "core:time"

// The profiles, each a home of its own: gone on in, made, made the default and
// deleted from one list. A row without a value is the one that makes another.

@(private)
fill_profiles :: proc(app: ^App) {
	d := &app.dialog
	stood := strings.clone(d.items[d.at].value if d.at < len(d.items) else "", context.temp_allocator)
	clear_items(d)
	for p in profiles.all() {
		facts := make([dynamic]string, context.temp_allocator)
		for fact in ([]string{p.about, p.model, "shares the keys" if p.shares else ""}) {
			if fact != "" {
				append(&facts, fact)
			}
		}
		item := offer(d, p.name, p.name, strings.join(facts[:], " · ", context.temp_allocator), here = p.root == app.home.root)
		used := "never used" if p.used == {} else "in use" if p.served_by != 0 else ago(p.used)
		item.aside = fmt.aprintf("%s%s", "starts by default · " if p.active else "", used)
	}
	offer(d, "", ADD_PROFILE, "a home of its own: its settings, sessions and cells")
	if stood != "" {
		for item, i in d.items {
			if item.value == stood {
				d.at = i
			}
		}
	}
}

@(private)
ADD_PROFILE :: "+ New profile"

// The kinds of a new one, by the value of the row that stands for it.
@(private)
NEW_PROFILES := [profiles.Kind][2]string {
	.Like  = {"Like this one", "its settings, copied; your memories and keys are shared"},
	.Blank = {"Empty", "nothing of this one; it asks you to sign in"},
	.Fork  = {"A full copy", "with memories, keys, definitions and cells; nothing is shared"},
}

@(private)
open_new_profile :: proc(app: ^App, sought: string) {
	// It is the dialog's own.
	name := strings.clone(sought, context.temp_allocator)
	close_dialog(app)
	d := &app.dialog
	d.kind = .New_Profile
	for words, kind in NEW_PROFILES {
		offer(d, fmt.tprint(int(kind)), words[0], words[1])
	}
	set_text(&d.look, name)
}

@(private)
make_profile :: proc(app: ^App) {
	d := &app.dialog
	name := strings.clone(strings.trim_space(said(&d.look)), context.temp_allocator)
	if name == "" {
		return
	}
	if _, problem := profiles.create(app.home.root, name, "", "", profiles.Kind(d.at)); problem != "" {
		notice(app, problem, bad = true)
		return
	}
	open_dialog(app, .Profiles)
	for item, i in app.dialog.items {
		if item.value == name {
			app.dialog.at = i
		}
	}
	notice(app, fmt.tprintf("%s is there; Enter goes on in it", name))
}

@(private)
stood_profile :: proc(d: ^Dialog) -> string {
	if shown := fitting(d); d.kind == .Profiles && d.at < len(shown) {
		return d.items[shown[d.at]].value
	}
	return ""
}

@(private)
default_profile :: proc(app: ^App) {
	d := &app.dialog
	name := stood_profile(d)
	if name == "" {
		return
	}
	said, problem := profiles.use(name)
	notice(app, said if problem == "" else problem, bad = problem != "")
	d.at = fitting(d)[d.at]
	empty(&d.look)
	fill_profiles(app)
}

// drop_profile deletes the profile stood on, at the second press. One that
// cannot be is said to be so at the first.
@(private)
drop_profile :: proc(app: ^App) {
	d := &app.dialog
	name := stood_profile(d)
	if name == "" {
		return
	}
	if d.detail != name {
		if _, problem := profiles.deletable(app.home.root, name); problem != "" {
			notice(app, problem, bad = true)
			return
		}
		keep(&d.detail, name)
		return
	}
	said, problem := profiles.remove(app.home.root, name)
	notice(app, said if problem == "" else problem, bad = problem != "")
	keep(&d.detail, "")
	empty(&d.look)
	fill_profiles(app)
}

@(private)
told_of_profiles :: proc(app: ^App, width: int, roomy: bool) -> []Line {
	d, p := &app.dialog, &app.palette
	name := stood_profile(d)
	if name == "" || d.detail != name {
		return nil
	}
	lines := make([dynamic]Line, context.temp_allocator)
	append(&lines, ..wrap(one(fmt.tprintf("Press Ctrl+X again to delete %s: its settings, its sessions and all else in %s", name, short_path(home.root_of(name, context.temp_allocator))), {fg = p[.Danger].fg}), width))
	if roomy {
		append(&lines, Line{})
	}
	return lines[:]
}

// ago is how long since a time, in one unit.
@(private)
ago :: proc(at: time.Time) -> string {
	minutes := int(time.duration_minutes(time.since(at)))
	switch {
	case minutes < 1:
		return "just now"
	case minutes < 60:
		return fmt.tprintf("%dm ago", minutes)
	case minutes < 24 * 60:
		return fmt.tprintf("%dh ago", minutes / 60)
	}
	return fmt.tprintf("%dd ago", minutes / 60 / 24)
}
