package home

import "../proc_run"
import "../sys"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:time"

// A profile is a home of its own: ~/.nodecode is the one named default, and
// ~/.nodecode/profiles/NAME any other. The builds share them.

DEFAULT_PROFILE :: "default"

// is_profile says whether a folder, a command and a unit may all have the name.
is_profile :: proc(name: string) -> bool {
	if len(name) == 0 || len(name) > 64 || name[0] == '_' || name[0] == '-' {
		return false
	}
	for c in name {
		switch c {
		case 'a' ..= 'z', '0' ..= '9', '_', '-':
		case:
			return false
		}
	}
	return true
}

// base is the default home, under which the others are.
base :: proc(allocator := context.allocator) -> (folder, problem: string) {
	user := sys.own_home()
	if user == "" {
		return "", "HOME is not set"
	}
	return fmt.aprintf("%s/.nodecode", strings.trim_right(user, "/"), allocator = allocator), ""
}

root_of :: proc(name: string, allocator := context.allocator) -> string {
	folder, _ := base(context.temp_allocator)
	if name == DEFAULT_PROFILE {
		return strings.clone(folder, allocator)
	}
	return fmt.aprintf("%s/profiles/%s", folder, name, allocator = allocator)
}

// active is the profile a launch that names none runs. A file that names one
// that is gone, or none, is the default's.
active :: proc() -> string {
	data, err := os.read_entire_file(active_file(), context.temp_allocator)
	name := strings.trim_space(string(data))
	if err != nil || !is_profile(name) || !os.is_directory(root_of(name, context.temp_allocator)) {
		return DEFAULT_PROFILE
	}
	return strings.clone(name)
}

active_file :: proc() -> string {
	folder, _ := base(context.temp_allocator)
	return fmt.tprintf("%s/active-profile", folder)
}

// name_of is the profile whose home a folder is, empty when it is none's.
name_of :: proc(root: string) -> string {
	folder, _ := base(context.temp_allocator)
	if root == folder {
		return DEFAULT_PROFILE
	}
	name := strings.trim_prefix(root, fmt.tprintf("%s/profiles/", folder))
	return name if name != root && is_profile(name) else ""
}

// locate finds the home of a launch: the profile it names, else NODECODE_HOME,
// else the active profile. A process does this once, as it starts: the active
// profile may be another before it ends.
locate :: proc(profile: string) -> (root, problem: string) {
	folder: string
	if folder, problem = base(); problem != "" {
		return
	}
	if profile != "" {
		if !is_profile(profile) {
			return "", fmt.aprintf("%s is not a profile name", profile)
		}
		root = root_of(profile)
		if profile != DEFAULT_PROFILE && !os.is_directory(root) {
			return "", fmt.aprintf("no profile named %s in %s/profiles", profile, folder)
		}
		return
	}
	if said := os.get_env("NODECODE_HOME", context.temp_allocator); said != "" {
		return absolute(said), ""
	}
	return root_of(active()), ""
}

// absolute is a path from the root on, whether anything is there or not.
absolute :: proc(path: string, allocator := context.allocator) -> string {
	whole := path
	if !sys.is_absolute(path) {
		here, _ := sys.working_folder()
		whole = fmt.tprintf("%s/%s", here, path)
	}
	whole, _ = os.clean_path(whole, context.temp_allocator)
	return strings.clone(sys.slashes(whole), allocator)
}

// resolved is where a path leads once every link in it is followed.
resolved :: proc(path: string) -> string {
	whole, there := sys.real_path(path)
	return whole if there else path
}

// link has a path lead to what is at another, which both then share.
link :: proc(at, to: string) -> (problem: string) {
	err := os.symlink(resolved(at), to)
	if err != nil && ODIN_OS == .Windows {
		// An account there may make no link unless it was given the right to.
		return copy_tree(resolved(at), to)
	}
	if err != nil {
		return fmt.aprintf("%s cannot be linked to %s: %v", to, at, err)
	}
	return ""
}

copy_tree :: proc(at, to: string) -> (problem: string) {
	r := proc_run.run({argv = {"cp", "-a", "--", at, to}, timeout = 10 * time.Minute}, context.temp_allocator)
	if r.ending != .Exited || r.exit_code != 0 {
		return fmt.aprintf("cp failed: %s", strings.trim_space(r.output) if r.ending == .Exited else fmt.tprint(r.ending))
	}
	return ""
}
