package cyber_security

import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "nodecode:wire"

// What is installed in a site's folder, as its own files have it. Each reader
// answers every version it finds; none and a problem is "not known", none and no
// problem is "not there".

is_gone :: proc(path: string) -> bool {
	_, err := os.stat(path, context.allocator)
	return err == .Not_Exist
}

contents :: proc(path: string) -> (text: string, there: bool, problem: string) {
	data, err := os.read_entire_file(path, context.allocator)
	if err == .Not_Exist {
		return
	}
	if err != nil {
		return "", true, fmt.tprintf("%s cannot be read: %v", path, err)
	}
	return string(data), true, ""
}

parsed :: proc(path: string) -> (value: wire.Value, there: bool, problem: string) {
	text: string
	if text, there, problem = contents(path); !there || problem != "" {
		return
	}
	ok: bool
	if value, ok = wire.parse(text); !ok || !wire.is_object(value) {
		problem = fmt.tprintf("%s is not JSON as it should be", path)
	}
	return
}

// is_package_name keeps a name of the feed's from leading out of the folder.
is_package_name :: proc(name: string, scoped: bool) -> bool {
	rest, parts := name, 0
	for name_part in strings.split_iterator(&rest, "/") {
		each := name_part
		if parts == 0 && scoped && strings.has_prefix(name, "@") && strings.contains(name, "/") {
			each = each[1:]
		}
		if each == "" || each[0] == '.' || !made_of(each, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._~-") {
			return false
		}
		parts += 1
	}
	return parts == 1 && name[0] != '@' && !strings.has_suffix(name, "/") || parts == 2 && scoped && name[0] == '@'
}

// npm_versions reads every copy of a package in package-lock.json, those under
// other packages too, else what node_modules has at its top and in pnpm's store.
npm_versions :: proc(dir, name: string) -> (versions: []string, problem: string) {
	found := make([dynamic]string)
	lock, locked, lock_problem := parsed(fmt.tprintf("%s/package-lock.json", dir))
	packages := wire.object(lock, "packages")
	place := fmt.tprintf("node_modules/%s", name)
	for key, entry in packages {
		if key == place || strings.has_suffix(key, place) && key[len(key) - len(place) - 1] == '/' {
			if version := wire.str(entry, "version"); version != "" {
				append(&found, version)
			}
		}
	}
	if len(found) > 0 {
		return found[:], ""
	}
	installed, there, why := parsed(fmt.tprintf("%s/node_modules/%s/package.json", dir, name))
	if why != "" {
		return nil, why
	}
	if there {
		append(&found, wire.str(installed, "version"))
	}
	in_store := strings.concatenate({strings.join(strings.split(name, "/"), "+"), "@"})
	stored, _ := os.read_all_directory_by_path(fmt.tprintf("%s/node_modules/.pnpm", dir), context.allocator)
	for entry in stored {
		if strings.has_prefix(entry.name, in_store) {
			version := entry.name[len(in_store):]
			if end := strings.index_any(version, "_("); end >= 0 {
				version = version[:end]
			}
			append(&found, version)
		}
	}
	if len(found) > 0 {
		return found[:], ""
	}
	switch {
	case lock_problem != "":
		return nil, lock_problem
	case packages != nil || os.is_directory(fmt.tprintf("%s/node_modules", dir)):
		return nil, ""
	case locked:
		return nil, "package-lock.json is of the form before npm 7, and there is no node_modules to read instead"
	case os.exists(fmt.tprintf("%s/package.json", dir)):
		return nil, "there is a package.json, but neither package-lock.json nor node_modules to read versions from"
	}
	return nil, ""
}

composer_versions :: proc(dir: string, names: []string) -> (versions: []string, problem: string) {
	found := make([dynamic]string)
	lock, there, why := parsed(fmt.tprintf("%s/composer.lock", dir))
	if why != "" {
		return nil, why
	}
	if !there && os.exists(fmt.tprintf("%s/composer.json", dir)) {
		return nil, "there is a composer.json, but no composer.lock to read versions from"
	}
	for list in ([]string{"packages", "packages-dev"}) {
		for each in wire.array(lock, list) {
			if slice.contains(names, wire.str(each, "name")) {
				append(&found, strings.trim_left(wire.str(each, "version"), "vV"))
			}
		}
	}
	return found[:], ""
}

// plugin_versions reads the header of each plugin that is there, as WordPress does:
// in the file of its folder that names it, and in that one's first 8 KB.
plugin_versions :: proc(dir: string, slugs: []string) -> (versions: []string, problem: string) {
	found := make([dynamic]string)
	search: for slug in slugs {
		folder := fmt.tprintf("%s/wp-content/plugins/%s", dir, slug)
		entries, err := os.read_all_directory_by_path(folder, context.allocator)
		if err == .Not_Exist {
			continue
		}
		for entry in entries {
			if !strings.has_suffix(strings.to_lower(entry.name), ".php") {
				continue
			}
			text, _, _ := contents(fmt.tprintf("%s/%s", folder, entry.name))
			text = text[:min(len(text), 8192)]
			if version := header(text, "Version"); version != "" && header(text, "Plugin Name") != "" {
				append(&found, version)
				continue search
			}
		}
		problem = fmt.tprintf("the plugin %s is there, but no file of it that can be read has its version", slug)
	}
	return found[:], problem
}

header :: proc(text, name: string) -> string {
	rest := text
	for each in strings.split_lines_iterator(&rest) {
		line := strings.trim_left(each, " \t/*#@")
		if len(line) > len(name) && line[len(name)] == ':' && strings.equal_fold(line[:len(name)], name) {
			return strings.trim_space(strings.trim_suffix(strings.trim_space(line[len(name) + 1:]), "*/"))
		}
	}
	return ""
}

// whole_path writes a folder with slashes, and ~ as the home it stands for.
whole_path :: proc(given: string) -> string {
	dir := given
	if dir == "~" || strings.has_prefix(dir, "~/") {
		if home, err := os.user_home_dir(context.allocator); err == nil {
			dir = strings.concatenate({home, dir[1:]})
		}
	}
	when ODIN_OS == .Windows {
		dir, _ = strings.replace_all(dir, `\`, "/")
	}
	return dir
}

folder_problem :: proc(dir: string) -> string {
	if dir == "" {
		return ""
	}
	if !os.is_absolute_path(dir) {
		return fmt.tprintf("%s is not a whole path", dir)
	}
	if !os.is_directory(dir) {
		return fmt.tprintf("there is no folder %s", dir)
	}
	if _, err := os.read_all_directory_by_path(dir, context.allocator); err != nil {
		return fmt.tprintf("%s cannot be read: %v", dir, err)
	}
	return ""
}
