// libraries makes what Odin needs to link a library on Windows, so that a
// machine without the build tools of Visual Studio can:
//
//	libraries SDK_LIB COMPILER INTO
//
// SDK_LIB is the Lib\VERSION folder of a Windows SDK, COMPILER the folder of
// Odin's own download, and INTO the bin\msvc of the one that is to link. There Odin
// looks first, for folders laid out as Microsoft's are. Nothing of Microsoft's is
// copied. Each import library there is read for the names in it and the DLL that has
// each, and one is made anew of those; the C runtime is what the folder start has and
// the system's ucrtbase.dll.
package libraries

import "core:encoding/endian"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"

// What Microsoft's compiler has in a runtime of its own, and ucrtbase.dll as well.
PRIVATE :: "LIBRARY ucrtbase.dll\nEXPORTS\nmemchr\nmemcmp\nmemcpy\nmemmove\nmemset\nstrchr\nstrrchr\nstrstr\nwcschr\nwcsrchr\nwcsstr\n"

main :: proc() {
	if len(os.args) != 4 {
		die("libraries SDK_LIB COMPILER INTO")
	}
	if err := os.make_directory_all(os.args[3]); err != nil && !os.exists(os.args[3]) {
		die("%s cannot be made: %v", os.args[3], err)
	}
	sdk, compiler, into := whole(os.args[1]), whole(os.args[2]), whole(os.args[3])
	linker := fmt.aprintf("%s/bin/lld-link.exe", compiler)
	work, err := os.make_directory_temp("", "libraries-*", context.allocator)
	if err != nil {
		die("no folder to work in: %v", err)
	}
	defer os.remove_all(work)

	files, read_err := os.read_all_directory_by_path(fmt.tprintf("%s/um/x64", sdk), context.allocator)
	if read_err != nil {
		die("%s/um/x64 cannot be read: %v", sdk, read_err)
	}
	_, version := os.split_path(sdk)
	kit, tools := fmt.tprintf("%s/Windows Kits/10", into), fmt.tprintf("%s/VC/Tools/MSVC/14.0.0/lib/x64", into)
	system_libraries, c_library := fmt.tprintf("%s/Lib/%s/um/x64", kit, version), fmt.tprintf("%s/Lib/%s/ucrt/x64", kit, version)
	// Odin asks for the SDK's programs too, though it runs none.
	for folder in ([]string{system_libraries, c_library, tools, fmt.tprintf("%s/bin/%s/x64", kit, version)}) {
		if make_err := os.make_directory_all(folder); make_err != nil {
			die("%s cannot be made: %v", folder, make_err)
		}
	}
	made := 0
	for file in files {
		name := strings.to_lower(file.name)
		if strings.has_suffix(name, ".lib") && remake(linker, file.fullpath, work, fmt.tprintf("%s/%s", system_libraries, name), {}) {
			made += 1
		}
	}

	private :: "private.lib"
	import_library(linker, PRIVATE, work, private)
	if copy_err := os.copy_file(fmt.tprintf("%s/vcruntime.lib", tools), fmt.tprintf("%s/%s", work, private)); copy_err != nil {
		die("vcruntime.lib cannot be written: %v", copy_err)
	}
	runtime := make([dynamic]string)
	append(&runtime, private)
	for part in ([]string{"runtime", "library", "program"}) {
		object := fmt.tprintf("%s.obj", part)
		run(work, {fmt.tprintf("%s/odin.exe", compiler), "build", fmt.tprintf("%s/start/%s.odin", #directory, part), "-file", "-build-mode:obj", "-no-entry-point", "-use-single-module", "-o:size", fmt.tprintf("-out:%s", object)})
		append(&runtime, object)
	}
	for part in ([]string{"main", "thread_local"}) {
		object := fmt.tprintf("%s.obj", part)
		run(work, {fmt.tprintf("%s/bin/nasm/windows/nasm.exe", compiler), "-f", "win64", "-o", object, fmt.tprintf("%s/start/%s.asm", #directory, part)})
		append(&runtime, object)
	}
	ucrt := fmt.tprintf("%s/ucrt/x64/ucrt.lib", sdk)
	// The first is what Odin links with, the others what its core:c/libc names. The
	// printf and scanf of C are in none: they are no functions of the DLL.
	for file in ([][2]string{{tools, "libcmt"}, {c_library, "libucrt"}, {tools, "legacy_stdio_definitions"}, {tools, "msvcprt"}}) {
		more := runtime[:] if file[1] == "libcmt" else []string{private}
		if !remake(linker, ucrt, work, fmt.tprintf("%s/%s.lib", file[0], file[1]), more) {
			die("%s has no imports", ucrt)
		}
		made += 1
	}
	fmt.printfln("%d libraries", made)
}

die :: proc(format: string, args: ..any) -> ! {
	fmt.eprint("libraries: ")
	fmt.eprintfln(format, ..args)
	os.exit(1)
}

// whole is a path that holds from any folder, as the tools run in another one.
whole :: proc(path: string) -> string {
	absolute, err := os.get_absolute_path(path, context.allocator)
	if err != nil {
		die("%s: %v", path, err)
	}
	return absolute
}

run :: proc(work: string, command: []string) {
	state, _, stderr, err := os.process_exec({working_dir = work, command = command}, context.allocator)
	if err != nil || state.exit_code != 0 {
		die("%v: %v %s", command, err, stderr)
	}
}

// import_library makes `name` in the folder `work`. The linker writes in it by which
// way it lies from there, so that is no path at all.
import_library :: proc(linker, definition, work, name: string) {
	file := fmt.tprintf("%s/names.def", work)
	if os.write_entire_file(file, definition) != nil {
		die("%s cannot be written", file)
	}
	run(work, {linker, "/lib", "/nologo", "/machine:x64", "/def:names.def", fmt.tprintf("/out:%s", name)})
}

// remake makes a library that imports what the one at `path` does, with `more` in
// it. False is one that imports nothing, but has code or data in it.
remake :: proc(linker, path, work, into: string, more: []string) -> bool {
	data, err := os.read_entire_file(path, context.allocator)
	if err != nil {
		die("%s cannot be read: %v", path, err)
	}
	defer delete(data)
	definitions := imports(data)
	if len(definitions) == 0 {
		return false
	}
	dlls, _ := slice.map_keys(definitions)
	slice.sort(dlls)
	command: [dynamic]string
	append(&command, linker, "/lib", "/nologo", "/machine:x64", "/out:made.lib")
	append(&command, ..more)
	for dll, i in dlls {
		part := fmt.tprintf("part-%d.lib", i)
		import_library(linker, fmt.tprintf("LIBRARY %s\nEXPORTS\n%s", dll, strings.to_string(definitions[dll])), work, part)
		append(&command, part)
	}
	run(work, command[:])
	if copy_err := os.copy_file(into, fmt.tprintf("%s/made.lib", work)); copy_err != nil {
		die("%s cannot be written: %v", into, copy_err)
	}
	return true
}

// imports reads an archive for its short import members, as "PE Format" of
// Microsoft lays them out: by DLL, the lines of a module definition.
imports :: proc(data: []byte) -> (definitions: map[string]strings.Builder) {
	HEADER :: 60
	SHORT :: 20
	at := len("!<arch>\n")
	for at + HEADER <= len(data) {
		size, ok := strconv.parse_int(strings.trim_space(string(data[at + 48:at + 58])), 10)
		if !ok || at + HEADER + size > len(data) {
			die("not an archive at byte %d", at)
		}
		member := data[at + HEADER:][:size]
		at += HEADER + size + size % 2
		if len(member) < SHORT || endian.unchecked_get_u32le(member) != 0xffff_0000 || endian.unchecked_get_u16le(member[4:]) != 0 {
			continue
		}
		names := strings.split(string(member[SHORT:]), "\x00")
		ordinal, kind := endian.unchecked_get_u16le(member[16:]), endian.unchecked_get_u16le(member[18:])
		if names[1] not_in definitions {
			definitions[names[1]] = strings.builder_make()
		}
		b := &definitions[names[1]]
		strings.write_string(b, names[0])
		switch kind >> 2 & 7 {
		case 0:
			fmt.sbprintf(b, " @%d NONAME", ordinal)
		case 4:
			fmt.sbprintf(b, " EXPORTAS %s", names[2])
		}
		switch kind & 3 {
		case 1:
			strings.write_string(b, " DATA")
		case 2:
			strings.write_string(b, " CONSTANT")
		}
		strings.write_byte(b, '\n')
	}
	return
}
