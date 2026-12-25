// chrome lets the model drive the operator's own, signed-in Chrome. The work is
// done by an extension that they load, in browser-extension: pi-chrome's, with the
// changes that its NOTICE lists. bridge.odin is what it asks for work, relay.odin
// how several processes share it, and format.odin makes text of what it answers.
package chrome

import own "declared:chrome"
import "core:encoding/base64"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:files"
import "nodecode:nc"
import "nodecode:wire"

// The manifest is last: a folder that is half written still reads as an older version.
EXTENSION := [?][2]string {
	{"LICENSE", #load("browser-extension/LICENSE", string)},
	{"NOTICE", #load("browser-extension/NOTICE", string)},
	{"service_worker.js", #load("browser-extension/service_worker.js", string)},
	{"snapshot_injected.js", #load("browser-extension/snapshot_injected.js", string)},
	{"manifest.json", MANIFEST},
}
MANIFEST :: #load("browser-extension/manifest.json", string)

PRIVATE :: os.Permissions{.Read_User, .Write_User}
PRIVATE_FOLDER :: os.Permissions{.Read_User, .Write_User, .Execute_User}

BACKGROUND :: "chrome:background"

bridge: ^Bridge

run :: proc() {
	context.allocator = context.temp_allocator
	folder := extension_folder()
	if problem := install(folder); problem != "" {
		fmt.panicf("%s", problem)
	}
	secret, problem := secret_of(folder)
	if problem != "" {
		fmt.panicf("%s", problem)
	}
	manifest, _ := wire.parse(MANIFEST)
	b := make_bridge(own.settings().port, wire.str(manifest, "version"), wire.str(manifest, "name"), secret, extension_origin(folder))
	sync.atomic_store(&bridge, b)
	free_all(context.temp_allocator)
	work(b)
}

stop :: proc() {
	if b := sync.atomic_load(&bridge); b != nil {
		close(b)
	}
}

// home is nodecode's folder, which the extension's is in: both builds, and every
// version of them, share that one, and Chrome reloads an extension from where it
// was loaded.
@(private)
home :: proc() -> string {
	return strings.trim_suffix(nc.data(), "/odin/data/chrome")
}

@(private)
extension_folder :: proc() -> string {
	return fmt.tprintf("%s/chrome-extension", home())
}

// install puts the extension into its folder, unless this version of it is there.
install :: proc(folder: string) -> (problem: string) {
	version_in :: proc(text: string) -> string {
		manifest, _ := wire.parse(text, allocator = context.temp_allocator)
		return wire.str(manifest, "version")
	}
	there, _ := os.read_entire_file(fmt.tprintf("%s/manifest.json", folder), context.temp_allocator)
	if version_in(string(there)) == version_in(MANIFEST) {
		return ""
	}
	for file in EXTENSION {
		if problem = write_private(folder, file[0], transmute([]byte)file[1]); problem != "" {
			return
		}
	}
	return ""
}

// secret_of is this home's secret, made the first time. The extension reads it as
// a file of its own, which no other extension and no other account can.
secret_of :: proc(folder: string) -> (secret, problem: string) {
	NAME :: "bridge-secret.txt"
	for _ in 0 ..< 2 {
		data, _ := os.read_entire_file(fmt.tprintf("%s/%s", folder, NAME), context.temp_allocator)
		secret = strings.trim_space(string(data))
		if len(secret) >= 32 && strings.trim_left(secret, "0123456789abcdefABCDEF") == "" {
			return secret, ""
		}
		// Read back, as another process may have made one at the same moment.
		if problem = write_private(folder, NAME, transmute([]byte)fmt.tprintln(random_text(32, context.temp_allocator))); problem != "" {
			return "", problem
		}
	}
	return "", fmt.tprintf("%s/%s does not keep what is written to it", folder, NAME)
}

// write_private replaces a file whole, for this account's eyes only.
@(private)
write_private :: proc(folder, name: string, data: []byte) -> (problem: string) {
	os.make_directory_all(folder, PRIVATE_FOLDER)
	path := fmt.tprintf("%s/%s", folder, name)
	beside := fmt.tprintf("%s.%s.tmp", path, random_text(4, context.temp_allocator))
	err := os.write_entire_file(beside, data, PRIVATE)
	if err == nil {
		err = files.replace(beside, path)
	}
	if err != nil {
		os.remove(beside)
		return fmt.tprintf("%s cannot be written: %v", path, err)
	}
	return ""
}

tool_chrome :: proc(arguments: string) -> string {
	context.allocator = context.temp_allocator
	said, _ := wire.parse(arguments)
	// Wherever an argument stands, it is one. Null is none.
	params := make(json.Object)
	for part in ([]wire.Value{wire.at(said, "args"), said}) {
		for key, value in wire.object(part) {
			if _, is_null := value.(json.Null); !is_null && value != nil && key != "args" {
				params[key] = value
			}
		}
	}
	action, _ := taken(&params, "action").(string)
	text, failure := act(action, &params)
	if trouble, is := failure.?; is {
		return fmt.tprintf("ERROR: %s: %s", action, here(trouble.text))
	}
	return text
}

@(private)
taken :: proc(params: ^json.Object, key: string) -> wire.Value {
	value := params[key] or_else nil
	delete_key(params, key)
	return value
}

@(private)
act :: proc(action: string, params: ^json.Object) -> (text: string, failure: Failure) {
	missing :: proc(what: string) -> (string, Failure) {
		return "", Trouble{.Failed, fmt.tprintf("it needs %s", what)}
	}
	limit := clamp(wire.integer(taken(params, "limit")) or_else USUAL_LIMIT, 200, 30_000)
	target := first(params^, "uid", "selector")
	switch action {
	case "status":
		return status_text(), nil
	case "tabs":
		return format_tabs(ask("tab.list", params) or_return, limit), nil
	case "snapshot":
		if "maxElements" not_in params {
			params["maxElements"] = json.Integer(40)
		}
		return format_snapshot(ask("page.snapshot", params) or_return, limit), nil
	case "inspect":
		if target == "" {
			return missing("a uid or a selector")
		}
		return format_inspect(ask("page.inspect", params) or_return, limit), nil
	case "click":
		if target == "" {
			if "x" not_in params || "y" not_in params {
				return missing("a uid, a selector, or x and y")
			}
			target = fmt.tprintf("%s,%s", number(params["x"]), number(params["y"]))
		}
		with_snapshot(params)
		return format_action(fmt.tprintf("Clicked %s", target), ask("page.click", params) or_return, limit), nil
	case "type":
		typed := wire.str(params^, "text")
		if typed == "" {
			return missing("text")
		}
		if submit := taken(params, "submit"); submit != nil {
			params["pressEnter"] = submit
		}
		with_snapshot(params)
		return format_action(fmt.tprintf("Typed %d characters into %s", strings.rune_count(typed), target if target != "" else "what has the focus"), ask("page.type", params) or_return, limit), nil
	case "fill":
		if target == "" || "text" not_in params {
			return missing("a uid or a selector, and text")
		}
		with_snapshot(params)
		return format_action(fmt.tprintf("Filled %s", target), ask("page.fill", params) or_return, limit), nil
	case "key":
		key := wire.str(params^, "key")
		if key == "" {
			return missing("a key")
		}
		modifiers := make(json.Object)
		for name in ([]string{"shift", "ctrl", "alt", "meta"}) {
			modifiers[fmt.tprintf("%sKey", name)] = taken(params, name).(bool) or_else false
		}
		params["modifiers"] = modifiers
		with_snapshot(params)
		return format_action(fmt.tprintf("Pressed %s", key), ask("page.key", params) or_return, limit), nil
	case "navigate":
		url := wire.str(params^, "url")
		if url == "" {
			return missing("a url")
		}
		if "timeoutMs" not_in params {
			params["timeoutMs"] = json.Integer(15_000)
		}
		tab := ask("page.navigate", params) or_return
		title := wire.str(tab, "title")
		return fmt.tprintf("Navigated to %s (tab %s: %s)", url, json_text(wire.at(tab, "id")), one_line(title if title != "" else "(untitled)", 80)), nil
	case "wait_for":
		selector, expression := wire.str(params^, "selector"), wire.str(params^, "expression")
		if selector == "" && expression == "" {
			return missing("a selector or an expression")
		}
		delete_key(params, "selector")
		delete_key(params, "expression")
		params["kind"] = "selector" if selector != "" else "expression"
		params["value"] = selector if selector != "" else expression
		if "timeoutMs" not_in params {
			params["timeoutMs"] = json.Integer(10_000)
		}
		return fmt.tprintf("Ready after %s ms", number(ask("page.waitFor", params) or_return, "elapsedMs")), nil
	case "evaluate":
		if wire.str(params^, "expression") == "" {
			return missing("an expression")
		}
		if "awaitPromise" not_in params {
			params["awaitPromise"] = true
		}
		return clip(json_text(ask("page.evaluate", params) or_return), limit), nil
	case "screenshot":
		return screenshot(params)
	}
	return clip(json_text(ask(action, params) or_return), limit), nil
}

@(private)
with_snapshot :: proc(params: ^json.Object) {
	if wanted, _ := taken(params, "snapshot").(bool); wanted {
		params["includeSnapshot"] = true
	}
}

// ask sends an action for the session that calls: its tab, its group of tabs, and
// whether it leaves Chrome's focus alone.
@(private)
ask :: proc(action: string, params: ^json.Object) -> (result: wire.Value, failure: Failure) {
	background := in_background()
	if said, is := taken(params, "background").(bool); is {
		background = said
	}
	params["foreground"] = !background
	if session := nc.session(); session != "" {
		title := fmt.tprintf("Nodecode: %s", session)
		params["sessionKey"] = fmt.tprintf("session:%s", session)
		if strings.has_prefix(action, "page.") {
			params["sessionGroupTitle"], params["joinSessionGroup"] = title, true
		} else if action == "tab.new" || action == "tab.group" {
			params["groupTitle"] = title
		}
	}
	seconds := DEFAULT_SECONDS
	if action == "page.screenshot" && yes(params^, "fullPage") {
		seconds = 120
	}
	if wanted := wire.number(params^, "timeoutMs") / 1000; wanted > 0 {
		seconds = clamp(wanted + 5, seconds, 300)
	}
	return perform(sync.atomic_load(&bridge), action, json_text(params^), seconds)
}

@(private)
in_background :: proc() -> bool {
	if kept, found := nc.state_get(BACKGROUND); found {
		return kept == "true"
	}
	return own.settings().background
}

// here puts what the extension calls things in its errors into this tool's words.
here :: proc(text: string) -> string {
	said := text
	for pair in ([][2]string {
			{"(chrome:snapshot)", "with action snapshot"},
			{"Re-target with (chrome:tabs)", "Pick one with action tabs"},
			{":url-includes/:title-includes instead of :target", "urlIncludes or titleIncludes instead of targetId"},
			{"Ask the user to pick Bring Chrome forward in /chrome to allow foreground work.", "Pass background false, or ask the user to run /chrome background off."},
		}) {
		said, _ = strings.replace_all(said, pair[0], pair[1], context.temp_allocator)
	}
	return said
}

@(private)
screenshot :: proc(params: ^json.Object) -> (text: string, failure: Failure) {
	@(static)
	count: int
	format := wire.str(params^, "format")
	switch format {
	case "":
		format = "png"
	case "png", "jpeg":
	case:
		return "", Trouble{.Failed, "format is png or jpeg"}
	}
	result := ask("page.screenshot", params) or_return
	folder := screenshot_folder()
	now := time.now()
	year, month, day := time.date(now)
	hour, minute, second := time.clock(now)
	name := fmt.tprintf("%04d%02d%02d-%02d%02d%02d-%d-%d", year, int(month), day, hour, minute, second, os.get_pid(), sync.atomic_add(&count, 1) + 1)
	save :: proc(folder, name: string, picture: wire.Value) -> Failure {
		_, _, data := strings.partition(wire.str(picture, "dataUrl"), ",")
		bytes, err := base64.decode(data, allocator = context.temp_allocator)
		if err != nil || len(bytes) == 0 {
			return Trouble{.Failed, "Chrome sent no picture"}
		}
		if problem := write_private(folder, name, bytes); problem != "" {
			return Trouble{.Failed, problem}
		}
		return nil
	}
	tiles := wire.array(result, "tiles")
	if len(tiles) == 0 {
		file := fmt.tprintf("%s.%s", name, format)
		save(folder, file, result) or_return
		return fmt.tprintf("Saved Chrome screenshot to %s/%s", folder, file), nil
	}
	b := strings.builder_make()
	fmt.sbprintf(&b, "Saved %d full-page tiles from top to bottom, not stitched:", len(tiles))
	for tile, i in tiles {
		file := fmt.tprintf("%s-tile%d.%s", name, i, format)
		save(folder, file, tile) or_return
		fmt.sbprintf(&b, "\n%s/%s from y=%s", folder, file, number(tile, "y"))
	}
	return strings.to_string(b), nil
}

@(private)
screenshot_folder :: proc() -> string {
	folder, _ := strings.replace_all(own.settings().screenshot_dir.? or_else fmt.tprintf("%s/chrome-screenshots", home()), "\\", "/")
	if strings.has_prefix(folder, "~/") {
		account, _ := strings.replace_all(os.get_env("HOME", context.temp_allocator), "\\", "/")
		return fmt.tprintf("%s%s", account, folder[1:])
	}
	return folder
}

@(private)
status_text :: proc() -> string {
	return fmt.tprintf("%s\nthis session: background %s", state_of(sync.atomic_load(&bridge)), "on" if in_background() else "off")
}

command_chrome :: proc(args: string) -> string {
	context.allocator = context.temp_allocator
	USAGE :: "/chrome doctor probes the extension, /chrome install says how to load it, /chrome background on|off decides whether this session leaves Chrome's focus alone"
	words := strings.fields(strings.to_lower(args))
	verb := words[0] if len(words) > 0 else ""
	choice := words[1] if len(words) > 1 else ""
	switch verb {
	case "":
		return fmt.tprintf("%s\n%s", status_text(), USAGE)
	case "status":
		return status_text()
	case "doctor":
		return doctor(sync.atomic_load(&bridge))
	case "install":
		folder := extension_folder()
		if problem := install(folder); problem != "" {
			return problem
		}
		show_extensions_page()
		return fmt.tprintf("At chrome://extensions turn Developer mode on and leave it on, pick Load unpacked, and choose %s\nDo so in one Chrome profile only, and remove any 'Pi Chrome Connector' first. Then /chrome doctor.", folder)
	case "background":
		switch choice {
		case "on", "off":
			nc.state_set(BACKGROUND, "true" if choice == "on" else "false")
		case "":
		case:
			return "/chrome background on, or off"
		}
		return "background is on for this session: its actions leave Chrome's focus alone" if in_background() else "background is off for this session: its actions bring Chrome forward"
	}
	return fmt.tprintf("/chrome has no %s. %s", verb, USAGE)
}

// doctor has the extension say its version, run a script and look at a page. That
// is in a tab of its own, at the bridge's /status, since no extension may touch the
// empty page that a tab begins with.
@(private)
doctor :: proc(b: ^Bridge) -> string {
	Doctor :: struct {
		b:       ^Bridge,
		// A command has 30 seconds in all.
		until:   time.Tick,
		failure: Failure,
	}
	// probe does nothing more once one has failed.
	probe :: proc(d: ^Doctor, action: string, more := "") -> (result: wire.Value) {
		if d.failure == nil {
			seconds := min(10, time.duration_seconds(remains(d.until)))
			result, d.failure = perform(d.b, action, fmt.tprintf(`{{"sessionKey":"doctor","foreground":false%s}}`, more), seconds)
		}
		return
	}
	d := Doctor{b = b, until = after(22 * time.Second)}
	version := wire.str(probe(&d, "tab.version"), "extensionVersion")
	if trouble, is := d.failure.?; is {
		return fmt.tprintf("Chrome doctor: %s", here(trouble.text))
	}
	probe(&d, "page.navigate", fmt.tprintf(`,"url":%s`, quoted(address(b, "/status"))))
	two := wire.number(probe(&d, "page.evaluate", `,"expression":"1+1","awaitPromise":true`))
	page := probe(&d, "page.probe")
	perform(b, "automation.cleanup", `{"sessionKey":"doctor","foreground":false}`, 3)
	if trouble, is := d.failure.?; is {
		return fmt.tprintf("Chrome doctor: extension %s answers, but a page cannot be driven: %s", version, here(trouble.text))
	}
	out := strings.builder_make()
	fmt.sbprintf(&out, "Chrome doctor: extension %s ok, evaluate %s, page %s", version, "ok" if two == 2 else "WRONG", "ok" if wire.number(page, "arithmetic") == 2 else "WRONG")
	if version != b.version {
		fmt.sbprintf(&out, "\nthe extension is not the %s that is installed here: reload it at chrome://extensions", b.version)
	}
	if yes(page, "webdriver") {
		strings.write_string(&out, "\nChrome tells sites that it is automated (navigator.webdriver)")
	}
	sync.guard(&b.lock)
	if recent(b.other_seen) {
		fmt.sbprintf(&out, "\n'%s' polls this port too: remove it at chrome://extensions", b.other)
	}
	return strings.to_string(out)
}
