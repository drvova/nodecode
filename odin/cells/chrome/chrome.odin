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
import "core:reflect"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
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

// Nil when it could not be made, which no_bridge then explains.
bridge: ^Bridge
no_bridge: string

on_start :: proc() {
	folder := extension_folder()
	problem := install(folder)
	secret: string
	if problem == "" {
		secret, problem = secret_of(folder)
	}
	if problem != "" {
		no_bridge = strings.clone(problem)
		return
	}
	manifest, _ := wire.parse(MANIFEST, allocator = context.temp_allocator)
	b := make_bridge(own.settings().port, wire.str(manifest, "version"), wire.str(manifest, "name"), secret, extension_origin(folder))
	sync.atomic_store(&bridge, b)
}

// on_run serves the bridge. Without one it ends the cell's own work, and only
// that: /chrome install is there to put right what was wrong.
on_run :: proc() {
	if bridge == nil {
		fmt.panicf("%s", no_bridge)
	}
	// on_stop may have come before there was a bridge to close.
	if !cell.ending() {
		work(bridge)
	}
}

on_stop :: proc() {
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

// Asked is one call of the tool, on its way to the extension.
Asked :: struct {
	// As the model names it.
	action: string,
	// What the extension is given.
	params: json.Object,
	// How many bytes the answer may have.
	limit:  int,
	// The uid or the selector, or empty.
	target: string,
}

// asked reads a call, an own.Chrome_ACTION. An argument is one wherever it
// stands; beside args it goes before the same in args. Null is none.
asked :: proc(action: string, call: any) -> (a: Asked) {
	a.action, a.params = action, make(json.Object, context.temp_allocator)
	args, _ := reflect.struct_field_value_by_name(call, "args").(wire.Value)
	for key, value in wire.object(args) {
		if _, is_null := value.(json.Null); !is_null && value != nil && key != "args" {
			a.params[key] = value
		}
	}
	// The fields that cell.json lists are texts and booleans, but for args.
	for field in reflect.struct_fields_zipped(call.id) {
		switch v in reflect.get_union_variant(reflect.struct_field_value(call, field)) {
		case string:
			a.params[field.name] = v
		case bool:
			a.params[field.name] = v
		}
	}
	a.limit = clamp(wire.integer(taken(&a, "limit")) or_else USUAL_LIMIT, 200, 30_000)
	a.target = first(a.params, "uid", "selector")
	return
}

@(private)
taken :: proc(a: ^Asked, key: string) -> wire.Value {
	value := a.params[key] or_else nil
	delete_key(&a.params, key)
	return value
}

@(private)
usual :: proc(a: ^Asked, key: string, value: wire.Value) {
	if key not_in a.params {
		a.params[key] = value
	}
}

@(private)
failed :: proc(a: Asked, text: string) -> cell.Answer {
	return cell.wrong("%s: %s", a.action, text)
}

@(private)
missing :: proc(a: Asked, what: string) -> cell.Answer {
	return failed(a, fmt.tprintf("it needs %s", what))
}

// ask sends an action for the session that calls: its tab, its group of tabs, and
// whether it leaves Chrome's focus alone. wrong is nil when all went well.
@(private)
ask :: proc(a: ^Asked, action: string) -> (result: wire.Value, wrong: cell.Answer) {
	context.allocator = context.temp_allocator
	background := in_background()
	if said, is := taken(a, "background").(bool); is {
		background = said
	}
	a.params["foreground"] = !background
	if session := nc.session(); session != "" {
		title := fmt.tprintf("Nodecode: %s", session)
		a.params["sessionKey"] = fmt.tprintf("session:%s", session)
		if strings.has_prefix(action, "page.") {
			a.params["sessionGroupTitle"], a.params["joinSessionGroup"] = title, true
		} else if action == "tab.new" || action == "tab.group" {
			a.params["groupTitle"] = title
		}
	}
	seconds := DEFAULT_SECONDS
	if action == "page.screenshot" && yes(a.params, "fullPage") {
		seconds = 120
	}
	if wanted := wire.number(a.params, "timeoutMs") / 1000; wanted > 0 {
		seconds = clamp(wanted + 5, seconds, 300)
	}
	failure: Failure
	result, failure = perform(bridge, action, json_text(a.params), seconds)
	if trouble, is := failure.?; is {
		return nil, failed(a^, here(trouble.text))
	}
	return
}

// act does what may be answered with a snapshot, and tells it as done.
@(private)
act :: proc(a: ^Asked, action, done: string) -> cell.Answer {
	if wanted, _ := taken(a, "snapshot").(bool); wanted {
		a.params["includeSnapshot"] = true
	}
	return format_action(done, ask(a, action) or_return, a.limit)
}

// raw is an action whose result the model reads as it is.
@(private)
raw :: proc(action: string, call: any) -> cell.Answer {
	a := asked(action, call)
	return clip(json_text(ask(&a, action) or_return), a.limit)
}

chrome_status :: proc() -> cell.Answer {
	return status_text()
}

chrome_tabs :: proc(call: own.Chrome_Tabs) -> cell.Answer {
	a := asked("tabs", call)
	return format_tabs(ask(&a, "tab.list") or_return, a.limit)
}

chrome_snapshot :: proc(call: own.Chrome_Snapshot) -> cell.Answer {
	a := asked("snapshot", call)
	usual(&a, "maxElements", json.Integer(40))
	return format_snapshot(ask(&a, "page.snapshot") or_return, a.limit)
}

chrome_inspect :: proc(call: own.Chrome_Inspect) -> cell.Answer {
	a := asked("inspect", call)
	if a.target == "" {
		return missing(a, "a uid or a selector")
	}
	return format_inspect(ask(&a, "page.inspect") or_return, a.limit)
}

chrome_click :: proc(call: own.Chrome_Click) -> cell.Answer {
	a := asked("click", call)
	if a.target == "" {
		if "x" not_in a.params || "y" not_in a.params {
			return missing(a, "a uid, a selector, or x and y")
		}
		a.target = fmt.tprintf("%s,%s", number(a.params["x"]), number(a.params["y"]))
	}
	return act(&a, "page.click", fmt.tprintf("Clicked %s", a.target))
}

chrome_type :: proc(call: own.Chrome_Type) -> cell.Answer {
	a := asked("type", call)
	typed := wire.str(a.params, "text")
	if typed == "" {
		return missing(a, "text")
	}
	if submit := taken(&a, "submit"); submit != nil {
		a.params["pressEnter"] = submit
	}
	return act(&a, "page.type", fmt.tprintf("Typed %d characters into %s", strings.rune_count(typed), a.target if a.target != "" else "what has the focus"))
}

chrome_fill :: proc(call: own.Chrome_Fill) -> cell.Answer {
	a := asked("fill", call)
	if a.target == "" || "text" not_in a.params {
		return missing(a, "a uid or a selector, and text")
	}
	return act(&a, "page.fill", fmt.tprintf("Filled %s", a.target))
}

chrome_key :: proc(call: own.Chrome_Key) -> cell.Answer {
	a := asked("key", call)
	key := wire.str(a.params, "key")
	if key == "" {
		return missing(a, "a key")
	}
	modifiers := make(json.Object, context.temp_allocator)
	for name in ([]string{"shift", "ctrl", "alt", "meta"}) {
		modifiers[fmt.tprintf("%sKey", name)] = taken(&a, name).(bool) or_else false
	}
	a.params["modifiers"] = modifiers
	return act(&a, "page.key", fmt.tprintf("Pressed %s", key))
}

chrome_navigate :: proc(call: own.Chrome_Navigate) -> cell.Answer {
	a := asked("navigate", call)
	url := wire.str(a.params, "url")
	if url == "" {
		return missing(a, "a url")
	}
	usual(&a, "timeoutMs", json.Integer(15_000))
	tab := ask(&a, "page.navigate") or_return
	title := wire.str(tab, "title")
	return fmt.tprintf("Navigated to %s (tab %s: %s)", url, json_text(wire.at(tab, "id")), one_line(title if title != "" else "(untitled)", 80))
}

chrome_wait_for :: proc(call: own.Chrome_Wait_For) -> cell.Answer {
	a := asked("wait_for", call)
	selector, _ := taken(&a, "selector").(string)
	expression, _ := taken(&a, "expression").(string)
	if selector == "" && expression == "" {
		return missing(a, "a selector or an expression")
	}
	a.params["kind"] = "selector" if selector != "" else "expression"
	a.params["value"] = selector if selector != "" else expression
	usual(&a, "timeoutMs", json.Integer(10_000))
	return fmt.tprintf("Ready after %s ms", number(ask(&a, "page.waitFor") or_return, "elapsedMs"))
}

chrome_evaluate :: proc(call: own.Chrome_Evaluate) -> cell.Answer {
	a := asked("evaluate", call)
	if wire.str(a.params, "expression") == "" {
		return missing(a, "an expression")
	}
	usual(&a, "awaitPromise", true)
	return clip(json_text(ask(&a, "page.evaluate") or_return), a.limit)
}

chrome_page_scroll :: proc(call: own.Chrome_Page_Scroll) -> cell.Answer {
	return raw("page.scroll", call)
}

chrome_page_hover :: proc(call: own.Chrome_Page_Hover) -> cell.Answer {
	return raw("page.hover", call)
}

chrome_page_drag :: proc(call: own.Chrome_Page_Drag) -> cell.Answer {
	return raw("page.drag", call)
}

chrome_page_tap :: proc(call: own.Chrome_Page_Tap) -> cell.Answer {
	return raw("page.tap", call)
}

chrome_page_upload :: proc(call: own.Chrome_Page_Upload) -> cell.Answer {
	return raw("page.upload", call)
}

chrome_page_console_list :: proc(call: own.Chrome_Page_Console_List) -> cell.Answer {
	return raw("page.console.list", call)
}

chrome_page_network_list :: proc(call: own.Chrome_Page_Network_List) -> cell.Answer {
	return raw("page.network.list", call)
}

chrome_page_network_get :: proc(call: own.Chrome_Page_Network_Get) -> cell.Answer {
	return raw("page.network.get", call)
}

chrome_page_probe :: proc(call: own.Chrome_Page_Probe) -> cell.Answer {
	return raw("page.probe", call)
}

chrome_tab_new :: proc(call: own.Chrome_Tab_New) -> cell.Answer {
	return raw("tab.new", call)
}

chrome_tab_activate :: proc(call: own.Chrome_Tab_Activate) -> cell.Answer {
	return raw("tab.activate", call)
}

chrome_tab_close :: proc(call: own.Chrome_Tab_Close) -> cell.Answer {
	return raw("tab.close", call)
}

chrome_tab_group :: proc(call: own.Chrome_Tab_Group) -> cell.Answer {
	return raw("tab.group", call)
}

chrome_tab_ungroup :: proc(call: own.Chrome_Tab_Ungroup) -> cell.Answer {
	return raw("tab.ungroup", call)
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

chrome_screenshot :: proc(call: own.Chrome_Screenshot) -> cell.Answer {
	@(static)
	count: int
	a := asked("screenshot", call)
	format := wire.str(a.params, "format")
	switch format {
	case "":
		format = "png"
	case "png", "jpeg":
	case:
		return failed(a, "format is png or jpeg")
	}
	result := ask(&a, "page.screenshot") or_return
	folder := screenshot_folder()
	now := time.now()
	year, month, day := time.date(now)
	hour, minute, second := time.clock(now)
	name := fmt.tprintf("%04d%02d%02d-%02d%02d%02d-%d-%d", year, int(month), day, hour, minute, second, os.get_pid(), sync.atomic_add(&count, 1) + 1)
	save :: proc(a: Asked, folder, name: string, picture: wire.Value) -> cell.Answer {
		_, _, data := strings.partition(wire.str(picture, "dataUrl"), ",")
		bytes, err := base64.decode(data, allocator = context.temp_allocator)
		if err != nil || len(bytes) == 0 {
			return failed(a, "Chrome sent no picture")
		}
		if problem := write_private(folder, name, bytes); problem != "" {
			return failed(a, problem)
		}
		return nil
	}
	tiles := wire.array(result, "tiles")
	if len(tiles) == 0 {
		file := fmt.tprintf("%s.%s", name, format)
		save(a, folder, file, result) or_return
		return fmt.tprintf("Saved Chrome screenshot to %s/%s", folder, file)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, "Saved %d full-page tiles from top to bottom, not stitched:", len(tiles))
	for tile, i in tiles {
		file := fmt.tprintf("%s-tile%d.%s", name, i, format)
		save(a, folder, file, tile) or_return
		fmt.sbprintf(&b, "\n%s/%s from y=%s", folder, file, number(tile, "y"))
	}
	return strings.to_string(b)
}

@(private)
screenshot_folder :: proc() -> string {
	context.allocator = context.temp_allocator
	folder, _ := strings.replace_all(own.settings().screenshot_dir.? or_else fmt.tprintf("%s/chrome-screenshots", home()), "\\", "/")
	if strings.has_prefix(folder, "~/") {
		account, _ := strings.replace_all(os.get_env("HOME", context.temp_allocator), "\\", "/")
		return fmt.tprintf("%s%s", account, folder[1:])
	}
	return folder
}

@(private)
status_text :: proc() -> string {
	context.allocator = context.temp_allocator
	return fmt.tprintf("%s\nthis session: background %s", state_of(bridge), "on" if in_background() else "off")
}

command_chrome :: proc(args: string) -> cell.Answer {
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
		return doctor(bridge)
	case "install":
		folder := extension_folder()
		if problem := install(folder); problem != "" {
			return cell.Problem{problem}
		}
		show_extensions_page()
		return fmt.tprintf("At chrome://extensions turn Developer mode on and leave it on, pick Load unpacked, and choose %s\nDo so in one Chrome profile only, and remove any 'Pi Chrome Connector' first. Then /chrome doctor.", folder)
	case "background":
		switch choice {
		case "on", "off":
			nc.state_set(BACKGROUND, "true" if choice == "on" else "false")
		case "":
		case:
			return cell.wrong("/chrome background on, or off")
		}
		return "background is on for this session: its actions leave Chrome's focus alone" if in_background() else "background is off for this session: its actions bring Chrome forward"
	}
	return cell.wrong("/chrome has no %s. %s", verb, USAGE)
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
	probe(&d, "page.navigate", fmt.tprintf(`,"url":%s`, cell.quoted(address(b, "/status"))))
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
