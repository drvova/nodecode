package organism

import "../../sdk/nc"
import "../programs"
import "../git"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:time"

// What a cell asked of the process around it.
@(private = "file")
Heard :: struct {
	lock:    sync.Mutex,
	said:    [dynamic]string,
	stopped: [dynamic]string,
}

@(private = "file")
service :: proc(heard: ^Heard) -> Service {
	return {
		data = heard,
		request = proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
			heard := (^Heard)(data)
			context.allocator = runtime.heap_allocator()
			sync.guard(&heard.lock)
			append(&heard.said, fmt.aprintf("%s %v %s", cell, verb, strings.join(arguments, " ")))
			return "", ""
		},
		stopped = proc(data: rawptr, cell: string) {
			heard := (^Heard)(data)
			context.allocator = runtime.heap_allocator()
			append(&heard.stopped, strings.clone(cell))
		},
	}
}

@(private = "file")
launch :: proc(t: ^testing.T, root: string, heard: ^Heard) -> (o: ^Organism, seat: ^Seat) {
	warning, problem: string
	o, warning, problem = create(root)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, warning, "")
	testing.expect_value(t, start_cells(o, service(heard)), "")
	return o, sit(o, root)
}

@(private = "file")
write :: proc(o: ^Organism, path, text: string) {
	_ = os.write_entire_file(fmt.tprintf("%s/%s", o.cells_folder, path), text)
}

@(private = "file")
WEATHER :: `{"name":"weather","description":"Says the weather.","depends_on":[],
"settings":{"units":{"default":"c"},"most":{"default":3}},
"tools":{"weather":{"description":"The weather.","parameters":{"type":"object","properties":{"day":{"type":"string"}}}}},
"commands":{"weather":"Its units"},"on":["start","stop","call","prompt"],"every":{"look":"1h","peek":"20ms"}}`

@(private = "file")
WEATHER_SOURCE :: `package weather
import own "declared:weather"
import "nodecode:cell"
import "nodecode:nc"
import "core:fmt"
import "core:sync"
import "core:thread"
told, peeks: int
city :: proc() -> string { return "Oslo" }
command_weather :: proc(args: string) -> cell.Answer {
	if args == "wait" {
		seen := sync.atomic_load(&peeks)
		for sync.atomic_load(&peeks) < seen + 2 && cell.sleep(1e6) {}
		return "it looked"
	}
	return own.settings().units
}
tool_weather :: proc(call: own.Weather_Call) -> cell.Answer {
	day, given := call.day.?
	return fmt.tprintf("%s %d", day, told) if given else cell.wrong("no %s", "day")
}
on_call :: proc(call: cell.Call) -> string { return "not that" if call == {"eval", "bad"} else "" }
on_prompt :: proc(prompt: string) -> string { return "" }
on_start :: proc() {
	// The reader of a type is by its name for cells that were written with one.
	told += 1 if own.read_Settings(nil).most == 3 && own.read_Weather_Call(nil).day == nil else 100
	// From a thread of its own, it is still the cell that speaks.
	t := thread.create_and_start(proc() { nc.row("w", nc.setting("most")) })
	thread.join(t)
}
every_look :: proc() { told += 10 if told != 1 else 0 }
every_peek :: proc() { sync.atomic_add(&peeks, 1) }
on_stop :: proc() { nc.notice("stopped after one start" if told == 1 else "kept its variables") }
`

@(test)
a_cell_is_turned_on_changed_and_turned_off :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-cells-*", context.allocator)
	defer os.remove_all(root)
	heard: Heard
	o, seat := launch(t, root, &heard)
	said, problem := cell_make(o, "weather", "Says the weather.")
	testing.expect(t, problem == "", problem)
	testing.expect(t, !defines(o, "command_weather"))

	// One whose parts a cell.json lists goes on as it always did.
	write(o, "weather/cell.json", `{"name":"weather","description":"Says the weather.","commands":{"weather":"Its units"}}`)

	// One that does not build is told of, and changes nothing.
	write(o, "weather/weather.odin", "package weather\nimport \"nodecode:cell\"\ncommand_weather :: proc(args: string) -> cell.Answer { return 1 }\n")
	_, problem = cell_on(o, "weather")
	testing.expect(t, strings.contains(problem, "weather/weather.odin(3:"), problem)
	write(o, "weather/weather.odin", WEATHER_SOURCE)
	_, problem = cell_on(o, "weather")
	testing.expect(t, strings.contains(problem, "tool_weather is no part that cell.json lists"), problem)
	write(o, "weather/cell.json", WEATHER)
	_ = os.write_entire_file(fmt.tprintf("%s/config.jsonc", root), `{"cells": {"weather": {"units": "f"}}}`)
	said, problem = cell_on(o, "weather")
	testing.expect(t, problem == "" && said == "weather is on\nWhat it does was not checked for tool_weather, command_weather, on_call: no example in cell.json says what they are to answer", problem, said)

	said = command(seat, "weather", "").text
	testing.expect_value(t, said, "f")
	said = command(seat, "weather", "wait").text
	testing.expect_value(t, said, "it looked")
	testing.expect_value(t, tools(o)[0].schema, `{"properties":{"day":{"type":"string"}},"type":"object"}`)
	said, _ = use(seat, "weather", `{"day":"today"}`)
	testing.expect_value(t, said, "today 1")
	said, _ = use(seat, "weather", "{}")
	testing.expect_value(t, said, "ERROR: no day")
	testing.expect_value(t, refused(seat, "eval", "good"), "")
	testing.expect(t, strings.contains(refused(seat, "eval", "bad"), "not that"))
	prompt, warnings := hooked(seat, "the prompt")
	testing.expect(t, prompt == "the prompt" && len(warnings) == 1)
	for _ in 0 ..< 200 {
		sync.guard(&heard.lock)
		if len(heard.said) > 0 {
			break
		}
		time.sleep(10 * time.Millisecond)
	}
	testing.expect(t, len(heard.said) > 0 && heard.said[0] == "weather Row w 3 ", fmt.tprint(heard.said))

	// Another is built on it, as is a kept definition. It cannot go from under them.
	os.make_directory(fmt.tprintf("%s/trip", o.cells_folder))
	write(o, "trip/cell.json", `{"name":"trip","description":"Plans.","depends_on":["weather"],"commands":{"trip":"Where to"}}`)
	write(o, "trip/trip.odin", "package trip\nimport w \"cells:weather\"\nimport \"nodecode:cell\"\ncommand_trip :: proc(args: string) -> cell.Answer { return w.city() }\n")
	_, problem = cell_on(o, "trip")
	testing.expect_value(t, problem, "")
	kept := eval(seat, {define = "import \"cells:weather\"\nhere :: proc() -> string { return weather.city() }", run = "nc.print(here())"})
	testing.expect(t, strings.contains(kept, "Oslo"), kept)
	_, problem = cell_off(o, "weather")
	testing.expect(t, strings.contains(problem, "trip needs weather"), problem)
	changed, _ := strings.replace_all(WEATHER_SOURCE, "Oslo", "Bergen")
	write(o, "weather/weather.odin", changed)
	testing.expect(t, strings.contains(cell_text(o, "weather"), "its files changed"))
	_, problem = cell_on(o, "weather")
	testing.expect_value(t, problem, "")
	said = command(seat, "trip", "").text
	testing.expect_value(t, said, "Bergen")

	// A new launch finds them on, without building them again.
	stop_cells(o)
	testing.expect(t, heard.said[len(heard.said) - 1] == "weather Notice stopped after one start 0 ", fmt.tprint(heard.said))
	o, seat = launch(t, root, &heard)
	said = command(seat, "trip", "").text
	testing.expect_value(t, said, "Bergen")
	cell_off(o, "trip")
	_, problem = cell_off(o, "weather")
	testing.expect_value(t, problem, "")
	testing.expect(t, !defines(o, "command_weather") && len(tools(o)) == 0)
	testing.expect_value(t, heard.stopped[len(heard.stopped) - 1], "weather")
	log, _ := git.run(fmt.tprintf("%s/weather", o.cells_folder), "log", "--format=%s")
	testing.expect_value(t, log, "turned on\nturned on\nmade")
}

@(test)
a_rollback_brings_back_the_layer_and_the_cells :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-back-*", context.allocator)
	defer os.remove_all(root)
	heard: Heard
	o, seat := launch(t, root, &heard)
	eval(seat, {define = "one :: 1"})
	cell_make(o, "first", "The first.")
	_, problem := cell_on(o, "first")
	testing.expect_value(t, problem, "")
	eval(seat, {define = "one :: 2\ntwo :: 2"})
	cell_make(o, "second", "The second.")
	cell_on(o, "second")
	// A hand's edit that nobody committed is not lost by going back.
	write(o, "first/first.odin", "package first\n")
	cell_off(o, "first")
	cell_off(o, "commit")
	list := generations_text(o)
	testing.expect(t, strings.contains(list, "   2  ") && strings.contains(list, "first turned on; cells: 1 on, 0 off"), list)

	said: string
	said, problem = rollback(o, 2)
	testing.expect(t, problem == "" && strings.contains(said, "second came later, and is off"), said, problem)
	testing.expect(t, defines(o, "command_first") && !defines(o, "command_second"))
	// It was on then too, only not brought yet.
	testing.expect(t, defines(o, "command_commit") && !strings.contains(said, "commit"), said)
	said = eval(seat, {run = "nc.print(one)"})
	testing.expect_value(t, said, "1\n")
	testing.expect_value(t, len(definitions(o)), 1)
	log, _ := git.run(fmt.tprintf("%s/first", o.cells_folder), "log", "--format=%s")
	testing.expect_value(t, log, "back to generation 2\nedited by hand\nmade")
	// And forward again.
	_, problem = rollback(o, 5)
	testing.expect(t, problem == "" && !defines(o, "command_first") && defines(o, "command_second") && len(definitions(o)) == 2, problem)
	_, problem = rollback(o, 99)
	testing.expect_value(t, problem, "there is no generation 99")
}

@(test)
memories_and_skills_are_kept_found_and_forgotten :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-kept-*", context.allocator)
	defer os.remove_all(root)
	heard: Heard
	o, seat := launch(t, root, &heard)
	testing.expect_value(t, index(seat), "")
	said := eval(seat, {define = "twice :: proc(n: int) -> int { return n * 2 }", run = `nc.remember("tabs", "Use tabs.", "The linter wants them.", kind = "feedback")
nc.skill("deploy", "How to ship.", "1. push", topic = "work", project = true)
nc.print(nc.help("tabs"))
nc.print(nc.index("PUSH"))`})
	testing.expect(t, strings.contains(said, "tabs: a memory, feedback, in ") && strings.contains(said, "The linter wants them.") && strings.contains(said, "[work] deploy: How to ship."), said)
	begins := index(seat)
	testing.expect(t, strings.contains(begins, "[memory]\ntabs: Use tabs.") && strings.contains(begins, "[work]\ndeploy: How to ship.") && strings.contains(begins, "[layer]\ntwice :: proc(n: int) -> int"), begins)
	// Another project does not read this one's.
	testing.expect(t, !strings.contains(index(sit(o, fmt.tprintf("%s/elsewhere", o.root))), "deploy"))
	testing.expect(t, strings.contains(eval(seat, {run = `nc.remember("twice", "x")`}), "already the name of"))
	testing.expect(t, strings.contains(eval(seat, {run = `nc.remember("../x", "x")`}), "cannot name it"))
	before := gone_count(o)
	testing.expect(t, strings.contains(eval(seat, {run = `nc.print(nc.forget("tabs"))`}), "forgot tabs"))
	testing.expect(t, gone_count(o) > before)
	log, _ := git.run(o.memory, "log", "--format=%s")
	testing.expect_value(t, log, "forget tabs\nkeep deploy\nkeep tabs")
	testing.expect(t, strings.contains(eval(seat, {run = `nc.print(nc.help("cells"))`}), "cell_make"))

	// What a fork may go by. The skill that comes along is no text of the prompt.
	skill, missing := role(seat, "tabs")
	testing.expect_value(t, missing, `no skill is named "tabs"; there are: deploy, scout`)
	skill, missing = role(seat, "scout")
	testing.expect(t, missing == "" && strings.has_prefix(skill.body, "Find out, change nothing.") && !strings.contains(index(seat), "scout"), missing)
	own := fmt.tprintf("%s/work/scout.md", o.memory)
	testing.expect(t, os.write_entire_file(own, "---\nname: scout\nmodel: fake/small\neffort: low\n---\nLook my way.") == nil)
	skill, missing = role(seat, "scout")
	testing.expect(t, missing == "" && skill.body == "Look my way." && skill.model == "fake/small" && skill.effort == "low", missing)
	// Kept anew by the agent, it stays on the model its person gave it.
	eval(seat, {run = `nc.skill("scout", "Looks.", "Look about.", topic = "work")`})
	skill, _ = role(seat, "scout")
	testing.expect(t, skill.body == "Look about." && skill.model == "fake/small", fmt.tprint(skill))
}

@(test)
a_fork_keeps_what_it_defines_to_itself :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-fork-*", context.allocator)
	defer os.remove_all(root)
	heard: Heard
	o, seat := launch(t, root, &heard)
	eval(seat, {define = "one :: 1"})
	fork := sit(o, root)
	fork.forked = true
	testing.expect(t, strings.contains(eval(fork, {define = "one :: 2"}), "a fork cannot change it"))
	testing.expect(t, strings.contains(eval(fork, {define = "two :: one + 1"}), "in this fork alone"))
	testing.expect_value(t, eval(fork, {run = "nc.print(two)"}), "2\n")
	testing.expect(t, strings.contains(eval(seat, {run = "nc.print(two)"}), "Undeclared name"))
	testing.expect(t, strings.contains(eval(fork, {run = `nc.forget("one")`}), "this is a fork"))
	own, _ := own_definitions(fork)
	testing.expect_value(t, len(own), 1)
}

@(test)
starts_that_die_early_lead_to_one_that_loads_nothing :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-start-*", context.allocator)
	defer os.remove_all(root)
	os.make_directory_all(fmt.tprintf("%s/odin", root))
	testing.expect(t, !begin_launch(root) && !begin_launch(root) && begin_launch(root))
	o, _, problem := create(root, pristine = true)
	testing.expect_value(t, problem, "")
	settled(o.root)
	testing.expect(t, !begin_launch(root))
}

// A repository on disk stands for one on the web: git is told so by its config.
@(test)
a_cell_from_the_hub_is_checked_before_it_is_here :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-hub-*", context.allocator)
	defer os.remove_all(root)
	heard: Heard
	o, _ := launch(t, root, &heard)
	far := fmt.tprintf("%s/far", root)
	os.make_directory_all(fmt.tprintf("%s/tools/lsp", far))
	_ = os.write_entire_file(fmt.tprintf("%s/tools/lsp/cell.json", far), `{"name":"lsp","description":"Checks.","commands":{"lsp":"Checks."}}`)
	_ = os.write_entire_file(fmt.tprintf("%s/tools/lsp/lsp.odin", far), "package lsp\nimport \"nodecode:cell\"\ncommand_lsp :: proc(args: string) -> cell.Answer { return \"ok\" }\n")
	git.commit(far, "one")
	first := git.head(far)
	// As git has a link, which not every system would let this make.
	to, _ := git.run(far, "hash-object", "-w", "tools/lsp/cell.json")
	git.run(far, "update-index", "--add", "--cacheinfo", fmt.tprintf("120000,%s,tools/lsp/link", to))
	git.run(far, "commit", "-q", "-m", "two")
	second := git.head(far)
	os.rename(fmt.tprintf("%s/tools/lsp", far), fmt.tprintf("%s/tools/old", far))
	git.commit(far, "three")

	entry := struct {
		name, commit, path, about: string,
	}{"lsp", second, "tools/lsp", "Checks."}
	put :: proc(o: ^Organism, far: string, entry: $T) -> string {
		sync.guard(&o.lock)
		return install(o, {name = entry.name, git = far, commit = entry.commit, path = entry.path, about = entry.about}, true)
	}
	testing.expect(t, strings.contains(put(o, far, entry), "symbolic link"))
	entry.commit = git.head(far)
	missing := put(o, far, entry)
	testing.expect(t, strings.contains(missing, "no folder tools/lsp"), missing)
	entry.path = "tools/old"
	entry.about = "Something else."
	testing.expect(t, strings.contains(put(o, far, entry), "the index as"))
	entry.commit, entry.path, entry.about = first, "tools/lsp", "Checks."
	testing.expect_value(t, put(o, far, entry), "")
	_, problem := cell_on(o, "lsp")
	testing.expect_value(t, problem, "")
	testing.expect(t, strings.contains(cells_text(o), fmt.tprintf("from %s at %s", far, first[:7])), cells_text(o))

	// Removed, and brought back at its commit by a rollback.
	said: string
	said, problem = cell_remove(o, "lsp")
	testing.expect(t, problem == "" && !strings.contains(cells_text(o), "lsp"), problem, said)
	said, problem = rollback(o, 1)
	testing.expect(t, problem == "" && defines(o, "command_lsp"), problem, said)
	// One edited here is not taken away.
	write(o, "lsp/lsp.odin", "package lsp\n")
	_, problem = cell_remove(o, "lsp")
	testing.expect(t, strings.contains(problem, "was edited here"), problem)
	programs.run({argv = {"chmod", "-R", "u+w", root}})
}
