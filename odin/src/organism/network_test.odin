package organism

import "../../sdk/nc"
import "../http"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:net"
import "core:os"
import "core:strings"
import "core:testing"
import "core:thread"
import "core:time"

// Site answers one connection after another, by the path asked for.
@(private = "file")
Site :: struct {
	socket: net.TCP_Socket,
	heard:  [dynamic]string,
	thread: ^thread.Thread,
}

@(private = "file")
serve :: proc(data: rawptr) {
	site := (^Site)(data)
	context.allocator = runtime.heap_allocator()
	for {
		client, _, err := net.accept_tcp(site.socket)
		if err != nil {
			return
		}
		said: strings.Builder
		chunk: [4096]byte
		for !strings.contains(strings.to_string(said), "\r\n\r\n") {
			n, _ := net.recv_tcp(client, chunk[:])
			if n <= 0 {
				break
			}
			strings.write_bytes(&said, chunk[:n])
		}
		asked := strings.to_string(said)
		append(&site.heard, asked)
		answer := "HTTP/1.1 200 OK\r\nX-Kind: plain\r\nContent-Length: 5\r\n\r\na\n\nb\x00"
		switch {
		case strings.has_prefix(asked, "GET /away "):
			answer = fmt.tprintf("HTTP/1.1 302 Found\r\nLocation: http://localhost:%d/there\r\nContent-Length: 0\r\n\r\n", port_of(site))
		case strings.has_prefix(asked, "GET /round "):
			answer = "HTTP/1.1 302 Found\r\nLocation: round\r\nContent-Length: 0\r\n\r\n"
		case strings.has_prefix(asked, "GET /silent "):
			// The connection stays open: who asked has to give up.
			continue
		case strings.has_prefix(asked, "GET /socket "):
			_, _, rest := strings.partition(asked, "Sec-WebSocket-Key: ")
			key, _, _ := strings.partition(rest, "\r\n")
			// Then the message "hi", and a goodbye of 4004 and "no".
			answer = fmt.tprintf("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n\x81\x02hi\x88\x04\x0f\xa4no", http.websocket_accept(key))
		case strings.has_prefix(asked, "GET /open "):
			_, _, rest := strings.partition(asked, "Sec-WebSocket-Key: ")
			key, _, _ := strings.partition(rest, "\r\n")
			answer = fmt.tprintf("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n", http.websocket_accept(key))
			net.send_tcp(client, transmute([]byte)answer)
			continue
		}
		net.send_tcp(client, transmute([]byte)answer)
		net.close(client)
	}
}

@(private = "file")
port_of :: proc(site: ^Site) -> int {
	at, _ := net.bound_endpoint(site.socket)
	return at.port
}

@(private = "file")
open_site :: proc(t: ^testing.T) -> ^Site {
	site := new(Site)
	err: net.Network_Error
	site.socket, err = net.listen_tcp({net.IP4_Loopback, 0})
	testing.expect_value(t, err, nil)
	site.thread = thread.create_and_start_with_data(site, serve)
	return site
}

@(private = "file")
launch :: proc(t: ^testing.T, root, name, manifest, source, config: string) -> (o: ^Organism, seat: ^Seat, problem: string) {
	o, _, problem = create(root)
	testing.expect_value(t, problem, "")
	start_cells(o, {})
	folder := fmt.tprintf("%s/%s", o.cells_folder, name)
	os.make_directory(folder)
	_ = os.write_entire_file(fmt.tprintf("%s/cell.json", folder), manifest)
	_ = os.write_entire_file(fmt.tprintf("%s/%s.odin", folder, name), source)
	_ = os.write_entire_file(fmt.tprintf("%s/config.jsonc", root), config)
	_, problem = cell_on(o, name)
	return o, sit(o, root), problem
}

@(test)
a_cell_is_held_to_what_its_cell_json_declares :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-declared-*", context.allocator)
	defer os.remove_all(root)
	MANIFEST :: `{"name":"shop","description":"Sells.",
"settings":{"most":{"type":"integer","default":3,"minimum":1,"doc":"how many"},"kinds":{"type":"array","items":{"type":"string"},"default":["a","b"]},
  "key":{"type":"secret","required":true,"doc":"the shop's key"},"note":{"type":"string"},"map":{"default":{"x":1}}},
"tools":{"sell":{"description":"Sells.","parameters":{"type":"object","required":["thing"],"additionalProperties":false,"properties":{
  "thing":{"type":"string","minLength":1},"count":{"type":"integer","default":2,"maximum":9},"price":{"type":"number"},"kind":{"type":"string","enum":["new","old"]},
  "in":{"type":"array","items":{"type":"object","properties":{"box-size":{"type":"number"}}}},"rest":{"type":"object"}}}}},"commands":{"shop":"Its settings"}}`
	SOURCE :: `package shop
import own "declared:shop"
import "core:fmt"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"
tool_sell :: proc(call: own.Sell_Call) -> cell.Answer {
	price, priced := call.price.?
	return fmt.tprintf("%s %d %v %v %v %d %v", call.thing, call.count, priced, price, call.kind == nil, len(call.in_), wire.integer(call.rest, "a"))
}
command_shop :: proc(args: string) -> cell.Answer {
	s := own.settings()
	_ = nc.data()
	return fmt.tprintf("%d %v %s %v %d", s.most, s.kinds, s.key, s.note == nil, wire.integer(s.map_, "x"))
}
`
	o, seat, problem := launch(t, root, "shop", MANIFEST, SOURCE, `{}`)
	testing.expect(t, strings.contains(problem, "cells.shop.key is needed: the shop's key. Name its file with cells.shop.key_file"), problem)
	key_file := fmt.tprintf("%s/key", root)
	_ = os.write_entire_file(key_file, " s3cret\n")
	configured :: proc(o: ^Organism, root, cells: string) -> string {
		_ = os.write_entire_file(fmt.tprintf("%s/config.jsonc", root), fmt.tprintf(`{{"cells": {{"shop": {{%s}}}}}}`, cells))
		_, why := cell_on(o, "shop")
		return why
	}
	for bad in ([][2]string {
		{`"key": "s3cret"`, "has no place in config.jsonc"},
		{`"key_file": "/nowhere"`, "cannot be read from /nowhere"},
		{`"key_file": "/x", "key_env": "Y"`, "is named twice"},
		{`"most": 0, "key_env": "HOME"`, "cells.shop.most must be at least 1, in config.jsonc"},
		{`"most": "3", "key_env": "HOME"`, "cells.shop.most must be an integer, not a string"},
		{`"kinds": ["a", 1], "key_env": "HOME"`, "cells.shop.kinds[1] must be a string"},
		{`"mots": 3`, "cells.shop.mots in config.jsonc is no setting of it; it has key, kinds, map, most, note"},
	}) {
		why := configured(o, root, bad[0])
		testing.expect(t, strings.contains(why, bad[1]), why)
	}
	testing.expect_value(t, configured(o, root, fmt.tprintf(`"key_file": %q, "note": null`, key_file)), "")
	said := command(seat, "shop", "").text
	testing.expect_value(t, said, `3 ["a", "b"] s3cret true 1`)
	// Nobody else is told a secret.
	testing.expect(t, !strings.contains(cell_text(o, "shop"), "s3cret") && strings.contains(cell_text(o, "shop"), "cells.shop.key = (set)"), cell_text(o, "shop"))
	told := eval(seat, {run = `nc.print(nc.setting("shop.key"))`})
	testing.expect(t, strings.contains(told, "is a secret"), told)

	for each in ([][2]string {
		{`{"thing":"hat"}`, "hat 2 false 0 true 0 0"},
		{`{"thing":"hat","count":4.0,"price":2,"kind":"old","in":[{"box-size":1.5}],"rest":{"a":7}}`, "hat 4 true 2 false 1 7"},
		{`{"thing":"hat","count":null}`, "hat 2 false 0 true 0 0"},
		{`{}`, "ERROR, not run: thing is missing"},
		{`{"thing":" "}`, "ERROR, not run: thing must not be empty"},
		{`{"thing":"hat","count":10}`, "ERROR, not run: count must be at most 9"},
		{`{"thing":"hat","kind":"odd"}`, `ERROR, not run: kind must be one of "new", "old"`},
		{`{"thing":"hat","in":[{"box-size":"big"}]}`, "ERROR, not run: in[0].box-size must be a number, not a string"},
		{`{"thing":"hat","cuont":1}`, "ERROR, not run: cuont is not known here; there is count, in, kind, price, rest, thing"},
		{`[1]`, "ERROR, not run: the arguments must be one JSON object"},
	}) {
		answer, known := use(seat, "sell", each[0])
		testing.expect(t, known)
		testing.expect_value(t, answer, each[1])
	}
	stop_cells(o)
}

@(test)
what_cell_json_cannot_mean_is_refused :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	for each in ([][2]string {
		{`{"settings":{"a":{"type":"text"}}}`, `settings.a in cell.json: "text" is no type`},
		{`{"settings":{"a":{"type":"integer","default":"x"}}}`, "the default of settings.a must be an integer, not a string"},
		{`{"settings":{"a":{"type":"secret","default":"x"}}}`, "a secret has no default"},
		{`{"settings":{"a-b":{"default":1},"a_b":{"default":1}}}`, "would both be the field a_b"},
		{`{"tools":{"t":{"description":"d","parameters":{"properties":{"a":{"type":"secret"}}}}}}`, "only a setting can be a secret"},
		{`{"tools":{"t":{"description":"d","parameters":{"properties":{"a":{"type":["string","null"]}}}}}}`, "its type must be one word"},
		{`{"tools":{"t":{"description":"d","parameters":{"properties":{},"required":["a"]}}}}`, `requires "a", which it does not describe`},
		{`{"tools":{"t":{"parameters":{}}}}`, "tools.t in cell.json has no description"},
		{`{"tools":{"t":{"description":"d"}}}`, "needs parameters, a JSON schema, or actions"},
		{`{"tools":{"t":{"description":"d","actions":{"go":{"to":{}}}}}}`, "tools.t.actions.go.to in cell.json needs a type"},
		{`{"tools":{"t":{"description":"d","actions":{"a":{"x":{"type":"string"}},"b":{"x":{"type":"integer"}}}}}}`, "is not what another action's x is"},
		{`{"tools":{"t":{"description":"d","fields":{"y":{"type":"string"}},"actions":{"a":{}}}}}`, "tools.t.fields.y in cell.json is taken by no action"},
		{`{"tools":{"t":{"description":"d","actions":{"a.b":{},"a_b":{}}}}}`, "two parts that would both be t_a_b"},
		{`{"on":["trun"]}`, `there is no "trun", but start, run, stop, call, prompt, news, turn`},
		{`{"on":["run"],"every":{"x":"1s"}}`, "both every and on run"},
		{`{"every":{"x":"soon"}}`, "every.x in cell.json must be a time"},
		{`{"every":{"x":"0s"}}`, "every.x in cell.json must be a time"},
		{`{"settings":{"wait":{"type":"integer"}},"every":{"x":"wait"}}`, "the setting wait must be an integer with a minimum of 1"},
	}) {
		c: Cell
		ok: bool
		c.manifest, ok = wire.parse(each[0])
		testing.expect(t, ok, each[0])
		problem: string
		if _, problem = parts_of(c.manifest); problem == "" {
			_, problem = generated(&c)
		}
		testing.expect(t, strings.contains(problem, each[1]), problem)
	}
}

@(test)
each_action_has_its_own_procedure_and_fields :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-actions-*", context.allocator)
	defer os.remove_all(root)
	MANIFEST :: `{"name":"door","description":"Opens.","settings":{"pause":{"type":"integer","default":3600,"minimum":1}},
"tools":{"door":{"description":"A door.","fields":{"id":{"type":"string","description":"which"}},"actions":{
  "open":{"id":{"required":true},"wide":{"type":"boolean","default":true}},"lock.all":{},"look":{"id":{}}}}},
"every":{"swing":"pause"}}`
	SOURCE :: `package door
import own "declared:door"
import "core:fmt"
import "nodecode:cell"
swings: int
every_swing :: proc() { swings += 1 }
door_open :: proc(call: own.Door_Open) -> cell.Answer { return fmt.tprintf("%s %v", call.id, call.wide) }
door_lock_all :: proc() -> cell.Answer { return "locked" }
`
	o, seat, problem := launch(t, root, "door", MANIFEST, SOURCE, `{}`)
	testing.expect(t, strings.contains(problem, "door.odin now has door_look\nstill to be written, where unimplemented() stands: door_look."), problem)
	path := fmt.tprintf("%s/door/door.odin", o.cells_folder)
	written, _ := os.read_entire_file(path, context.allocator)
	testing.expect_value(t, string(written), SOURCE + "\ndoor_look :: proc(call: own.Door_Look) -> cell.Answer {\n\tunimplemented()\n}\n")
	_ = os.write_entire_file(path, SOURCE + "door_look :: proc(call: own.Door_Look) -> string { return \"\" }\n")
	_, problem = cell_on(o, "door")
	testing.expect(t, strings.contains(problem, "cell.json gives the parts these forms:") && strings.contains(problem, "\ndoor_look :: proc(call: own.Door_Look) -> cell.Answer"), problem)
	_ = os.write_entire_file(path, SOURCE + "door_look :: proc(call: own.Door_Look) -> cell.Answer { return cell.wrong(\"%s is dark\", call.id.? or_else \"it\") }\nhook_turn :: proc(turn: string) -> string { return \"\" }\n")
	_, problem = cell_on(o, "door")
	testing.expect(t, strings.contains(problem, "nodecode calls no hook_turn in a cell"), problem)
	_ = os.write_entire_file(path, SOURCE + "door_look :: proc(call: own.Door_Look) -> cell.Answer { return cell.wrong(\"%s is dark\", call.id.? or_else \"it\") }\n")
	_, problem = cell_on(o, "door")
	testing.expect_value(t, problem, "")
	testing.expect_value(t, tools(o)[0].schema, `{"additionalProperties":false,"properties":{"action":{"enum":["lock.all","look","open"],"type":"string"},"id":{"description":"for look, open (needed): which","type":"string"},"wide":{"default":true,"description":"for open","type":"boolean"}},"required":["action"],"type":"object"}`)
	for each in ([][2]string {
		{`{"action":"open","id":"front"}`, "front true"},
		{`{"action":"open","id":"front","wide":false}`, "front false"},
		{`{"action":"lock.all","id":null}`, "locked"},
		{`{"action":"look"}`, "ERROR: it is dark"},
		{`{"action":"open"}`, "ERROR, not run: action open: id is missing"},
		{`{"action":"look","wide":true}`, "ERROR, not run: action look: wide is not known here; there is id"},
		{`{"action":"burn"}`, `ERROR, not run: action must be one of "lock.all", "look", "open"`},
		{`{}`, "ERROR, not run: action is missing"},
	}) {
		answer, _ := use(seat, "door", each[0])
		testing.expect_value(t, answer, each[1])
	}
	stop_cells(o)
}

// The author gives cell.json alone; the rest is written, asked for and tried.
@(test)
a_cell_is_held_to_its_examples :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-examples-*", context.allocator)
	defer os.remove_all(root)
	MANIFEST :: `{"name":"till","description":"Counts money.","tools":{"till":{"description":"A till.","actions":{
  "add":{"cents":{"type":"integer","required":true}},"total":{}}}},"commands":{"till":"What is in it"},"on":["start","stop","call"],
"examples":[
  {"tool":"till","call":{"action":"add","cents":5},"answer":"5"},
  {"tool":"till","call":{"action":"add","cents":7},"answer":"12"},
  {"tool":"till","call":{"action":"add","cents":-1},"wrong":"less than nothing"},
  {"tool":"till","call":{"action":"total"},"answer":"12"},
  {"on":"call","call":{"tool":"eval","arguments":{"run":"rob()"}},"answer":"no robbing"},
  {"on":"call","call":{"tool":"eval","arguments":{"run":"x"}},"answer":""}
]}`
	o, _, _ := create(root)
	start_cells(o, {request = alone})
	folder := fmt.tprintf("%s/till", o.cells_folder)
	path := fmt.tprintf("%s/till.odin", folder)
	os.make_directory(folder)
	_ = os.write_entire_file(fmt.tprintf("%s/cell.json", folder), MANIFEST)
	_, problem := cell_on(o, "till")
	testing.expect(t, strings.contains(problem, "till.odin now has till_add, till_total, command_till, on_start, on_stop, on_call"), problem)
	written, _ := os.read_entire_file(path, context.allocator)
	testing.expect(t, strings.has_prefix(string(written), "// Counts money.\npackage till\n\nimport own \"declared:till\"\nimport \"nodecode:cell\"\n\ntill_add :: proc(call: own.Till_Add) -> cell.Answer {\n\tunimplemented()\n}\n"), string(written))
	// What was written stands as it is, and is not written twice.
	_, problem = cell_on(o, "till")
	again, _ := os.read_entire_file(path, context.allocator)
	testing.expect(t, string(again) == string(written) && strings.contains(problem, "still to be written, where unimplemented() stands: till_add, till_total, command_till, on_start, on_stop, on_call."), problem)

	HEAD :: `package till
import own "declared:till"
import "core:fmt"
import "core:os"
import "core:strings"
import "nodecode:cell"
import "nodecode:nc"
total: int
kept: string
on_start :: proc() {
	kept = strings.clone(fmt.tprintf("%s/total", nc.data()))
	nc.notice(nc.session())
}
on_stop :: proc() {}
command_till :: proc(args: string) -> cell.Answer { return fmt.tprintf("%d %v", total, os.exists(kept)) }
till_total :: proc() -> cell.Answer { return fmt.tprint(total) }
`
	CALL :: "on_call :: proc(call: cell.Call) -> string { return \"no robbing\" if strings.contains(call.arguments, \"rob\") else \"\" }\n"
	ADD :: `till_add :: proc(call: own.Till_Add) -> cell.Answer {
	if call.cents < 0 { return cell.wrong("%d is less than nothing", call.cents) }
	total += call.cents
	_ = os.write_entire_file(kept, fmt.tprint(total))
	return fmt.tprint(total)
}
`
	turn :: proc(t: ^testing.T, o: ^Organism, path, source: string) -> string {
		_ = os.write_entire_file(path, source)
		said, problem := cell_on(o, "till")
		return problem if problem != "" else said
	}
	// Each compiles, and is wrong.
	set, _ := strings.replace_all(ADD, "total +=", "total =")
	said := turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, set))
	testing.expect(t, strings.contains(said, "2 of its 6 examples in cell.json are not met:\ntill {\"action\":\"add\",\"cents\":7}\n  is to answer \"12\", and it answered \"7\"") && !strings.contains(said, "goes on"), said)
	said = turn(t, o, path, fmt.tprintf("%s%son_call :: proc(call: cell.Call) -> string {{ return \"\" }}\n", HEAD, ADD))
	testing.expect(t, strings.contains(said, "1 of its 6 examples") && strings.contains(said, "is to answer \"no robbing\", and it let the call run"), said)
	crash, _ := strings.replace_all(ADD, "total += call.cents", "assert(call.cents < 6)")
	said = turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, crash))
	testing.expect(t, strings.contains(said, "it failed: ") && strings.contains(said, "till.odin("), said)
	// And these the compiler knows.
	dropped, _ := strings.replace_all(ADD, "{ return cell.wrong(\"%d is less than nothing\", call.cents) }", "{ cell.wrong(\"less\") }")
	said = turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, dropped))
	testing.expect(t, strings.contains(said, "requires that its results must be handled"), said)
	unused, _ := strings.replace_all(ADD, "	total +=", "	after := total + call.cents\n	total +=")
	said = turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, unused))
	testing.expect(t, strings.contains(said, "'after' declared but not used"), said)

	said = turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, ADD))
	testing.expect_value(t, said, "till is on\nWhat it does was not checked for command_till: no example in cell.json says what they are to answer")
	// What the examples did is not there: neither the variables nor the data.
	seat := sit(o, root)
	answer := command(seat, "till", "").text
	testing.expect_value(t, answer, "0 false")
	// One that no longer does what it is to does not take its place.
	said = turn(t, o, path, fmt.tprintf("%s%s%s", HEAD, CALL, set))
	testing.expect(t, strings.contains(said, "The one that ran goes on"), said)
	answer, _ = use(seat, "till", `{"action":"add","cents":3}`)
	testing.expect_value(t, answer, "3")
	stop_cells(o)
}

// What a cell is to do is agreed on in words that come from its cell.json, and a
// cell.json that says something else is not turned on.
@(test)
a_cell_is_agreed_on_before_it_is_written :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-agreed-*", context.allocator)
	defer os.remove_all(root)
	MANIFEST :: `{"name":"till","description":"Counts money.","settings":{"key":{"type":"secret","required":true}},
"tools":{"till":{"description":"A till.","actions":{"add":{"cents":{"type":"integer","required":true},"note":{"type":"string"}},"total":{}}}},
"commands":{"till":"What is in it"},"on":["start","call"],"every":{"count":"10m"},
"examples":[
  {"tool":"till","call":{"action":"add","cents":-1,"note":"a gift"},"wrong":"less than nothing"},
  {"command":"till","args":"","answer":"0"},
  {"on":"call","call":{"tool":"eval","arguments":{"run":"rob()"}},"answer":"no robbing"}
]}`
	WORDS :: `Counts money.

You can type
  /till: What is in it

I can use
  till add (cents, note)
  till total

By itself
  looks at every tool call before it runs, and may stop it
  count, every 10m

You can set
  key, a secret, which it needs

It is turned on only when
  till add, cents -1, note a gift: refuses with "less than nothing"
  /till: says "0"
  before eval, run rob(): stops it with "no robbing"

Nothing checks
  till total
  count, which goes by the clock`
	Operator :: struct {
		asked:  [dynamic]string,
		answer: string,
	}
	operator: Operator
	o, _, _ := create(root)
	start_cells(o, {})
	seat := sit(o, root, {data = &operator, request = proc(data: rawptr, cell: string, verb: nc.Verb, arguments: []string, cancel: ^bool) -> (text, problem: string) {
		operator := (^Operator)(data)
		append(&operator.asked, strings.clone(arguments[0]), strings.clone(arguments[1]))
		return strings.clone(operator.answer), ""
	}})
	seat.session = "s"
	folder := fmt.tprintf("%s/till", o.cells_folder)
	manifest := fmt.aprintf("%s/cell.json", folder)
	os.make_directory(folder)
	_ = os.write_entire_file(manifest, MANIFEST)

	prompt := want_cell(seat, "count my money")
	testing.expect(t, strings.has_prefix(prompt, "Make a cell for this: count my money\n"), prompt)
	on, ask := `nc.print(nc.cell_on("till"))`, `nc.print(nc.cell_agree("till"))`
	said := eval(seat, {run = on})
	testing.expect(t, strings.contains(said, "the operator has yet to agree"), said)
	testing.expect(t, !os.exists(fmt.tprintf("%s/till.odin", folder)), "code was written before they agreed")

	said = eval(seat, {run = ask})
	testing.expect(t, strings.contains(said, "nobody answered"), said)
	operator.answer = OTHERWISE
	said = eval(seat, {run = ask})
	testing.expect(t, strings.contains(said, "want it otherwise"), said)
	testing.expect(t, strings.contains(eval(seat, {run = on}), "has yet to agree"))
	operator.answer = AGREED
	said = eval(seat, {run = ask})
	testing.expect(t, strings.contains(said, "they agreed."), said)
	testing.expect_value(t, len(operator.asked), 6)
	testing.expect_value(t, operator.asked[4], "Is this what the cell till is to do?")
	testing.expect_value(t, operator.asked[5], WORDS)
	said = eval(seat, {run = on})
	testing.expect(t, strings.contains(said, "till.odin now has command_till, on_call, on_start, every_count") || strings.contains(said, "till.odin now has till_add"), said)

	// An example that is made to fit the code is seen.
	altered, _ := strings.replace_all(MANIFEST, "less than nothing", "no")
	_ = os.write_entire_file(manifest, altered)
	said = eval(seat, {run = on})
	testing.expect(t, strings.contains(said, "is not what the operator agreed to") && strings.contains(said, "+   till add, cents -1, note a gift: refuses with \"no\"") && strings.contains(said, "-   till add, cents -1, note a gift: refuses with \"less than nothing\""), said)
	// Another session is held to it as well, and what nobody was told of may change.
	second := sit(o, root)
	testing.expect(t, strings.contains(eval(second, {run = on}), "is not what the operator agreed to"))
	altered, _ = strings.replace_all(MANIFEST, "A till.", "A drawer.")
	_ = os.write_entire_file(manifest, altered)
	said = eval(seat, {run = on})
	testing.expect(t, strings.contains(said, "cells.till.key is needed"), said)
	testing.expect(t, strings.contains(eval(seat, {run = ask}), "they agreed to till as it is"))
	testing.expect_value(t, len(operator.asked), 6)
	stop_cells(o)
}

@(test)
a_cell_uses_the_network :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-network-*", context.allocator)
	defer os.remove_all(root)
	site := open_site(t)
	defer net.close(site.socket)
	SOURCE :: `package caller
import "core:fmt"
import "core:strings"
import "nodecode:cell"
import "nodecode:nc"
command_get :: proc(args: string) -> cell.Answer {
	r := nc.http(args, headers = {{"Authorization", "k"}, {"Accept", "x/y"}}, seconds = 2)
	return fmt.tprintf("%d %s %q %s", r.status, nc.header(r, "x-kind"), r.body, r.failure)
}
command_socket :: proc(args: string) -> cell.Answer {
	s, problem := nc.socket_open(args)
	if problem != "" { return problem }
	b: strings.Builder
	for {
		message, open := nc.socket_next(s)
		fmt.sbprintf(&b, "%v %s;", open, message)
		if !open { break }
	}
	fmt.sbprint(&b, nc.socket_send(s, "late"))
	return strings.to_string(b)
}
listening: nc.Socket
command_listen :: proc(args: string) -> cell.Answer {
	problem: string
	listening, problem = nc.socket_open(args)
	return problem
}
command_wait :: proc(args: string) -> cell.Answer {
	message, open := nc.socket_next(listening)
	nc.write_file(args, fmt.tprint(open, message))
	return ""
}
`
	o, seat, problem := launch(t, root, "caller", `{"name":"caller","description":"Calls.","commands":{"get":"g","socket":"s","listen":"l","wait":"w"}}`, SOURCE, `{}`)
	testing.expect_value(t, problem, "")
	ask :: proc(seat: ^Seat, name: string, site: ^Site, path: string) -> string {
		return command(seat, strings.trim_prefix(name, COMMAND_PREFIX), fmt.tprintf("http://127.0.0.1:%d%s", port_of(site), path)).text
	}
	testing.expect_value(t, ask(seat, "command_get", site, "/a"), `200 plain "a\n\nb\x00" `)
	testing.expect(t, strings.contains(site.heard[0], "Authorization: k"), site.heard[0])
	// What was sent to one host is not another's.
	testing.expect_value(t, ask(seat, "command_get", site, "/away"), `200 plain "a\n\nb\x00" `)
	there := site.heard[len(site.heard) - 1]
	testing.expect(t, strings.has_prefix(there, "GET /there ") && !strings.contains(there, "Authorization") && strings.contains(there, "x/y"), there)
	testing.expect(t, strings.contains(ask(seat, "command_get", site, "/round"), "redirects without end"))
	silent := ask(seat, "command_get", site, "/silent")
	testing.expect(t, strings.has_prefix(silent, `0  "" `) && len(silent) > 6, silent)

	testing.expect_value(t, ask(seat, "command_socket", site, "/socket"), "true hi;false 4004 no;false")
	testing.expect(t, strings.contains(ask(seat, "command_socket", site, "/a"), "it answered 200"))
	refused_ := eval(seat, {run = fmt.tprintf(`_, _ = nc.socket_open("http://127.0.0.1:%d/open")`, port_of(site))})
	testing.expect(t, strings.contains(refused_, "only a cell can hold a WebSocket"), refused_)

	// Turned off, a cell's sockets end, whoever waits in them.
	testing.expect_value(t, ask(seat, "command_listen", site, "/open"), "")
	file := fmt.aprintf("%s/ended", root)
	Waiter :: struct {
		seat: ^Seat,
		file: string,
	}
	waiter := Waiter{seat, file}
	other := thread.create_and_start_with_poly_data(&waiter, proc(w: ^Waiter) {
		context.allocator = runtime.heap_allocator()
		command(w.seat, "wait", w.file)
	})
	time.sleep(200 * time.Millisecond)
	started := time.tick_now()
	stop_cells(o)
	thread.join(other)
	testing.expect(t, time.tick_since(started) < 3 * time.Second)
	ended, _ := os.read_entire_file(file, context.allocator)
	testing.expect_value(t, string(ended), "false 0 ")

	// An evaluation that is stopped does not wait for its answer.
	started = time.tick_now()
	stopped := eval(seat, {run = fmt.tprintf(`_ = nc.http("http://127.0.0.1:%d/silent", seconds = 60)`, port_of(site)), yield_ms = 200})
	testing.expect(t, strings.contains(stopped, "running in the background"), stopped)
	testing.expect(t, interrupt(seat, 1) || interrupt(seat, 2) || interrupt(seat, 3))
	testing.expect(t, time.tick_since(started) < 10 * time.Second)
}
