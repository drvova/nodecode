package organism

import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
@(require) import "core:strconv"
import "core:strings"
import "core:testing"
import "core:time"

@(private = "file")
JOBS :: `// Runs jobs. Second sentence.
package jobs

import "core:fmt"
import "core:strings"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"

Often :: enum {Hourly, Twice_A_Day}

MOST :: 7

Rule :: struct {
	id:    string,
	gated: bool,
}

Settings :: struct {
	failures: int      ` + "`" + `default:"3" minimum:"1" doc:"in a row that pause a job"` + "`" + `,
	often:    Often    ` + "`" + `default:"twice_a_day" doc:"how often one runs"` + "`" + `,
	key:      string   ` + "`" + `secret:"yes" env:"NC_JOBS_KEY" doc:"from jobs.example"` + "`" + `,
	folders:  []string ` + "`" + `doc:"where"` + "`" + `,
	rules:    []Rule   ` + "`" + `doc:"yours"` + "`" + `,
	pause:    int      ` + "`" + `default:"3600" minimum:"1" doc:"seconds between looks"` + "`" + `,
}

// What the tool is for.
// id: which job
@(tool = "jobs")
ABOUT :: "Keeps jobs. " +
	"Use it for what is to be done later."

names: [dynamic]string

@(on = "start")
begin :: proc() {
	clear(&names)
}

// Lists the jobs, the newest last.
// Shown to whoever asks.
// example: -> nothing
@(command = "jobs", tool = "jobs list")
list :: proc() -> cell.Answer {
	s := cell.settings(Settings)
	return fmt.tprintf("%s; %d %v %d %v", strings.join(names[:], " ", context.temp_allocator) if len(names) > 0 else "nothing", s.failures, s.often, len(s.folders), s.rules)
}

// Adds a job.
// name (1..): what it is called
// days (1..30): how long it stays,
//   from now
// prompt: what is done
// example: "tea time" days=2 make tea -> tea time Hourly 2
// wrong: tea often=99 -> often must be hourly or twice_a_day
@(command = "jobs add", tool = "jobs add")
add_job :: proc(name: string, often := Often.Hourly, days: Maybe(int) = nil, wait := 5 * time.Minute, prompt := "") -> cell.Answer {
	append(&names, strings.clone(name))
	return fmt.tprintf("%s %v %d %v %s", name, often, days.? or_else MOST, wait, prompt)
}

// Stops one.
// wrong: none -> no job
@(command = "jobs stop", tool = "jobs stop")
stop :: proc(id: string, count := MOST) -> cell.Answer {
	return cell.wrong("no job %s, of %d", id, count)
}

// Asks the model.
@(command = "jobs ask")
ask :: proc(question: string) -> cell.Reply {
	if question == "nothing" {
		return cell.wrong("that is no question")
	}
	return cell.Prompt{fmt.tprintf("/jobs ask %s", question), "facts"}
}

// Leads there.
@(command = "leave")
leave :: proc() -> cell.Reply {
	return cell.Go{"s-1", "gone"}
}

// Counts texts.
@(tool = "count_all")
count_all :: proc(texts: []string, rules: []Rule = nil, any_json: wire.Value = nil, often: Maybe(Often) = nil) -> cell.Answer {
	return fmt.tprintf("%d %v", len(texts), rules) if often == nil else fmt.tprint(often)
}

@(every = "pause")
look :: proc() {}

// example: eval {"run": "rob()"} -> no robbing
// example: eval {"run": "x"} ->
@(on = "call")
judge :: proc(call: cell.Call) -> string {
	return "no robbing" if strings.contains(call.arguments, "rob") else ""
}

// tell has nothing to do with nodecode.
tell :: proc() { nc.print("x") }
`

@(private = "file")
launched :: proc(root, name, source: string) -> (o: ^Organism, seat: ^Seat, problem: string) {
	o, _, _ = create(root)
	start_cells(o, {request = alone})
	written(o, name, source)
	_, problem = cell_on(o, name)
	return o, sit(o, root), problem
}

@(private = "file")
written :: proc(o: ^Organism, name, source: string) {
	os.make_directory(fmt.tprintf("%s/%s", o.cells_folder, name))
	_ = os.write_entire_file(fmt.tprintf("%s/%s/%s.odin", o.cells_folder, name, name), source)
}

// The procedures alone say what the cell is, to the model, the operator and the host.
@(test)
a_cell_is_its_procedures :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-typed-*", context.allocator)
	defer os.remove_all(root)
	source, _ := strings.replace_all(JOBS, `import "nodecode:nc"`, "import \"nodecode:nc\"\nimport \"nodecode:wire\"")
	o, seat, problem := launched(root, "jobs", source)
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	c := cell_named(o, "jobs")
	testing.expect_value(t, c.about, "Runs jobs")
	testing.expect_value(t, strings.join(c.names, " "), "on_start every_look on_call tool_jobs command_jobs command_leave tool_count_all")
	testing.expect_value(t, usage(c, "jobs"), `/jobs: Lists the jobs, the newest last
/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job
/jobs stop ID [COUNT]: Stops one
/jobs ask QUESTION: Asks the model`)
	for tool in tools(o) {
		switch tool.name {
		case "jobs":
			testing.expect_value(t, tool.about, "Keeps jobs. Use it for what is to be done later.")
			testing.expect_value(t, tool.schema, `{"additionalProperties":false,"properties":{"action":{"enum":["add","list","stop"],"type":"string"},"count":{"default":7,"description":"for stop","type":"integer"},"days":{"description":"for add: how long it stays, from now","maximum":30,"minimum":1,"type":"integer"},"id":{"description":"for stop (needed): which job","type":"string"},"name":{"description":"for add (needed): what it is called","minLength":1,"type":"string"},"often":{"default":"hourly","description":"for add","enum":["hourly","twice_a_day"],"type":"string"},"prompt":{"description":"for add: what is done","type":"string"},"wait":{"default":"5m","description":"for add","pattern":"^([0-9]+(ms|s|m|h|d))+$","type":"string"}},"required":["action"],"type":"object"}`)
		case "count_all":
			testing.expect_value(t, tool.about, "Counts texts.")
			testing.expect_value(t, tool.schema, `{"additionalProperties":false,"properties":{"any_json":{},"often":{"enum":["hourly","twice_a_day"],"type":"string"},"rules":{"items":{"additionalProperties":false,"properties":{"gated":{"type":"boolean"},"id":{"type":"string"}},"type":"object"},"type":"array"},"texts":{"items":{"type":"string"},"type":"array"}},"required":["texts"],"type":"object"}`)
		}
	}
	_ = os.write_entire_file(fmt.tprintf("%s/config.jsonc", root), `{"cells": {"jobs": {"often": "hourly", "folders": ["a", "b"], "rules": [{"id": "x"}]}}}`)
	for each in ([][2]string {
		{"", "nothing; 3 Hourly 2 [Rule{id = \"x\", gated = false}]"},
		{"add tea", "tea Hourly 7 5m0s "},
		{`ADD "tea time" often=twice_a_day wait=30s 'don't' do=it  now`, "tea time Twice_A_Day 7 30s 'don't' do=it  now"},
		{"add tea prompt=x days=3", "tea Hourly 3 5m0s x"},
		{"add", "name is missing\n/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job"},
		{"add tea often=sometimes", "often must be hourly or twice_a_day, not sometimes\n/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job"},
		{"add tea days=99", "days must be at most 30\n/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job"},
		{"add tea days=x", "days must be a whole number, not x\n/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job"},
		{"add tea wait=soon", "wait must be a time such as 30s, 5m or 1h, not soon\n/jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job"},
		{"stop a", "no job a, of 7"},
		{"stop a 2 more", "\"more\" is more than it takes\n/jobs stop ID [COUNT]: Stops one"},
	}) {
		testing.expect_value(t, command(seat, "jobs", each[0]).text, each[1])
	}
	lost := command(seat, "jobs", "dance now")
	testing.expect(t, lost.wrong && strings.has_prefix(lost.text, "there is no /jobs dance now\n/jobs: Lists"), lost.text)
	testing.expect_value(t, command(seat, "jobs", "ask why?"), Outcome{prompt = "/jobs ask why?", facts = "facts"})
	testing.expect_value(t, command(seat, "jobs", "ask nothing"), Outcome{text = "that is no question", wrong = true})
	testing.expect_value(t, command(seat, "leave", ""), Outcome{text = "gone", session = "s-1"})
	for each in ([][3]string {
		{"jobs", `{"action":"add","name":"a","days":null,"prompt":"p"}`, "a Hourly 7 5m0s p"},
		{"jobs", `{"action":"add"}`, "ERROR, not run: action add: name is missing"},
		{"jobs", `{"action":"add","name":" "}`, "ERROR, not run: action add: name must not be empty"},
		{"jobs", `{"action":"add","name":"a","wait":"soon"}`, "ERROR, not run: action add: wait must be a time such as 30s, 5m or 1h"},
		{"jobs", `{"action":"add","name":"a","days":31}`, "ERROR, not run: action add: days must be at most 30"},
		{"count_all", `{"texts":["a","b"],"rules":[{"id":"r","gated":true}]}`, "2 [Rule{id = \"r\", gated = true}]"},
		{"count_all", `{"texts":[],"often":"twice_a_day"}`, "Twice_A_Day"},
		{"count_all", `{"texts":[],"rules":[{"name":"r"}]}`, "ERROR, not run: rules[0].name is not known here; there is gated, id"},
	}) {
		answer, _ := use(seat, each[0], each[1])
		testing.expect_value(t, answer, each[2])
	}
	for offered in commands(o) {
		if offered.name == "jobs" {
			testing.expect_value(t, len(offered.words), 3)
			testing.expect_value(t, offered.words[0], [2]string{"add", "Adds a job"})
			testing.expect_value(t, offered.about, "Lists the jobs, the newest last")
		}
	}
	testing.expect_value(t, in_words(c), `Runs jobs

You can type
  /jobs: Lists the jobs, the newest last
  /jobs add NAME [often=hourly|twice_a_day] [days=N] [wait=30s] [PROMPT]: Adds a job
  /jobs stop ID [COUNT]: Stops one
  /jobs ask QUESTION: Asks the model
  /leave: Leads there

I can use
  count_all (any_json, often, rules, texts)
  jobs add (days, name, often, prompt, wait)
  jobs list
  jobs stop (count, id)

By itself
  looks at every tool call before it runs, and may stop it
  look, every pause

You can set
  failures
  folders
  key, a secret
  often
  pause
  rules

It is turned on only when
  /jobs: says "nothing"
  /jobs add "tea time" days=2 make tea: says "tea time Hourly 2"
  /jobs add tea often=99: refuses with "often must be hourly or twice_a_day"
  /jobs stop none: refuses with "no job"
  before eval, run rob(): stops it with "no robbing"
  before eval, run x: lets it run

Nothing checks
  look, which goes by the clock
  /jobs ask
  /leave
  count_all`)

	// It is not asked of the compiler again until a file of it changes.
	kept := o.compiler
	o.compiler = "/nowhere"
	again := read_cell(o, "jobs")
	testing.expect(t, again.problem == "" && again.key == c.key, again.problem)
	o.compiler = kept
}

// What a declaration cannot serve is refused with its place and what to write.
@(test)
a_declaration_that_cannot_serve_is_refused :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-typed-*", context.allocator)
	defer os.remove_all(root)
	o, _, _ := create(root)
	HEAD :: "// Does x.\npackage x\nimport \"nodecode:cell\"\nimport \"core:time\"\n_ :: time.Second\n_ :: cell.wrong\n"
	for each in ([][2]string {
		{"package x\n", "x.odin needs a comment above its package line"},
		{HEAD + "command_x :: proc() {}\n", `x.odin(7): nothing calls command_x. Without a cell.json a procedure is a part of the cell by its attribute, here @(command = "x")`},
		{HEAD + "@(command = \"x\") a :: proc() -> cell.Answer { return \"\" }\n", "x.odin(7): a needs a comment above it that says what it does"},
		{HEAD + "// A.\n@(command = \"x\") a :: proc() {}\n", "x.odin(8): a must answer with one cell.Answer, or a string"},
		{HEAD + "// A.\n@(tool = \"x\") a :: proc() -> cell.Reply { return \"\" }\n", "a cell.Reply only as a command that is no tool"},
		{HEAD + "// A.\n@(command = \"x\") a :: proc(at: ^int) -> cell.Answer { return \"\" }\n", "x.odin(8): at of a: there are no words for its type. Use string"},
		{HEAD + "// A.\n@(command = \"x\") a :: proc(at: map[string]int) -> cell.Answer { return \"\" }\n", "x.odin(8): at of a: there are no words for its type"},
		{HEAD + "// A.\n@(command = \"x\") a :: proc(n := len(\"abc\")) -> cell.Answer { return \"\" }\n", `x.odin(8): n of a: its default, len("abc"), must be a literal of its type`},
		{HEAD + "// A.\n// m: what\n@(command = \"x\") a :: proc(n: int) -> cell.Answer { return \"\" }\n", `x.odin(9): the comment says what "m" is, and there is no parameter of that name`},
		{HEAD + "// A.\n// n (1..9): what\n@(command = \"x\") a :: proc(n: string) -> cell.Answer { return \"\" }\n", "x.odin(9): n is a text, and has a least length only: n (1..): …"},
		{HEAD + "// A.\n// example: 3\n@(command = \"x\") a :: proc(n: int) -> cell.Answer { return \"\" }\n", `x.odin(9): "example: 3" needs what it is to answer`},
		{HEAD + "// A.\n// example: b -> c\n@(command = \"x\") a :: proc(n: int) -> cell.Answer { return \"\" }\n", `x.odin(9): the example "/x b": n must be a whole number, not b`},
		{HEAD + "// A.\n@(command = \"x\") a :: proc() -> cell.Answer { return \"\" }\n// B.\n@(command = \"x\") b :: proc() -> cell.Answer { return \"\" }\n", "x.odin(10): a and b are both /x"},
		{HEAD + "// A.\n@(tool = \"x go\") a :: proc() -> cell.Answer { return \"\" }\n", `the tool x has actions, and nothing says what it is for: @(tool = "x") NAME :: "what`},
		{HEAD + "@(tool = \"x\") A :: \"a\"\n", `the tool x has a description, and no procedure with @(tool = "x ACTION")`},
		{HEAD + "@(tool = \"x\") A :: \"a\"\n// A.\n@(tool = \"x go\") a :: proc(n: int) -> cell.Answer { return \"\" }\n// B.\n@(tool = \"x by\") b :: proc(n: string) -> cell.Answer { return \"\" }\n", "x.actions.go.n is not what another action's n is"},
		{HEAD + "@(on = \"noon\") a :: proc() {}\n", `x.odin(7): there is no event "noon", but start, run`},
		{HEAD + "@(on = \"turn\") a :: proc() {}\n", "x.odin(7): a must be proc(turn: cell.Turn)"},
		{HEAD + "@(on = \"turn\") a :: proc(t: cell.Turn) {}\n@(on = \"turn\") b :: proc(t: cell.Turn) {}\n", "x.odin(8): a and b are both for turn"},
		{HEAD + "@(every = \"soon\") a :: proc() {}\n", "every.a must be a time like"},
		{HEAD + "@(every = \"5s\") a :: proc() {}\n@(on = \"run\") b :: proc() {}\n", "it has both an every and an on run"},
		{HEAD + "@(every = \"5s\", private) a :: proc() {}\n", "x.odin(7): it is private, so nodecode cannot call it"},
		{HEAD + "Settings :: struct { a: int }\n", "x.odin(7): the setting a needs a doc"},
		{HEAD + "Settings :: struct { a: int `default:\"b\" doc:\"d\"` }\n", "x.odin(7): Settings.a: default:\"b\" is not JSON"},
		{HEAD + "Settings :: struct { a: int `default:\"3\" minimum:\"one\" doc:\"d\"` }\n", "x.odin(7): Settings.a: minimum:\"one\" is no number"},
		{HEAD + "// A.\n// n (1..9): what\n@(command = \"x\") a :: proc(n := 0) -> cell.Answer { return \"\" }\n", "x.odin(9): n of a: its default must be at least 1"},
		{HEAD + "@(private)\nSettings :: struct { a: int `doc:\"d\"` }\n", "Settings has nothing that nodecode can read: it is private"},
		{HEAD + "Settings :: struct { a: int `defualt:\"3\" doc:\"d\"` }\n", "x.odin(7): Settings.a: its tag says defualt, and a tag can say default, doc"},
		{HEAD + "Settings :: struct { a: enum {B, C} `doc:\"d\"` }\n", "x.odin(7): Settings.a: without a default nothing would tell"},
		{HEAD + "// A.\n@(comand = \"x\") a :: proc() -> cell.Answer { return \"\" }\n", "x/x.odin(8:"},
		{HEAD + "// A.\n@(command = \"x\") a :: proc() -> cell.Answer { return 3 }\n", "x/x.odin(8:"},
	}) {
		written(o, "x", each[0])
		c := read_cell(o, "x")
		testing.expect(t, strings.contains(c.problem, each[1]), fmt.tprintf("%s\n   for %s", c.problem, each[0]))
		drop_cell(c)
	}
	// Signatures alone are enough to agree on.
	written(o, "x", HEAD + "// Says a.\n@(command = \"x\") a :: proc(n: int) -> cell.Answer { unimplemented() }\n")
	c := read_cell(o, "x")
	defer drop_cell(c)
	testing.expect_value(t, c.problem, "")
	testing.expect_value(t, strings.join(c.unwritten, " "), "a")
	testing.expect_value(t, in_words(c), "Does x\n\nYou can type\n  /x N: Says a\n\nNothing checks\n  /x")
	// What may be left out may say so, an enum's name too.
	written(o, "y", "// Does y.\npackage y\nimport \"nodecode:cell\"\n// Says a.\n@(command = \"y\") a :: proc(how: Maybe(enum {On, Off}) = nil) -> cell.Answer { unimplemented() }\n")
	may := read_cell(o, "y")
	defer drop_cell(may)
	testing.expect_value(t, may.problem, "")
	testing.expect_value(t, usage(may, "y"), "/y [on|off]: Says a")
}

// The manual's example is a cell as it stands, and does what the manual says of it.
@(test)
the_example_of_the_manual_is_a_cell :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-manual-*", context.allocator)
	defer os.remove_all(root)
	_, _, rest := strings.partition(MANUAL[0][1], "```odin\n")
	source, _, _ := strings.partition(rest, "```")
	o, seat, problem := launched(root, "weather", source)
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	c := cell_named(o, "weather")
	testing.expect_value(t, c.about, "Tells the weather of the cities you watch")
	testing.expect_value(t, len(c.examples), 3)
	testing.expect_value(t, usage(c, "weather"), "/weather watch CITY [DAYS]: Watches the weather of a city\n/weather: Lists the cities")
	testing.expect_value(t, command(seat, "weather", "watch Bergen").text, "Bergen for 3 days")
	testing.expect_value(t, command(seat, "weather", "").text, "Bergen")
	said, _ := use(seat, "weather", `{"action":"watch","city":"Oslo","days":31}`)
	testing.expect(t, strings.contains(said, "days must be at most 30"), said)
}

@(test)
the_example_for_a_person_is_a_cell :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-manual-*", context.allocator)
	defer os.remove_all(root)
	_, _, rest := strings.partition(#load("../../CELLS.md", string), "```odin\n")
	source, _, _ := strings.partition(rest, "```")
	o, seat, problem := launched(root, "tea", source)
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, command(seat, "tea", "add").text, "name is missing\n/tea add NAME [STEEPS]: Puts one on")
	testing.expect_value(t, command(seat, "tea", "add green").text, "green in 4m0s")
}

@(test)
a_sentence_ends_at_its_period :: proc(t: ^testing.T) {
	for each in ([][2]string {
		{"Lists the jobs. The newest is last.", "Lists the jobs"},
		{"Adds one: NAME [--env KEY]... WORDS, or NAME https://...", "Adds one: NAME [--env KEY]... WORDS, or NAME https://..."},
		{"Adds one... or two. Then stops.", "Adds one... or two"},
		{"", ""},
	}) {
		testing.expect_value(t, first_sentence(each[0]), each[1])
	}
}

// What is known of a cell stays as it was read, whatever came into temporary memory since.
@(test)
what_is_read_of_a_cell_lasts :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-lasts-*", context.allocator)
	defer os.remove_all(root)
	o, _, _ := create(root)
	told :: proc(c: ^Cell) -> string {
		return fmt.aprint(c.about, c.names, c.acts, c.parts, c.examples, encoded(c.manifest))
	}
	for b in BUNDLED {
		testing.expect_value(t, write_bundled(b, fmt.tprintf("%s/%s", o.cells_folder, b.name)), "")
		c := read_cell(o, b.name)
		testing.expect_value(t, c.problem, "")
		before := told(c)
		free_all(context.temp_allocator)
		for _ in 0 ..< 64 {
			over, _ := make([]u8, 16 << 10, context.temp_allocator)
			for &each in over {
				each = '#'
			}
		}
		testing.expectf(t, told(c) == before, "%s is told otherwise", b.name)
	}
}

// An example that says what is usual holds for who set it otherwise, and nothing of theirs is reached.
@(test)
examples_are_tried_with_the_usual_settings :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-usual-*", context.allocator)
	defer os.remove_all(root)
	_ = os.write_entire_file(fmt.tprintf("%s/key", root), "k-1")
	_ = os.write_entire_file(fmt.tprintf("%s/config.jsonc", root), strings.concatenate({`{"cells": {"watch": {"places": ["mine"], "key_file": `, wire.quoted(fmt.tprintf("%s/key", root)), `, "who": "me"}}}`}))
	o, seat, problem := launched(root, "watch", `// Watches places.
package watch

import "core:fmt"
import "nodecode:cell"
import "nodecode:nc"

Settings :: struct {
	places: []string ` + "`" + `default:"[]" doc:"what is watched"` + "`" + `,
	key:    string   ` + "`" + `secret:"yes" doc:"for the places"` + "`" + `,
	who:    string   ` + "`" + `required:"yes" doc:"who watches"` + "`" + `,
}

// Shows them.
// example: -> [] "" me []
@(command = "watch")
show :: proc() -> cell.Answer {
	set := cell.settings(Settings)
	return fmt.tprintf("%v %q %s %s", set.places, set.key, set.who, nc.setting("places"))
}
`)
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, command(seat, "watch", "").text, `["mine"] "k-1" me ["mine"]`)
}

// Who reads why a call failed knows its procedure by the author's name, and what it was held to.
@(test)
a_call_that_fails_says_what_and_why :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-typed-*", context.allocator)
	defer os.remove_all(root)
	o, seat, problem := launched(root, "x", "// Does x.\npackage x\nimport \"nodecode:cell\"\n// Fails.\n@(command = \"x\") fall :: proc(n: int) -> cell.Answer {\n\ta := []int{1}\n\tfor n < 0 {}\n\treturn \"one\" if a[n] == 1 else \"\"\n}\n")
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	said := command(seat, "x", "3").text
	testing.expect(t, strings.has_prefix(said, "fall: ERROR: x.odin(8:") && strings.contains(said, "3 is out of range"), said)
	c := cell_named(o, "x")
	late, ok := called(seat, c.module, c, "act_fall", `{"n":-1}`, time.Second)
	testing.expect(t, !ok)
	testing.expect_value(t, late, "fall: it had not answered after 1 seconds, and was told to stop")
}

// Each cell that is on, and each that was, holds what was read of it.
@(test)
the_syntax_of_a_cell_is_not_kept :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-typed-*", context.allocator)
	defer os.remove_all(root)
	o, _, _ := create(root)
	b := strings.builder_make()
	strings.write_string(&b, "// Does x.\npackage x\n")
	for i in 0 ..< 1000 {
		fmt.sbprintfln(&b, "p%d :: proc(a, b: int) -> int {{return a + b * %d}}", i, i)
	}
	written(o, "x", strings.to_string(b))
	c := read_cell(o, "x")
	defer drop_cell(c)
	testing.expect_value(t, c.problem, "")
	testing.expect(t, c.memory.total_used < 1 << 20, fmt.tprintf("%d KB for a source of %d", c.memory.total_used >> 10, strings.builder_len(b) >> 10))
}

when ODIN_OS == .Linux {

// taken is how many KB this process has of the address space, and of memory.
@(private = "file")
taken :: proc() -> (mapped, resident: int) {
	data, _ := os.read_entire_file("/proc/self/status", context.temp_allocator)
	rest := string(data)
	for line in strings.split_lines_iterator(&rest) {
		if words := strings.fields(line, context.temp_allocator); len(words) == 3 {
			switch words[0] {
			case "VmSize:":
				mapped, _ = strconv.parse_int(words[1], 10)
			case "VmRSS:":
				resident, _ = strconv.parse_int(words[1], 10)
			}
		}
	}
	return
}

// A cell is called for as long as nodecode runs. The thread of a call has a stack, and
// core:os keeps 4 MB for it on either side.
@(test)
a_call_gives_back_its_thread_and_its_memory :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-typed-*", context.allocator)
	defer os.remove_all(root)
	o, seat, problem := launched(root, "x", "// Does x.\npackage x\nimport \"core:os\"\nimport \"nodecode:cell\"\nSettings :: struct { n: int `default:\"3\" doc:\"a number\"` }\n// Looks.\n// example: -> yes\n@(command = \"x\") look :: proc() -> cell.Answer {\n\tdata, _ := os.read_entire_file(\"/proc/self/status\", context.temp_allocator)\n\treturn \"yes\" if cell.settings(Settings).n == 3 && len(data) > 0 else \"no\"\n}\n")
	defer stop_cells(o)
	testing.expect_value(t, problem, "")
	mapped, resident := taken()
	for _ in 0 ..< 200 {
		testing.expect_value(t, command(seat, "x", "").text, "yes")
	}
	then, held := taken()
	// Other tests run beside this one. What is kept of each call would be 14 GB and 1.6 GB.
	testing.expect(t, then - mapped < 4 << 20, fmt.tprintf("%d MB of address space for 200 calls", (then - mapped) >> 10))
	testing.expect(t, held - resident < 400 << 10, fmt.tprintf("%d MB for 200 calls", (held - resident) >> 10))
}

}
