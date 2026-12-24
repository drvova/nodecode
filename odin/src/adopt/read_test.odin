package adopt

import "../wire"
import "core:strings"
import "core:testing"

// as_json is a tree in one spelling, members by name.
@(private)
as_json :: proc(value: wire.Value) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.encode(&b, value)
	return strings.to_string(b)
}

@(private)
same :: proc(t: ^testing.T, got: wire.Value, want: string, loc := #caller_location) {
	expected, ok := wire.parse(want)
	testing.expect(t, ok, loc = loc)
	testing.expect(t, equal(got, expected), as_json(got), loc = loc)
}

@(private)
equal :: proc(a, b: wire.Value) -> bool {
	if wire.is_object(a) || wire.is_object(b) {
		one, two := wire.object(a), wire.object(b)
		for key, value in one {
			if key not_in two || !equal(value, two[key]) {
				return false
			}
		}
		return len(one) == len(two) && wire.is_object(a) && wire.is_object(b)
	}
	one, two := wire.array(a), wire.array(b)
	if len(one) != len(two) {
		return false
	}
	for value, i in one {
		if !equal(value, two[i]) {
			return false
		}
	}
	return len(one) > 0 || as_json(a) == as_json(b)
}

@(test)
yaml_settings_are_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	value, refused, problem := read_yaml(`# written by a dumper
model:
  default: gpt-5.5   # the pick
  provider: custom:sub-1
empty: {}
toolsets:
- cli
- 'it''s quoted'
none: null
agent:
  turns: 90
  hint: ''
  ratio: 0.5
  flag: true
  version: 0.21.1
  url: https://ai.example.test/v1#part
  said: don't # stop
  creative: Think outside the box and offer
    solutions.
  pirate: 'Arrr! Ye be talkin'' to
    a captain'
custom:
- name: one
  models:
    m-1:
      name: m-1
- name: two
  api_key: "with \"quotes\""
args: ["-y", "@scope/pkg", plain, [1, 2]]
inline: {a: 1, b: two, c: {d: [x, y]}}
long: [one,
  two]
note: |
  first
    # second
folded: >-
  one
  two
`)
	testing.expect_value(t, problem, "")
	testing.expect_value(t, len(refused), 0)
	same(t, value, `{"model":{"default":"gpt-5.5","provider":"custom:sub-1"},"empty":{},"toolsets":["cli","it's quoted"],"none":null,
"agent":{"turns":90,"hint":"","ratio":0.5,"flag":true,"version":"0.21.1","url":"https://ai.example.test/v1#part","said":"don't",
"creative":"Think outside the box and offer solutions.","pirate":"Arrr! Ye be talkin' to a captain"},
"custom":[{"name":"one","models":{"m-1":{"name":"m-1"}}},{"name":"two","api_key":"with \"quotes\""}],
"args":["-y","@scope/pkg","plain",[1,2]],"inline":{"a":1,"b":"two","c":{"d":["x","y"]}},"long":["one","two"],
"note":"first\n  # second\n","folded":"one two"}`)
}

@(test)
yaml_loses_only_the_section_it_cannot_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	value, refused, problem := read_yaml("providers:\n  a:\n    api_key: kept\ndisplay:\n  this is no key\nmodel:\n  default: m\n")
	testing.expect_value(t, problem, "")
	same(t, value, `{"providers":{"a":{"api_key":"kept"}},"model":{"default":"m"}}`)
	testing.expect(t, len(refused) == 1 && strings.has_prefix(refused[0], "display"))
	// What an alias stands for is not known, so nothing around it can be trusted.
	_, _, problem = read_yaml("good: 1\nbad: *ref\nafter: 2")
	testing.expect(t, strings.contains(problem, "line 2: anchors"), problem)
	_, _, problem = read_yaml(strings.concatenate({"a: ", strings.repeat("[", 5000)}))
	testing.expect_value(t, problem, "")
}

@(test)
toml_settings_are_read :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	value, problem := read_toml(`model = "gpt" # the pick
hex = 0xff
under = 1_000
real = 1.5
yes = true
when = 1979-05-27T07:32:00Z
plain = 'no \n escape'
escaped = "a\tb\u00e9"
multi = """
first
second \
   goes on"""
tools = ["a", # one
  "b",
]
a.b."c d" = 1

[providers.acme]
base_url = "https://acme.test/v1"
params = { api-version = "2026", deep = { x = [1, 2] } }

[[rows]]
id = 1
[rows.more]
x = 1
[[rows]]
id = 2
`)
	testing.expect_value(t, problem, "")
	same(t, value, `{"model":"gpt","hex":255,"under":1000,"real":1.5,"yes":true,"when":"1979-05-27T07:32:00Z","plain":"no \\n escape","escaped":"a\tbé",
"multi":"first\nsecond goes on","tools":["a","b"],"a":{"b":{"c d":1}},
"providers":{"acme":{"base_url":"https://acme.test/v1","params":{"api-version":"2026","deep":{"x":[1,2]}}}},
"rows":[{"id":1,"more":{"x":1}},{"id":2}]}`)
	for wrong in ([][2]string{{"good = 1\nbroken\n", "line 2: not a"}, {"a = 1\na = 2\n", "line 2: a is set twice"}, {"a = \"x\nb = 1", "not closed"}, {"[a\nb = 1", "not closed"}, {"a = [1", "not closed"}, {"a = 1 2 # x\n b", "line 2"}}) {
		_, problem = read_toml(wrong[0])
		testing.expectf(t, strings.contains(problem, wrong[1]), "%q: %q", wrong[0], problem)
	}
}
