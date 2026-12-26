package wire

import "core:strings"
import "core:testing"
import "core:time"

@(test)
a_wrong_type_reads_as_nothing :: proc(t: ^testing.T) {
	v, ok := parse(`{"a": {"b": "x", "n": 3, "z": null, "f": 2.5}, "l": [1, 2]}`, false, context.temp_allocator)
	testing.expect(t, ok)
	testing.expect_value(t, str(v, "a", "b"), "x")
	testing.expect_value(t, str(v, "a", "n"), "")
	testing.expect_value(t, str(v, "a", "z"), "")
	testing.expect_value(t, str(v, "l", "b"), "")
	testing.expect_value(t, len(array(v, "l")), 2)
	testing.expect_value(t, len(array(v, "a")), 0)
	n, found := integer(v, "a", "n")
	testing.expect(t, found && n == 3)
	_, found = integer(v, "a", "f")
	testing.expect(t, !found)
}

@(test)
comments_are_read_only_when_relaxed :: proc(t: ^testing.T) {
	text := "{\n  // the key\n  \"a\": \"http://x\", /* two */\n}"
	v, ok := parse(text, true, context.temp_allocator)
	testing.expect(t, ok)
	testing.expect_value(t, str(v, "a"), "http://x")
	_, ok = parse(text, false, context.temp_allocator)
	testing.expect(t, !ok)
}

@(test)
any_bytes_come_back_as_they_went_out :: proc(t: ^testing.T) {
	b := strings.builder_make(context.temp_allocator)
	strings.write_byte(&b, '{')
	str_member(&b, "k", "q\" \\ \n\t\r\x01\x7f é 😀")
	str_member(&b, "bad", "a\xffb")
	strings.write_byte(&b, '}')
	v, ok := parse(strings.to_string(b), false, context.temp_allocator)
	testing.expect(t, ok, strings.to_string(b))
	testing.expect_value(t, str(v, "k"), "q\" \\ \n\t\r\x01\x7f é 😀")
	testing.expect_value(t, str(v, "bad"), "a\ufffdb")
}

@(test)
settings_are_edited_in_place :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	TEXT :: `{ // mine
  "general": {"theme": "x" /* } */},
  "providers": {
    "a": {"sdk": "s"}, // first
    'b': {"key": "it's, {"},
  },
}
`
	put :: proc(t: ^testing.T, text, value: string, path: ..string) -> string {
		edited, ok := set(text, value, ..path)
		testing.expect(t, ok, text)
		_, parsed := parse(edited, true)
		testing.expect(t, parsed, edited)
		return edited
	}
	text := put(t, TEXT, `"y"`, "general", "theme")
	testing.expect(t, strings.contains(text, `{"theme": "y" /* } */}`), text)
	text = put(t, text, `"m"`, "general", "default_model", "model")
	testing.expect(t, strings.contains(text, `"y", "default_model": {"model": "m"} /* } */}`), text)
	text = put(t, text, `{"sdk":"c"}`, "providers", "c")
	testing.expect(t, strings.contains(text, "{\"key\": \"it's, {\"},\n    \"c\": {\"sdk\":\"c\"}\n"), text)
	testing.expect(t, strings.has_prefix(text, "{ // mine\n"), text)
	back, ok := remove(text, "providers", "c")
	testing.expect(t, ok && !strings.contains(back, `"c"`), back)
	back, ok = remove(back, "providers", "a", "sdk")
	testing.expect(t, ok && strings.contains(back, `"a": {}, // first`), back)
	back, ok = remove(back, "providers", "a")
	_, parsed := parse(back, true)
	testing.expect(t, ok && parsed && !strings.contains(back, `"a"`), back)
	same, _ := remove(back, "nothing", "here")
	testing.expect_value(t, same, back)

	testing.expect_value(t, put(t, "", "1", "a", "b"), "{\"a\": {\"b\": 1}}\n")
	testing.expect_value(t, put(t, "{}", "1", "a"), `{"a": 1}`)
	testing.expect_value(t, put(t, `{"a": 1}`, "2", "b"), `{"a": 1, "b": 2}`)
	_, ok = set(`{"a": 1}`, "2", "a", "b")
	testing.expect(t, !ok)
	_, ok = set(`{"a": `, "2", "b")
	testing.expect(t, !ok)
}

@(test)
a_value_is_read_by_the_type_it_is_for :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	Often :: enum {
		Hourly,
		Twice_A_Day,
	}
	Job :: struct {
		name:  string,
		often: Often `default:"twice_a_day"`,
		most:  int `default:"3"`,
	}
	All :: struct {
		jobs:   []Job,
		wait:   time.Duration `default:"30s"`,
		share:  f64,
		loud:   bool,
		most:   Maybe(int),
		none:   Maybe(string),
		often:  Maybe(Often),
		any_:   Value `json:"any"`,
		names:  []string `default:"['a']"`,
		small:  u8,
		empty:  int,
	}
	v, _ := parse(`{"jobs": [{"name": "a", "most": 4, "often": "hourly"}, {"name": 7}], "wait": "5m", "share": 2, "loud": true, "most": 0, "none": null, "often": "HOURLY", "any": {"x": 1}, "small": 200, "empty": "x"}`)
	a := read(All, v)
	testing.expect_value(t, len(a.jobs), 2)
	testing.expect_value(t, a.jobs[0], Job{"a", .Hourly, 4})
	testing.expect_value(t, a.jobs[1], Job{"", .Twice_A_Day, 3})
	testing.expect_value(t, a.wait, 5 * time.Minute)
	testing.expect_value(t, a.share, 2)
	testing.expect(t, a.loud)
	testing.expect_value(t, a.most, 0)
	testing.expect_value(t, a.none, nil)
	testing.expect_value(t, a.often, Often.Hourly)
	testing.expect_value(t, enum_word("Twice_A_Day"), "twice_a_day")
	testing.expect_value(t, enum_word("pageMap"), "pageMap")
	testing.expect_value(t, enum_word("P0"), "P0")
	testing.expect_value(t, integer(a.any_, "x"), 1)
	testing.expect_value(t, a.names[0], "a")
	testing.expect_value(t, a.small, 200)
	testing.expect_value(t, a.empty, 0)
	testing.expect_value(t, read(All, nil).wait, 30 * time.Second)
	testing.expect_value(t, duration("1h30m") or_else 0, 90 * time.Minute)
	for each in ([]string{"", "3", "s", "-3s", "99999999999h", "3 s", "1h30", "200000d"}) {
		_, ok := duration(each)
		testing.expect(t, !ok, each)
	}
}
