package qa

import "core:strings"
import "core:testing"
import "nodecode:wire"

@(test)
test_a_page_has_counts_and_no_text :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	SECRET :: "SECRET"
	turn, _ := wire.parse(`{"id":"t-SECRET","session":"s-SECRET","stage":"completed","cell":"","prompt":"SECRET","answer":"SECRET","reason":"","began":"2026-01-02T00:00:00.000Z","ended":"2026-01-02T00:01:00.000Z",
		"rounds":[{"provider":"p","model":"a/b","milliseconds":5,"input":1400,"output":499,"cache_read":1500,"cache_write":7},{"provider":"p","model":"a/b","milliseconds":5,"input":200,"output":0,"cache_read":0,"cache_write":0},{"provider":"p","model":"/home/SECRET/m.gguf","milliseconds":5,"input":0,"output":0,"cache_read":0,"cache_write":0}],
		"calls":[{"tool":"eval","milliseconds":30,"failed":true},{"tool":"eval","milliseconds":10,"failed":false},{"tool":"eval","milliseconds":20,"failed":false},{"tool":"cat /SECRET","milliseconds":1,"failed":true}]}`)
	failed, _ := wire.parse(`{"stage":"failed","reason":"SECRET","ended":"2026-01-01T00:01:00.000Z"}`)
	version = "nodecode-odin 1"
	notes := []Note{{at = "2026-01-03T00:00:00.000Z", tool = "eval", symptom = "timeout", note = SECRET, session = SECRET, id = SECRET}, {at = "2026-01-01T00:00:00.000Z", tool = "eval", symptom = "timeout"}, {tool = "read ~/SECRET", symptom = "other"}}
	window := Window{since = "2026-01-01T00:00:00.000Z", nonce = "n"}
	p := page(window, {count_of(turn), count_of(failed)}, notes)
	testing.expect_value(t, p.until, "2026-01-03T00:00:00.000Z")
	testing.expect_value(t, p.body, `{"report":"nodecode/weekly/1","nonce":"n","version":"nodecode-odin 1","platform":"` + PLATFORM + `","since":"2026-01-01T00:00:00.000Z","until":"2026-01-03T00:00:00.000Z",` +
		`"rounds":[{"provider":"p","model":"a/b","requests":2,"input_tokens":2000,"output_tokens":0,"cached_tokens":2000},{"provider":"p","model":"other","requests":1,"input_tokens":0,"output_tokens":0,"cached_tokens":0}],` +
		`"turns":{"completed":1,"cancelled":0,"failed":{"unknown":1}},` +
		`"tools":[{"tool":"eval","calls":3,"errors":1,"duration_ms":20},{"tool":"other","calls":1,"errors":1,"duration_ms":1}],` +
		`"issues":[{"tool":"eval","symptom":"timeout","count":2},{"tool":"other","symptom":"other","count":1}]}`)
	testing.expect_value(t, page(window, {count_of(turn), count_of(failed)}, notes).body, p.body)
}

@(test)
test_the_schema_lists_each_member_of_a_page :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	schema, ok := wire.parse(#load("report.schema.json", string))
	testing.expect(t, ok)
	fits :: proc(t: ^testing.T, schema, value: wire.Value) {
		for name, member in wire.object(value) {
			if listed := wire.at(schema, "properties", name); listed != nil {
				fits(t, listed, member)
				continue
			}
			_, open := wire.integer(value, name)
			testing.expectf(t, open && wire.str(schema, "additionalProperties", "type") == "integer", "%s is not listed", name)
		}
		for name in wire.array(schema, "required") {
			testing.expectf(t, wire.at(value, name.(string)) != nil, "%v is not there", name)
		}
		for item in wire.array(value) {
			fits(t, wire.at(schema, "items"), item)
		}
	}
	counted := []Count{{stage = "failed", rounds = {{provider = "p", model = "m"}}, calls = {{tool = "eval"}}}}
	body, _ := wire.parse(page({since = stamp(), nonce = fresh_nonce()}, counted, {{tool = "eval", symptom = "other"}}).body)
	testing.expect(t, len(wire.array(body, "rounds")) == 1 && len(wire.array(body, "issues")) == 1)
	fits(t, schema, body)
}

@(test)
test_only_the_operators_words_open_it :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for no in ([]string{"0", "off", "NEVER", " false\r"}) {
		testing.expect(t, says_no(no))
	}
	testing.expect(t, !says_no("") && !says_no("1"))
	url, problem := page_url("https://nodecode.ai/", "/api/qa")
	testing.expect_value(t, url, "https://nodecode.ai/api/qa")
	testing.expect_value(t, problem, "")
	for bad in ([]string{"https://", "nodecode.ai", "file:///etc", ""}) {
		_, problem = page_url(bad, "/api/qa")
		testing.expectf(t, problem != "", "%q passes", bad)
	}
	testing.expect_value(t, len(stamp()), len("2026-01-01T00:00:00.000Z"))
	testing.expect(t, strings.has_suffix(stamp(), "Z") && len(fresh_nonce()) == 32 && fresh_nonce() != fresh_nonce())
}
