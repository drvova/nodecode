package link

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"

@(test)
test_names_of_strangers :: proc(t: ^testing.T) {
	testing.expect_value(t, agent_name("Mozilla/5.0 (Windows NT 10.0) Chrome/130.0 Safari/537.36 Edg/130.0"), "Edge on Windows")
	testing.expect_value(t, agent_name("Mozilla/5.0 (iPhone; CPU iPhone OS 18 like Mac OS X) CriOS/130 Safari/604.1"), "Chrome on iPhone")
	testing.expect_value(t, agent_name("allow me \x1b[2J"), "a browser on an unknown system")
	testing.expect_value(t, place_name("São Paulo, \x1b[31m<BR>\n"), "São Paulo, 31mBR")
	testing.expect_value(t, len(place_name(strings.repeat("a", 90, context.temp_allocator))), 40)
}

@(test)
test_asks :: proc(t: ^testing.T) {
	// As on the threads that share it.
	context.allocator = runtime.heap_allocator()
	l: Link
	root, _ := os.make_directory_temp("", "link-*", context.temp_allocator)
	defer os.remove_all(root)
	os.make_directory(fmt.tprintf("%s/odin", root))
	l.host.root = root

	ask, problem := begin_ask(&l, "192.0.2.1", "Safari on iPhone", "")
	testing.expect_value(t, problem, "")
	_, problem = begin_ask(&l, "192.0.2.2", "Firefox on Linux", "")
	testing.expect(t, strings.contains(problem, "another browser is asking"), problem)
	testing.expect(t, strings.has_prefix(allow(&l, spoken(ask.code)), "link: allowed"))
	// The answer is given once.
	cookie := strings.clone(l.ask.cookie, context.temp_allocator)
	flow := Flow{l = &l}
	state, given := await_ask(&flow, ask.id, 0)
	testing.expect(t, state == .allowed && given == cookie)
	state, given = await_ask(&flow, ask.id, 0)
	testing.expect(t, state == .expired && given == "")

	cookies := fmt.tprintf("a=b; __Host-link=%s", cookie)
	testing.expect_value(t, allowed_browser(&l, cookies), l.browsers[0].id)
	testing.expect_value(t, allowed_browser(&l, fmt.tprintf("link=%s", cookie)), "")
	testing.expect_value(t, allowed_browser(&l, fmt.tprintf("__Host-link=%s", l.browsers[0].hash)), "")

	// One address may ask only so often, whatever became of its asks.
	for _ in 1 ..< MAX_ASKS {
		_, problem = begin_ask(&l, "192.0.2.1", "", "")
		testing.expect_value(t, problem, "")
		deny(&l)
	}
	_, problem = begin_ask(&l, "192.0.2.1", "", "")
	testing.expect(t, strings.contains(problem, "too many"), problem)
	_, problem = begin_ask(&l, "192.0.2.2", "", "")
	testing.expect_value(t, problem, "")

	remove(&l, l.browsers[0].id)
	testing.expect_value(t, allowed_browser(&l, cookies), "")
}

// Two readers, ZXing's and OpenCV's, read this one back when it was written.
// What holds the flows is not the first one's, to go when it ends.
@(test)
test_flows_outlast_a_request :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	l: Link
	defer delete(l.flows)
	on_open(&l, 1, `{"kind":"http","method":"GET","path":"/"}`)
	on_open(&l, 2, `{"kind":"http","method":"GET","path":"/two"}`)
	on_reset(&l, 1)
	testing.expect_value(t, len(l.flows), 1)
	second := l.flows[2]
	testing.expect(t, second != nil && second.path == "/two")
	on_reset(&l, 2)
}

@(test)
test_qr_code :: proc(t: ^testing.T) {
	GOLDEN :: `000000000000000000000000000000000
000000000000000000000000000000000
001111111000000001111110111111100
001000001001011000010000100000100
001011101010111010100110101110100
001011101010011000110100101110100
001011101010101111001110101110100
001000001010001111100000100000100
001111111010101010101010111111100
000000000011001101001110000000000
001011111001001011010100111110000
000110110010001001101100101000100
001010111011100000000011011000000
001111010001111010100100010101000
001101111011100000010101000110000
001011000001111111001111101000100
001100111100000111111000101110000
000111000000000100100111100001000
001101101010101010010100010110000
001010100101111000011110111010100
001011111000000001110010010010000
001010010011000011000000010001000
001011101001100000010111111011100
000000000010101110101010001111100
001111111001100111100110101110000
001000001011010101001110001000000
001011101010101011010011111011000
001011101011110000101000000111100
001011101010011101000110111111000
001000001001010110100011000101000
001111111011011110011101001010000
000000000000000000000000000000000
000000000000000000000000000000000`
	context.allocator = context.temp_allocator
	rows := qr_rows("https://box-1.uplink.nodecode.ai/")
	testing.expect_value(t, strings.join(rows, "\n"), GOLDEN)
	testing.expect(t, qr_rows(strings.repeat("a", 2331)) != nil && qr_rows(strings.repeat("a", 2332)) == nil)
}
