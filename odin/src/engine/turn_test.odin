package engine

import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:strings"
import "core:testing"
import "core:time"

// calling is an answer that calls eval with that code.
calling :: proc(code: string) -> string {
	return ok_stream(fmt.aprintf(`{{"choices":[{{"delta":{{"tool_calls":[{{"index":0,"id":"a","function":{{"name":"eval","arguments":"{{\"run\":\"%s\"}}"}}}}]}},"finish_reason":"tool_calls"}}]}}`, code))
}

saying :: proc(text: string, finish := "stop") -> string {
	return ok_stream(fmt.aprintf(`{{"choices":[{{"delta":{{"content":"%s"}},"finish_reason":"%s"}}]}}`, text, finish))
}

@(test)
the_same_call_again_and_again_ends_the_turn :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	told :: proc(s: Session) -> (count: int) {
		for m in s.messages {
			count += strings.count(m.text, SAME_TEXT)
		}
		return
	}
	{
		// Blanks at the ends do not make another call of it.
		same := calling("look")
		f: Fake
		fake_start(&f, same, same, same, same, same, same, same, saying("done"))
		s := session(.Openai_Completions, f.url)
		ending, problem := run_turn(&s, "go", "", {})
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect_value(t, problem, "stopped: the same call was made 6 times with the same result")
		testing.expect_value(t, len(s.messages), 13)
		testing.expect_value(t, told(s), 1)
		testing.expect_value(t, s.messages[4].text, "ran look")
		testing.expect_value(t, s.messages[6].text, "ran look\n\n" + SAME_TEXT)
		// Asked again, the count begins anew.
		ending, problem = continue_turn(&s, {})
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, told(s), 1)
		fake_stop(&f)
	}
	{
		// Two that take turns are no loop, and neither is code that sleeps.
		f: Fake
		fake_start(&f, calling("a"), calling("b"), calling("a"), calling("b"), calling("a"), calling("b"), calling("a"),
			calling("sleep(1)"), calling("sleep(1)"), calling("sleep(1)"), calling("sleep(1)"), saying("done"))
		s := session(.Openai_Completions, f.url)
		ending, _ := run_turn(&s, "go", "", {})
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, told(s), 0)
	}
	{
		// A result that changes is progress.
		@(static)
		round: int
		round = 0
		f: Fake
		fake_start(&f, calling("a"), calling("a"), calling("a"), calling("a"), saying("done"))
		s := session(.Openai_Completions, f.url)
		s.evaluate = proc(seat: ^organism.Seat, input: organism.Input) -> string {
			round += 1
			return "ab" if round <= 2 else "ac"
		}
		run_turn(&s, "go", "", {})
		testing.expect_value(t, told(s), 0)
		fake_stop(&f)
	}
	{
		// A steer ends the turn, and what goes on after it counts from there.
		steered := true
		f: Fake
		fake_start(&f, calling("a"), calling("a"), calling("a"), saying("done"))
		s := session(.Openai_Completions, f.url)
		s.steered = &steered
		run_turn(&s, "go", "", {})
		steered = false
		run_turn(&s, "go on so", "", {})
		testing.expect_value(t, told(s), 0)
		fake_stop(&f)
	}
}

@(test)
a_round_is_the_same_only_when_nothing_was_worth_waiting_for :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	call := Tool_Call{name = "eval", arguments = "{}"}
	r: Rounds
	round :: proc(r: ^Rounds, call: Tool_Call, result: string, steps := "", took: time.Duration = 0) -> int {
		round_call(r, call, result, nil, steps, took)
		return round_over(r)
	}
	testing.expect_value(t, round(&r, call, "x"), 1)
	testing.expect_value(t, round(&r, {name = "eval", arguments = " {}\n"}, "x"), 2)
	testing.expect_value(t, round(&r, call, "x", took = 6 * time.Second), 0)
	testing.expect_value(t, round(&r, call, "x"), 1)
	testing.expect_value(t, round(&r, call, "x", `[{"kind":"asked","what":"go on?","ms":10}]`), 0)
	testing.expect_value(t, round(&r, call, "x"), 1)
	testing.expect_value(t, round(&r, call, "x"), 2)
	// Only the number of the evaluation differs.
	behind := "out\n[running in the background as eval %d. Its end will be reported to you; nc.eval_status(%d) looks, nc.eval_stop(%d) ends it]"
	testing.expect_value(t, round(&r, call, fmt.tprintf(behind, 9, 9, 9)), 1)
	testing.expect_value(t, round(&r, call, fmt.tprintf(behind, 10, 10, 10)), 2)
	// Digits anywhere else count.
	testing.expect_value(t, round(&r, call, "eval 1"), 1)
	testing.expect_value(t, round(&r, call, "eval 2"), 1)
}

// Heard is what an observer was told.
Heard :: struct {
	notices: [dynamic]string,
	barred:  int,
}

hearing :: proc(h: ^Heard) -> Observer {
	return {data = h, notice = proc(data: rawptr, text: string) {
		append(&(^Heard)(data).notices, strings.clone(text))
	}}
}

@(test)
an_answer_cut_at_the_output_limit_goes_on :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	THOUGHT :: `{"choices":[{"delta":{"reasoning_content":"hm"},"finish_reason":"length"}]}`
	{
		f: Fake
		fake_start(&f, saying("one ", "length"), ok_stream(THOUGHT), saying("two"), saying("again"))
		s := session(.Openai_Completions, f.url)
		h: Heard
		ending, problem := run_turn(&s, "go", "", hearing(&h))
		testing.expect_value(t, ending, Ending.Completed)
		testing.expect_value(t, problem, "")
		testing.expect_value(t, len(h.notices), 2)
		testing.expect_value(t, h.notices[0], "cut at the output limit; going on")
		testing.expect_value(t, len(s.messages), 4)
		testing.expect_value(t, answer_of(s.messages[:]), "one two")
		// It is no prompt: the last one is still the person's.
		testing.expect_value(t, last_prompt(&s), 0)
		run_turn(&s, "next", "", {})
		fake_stop(&f)
		sent, _ := wire.parse(f.asked[3])
		said := make([dynamic]string)
		for m in wire.array(sent, "messages")[1:] {
			append(&said, fmt.aprintf("%s: %s", wire.str(m, "role"), wire.str(m, "content")))
		}
		testing.expect_value(t, strings.join(said[:], "\n"), "user: go\nassistant: one \nuser: " + GO_ON + "\nuser: " + THINK_LESS + "\nassistant: two\nuser: next")
	}
	{
		// Blanks are nothing written, and an answer of blanks is refused.
		f: Fake
		fake_start(&f, saying("\\n\\n", "length"), saying("two"))
		s := session(.Openai_Completions, f.url)
		run_turn(&s, "go", "", {})
		fake_stop(&f)
		sent, _ := wire.parse(f.asked[1])
		said := wire.array(sent, "messages")
		testing.expect_value(t, len(said), 3)
		testing.expect_value(t, wire.str(said[2], "content"), THINK_LESS)
		testing.expect_value(t, wire.str(said[1], "role"), "user")
	}
	{
		// Twice in a row is the most.
		f: Fake
		fake_start(&f, saying("a", "length"), saying("b", "length"), saying("c", "length"))
		s := session(.Openai_Completions, f.url)
		h: Heard
		ending, problem := run_turn(&s, "go", "", hearing(&h))
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect_value(t, problem, CUT_THERE)
		testing.expect_value(t, len(h.notices), 2)
		testing.expect_value(t, s.messages[3].onward, "")
	}
	{
		// Half a call is never run, and counts too.
		half := ok_stream(`{"choices":[{"delta":{"tool_calls":[{"index":0,"id":"a","function":{"name":"eval","arguments":"{\"run\":\"rm"}}]},"finish_reason":"length"}]}`)
		f: Fake
		fake_start(&f, half, half, calling("ok"), half, half, half)
		s := session(.Openai_Completions, f.url)
		@(static)
		ran: int
		ran = 0
		s.evaluate = proc(seat: ^organism.Seat, input: organism.Input) -> string {
			ran += 1
			return input.run
		}
		h: Heard
		ending, problem := run_turn(&s, "go", "", hearing(&h))
		fake_stop(&f)
		testing.expect_value(t, ending, Ending.Failed)
		testing.expect_value(t, problem, CUT_THERE)
		testing.expect_value(t, ran, 1)
		testing.expect_value(t, len(h.notices), 4)
		testing.expect(t, strings.contains(s.messages[2].text, "not run"), s.messages[2].text)
		testing.expect_value(t, len(f.asked), 6)
	}
	{
		// What bars a request bars this one.
		f: Fake
		fake_start(&f, saying("a", "length"))
		s := session(.Openai_Completions, f.url)
		h: Heard
		observer := hearing(&h)
		observer.barred = proc(data: rawptr) -> string {
			h := (^Heard)(data)
			h.barred += 1
			return "too dear" if h.barred > 1 else ""
		}
		_, problem := run_turn(&s, "go", "", observer)
		fake_stop(&f)
		testing.expect_value(t, problem, "too dear")
	}
}
