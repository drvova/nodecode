package engine

import "../organism"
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
