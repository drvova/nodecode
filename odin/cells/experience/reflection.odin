package experience

import own "declared:experience"
import "core:fmt"
import "core:odin/tokenizer"
import "core:slice"
import "core:strings"
import "core:sync"
import "nodecode:nc"
import "nodecode:wire"

// What a reflection is asked, and what it may do. It reads what is kept and
// adds to it; every other call is refused.

// A format of how many lines the recap may have, and the s of their plural.
PROMPT :: `[experience] The turn above just ended. You are the same assistant, in a fork of that session, looking back before its next request. Nothing you say here reaches the operator but by the word in step 3. Do these in order, then answer.

1. Check. If the turn changed code, config, data or a live surface, or made a claim, say to yourself what the operator was to see of it, and look for the narrowest evidence of that in the turn. A write that succeeded is no proof: a result read back is. Nothing can be run or repaired from here, so what failed, is blocked or was never checked goes into the recap with its smallest next step. Never claim that a check ran.

2. Keep what the next session would otherwise find out again, through eval, whose run may hold only these calls: nc.index(text) and nc.help(name) to read what is kept, nc.recall, nc.recall_entry and nc.recall_search for the log, nc.remember and nc.skill to keep, nc.print and nc.text(name) for the strings you send along. No define, no other procedure, no loop: anything else is refused.
- A standing preference or correction the operator stated in so many words: nc.remember("name", "one declarative sentence", kind = "feedback"), or kind = "user" for who they are.
- A fact about this project that the turn verified: kind = "project", project = true. A fact true only of this folder, a path or a value, is said as one and never as a general rule. A verified fact of wider use is kind = "reference".
- What went wrong and what worked after: kind = "lesson".
- A procedure this turn worked out, that nothing kept covers and a later session would repeat: nc.skill("name", "when to use it, in one sentence", nc.text("steps")). One that is code has the code in its steps.
A skill or lesson rests on this turn's evidence, and its text carries it: the shape of situation it is for, neither so general that it changes nothing nor so narrow that it never fits again; the moment in the turn that shows it, quoted; and how sure it is, high or medium, and why. When one good outcome, or several changes at once, is all that speaks for it, narrow it to what the turn does show, or keep nothing. Look with nc.index(text) first: saying something again under its own name replaces it, so extend what is there before you add a second, and put right what the turn read there and found wrong or incomplete. Never keep a failure of the environment, a claim that a tool does not work, an error that resolved itself, a one-off task, or a method that never worked. Nothing to keep is a fine answer.

3. The recap. Answer with it alone: at most %d line%s, in your own voice, what you would tell yourself before the next request: what was asked, what was done, what is open, what to carry forward. No preamble and no headings. It is a note to yourself. If, and only if, the operator must see it, since something broke that they would act on, or only they can decide, or there is a risk, begin it with ATTENTION: and say plainly what they should know or do; it is then shown to them too.`

// The calls a reflection's code may make.
ALLOWED := []string{"index", "help", "recall", "recall_entry", "recall_search", "remember", "skill", "print", "printf", "text"}

hook_tool :: proc(call: string) -> string {
	context.allocator = context.temp_allocator
	session := nc.session()
	child_turn: string
	{
		sync.guard(&lock)
		o := reflected_in(session)
		if o == nil {
			return ""
		}
		child_turn = strings.clone(o.child_turn)
	}
	said, _ := wire.parse(call)
	if why := refusal(wire.str(said, "tool"), wire.str(said, "arguments")); why != "" {
		return why
	}
	s := own.settings()
	return over_budget(turn_of(child_turn), int(s.budget_calls.? or_else -1), int(s.budget_tokens.? or_else -1))
}

// over_budget says so once a reflection has made its calls or spent its tokens. -1 is no limit.
over_budget :: proc(turn: wire.Value, calls, tokens: int) -> string {
	OVER :: "this reflection has %s. Answer now, with your recap"
	if calls >= 0 && len(wire.array(turn, "calls")) >= calls {
		return fmt.tprintf(OVER, "made the calls it may make")
	}
	spent := 0
	for round in wire.array(turn, "rounds") {
		spent += wire.integer(round, "input") + wire.integer(round, "cache_write") + wire.integer(round, "output")
	}
	if tokens >= 0 && spent >= tokens {
		return fmt.tprintf(OVER, "spent the tokens it may spend")
	}
	return ""
}

// refusal says why a reflection may not make a call, or nothing.
refusal :: proc(tool, arguments: string) -> string {
	WHY :: "a reflection only reads and adds to what is kept. In eval's run it may call nc.%s, and nothing else; %s is something else"
	if tool != "eval" {
		return fmt.tprintf(WHY, strings.join(ALLOWED, ", nc."), tool)
	}
	// What cannot be read does not run either: eval says what is wrong with it.
	sent, _ := wire.parse(arguments)
	offender := "define" if strings.trim_space(wire.str(sent, "define")) != "" else offender_of(wire.str(sent, "run"))
	return fmt.tprintf(WHY, strings.join(ALLOWED, ", nc."), offender) if offender != "" else ""
}

// offender_of is the first thing in Odin statements that is more than values and
// allowed calls. Every call is a name and a parenthesis, so it is enough that each
// parenthesis behind a name is behind nc.ALLOWED, that nothing that is no name is
// called, and that nc stands for nothing else.
offender_of :: proc(source: string) -> string {
	t: tokenizer.Tokenizer
	tokenizer.init(&t, source, "", nil)
	// The four tokens before this one, the nearest first.
	past: [4]tokenizer.Token
	for {
		token := tokenizer.scan(&t)
		is_nc := past[2].kind == .Ident && past[2].text == "nc" && past[1].kind == .Period && past[3].kind != .Period
		#partial switch token.kind {
		case .EOF:
			return "nc" if past[0].kind == .Ident && past[0].text == "nc" else ""
		case .Comment:
			continue
		case .Invalid, .File_Tag, .Hash, .At, .Import, .Foreign, .Package, .Proc, .Asm, .Using, .Context, .Cast, .Transmute, .Auto_Cast, .For:
			return strings.clone(token.text if token.text != "" else "what it holds")
		case .Open_Paren:
			#partial switch past[0].kind {
			case .Ident:
				if !is_nc || !slice.contains(ALLOWED, past[0].text) {
					return strings.clone(past[0].text)
				}
			case .Close_Paren, .Close_Bracket, .Close_Brace, .Question, .Pointer:
				return "a call through a value"
			}
		}
		if past[0].kind == .Ident && past[0].text == "nc" && token.kind != .Period {
			return "nc"
		}
		if past[0].kind == .Period && past[1].kind == .Ident && past[1].text == "nc" && !slice.contains(ALLOWED, token.text) {
			return strings.clone(fmt.tprintf("nc.%s", token.text))
		}
		past = {token, past[0], past[1], past[2]}
	}
}
