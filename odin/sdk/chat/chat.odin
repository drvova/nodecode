// package chat is what the cells have in common that carry messages between a chat
// and nodecode: telegram, discord and slack.
package chat

import "base:runtime"
import "core:strings"
import "core:thread"
import "core:time"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// Bot is what one chat has of its own.
Bot :: struct #all_or_none {
	// Learns who the bot is. It is asked again until it does, or the refusal is final.
	meet:    proc() -> Refusal,
	// Hears messages until the cell ends, or no more can come.
	listen:  proc(),
	// Shows in a room that nodecode is at work there. Tried once.
	show:    proc(o: nc.Outgoing),
	// Sends a text whole. It is not done when nodecode stops meanwhile: then it is
	// sent anew. problem is why it can never be.
	deliver: proc(o: nc.Outgoing) -> (problem: string, done: bool),
}

// Refusal is why the chat did not do what it was asked. It did when text is empty.
Refusal :: struct {
	text:  string,
	// HTTP's; 0 when it was not reached.
	code:  int,
	// The seconds it asks to be left alone.
	after: f64,
	// Another try would hear the same.
	final: bool,
}

// carry is a bot's whole work, for @(on = "run"): one thread listens, another sends.
carry :: proc(bot: Bot) {
	failures := 0
	for {
		refused := bot.meet()
		if refused.text == "" {
			break
		}
		nc.channel_state(refused.text, false)
		if refused.final || !wait(&failures, refused) {
			return
		}
	}
	bot := bot
	sender := thread.create_and_start_with_poly_data(&bot, send, context)
	defer thread.destroy(sender)
	bot.listen()
}

@(private)
send :: proc(bot: ^Bot) {
	// It never ends, and would keep every message.
	context.allocator = context.temp_allocator
	for !cell.ending() {
		free_all(context.temp_allocator)
		o, found := nc.outgoing()
		switch {
		case !found:
		case o.id == "":
			bot.show(o)
		case:
			if problem, done := bot.deliver(o); done {
				nc.delivered(o.id, problem)
			}
		}
	}
}

// insist asks until the chat does it, or says that it never will. done is false when
// the cell is turned off meanwhile.
insist :: proc(ask: proc(request: $R) -> (wire.Value, Refusal), request: R) -> (answer: wire.Value, refused: Refusal, done: bool) {
	for failures := 0; !cell.ending(); {
		answer, refused = ask(request)
		if refused.text == "" || refused.final {
			return answer, refused, true
		}
		wait(&failures, refused)
	}
	return nil, {}, false
}

// wait is before the next try, longer each time, or as long as the chat asks. It is
// false when the cell is turned off meanwhile.
wait :: proc(failures: ^int, refused := Refusal{}) -> bool {
	seconds := refused.after if refused.after > 0 else f64(min(1 << uint(failures^), 30))
	failures^ = min(failures^ + 1, 5)
	return cell.sleep(time.Duration(seconds * 1000) * time.Millisecond)
}

// kept is a text that outlasts the round it came in.
kept :: proc(text: string) -> string {
	return strings.clone(text, runtime.heap_allocator())
}
