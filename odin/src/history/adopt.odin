package history

import "../engine"
import "../store"

// Exchange is a prompt and its answer from another program's record.
Exchange :: struct {
	prompt, answer, model: string,
	// When each was said, in the store's own form.
	asked, answered:       string,
}

// adopt stores another program's conversation as a session, all of it or none.
// It has its own times, so it stands among the sessions where it belongs.
adopt :: proc(log: ^store.Store, id, folder, title: string, exchanges: []Exchange) -> (problem: string) {
	events := make([dynamic]store.Event, context.temp_allocator)
	began := exchanges[0].asked
	append(&events, store.Event{kind = CREATED, at = began, payload = object({"cwd", folder})})
	if title != "" {
		append(&events, store.Event{kind = TITLE, at = began, text = line_of(title, TITLE_LENGTH)})
	}
	head := ""
	for exchange in exchanges {
		turn := new_turn()
		append(
			&events,
			store.Event{turn = turn, kind = STARTED, at = exchange.asked, text = exchange.prompt, payload = asked({"parent-turn-id", head})},
			store.Event{turn = turn, kind = ANSWER, at = exchange.answered, text = exchange.answer, payload = answer_payload(engine.Message{model = exchange.model})},
			store.Event{turn = turn, kind = COMPLETED, at = exchange.answered},
		)
		head = turn
	}
	for &event in events {
		event.session = id
	}
	_, problem = store.append_events(log, events[:])
	return
}
