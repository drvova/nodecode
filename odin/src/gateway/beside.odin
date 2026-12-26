package gateway

import "../engine"
import "../history"
import "../http"
import "../messages"
import "../sys"
import "../wire"
import "base:runtime"
import "core:strings"
import "core:sync"
import "core:time"

// /btw asks something beside the conversation, also while a turn runs: one
// request on a thread of its own. The result of the command comes when the
// model has answered, and the client's other commands are carried out
// meanwhile. What stays of it in the log is what it cost.

// How long one that was stopped may take to end while the next waits for it.
@(private)
BESIDE_END :: 5 * time.Second

@(private)
Beside :: struct {
	live:     ^Live,
	peer:     ^Peer,
	about:    About,
	question: string,
}

// beside_question is what a command asks beside the conversation, if it is
// one that does.
@(private)
beside_question :: proc(kind: messages.Ask, command: wire.Value) -> (question: string, ok: bool) {
	if kind != .slash {
		return
	}
	name, _, args := strings.partition(strings.trim_prefix(strings.trim_space(wire.str(command, "line")), "/"), " ")
	return strings.trim_space(args), name == "btw"
}

// ask_beside has a question answered. Accepted, its thread tells the peer the
// result; else it is told why not by who called.
@(private)
ask_beside :: proc(peer: ^Peer, about: About, question: string) -> Answer {
	if question == "" {
		return rejected("invalid_request", "/btw takes a question: /btw QUESTION")
	}
	// Its own hold on the session.
	live, problem := find(peer.g, about.session)
	if problem != "" {
		return rejected("unknown_session", problem)
	}
	taken: bool
	{
		sync.guard(&live.lock)
		// One that was stopped is about to end, and who stopped it may ask anew at once.
		began := time.tick_now()
		for live.asked_beside && http.is_stopped(&live.beside) {
			left := BESIDE_END - time.tick_since(began)
			if left <= 0 || !sync.cond_wait_with_timeout(&live.changed, &live.lock, left) {
				break
			}
		}
		taken = live.asked_beside
		if !taken {
			live.asked_beside = true
			http.ready(&live.beside)
			if sync.atomic_load(&peer.g.stopping) {
				http.stop(&live.beside)
			}
		}
	}
	if taken {
		let_go(live)
		return rejected("already_asked", "another /btw of this session is still being answered")
	}
	context.allocator = runtime.heap_allocator()
	{
		sync.guard(&peer.lock)
		append(&peer.beside, live)
	}
	b := new(Beside)
	b^ = {live, peer, {strings.clone(about.command), strings.clone(about.correlation), strings.clone(about.session), about.kind}, strings.clone(question)}
	sys.apart(b, answer_beside)
	return accepted("asked")
}

@(private)
answer_beside :: proc(b: ^Beside) {
	live, peer := b.live, b.peer
	answer := answered_beside(live, b.question)
	{
		// Before it is told: who hears it may ask the next at once.
		sync.guard(&live.lock)
		live.asked_beside = false
		sync.cond_broadcast(&live.changed)
	}
	tell_result(peer, b.about, answer)
	{
		// With none left the peer may be gone at any moment.
		sync.guard(&peer.lock)
		for asked, i in peer.beside {
			if asked == live {
				unordered_remove(&peer.beside, i)
				break
			}
		}
		sync.cond_broadcast(&peer.more)
	}
	let_go(live)
	for text in ([]string{b.about.command, b.about.correlation, b.about.session, b.question}) {
		delete(text)
	}
	free(b)
	free_all(context.temp_allocator)
}

@(private)
answered_beside :: proc(live: ^Live, question: string) -> Answer {
	STOPPED :: "it was stopped"
	if why, _ := over_limit(live); why != "" {
		return rejected("not_asked", strings.trim_suffix(why, THEN_RETRY))
	}
	request: engine.Beside
	for ready := false; !ready; {
		if http.is_stopped(&live.beside) {
			return rejected("stopped", STOPPED)
		}
		// A turn that runs has readied what this goes with, or is about to.
		if at_rest(live) {
			defer sync.unlock(&live.work)
			if problem := resolve(live, wanted(live, {})); problem != "" {
				return rejected("not_asked", problem)
			}
			engine.ready(&live.conversation)
		}
		if request, ready = engine.beside(&live.conversation, question); !ready {
			time.sleep(20 * time.Millisecond)
		}
	}
	text, usage, problem := engine.ask_beside(request, &live.beside)
	if usage != {} {
		history.note_side_call(live.past, "btw", request.provider.id, request.provider.model, usage)
	}
	switch {
	case http.is_stopped(&live.beside):
		return rejected("stopped", STOPPED)
	case problem != "":
		return rejected("failed", problem)
	}
	return answered(text)
}

// stop_beside ends the request under way, and nothing of the turn.
@(private)
stop_beside :: proc(live: ^Live) -> Answer {
	sync.guard(&live.lock)
	if !live.asked_beside {
		return rejected("not_asked", "no /btw is being answered")
	}
	http.stop(&live.beside)
	return accepted("stop requested")
}
