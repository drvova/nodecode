// The names of what the gateway and its clients say to each other: the shells, rpc, acp
// and mcp by way of src/client, and the web page. Who writes one and who reads it take
// it from here. Programs of others read these names too, so none may change.
package messages

import "../history"
import "core:reflect"

// Ask is a client's command, by the name it goes under.
Ask :: enum {
	set_session_subscriptions,
	create_session,
	list_sessions,
	preview_session,
	search_sessions,
	list_commands,
	list_models,
	list_logins,
	save_login,
	use_login,
	drop_login,
	reread_logins,
	list_prompts,
	organism,
	usage,
	overview,
	list_generations,
	way_back,
	go_back,
	list_settings,
	change_setting,
	reset_settings,
	web,
	channels,
	channel_form,
	channel_setup,
	link,
	list_cells,
	add_cell,
	answer_question,
	start_turn,
	steer_turn,
	withdraw_prompt,
	cancel_turn,
	list_execs,
	interrupt_exec,
	navigate_checkpoint,
	get_state,
	slash,
	stop_beside,
	select_model,
	previous_model,
	select_effort,
	list_turns,
	list_context,
	list_kept,
	export,
}

// CONNECT is what a page says first, to the web server: it has the link's token.
CONNECT :: "gateway_connect"

// Told is what the gateway sends, by its payload's type.
Told :: enum {
	Hello,
	Result,
	Refusal,
	// What is there of a session, and then each fact as it comes.
	Resumed,
	Event,
	// The conversation is another one now: it is to be read anew.
	Resync,
	// A Piece of what the model is saying.
	Delta,
	Titled,
	Commands_Changed,
	Note,
	Notice,
	Plan,
	Rows,
	Questions,
}

TOLD := [Told]string {
	.Hello            = "gateway_connect_ack",
	.Result           = "gateway_turn_command_result",
	.Refusal          = "sync_protocol_error",
	.Resumed          = "session_stream_resumed",
	.Event            = "session_stream_event",
	.Resync           = "session_resync_required",
	.Delta            = "item_delta",
	.Titled           = "session_titled",
	.Commands_Changed = "commands_changed",
	.Note             = "organism.note",
	.Notice           = "organism.notice",
	.Plan             = "organism.plan",
	.Rows             = "organism.rows",
	.Questions        = "organism.questions",
}

// Piece is what a Delta brings.
Piece :: enum {
	Text,
	Thought,
	// What came so far is void.
	Reset,
}

PIECES := [Piece]string {
	.Text    = "text",
	.Thought = "reasoning",
	.Reset   = "stream_reset",
}

// Fact is what happened in a session, under the log's name where it is one of its events.
Fact :: enum {
	Started,
	Asked,
	Answer,
	Call,
	Result,
	Changed,
	Completed,
	Failed,
	Cancelled,
	Errand_Ended,
}

FACTS := [Fact]string {
	.Started      = history.STARTED,
	.Asked        = "turn.input_committed",
	.Answer       = history.ANSWER,
	.Call         = history.CALL,
	.Result       = history.RESULT,
	.Changed      = history.CHANGED,
	.Completed    = history.COMPLETED,
	.Failed       = history.FAILED,
	.Cancelled    = history.CANCELLED,
	.Errand_Ended = history.ERRAND_ENDED,
}

// name_of is what a command is called on the wire.
name_of :: proc(ask: Ask) -> string {
	return reflect.enum_string(ask)
}

// asked is the command of a name.
asked :: proc(name: string) -> (ask: Ask, known: bool) {
	return reflect.enum_from_name(Ask, name)
}

// named finds a name in one of the tables here.
named :: proc(names: ^[$E]string, text: string) -> (which: E, known: bool) {
	for name, each in names {
		if name == text {
			return each, true
		}
	}
	return
}
