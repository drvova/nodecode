package messages

import "core:strings"
import "core:testing"

// Programs of others go by these names, so none of them may change. A new one is added.
@(private)
ASKED :: "set_session_subscriptions create_session list_sessions preview_session search_sessions list_commands list_models list_logins save_login use_login drop_login reread_logins list_prompts organism usage overview list_generations way_back go_back list_settings change_setting reset_settings web channels channel_form channel_setup link list_cells add_cell answer_question start_turn steer_turn withdraw_prompt cancel_turn list_execs interrupt_exec navigate_checkpoint get_state slash stop_beside select_model previous_model select_effort list_turns list_context list_kept export"
@(private)
TOLD_AS :: "gateway_connect_ack gateway_turn_command_result sync_protocol_error session_stream_resumed session_stream_event session_resync_required item_delta session_titled commands_changed organism.note organism.notice organism.plan organism.rows organism.questions"
@(private)
FACTS_AS :: "turn.started turn.input_committed turn.assistant_message_completed turn.tool_call_started turn.tool_result turn.files_changed turn.completed turn.failed turn.cancelled session.errand_ended"

@(test)
the_names_stay :: proc(t: ^testing.T) {
	defer free_all(context.temp_allocator)
	asks := make([dynamic]string, context.temp_allocator)
	for ask in Ask {
		append(&asks, name_of(ask))
		again, known := asked(name_of(ask))
		testing.expect(t, known && again == ask)
	}
	joined :: proc(names: []string) -> string {
		return strings.join(names, " ", context.temp_allocator)
	}
	testing.expect_value(t, joined(asks[:]), ASKED)
	testing.expect_value(t, joined(all_of(&TOLD)), TOLD_AS)
	testing.expect_value(t, joined(all_of(&FACTS)), FACTS_AS)
	testing.expect_value(t, joined(all_of(&PIECES)), "text reasoning stream_reset")
	testing.expect_value(t, CONNECT, "gateway_connect")
	_, known := named(&TOLD, "")
	testing.expect(t, !known)
}

@(private)
all_of :: proc(names: ^[$E]string) -> []string {
	list := make([dynamic]string, context.temp_allocator)
	for name in names {
		append(&list, name)
	}
	return list[:]
}
