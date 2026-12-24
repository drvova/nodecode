// channel is how people reach the organism from a chat: who may talk to it, which
// session a room is, and what is still to be said there. A cell carries the
// messages. It is never asked, nor told, whether somebody may talk.
package channel

import "../sys"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:slice"
import "core:strings"

Place :: enum {
	Private,
	Group,
	// A side conversation of a group's: once the bot answers in it, it is one of those talking.
	Thread,
}

// Heard is a message as the cell read it off the chat. All of it but place,
// addressed and is_bot is the chat's, and may be anything.
Heard :: struct {
	place:             Place,
	// A thread's parent is the group it hangs under.
	room, parent:      string,
	user, name:        string,
	// The message's own, unique in its room.
	id, text:          string,
	// The message this one replies to.
	quoted:            string,
	roles:             []string,
	files:             int,
	// It mentions the bot, or replies to it.
	addressed, is_bot: bool,
	// Unix time; 0 when the chat does not say.
	sent:              i64,
}

// Access is the rules, as they stand in the channel's section of the config.
Access :: struct {
	owner:                                                       string,
	users, roles, chats, ignored, free_response, needs_mention: []string,
	private, group, pairing, mention:                            bool,
	catch_up:                                                    int,
	folder:                                                      string,
}

// The settings every channel has. Its cell can neither declare nor read them.
KEYS := []string {
	"allowed_chats",
	"allowed_roles",
	"allowed_users",
	"allow_group_chats",
	"allow_private_chats",
	"catch_up_minutes",
	"folder",
	"free_response_chats",
	"ignored_chats",
	"owner",
	"pairing",
	"require_mention",
	"require_mention_chats",
}

// EVERYONE among the users is whoever can reach the bot.
EVERYONE :: "*"

// access reads the rules out of a section. What it cannot read as meant is a
// problem, and then nobody is let in.
access :: proc(section: wire.Value) -> (a: Access, problem: string) {
	a = {private = true, group = true, pairing = true, mention = true, catch_up = 60}
	for key in KEYS {
		value, found := wire.given(section, key)
		if !found {
			continue
		}
		ok := true
		switch key {
		case "owner":
			a.owner, ok = id_of(value)
			ok &&= a.owner != EVERYONE
		case "folder":
			a.folder, ok = value.(string)
			ok &&= sys.is_absolute(a.folder) || strings.has_prefix(a.folder, "~/")
		case "catch_up_minutes":
			a.catch_up, ok = wire.integer(section, key)
			ok &&= a.catch_up > 0
		case "allowed_users":
			a.users, ok = ids_of(value)
		case "allowed_roles":
			a.roles, ok = ids_of(value)
		case "allowed_chats":
			a.chats, ok = ids_of(value)
		case "ignored_chats":
			a.ignored, ok = ids_of(value)
		case "free_response_chats":
			a.free_response, ok = ids_of(value)
		case "require_mention_chats":
			a.needs_mention, ok = ids_of(value)
		case "allow_private_chats":
			a.private, ok = value.(bool)
		case "allow_group_chats":
			a.group, ok = value.(bool)
		case "pairing":
			a.pairing, ok = value.(bool)
		case "require_mention":
			a.mention, ok = value.(bool)
		}
		if !ok {
			return {}, fmt.aprintf("%s must be %s", key, WANTED[wanted(key)])
		}
	}
	if a.owner == "" && len(a.users) + len(a.roles) + len(a.chats) == 0 && !a.pairing {
		return {}, strings.clone("nobody could ever talk to it: name an owner, allowed_users or allowed_chats, or leave pairing on")
	}
	return
}

@(private)
Wanted :: enum {
	Yes_Or_No,
	Id,
	Ids,
	Minutes,
	Folder,
}

@(private)
WANTED := [Wanted]string {
	.Yes_Or_No = "true or false",
	.Id        = "the id of one user",
	.Ids       = "a list of ids",
	.Minutes   = "a whole number from 1",
	.Folder    = "the absolute path of a folder",
}

@(private)
wanted :: proc(key: string) -> Wanted {
	switch key {
	case "owner":
		return .Id
	case "folder":
		return .Folder
	case "catch_up_minutes":
		return .Minutes
	case "allow_private_chats", "allow_group_chats", "pairing", "require_mention":
		return .Yes_Or_No
	}
	return .Ids
}

// Some chats number their people, and a number in the config is as good.
@(private)
id_of :: proc(value: wire.Value) -> (id: string, ok: bool) {
	#partial switch v in value {
	case string:
		id = strings.trim_space(v)
	case i64:
		id = fmt.aprint(v)
	}
	return id, id != ""
}

@(private)
ids_of :: proc(value: wire.Value) -> (ids: []string, ok: bool) {
	items := value.(json.Array) or_return
	ids = make([]string, len(items))
	for item, i in items {
		ids[i] = id_of(item) or_return
	}
	return ids, true
}

// is_id takes what a chat could call one of its own. It goes into lines that
// nodecode writes itself.
@(private)
is_id :: proc(text: string) -> bool {
	for c in text {
		if c <= ' ' || c == 0x7f {
			return false
		}
	}
	return len(text) > 0 && len(text) <= 200
}

Verdict :: enum {
	Admitted,
	Refused,
	// Nobody knows them, and they may ask to be let in.
	Stranger,
}

// decide says whether a message is for the model. paired is whether the operator
// let its user in; joined, whether the bot talks in its room already; now is
// Unix time. why is for the operator, never for the chat.
decide :: proc(a: Access, h: Heard, paired, joined: bool, now: i64) -> (verdict: Verdict, why: string) {
	here :: proc(list: []string, h: Heard) -> bool {
		return slice.contains(list, h.room) || h.parent != "" && slice.contains(list, h.parent)
	}
	is_owner := a.owner != "" && h.user == a.owner
	known := is_owner || paired || slice.contains(a.users, h.user) || slice.contains(a.users, EVERYONE)
	for role in h.roles {
		known ||= slice.contains(a.roles, role)
	}
	switch {
	case h.is_bot:
		return .Refused, "a bot wrote it"
	case !is_id(h.user) || !is_id(h.room) || !is_id(h.id):
		return .Refused, "the chat does not say who wrote it"
	case here(a.ignored, h):
		return .Refused, "the chat is in ignored_chats"
	case h.sent > 0 && now - h.sent > i64(a.catch_up) * 60:
		return .Refused, "it is older than catch_up_minutes"
	case h.place == .Private:
		switch {
		case !a.private:
			return .Refused, "allow_private_chats is off"
		case known || here(a.chats, h):
			return .Admitted, ""
		case a.pairing:
			return .Stranger, "the user was not let in yet"
		}
		return .Refused, "the user is not in allowed_users"
	case !a.group:
		return .Refused, "allow_group_chats is off"
	case len(a.chats) > 0 && !here(a.chats, h):
		return .Refused, "the chat is not in allowed_chats"
	}
	// A list of chats alone says that whoever is in them may talk.
	if !known && (len(a.chats) == 0 || len(a.users) + len(a.roles) > 0) {
		return .Refused, "the user is not in allowed_users"
	}
	free := !a.mention || here(a.free_response, h) || h.place == .Thread && joined
	if (!free || here(a.needs_mention, h)) && !h.addressed {
		return .Refused, "it does not mention the bot"
	}
	return .Admitted, ""
}
