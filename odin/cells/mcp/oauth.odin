package mcp

import "core:fmt"
import "core:time"

Verdict :: enum {
	Not_Ours,
	Try_Again,
	Sign_In,
}

signs_in :: proc(s: Spec) -> bool {
	return false
}
token_for :: proc(c: ^Connection, until: time.Tick) -> string {
	return ""
}
kept_token :: proc(c: ^Connection) -> string {
	return ""
}
unauthorized :: proc(c: ^Connection, token, challenge: string, status: int, until: time.Tick, why: ^string) -> Verdict {
	return .Not_Ours
}
needs_sign_in :: proc(name, why: string) -> string {
	return fmt.tprintf("%s needs a sign-in: %s", name, why)
}
login :: proc(name, address: string) -> string {
	return ""
}
logout :: proc(name: string) -> string {
	return ""
}
