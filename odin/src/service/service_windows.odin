package service

import "../home"
import "core:strings"

@(private)
REASON :: "there is no background gateway on Windows; `nodecode-odin serve` in a terminal you keep open does the same"

// notify has nobody to tell here.
notify :: proc(message: string) {
}

installed :: proc(root: string) -> bool {
	return false
}

keeper :: proc(profile: string) -> string {
	return ""
}

command :: proc(h: home.Home, words: []string) -> (said: string, code: int) {
	verb := words[0] if len(words) > 0 else "status"
	switch verb {
	case "help", "--help", "-h":
		return HELP, 0
	case "setup":
		return strings.clone("setup asks for secrets, so it is for a terminal: nodecode-odin gateway setup NAME"), 2
	case "status":
		return strings.clone("unavailable: " + REASON), 0
	}
	return strings.clone(REASON), 1
}

follow_argv :: proc(root: string) -> []string {
	return nil
}
