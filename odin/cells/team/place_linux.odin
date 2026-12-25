package team

import "nodecode:nc"

// unfit says why no team can work on this machine, or "".
unfit :: proc() -> string {
	if _, code := nc.sh_status("command -v flock && command -v timeout"); code != 0 {
		return "a team's scripts need the programs flock and timeout, of the packages util-linux and coreutils, and they are not on the PATH"
	}
	return ""
}
