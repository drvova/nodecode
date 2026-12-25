package team

// unfit says why no team can work on this machine. The scripts that keep the
// sessions from writing over each other are for a POSIX shell with flock, which
// the shell that comes with Git for Windows does not have.
unfit :: proc() -> string {
	return "teams do not work on Windows: the sessions share their folder through shell scripts that need flock. Nothing was started"
}
