package goal

import "core:fmt"
import "core:os"
import "core:path/slashpath"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"
import "nodecode:cell"
import "nodecode:files"
import "nodecode:git"
import "nodecode:nc"
import "nodecode:programs"

// A goal that is a number. Each try is one turn; then the command is measured,
// and the try is kept when it is better by more than the noise. Otherwise the
// files it changed are put back from a commit of the folder that was made ahead
// of it, as the attempts of a goal tried several ways are.
//
// `before` and `after` of the goal are the folder ahead of the open try and as
// its turn left it. They and the verdict are in the goal's file before the next
// thing is done, so a restart goes on from there.

Aim :: enum {
	None,
	Lower,
	Higher,
}

Fate :: enum {
	Kept,
	Back,
	// It changed what measures it.
	Void,
}

Try :: struct {
	turn, what: string,
	from, to:   f64,
	fate:       Fate,
	// Why there is no number, or empty.
	why:        string,
	// What it changed and somebody else did after it, so that it was left.
	left:       string,
}

RUNS :: 3
MOST_TRIES :: 50
// So many tries in a row without a gain end it.
FRUITLESS :: 5
// So many are told of.
RECENT :: 8

TRY :: `[goal] Try %d of %d at making a number better: %s
The number is the last that %s prints in this session's folder, and %s is better. It began at %s, the best so far is %s, which is what the folder holds now, and a gain has to be more than %s.%s
Make one change that can better it, and end your turn: it is then measured %d times. A try without a gain is put back, and one that changes a file the command names does not count. Begin your last answer with a line of a few words that names the change. If you cannot go on without the operator, say what you need and call the goal tool with the action stop and the reason.`

step_measured :: proc(g: ^Goal) -> Step {
	show_row(g)
	defer show_row(g)
	if g.end != .None {
		return .Idle if g.before == "" else settle(g)
	}
	heard: string
	{
		sync.guard(&lock)
		heard = g.cancelled
	}
	if g.before == "" {
		if heard != "" {
			finish(g, .Cancelled, "a turn was stopped")
			return .Went_On
		}
		return open_try(g)
	}
	if judged(g) {
		return close_try(g)
	}
	if g.turn == "" {
		return open_again(g)
	}
	given := cell.turn(g.turn)
	if under_way(g, given, g.session) {
		return .Idle
	}
	#partial switch given.stage {
	case .Completed:
		if heard == "" {
			return judge_try(g, given)
		}
		fallthrough
	case .Cancelled, .Failed:
		left, problem := put_back(g)
		if problem == "" {
			forget_try(g)
			if left != "" {
				problem = fmt.tprintf("the try is put back%s", but_for(left))
			}
		}
		how, why := End.Cancelled, "a turn was stopped"
		if given.stage == .Failed {
			how, why = .Failed, fmt.tprintf("its turn failed: %s", given.reason)
		}
		note_stuck(g)
		finish(g, how, fmt.tprintf("%s%s%s", why, "\n" if problem != "" else "", problem))
		return .Went_On
	case .Withdrawn:
		// It never ran.
		forget_try(g)
		finish(g, .Cancelled, "a turn was stopped")
		return .Went_On
	}
	return again(g, "its turn did not begin", open_again)
}

// open_again is for a try whose turn never began: the folder may be another by now.
open_again :: proc(g: ^Goal) -> Step {
	forget_try(g)
	return open_try(g)
}

// open_try measures where it begins, or ends it, or has the next try begin from
// the folder as it stands.
open_try :: proc(g: ^Goal) -> Step {
	about, there := cell.session(g.session)
	if !there || cell.busy(about) || is_unsettled(g.session) {
		return .Idle
	}
	if !g.started {
		value, noise, why := measured(g, about.folder)
		if why != "" {
			finish(g, .Failed, why)
			return .Went_On
		}
		sync.guard(&lock)
		g.start, g.best, g.noise, g.started = value, value, noise, true
		save(g)
		return .Went_On
	}
	if why := is_over(g); why != "" {
		finish(g, .Spent, why)
		return .Went_On
	}
	commit, problem := snapshot(g)
	if problem != "" {
		finish(g, .Failed, problem)
		return .Went_On
	}
	// What another turn did meanwhile would pass for the try's.
	if after := cell.session(g.session); cell.busy(after) || after.turn != about.turn {
		return .Idle if cell.busy(after) else .Went_On
	}
	{
		sync.guard(&lock)
		if g.end != .None {
			return .Went_On
		}
		g.before, g.after, g.turn = kept(g, commit), "", ""
		save(g)
	}
	return give_try(g)
}

// is_unsettled says whether a goal of the session that ended has its try in the
// folder yet.
is_unsettled :: proc(session: string) -> bool {
	sync.guard(&lock)
	for g in goals {
		if g.session == session && g.end != .None && g.before != "" {
			return true
		}
	}
	return false
}

give_try :: proc(g: ^Goal) -> Step {
	number := len(g.tries) + 1
	turn, problem := nc.session_prompt(g.session, try_prompt(g))
	if problem != "" {
		return later(g, fmt.tprintf("try %d could not start: %s", number, problem))
	}
	sync.guard(&lock)
	g.turn, g.given = kept(g, turn), time.tick_now()
	g.failures, g.again = 0, {}
	save(g)
	return .Idle
}

// judge_try measures what a turn left, and keeps the verdict.
judge_try :: proc(g: ^Goal, given: cell.Turn) -> Step {
	// At once: what changes from here on is somebody else's.
	if problem := note_after(g); problem != "" {
		note_stuck(g)
		finish(g, .Failed, problem)
		return .Went_On
	}
	about, there := cell.session(g.session)
	if !there || cell.busy(about) {
		return .Idle
	}
	changed, problem := differences(g, g.before, g.after)
	if problem != "" {
		note_stuck(g)
		finish(g, .Failed, problem)
		return .Went_On
	}
	try := Try{given.id, try_name(given.answer), g.best, g.best, .Back, "", ""}
	void := false
	for name in named_files(g.check, g.top, g.prefix) {
		for c in changed {
			void ||= c.path == name
		}
	}
	switch {
	case void:
		try.fate, try.why = .Void, "the measure itself was changed"
	case len(changed) == 0:
		try.why = "no file was changed"
	case:
		if try.to, _, try.why = measured(g, about.folder); try.why == "" && is_better(g, try.to) {
			try.fate = .Kept
		}
	}
	if cell.ending() {
		return .Idle
	}
	sync.guard(&lock)
	if g.end != .None {
		return .Went_On
	}
	append(&g.tries, Try{kept(g, try.turn), kept(g, try.what), try.from, try.to, try.fate, kept(g, try.why), ""})
	if try.fate == .Kept {
		g.best = try.to
		g.before, g.after = "", ""
	}
	save(g)
	return .Went_On
}

// judged says whether the open try has its verdict, so that only its files are
// left to put back.
judged :: proc(g: ^Goal) -> bool {
	return len(g.tries) > 0 && g.tries[len(g.tries) - 1].turn == g.turn
}

close_try :: proc(g: ^Goal) -> Step {
	left, problem := put_back(g)
	if problem != "" {
		note_stuck(g)
		finish(g, .Failed, problem)
		return .Went_On
	}
	{
		sync.guard(&lock)
		g.tries[len(g.tries) - 1].left = kept(g, left)
	}
	forget_try(g)
	return .Went_On
}

// note_stuck has it told that an open try is in the folder yet.
note_stuck :: proc(g: ^Goal) {
	sync.guard(&lock)
	g.stuck = g.before != ""
}

forget_try :: proc(g: ^Goal) {
	sync.guard(&lock)
	g.before, g.after = "", ""
	save(g)
}

// settle puts back the try that was open when its goal ended.
settle :: proc(g: ^Goal) -> Step {
	given := cell.turn(g.turn)
	if g.turn != "" && under_way(g, given, g.session) {
		return .Idle
	}
	ran := given.stage == .Completed || given.stage == .Cancelled || given.stage == .Failed
	if ran && (g.end == .Stopped || g.end == .Replaced) {
		problem := note_after(g)
		left: string
		changed: []Change
		if problem == "" {
			changed, _ = differences(g, g.before, g.after)
			left, problem = put_back(g)
		}
		if cell.ending() {
			return .Idle
		}
		if problem != "" {
			note_stuck(g)
			nc.notice(fmt.tprintf("[goal] %s", problem), .Warning)
		} else if len(changed) > 0 {
			nc.notice(fmt.tprintf("[goal] the try that was under way is put back%s", but_for(left)))
		}
	}
	// Any other end tried it, and said so when it could not.
	forget_try(g)
	return .Idle
}

is_better :: proc(g: ^Goal, value: f64) -> bool {
	return (g.best - value if g.aim == .Lower else value - g.best) > g.noise
}

// is_over says why no further try is made, or nothing.
is_over :: proc(g: ^Goal) -> string {
	if len(g.tries) >= g.turns {
		return fmt.tprintf("the %s are done", counted_tries(g.turns)) if g.turns > 1 else "the one try is done"
	}
	fruitless := 0
	#reverse for t in g.tries {
		if t.fate == .Kept {
			break
		}
		fruitless += int(t.fate == .Back)
	}
	return fmt.tprintf("%d tries in a row gained nothing", FRUITLESS) if fruitless >= FRUITLESS else ""
}

// measured runs the command: its middle value, and how far the values lie apart.
measured :: proc(g: ^Goal, at: string) -> (value, noise: f64, why: string) {
	values: [RUNS]f64
	for &v in values {
		{
			sync.guard(&lock)
			if g.end != .None {
				return 0, 0, "it was stopped"
			}
		}
		said, code, late := shell(fmt.tprintf("%s\n", g.check), at)
		last := strings.trim_space(said)
		last = cell.clip(last[strings.last_index_byte(last, '\n') + 1:], 200)
		switch {
		case late:
			return 0, 0, fmt.tprintf("%s ran past %d s and was killed", check_name(g), cell.settings(Settings).check_seconds)
		case code != 0:
			return 0, 0, fmt.tprintf("%s failed: it exited %d%s%s", check_name(g), code, ": " if last != "" else "", last)
		}
		read: bool
		if v, read = last_number(last); !read {
			return 0, 0, fmt.tprintf("%s printed no number%s%s", check_name(g), " on its last line: " if last != "" else "", last)
		}
	}
	slice.sort(values[:])
	return values[RUNS / 2], values[RUNS - 1] - values[0], ""
}

// last_number is the last number of a line. A unit may follow it at once; digits
// behind a letter, as in p99, are a name's.
last_number :: proc(line: string) -> (value: f64, found: bool) {
	digit :: proc(text: string, at: int) -> bool {
		return at < len(text) && text[at] >= '0' && text[at] <= '9'
	}
	named :: proc(c: u8) -> bool {
		return c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c == '_' || c >= 0x80
	}
	// Behind a colour, whose last letter is no name's.
	bare := 0
	for i := 0; i < len(line); {
		if line[i] == '\x1b' && i + 1 < len(line) && line[i + 1] == '[' {
			// A colour.
			for i += 2; i < len(line) && !named(line[i]); i += 1 {}
			i += 1
			bare = i
			continue
		}
		if !digit(line, i) && !(line[i] == '.' && digit(line, i + 1)) {
			i += 1
			continue
		}
		from := i
		for digit(line, i) || i < len(line) && line[i] == ',' && digit(line, i + 1) && digit(line, i + 2) && digit(line, i + 3) && !digit(line, i + 4) {
			i += 1
		}
		if i < len(line) && line[i] == '.' && digit(line, i + 1) {
			for i += 1; digit(line, i); i += 1 {}
		}
		if i < len(line) && line[i] | 32 == 'e' {
			at := i + 1
			if at < len(line) && (line[at] == '-' || line[at] == '+') {
				at += 1
			}
			if digit(line, at) {
				for i = at; digit(line, i); i += 1 {}
			}
		}
		if from > bare && named(line[from - 1]) {
			continue
		}
		// A dash behind a word or a number joins, it takes nothing away.
		if from > bare && line[from - 1] == '-' && (from - 1 == bare || !named(line[from - 2]) && !digit(line, from - 2)) {
			from -= 1
		}
		plain, _ := strings.remove_all(line[from:i], ",", context.temp_allocator)
		if read, ok := strconv.parse_f64(plain); ok && abs(read) <= max(f64) {
			value, found = read, true
		}
	}
	return
}

// number_text is a number as it is told, to six places at most.
number_text :: proc(value: f64) -> string {
	size := abs(value)
	if size != 0 && (size < 1e-4 || size >= 1e15) {
		return fmt.tprintf("%.3e", value)
	}
	places := 5
	for whole := size; whole >= 10 && places > 0; whole /= 10 {
		places -= 1
	}
	text := fmt.tprintf("%.*f", places, value)
	if strings.contains(text, ".") {
		text = strings.trim_right(strings.trim_right(text, "0"), ".")
	}
	return text
}

// named_files is the paths a command's words may be, from the repository's top.
named_files :: proc(command, top, prefix: string) -> []string {
	found := make([dynamic]string, context.temp_allocator)
	at := prefix
	moves := false
	for word in strings.fields_proc(command, proc(r: rune) -> bool {return strings.contains_rune(" \t\r\n\"'`;|&()<>={}$,", r)}, context.temp_allocator) {
		path := word
		if strings.has_prefix(path, fmt.tprintf("%s/", top)) {
			path = path[len(top) + 1:]
		} else {
			path = slashpath.join({at, path}, context.temp_allocator)
		}
		path = slashpath.clean(path, context.temp_allocator)
		if moves {
			at = path
		} else {
			append(&found, path)
		}
		moves = word == "cd"
	}
	return found[:]
}

// RAW has git take files as they are, whatever a repository would have it do to
// their line endings, so that what is put back is the same to the byte. A git
// before 2.41, and .git/info/attributes in any, have their way all the same, which
// back_script undoes. No hook of the person's runs.
RAW :: `GIT_CONFIG_COUNT=3 GIT_CONFIG_KEY_0=core.autocrlf GIT_CONFIG_VALUE_0=false GIT_CONFIG_KEY_1=core.hooksPath GIT_CONFIG_VALUE_1=/dev/null GIT_CONFIG_KEY_2=core.fsmonitor GIT_CONFIG_VALUE_2=false GIT_ATTR_SOURCE=$(git hash-object -t tree /dev/null) || exit
export GIT_CONFIG_COUNT GIT_CONFIG_KEY_0 GIT_CONFIG_VALUE_0 GIT_CONFIG_KEY_1 GIT_CONFIG_VALUE_1 GIT_CONFIG_KEY_2 GIT_CONFIG_VALUE_2 GIT_ATTR_SOURCE
`

snapshot :: proc(g: ^Goal) -> (commit, problem: string) {
	script := fmt.tprintf("%s%s", RAW, snapshot_script(g, g.before))
	if g.before == "" {
		r := git.look({top = g.top, cancel = cell.off()}, {"ls-files", "-z", "--others", "--ignored", "--exclude-standard", "--directory"})
		if problem = unread(r); problem == "" {
			problem = files.write(ignored_file(g), r.output)
		}
		if problem != "" {
			return "", fmt.tprintf("the folder could not be copied: %s", problem)
		}
	}
	said, code, late := shell(script, g.top, true)
	commit = strings.trim_space(said)
	if code != 0 || late {
		return "", fmt.tprintf("the folder could not be copied: %s", cell.clip(cell.one_line(commit), 300))
	}
	return
}

// ignored_file names what git ignored ahead of the open try. A try may have
// changed that, and nothing of it is the try's to take away.
ignored_file :: proc(g: ^Goal) -> string {
	return fmt.tprintf("%s/ignored", copies(g))
}

// read_ignored reads that. A folder stands for all in it, unless what is in it
// is named too: then new files there were none that are ignored.
read_ignored :: proc(text: string) -> []string {
	list := make([dynamic]string, context.temp_allocator)
	rest := text
	for path in strings.split_iterator(&rest, "\x00") {
		if len(list) > 0 && strings.has_suffix(list[len(list) - 1], "/") && strings.has_prefix(path, list[len(list) - 1]) {
			pop(&list)
		}
		if path != "" {
			append(&list, path)
		}
	}
	return list[:]
}

was_ignored :: proc(ignored: []string, path: string) -> bool {
	for each in ignored {
		if each == path || strings.has_suffix(each, "/") && strings.has_prefix(path, each) {
			return true
		}
	}
	return false
}

// note_end keeps the folder as a try's turn left it. It runs on the session's own
// thread, ahead of what waits there, while `take_steps` may be busy for minutes:
// what somebody does meanwhile is not the try's.
note_end :: proc(turn: string) {
	g: ^Goal
	script, top, before: string
	{
		sync.guard(&lock)
		for each in goals {
			if each.aim != .None && each.turn == turn && each.before != "" && each.after == "" {
				g = each
				script = fmt.tprintf("%s%s", RAW, snapshot_script(g, g.before, "index.end"))
				top, before = strings.clone(g.top, context.temp_allocator), strings.clone(g.before, context.temp_allocator)
			}
		}
	}
	if g == nil {
		return
	}
	said, code, _ := shell(script, top, true, END_SECONDS)
	if code != 0 {
		// `take_steps` does it then.
		return
	}
	sync.guard(&lock)
	if slice.contains(goals[:], g) && g.turn == turn && g.before == before && g.after == "" {
		g.after = kept(g, strings.trim_space(said))
		save(g)
	}
}

// nodecode gives up on who hears of a turn after 30 s.
END_SECONDS :: 25

// note_after keeps the folder as the turn left it, once, for a turn whose end
// `note_end` did not hear or was too slow for.
note_after :: proc(g: ^Goal) -> (problem: string) {
	if g.after != "" {
		return
	}
	if about := cell.session(g.session); about.turn != g.turn {
		sync.guard(&lock)
		if g.after == "" {
			return "what the try changed is not put back: the session went on before it could be told apart"
		}
		return
	}
	commit: string
	if commit, problem = snapshot(g); problem == "" {
		sync.guard(&lock)
		if g.after == "" {
			g.after = kept(g, commit)
			save(g)
		}
	}
	return
}

// Change is a file that is not the same in two commits. A mode of 000000 is of a
// file that is not there.
Change :: struct {
	path, old_mode, new_mode, old, new: string,
}

differences :: proc(g: ^Goal, from, to: string) -> (list: []Change, problem: string) {
	r := git.look({top = g.top, cancel = cell.off()}, {"diff-tree", "-r", "-z", "--no-renames", from, to})
	if problem = unread(r); problem != "" {
		return nil, fmt.tprintf("what the try changed could not be read: %s", problem)
	}
	return read_changes(r.output), ""
}

// unread is why git did not tell what it was asked, or nothing.
unread :: proc(r: programs.Result) -> string {
	return fmt.tprintf("git exited %d", r.exit_code) if r.ending == .Exited && r.exit_code != 0 else programs.trouble(r)
}

// read_changes reads what git diff-tree -z says: :MODE MODE HASH HASH KIND, then
// the path, each ended by a zero.
read_changes :: proc(text: string) -> []Change {
	list := make([dynamic]Change, context.temp_allocator)
	parts := strings.split(text, "\x00", context.temp_allocator)
	for i := 0; i + 1 < len(parts); i += 2 {
		if words := strings.fields(parts[i], context.temp_allocator); len(words) == 5 {
			append(&list, Change{parts[i + 1], words[0][1:], words[1], words[2], words[3]})
		}
	}
	return list[:]
}

// put_back has the files of the open try be as they were ahead of it, but for
// those that are no more as its turn left them: `left` names these.
put_back :: proc(g: ^Goal) -> (left, problem: string) {
	if problem = note_after(g); problem != "" {
		return
	}
	now: string
	if now, problem = snapshot(g); problem != "" {
		return
	}
	made, since: []Change
	if made, problem = differences(g, g.before, g.after); problem != "" {
		return
	}
	if since, problem = differences(g, g.before, now); problem != "" {
		return
	}
	named, err := os.read_entire_file(ignored_file(g), context.temp_allocator)
	if err != nil {
		return "", "the try could not be put back: what git ignored ahead of it is not known"
	}
	script, others := back_script(made, since, read_ignored(string(named)), g.prefix)
	left = strings.join(others, ", ", context.temp_allocator)
	if script == "" {
		return
	}
	at := fmt.tprintf("%s/back.sh", copies(g))
	if problem = files.write(at, script); problem != "" {
		return "", fmt.tprintf("the try could not be put back: %s", problem)
	}
	if said, code, late := shell(fmt.tprintf("%ssh %s", RAW, cell.shell_word(at)), g.top, true); code != 0 || late {
		return "", fmt.tprintf("the try could not be put back whole: %s. In git the folder as it was before is %s", cell.clip(cell.one_line(said), 300), g.before)
	}
	return
}

// back_script undoes what a try made. `since` is how the folder differs by now
// from what it was: a file that is not in it is back already, and one that is
// there in another way than the try left it is somebody else's. One that was
// ignored was there before, though it looks as if the try had made it.
back_script :: proc(made, since: []Change, ignored: []string, prefix: string) -> (script: string, left: []string) {
	b := strings.builder_make(context.temp_allocator)
	others := make([dynamic]string, context.temp_allocator)
	now := make(map[string]Change, context.temp_allocator)
	for c in since {
		now[c.path] = c
	}
	// What was added goes first: a folder may be in the way of a file.
	for writing in ([]bool{false, true}) {
		for c in made {
			n, differs := now[c.path]
			if !differs || c.old_mode == "160000" || c.new_mode == "160000" || writing != (c.old_mode != "000000") || !writing && was_ignored(ignored, c.path) {
				continue
			}
			if n.new != c.new || n.new_mode != c.new_mode {
				append(&others, strings.trim_prefix(c.path, prefix))
				continue
			}
			file := cell.shell_word(fmt.tprintf("./%s", c.path))
			if !writing {
				fmt.sbprintf(&b, "rm -f %s || bad=1\n", file)
				for other in made {
					if other.old_mode != "000000" && strings.has_prefix(c.path, fmt.tprintf("%s/", other.path)) {
						// Its folder took a file's place. One with more in it stays.
						fmt.sbprintf(&b, "rmdir -p %s 2>/dev/null\n", cell.shell_word(fmt.tprintf("./%s", c.path[:strings.last_index_byte(c.path, '/')])))
						break
					}
				}
				continue
			}
			if at := strings.last_index_byte(c.path, '/'); at >= 0 && c.new_mode == "000000" {
				fmt.sbprintf(&b, "mkdir -p %s || bad=1\n", cell.shell_word(fmt.tprintf("./%s", c.path[:at])))
			}
			if c.old_mode == "120000" || c.new_mode == "120000" {
				fmt.sbprintf(&b, "rm -f %s || bad=1\n", file)
			}
			if c.old_mode == "120000" {
				fmt.sbprintf(&b, "ln -s \"$(git cat-file blob %s)\" %s || bad=1\n", c.old, file)
				continue
			}
			// Into the file that is there, whose rights then stay. What git makes of a
			// file on its way in is undone on its way out.
			fmt.sbprintf(&b, "git cat-file --filters --path=%s %s >%s || bad=1\n", cell.shell_word(c.path), c.old, file)
			if c.old_mode != c.new_mode {
				fmt.sbprintf(&b, "chmod %s %s || bad=1\n", "+x" if c.old_mode == "100755" else "-x", file)
			}
		}
	}
	if strings.builder_len(b) == 0 {
		return "", others[:]
	}
	return fmt.tprintf("bad=0\n%sexit $bad\n", strings.to_string(b)), others[:]
}

// How it is told.

try_name :: proc(answer: string) -> string {
	head, _ := first_line(answer)
	line := cell.clip(cell.one_line(head), 60)
	return line if line != "" else "no word on it"
}

but_for :: proc(left: string) -> string {
	return fmt.tprintf(", but not %s, which changed meanwhile", left) if left != "" else ""
}

counted_tries :: proc(number: int) -> string {
	return "1 try" if number == 1 else fmt.tprintf("%d tries", number)
}

aim_name :: proc(g: ^Goal) -> string {
	return "lower" if g.aim == .Lower else "higher"
}

// tries_text is the last tries, a line for each.
tries_text :: proc(g: ^Goal) -> string {
	b := strings.builder_make(context.temp_allocator)
	for t, i in g.tries {
		if i < len(g.tries) - RECENT {
			continue
		}
		fmt.sbprintf(&b, "\n#%d · %s · ", i + 1, t.what)
		switch {
		case t.why != "":
			fmt.sbprintf(&b, "%s · put back", t.why)
		case:
			fmt.sbprintf(&b, "%s -> %s · %s", number_text(t.from), number_text(t.to), "kept" if t.fate == .Kept else "put back")
		}
		strings.write_string(&b, but_for(t.left))
	}
	return strings.to_string(b)
}

try_prompt :: proc(g: ^Goal) -> string {
	said := tries_text(g)
	return fmt.tprintf(TRY, len(g.tries) + 1, g.turns, g.condition, check_name(g), aim_name(g), number_text(g.start), number_text(g.best), number_text(g.noise), fmt.tprintf("\nThe tries so far:%s", said) if said != "" else "", RUNS)
}

// outcome is what came of the tries.
outcome :: proc(g: ^Goal) -> string {
	last: string
	if len(g.tries) > 0 {
		if left := g.tries[len(g.tries) - 1].left; left != "" {
			last = fmt.tprintf("\nthe last try is put back%s", but_for(left))
		}
	}
	switch {
	case !g.started:
		return "nothing was measured"
	case g.stuck:
		return fmt.tprintf("measured %s -> %s (%s is better) in %s; what the last try changed is still in the folder", number_text(g.start), number_text(g.best), aim_name(g), counted_tries(len(g.tries)))
	case g.best == g.start:
		return fmt.tprintf("measured %s (%s is better), and no better in %s; the folder is as it was%s", number_text(g.start), aim_name(g), counted_tries(len(g.tries)), last)
	}
	return fmt.tprintf("measured %s -> %s (%s is better) in %s; the best is in the folder%s", number_text(g.start), number_text(g.best), aim_name(g), counted_tries(len(g.tries)), last)
}

// measured_standing is a running one as it is. The caller holds the lock.
measured_standing :: proc(g: ^Goal) -> string {
	if !g.started {
		return fmt.tprintf("goal: %s\nmeasure: %s, %s is better\nit is measured %d times first, to know where it begins", g.condition, check_name(g), aim_name(g), RUNS)
	}
	return fmt.tprintf("goal: %s\nmeasure: %s, %s is better, and a gain is more than %s\n%s%s", g.condition, check_name(g), aim_name(g), number_text(g.noise), row_text(g), tries_text(g))
}

row_text :: proc(g: ^Goal) -> string {
	if !g.started {
		return "goal · measuring where it begins"
	}
	best := number_text(g.best)
	if g.best != g.start {
		best = fmt.tprintf("%s from %s", best, number_text(g.start))
	}
	return fmt.tprintf("goal · %s · try %d of %d", best, min(len(g.tries) + 1, g.turns), g.turns)
}

// show_row keeps the line over the prompt as the goal is.
show_row :: proc(g: ^Goal) {
	text: string
	{
		sync.guard(&lock)
		text = strings.clone(row_text(g) if g.end == .None else "", context.temp_allocator)
		if text == g.row {
			return
		}
		g.row = kept(g, text)
	}
	nc.row(g.id, text, g.session)
}
