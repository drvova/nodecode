package main

import "../client"
import "../gateway"
import "../home"
import "../sys"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// run is one prompt from the command line, for people and for scripts: its answer
// alone goes to stdout, and how it ended is the exit code.

@(private)
RUN_USE :: "run takes a prompt: nodecode-odin run WORDS, or one on standard input. help tells of its flags"

@(private)
MOST_PIPED :: 10 * 1024 * 1024

// How long a turn that is stopped is waited for.
@(private)
RUN_ENDS_IN :: 3 * time.Second

@(private)
Code :: enum {
	Done    = 0,
	Failed  = 1,
	Misused = 2,
	Limit   = 3,
	Late    = 124,
	Stopped = 130,
}

@(private)
Run_Flags :: struct {
	provider, model, effort, session, profile: string,
	seconds:                                   int,
	json, ephemeral:                           bool,
	words:                                     []string,
}

@(private)
Run :: struct {
	link:        ^client.Link,
	flags:       Run_Flags,
	began:       time.Tick,
	// Guards the rest, and what is printed.
	lock:        sync.Mutex,
	changed:     sync.Cond,
	command:     string,
	turn:        string,
	shown:       client.Shown,
	// The answer's last line has no end yet.
	open:        bool,
	// The last answer, how the turn ended, and why.
	answer:      string,
	// The next answer is the rest of it.
	goes_on:     bool,
	state:       string,
	reason:      string,
	// Nobody reads stdout any longer.
	unread:      bool,
	interrupted: bool,
}

// run_flags reads the words behind `run`. problem is what is wrong with them.
@(private)
run_flags :: proc(args: []string) -> (f: Run_Flags, problem: string) {
	words := make([dynamic]string)
	for i := 0; i < len(args); i += 1 {
		word := args[i]
		switch word {
		case "--":
			append(&words, ..args[i + 1:])
			f.words = words[:]
			return
		case "--json":
			f.json = true
			continue
		case "--ephemeral":
			f.ephemeral = true
			continue
		case "-m", "--model", "-e", "--effort", "--session", "--seconds", "-p", "--profile":
		case:
			if len(word) > 1 && word[0] == '-' {
				return f, fmt.tprintf("run has no %s; a -- ahead of the words has them taken as they are", word)
			}
			append(&words, word)
			continue
		}
		if i += 1; i == len(args) || args[i] == "" {
			return f, fmt.tprintf("%s needs a value", word)
		}
		value := args[i]
		switch word {
		case "-m", "--model":
			slash: string
			if f.provider, slash, f.model = strings.partition(value, "/"); f.provider == "" || f.model == "" {
				return f, fmt.tprintf("%s takes PROVIDER/MODEL, not %q", word, value)
			}
		case "-e", "--effort":
			f.effort = value
		case "--session":
			f.session = value
		case "-p", "--profile":
			f.profile = value
		case "--seconds":
			read: bool
			if f.seconds, read = strconv.parse_int(value, 10); !read || f.seconds < 1 {
				return f, fmt.tprintf("--seconds takes a number of seconds, not %q", value)
			}
		}
	}
	f.words = words[:]
	if f.session != "" && f.ephemeral {
		problem = "an --ephemeral organism has no session to go on with"
	}
	return
}

@(private)
run_prompt :: proc(before: Options, args: []string) -> ! {
	r := new(Run)
	r.began = time.tick_now()
	problem: string
	if r.flags, problem = run_flags(args); problem != "" {
		quit(2, "%s", problem)
	}
	f := &r.flags
	if before.last || before.line || before.yes || before.print || before.while_used || before.has_cursor {
		quit(2, "only -p and --ephemeral go before run")
	}
	if before.profile != "" && f.profile != "" {
		quit(2, "-p names a second profile, %s; a launch runs one", f.profile)
	}
	f.profile = before.profile if before.profile != "" else f.profile
	f.ephemeral ||= before.ephemeral
	if f.ephemeral && f.session != "" {
		quit(2, "an --ephemeral organism has no session to go on with")
	}

	prompt := strings.trim_space(strings.join(f.words, " "))
	if !os.is_tty(os.stdin) {
		piped, fits := all_of_stdin()
		if !fits {
			quit(2, "standard input is larger than %d MB", MOST_PIPED / 1024 / 1024)
		}
		if text := strings.trim_space(piped); text != "" {
			prompt = fmt.aprintf("%s\n\n%s", prompt, text) if prompt != "" else text
		}
	}
	if prompt == "" {
		quit(2, "%s", RUN_USE)
	}

	root: string
	if root, problem = home.locate(f.profile); problem != "" {
		quit(2, "%s", problem)
	}
	if f.profile == "" && os.get_env("NODECODE_HOME", context.temp_allocator) != "" {
		// Whole, for the processes this one starts in other folders.
		os.set_env("NODECODE_HOME", root)
	}
	h: home.Home
	if h, problem = home.open(root); problem != "" {
		finish(r, .Failed, problem)
	}
	folder, there := sys.working_folder(context.allocator)
	if !there {
		finish(r, .Failed, "the current folder cannot be read")
	}
	if r.link, problem = client.open({home = h, version = VERSION, ephemeral = f.ephemeral}); problem != "" {
		finish(r, .Failed, problem)
	}
	client.listen(r.link, r, on_run_event)
	if r.link.started && f.model == "" {
		if _, problem = home.chosen(h); problem != "" {
			finish(r, .Failed, problem)
		}
	}
	state: wire.Value
	if state, problem = client.choose(r.link, f.session, folder); problem != "" {
		finish(r, .Misused if f.session != "" else .Failed, problem)
	}
	// Of this session alone: the settings are not touched.
	switch {
	case f.model != "":
		_, problem = client.ask(r.link, "select_model", r.link.session, {"provider", f.provider}, {"model", f.model}, {"effort", f.effort})
	case f.effort != "":
		_, problem = client.ask(r.link, "select_effort", r.link.session, {"effort", f.effort})
	}
	if problem != "" {
		finish(r, .Misused, problem)
	}

	stop_on_interrupt(r)
	client.follow(r.link, wire.integer(state, "cursor"))
	r.command = client.new_command()
	taken: wire.Value
	if taken, problem = client.ask(r.link, "start_turn", r.link.session, id = r.command, raw = client.prompt_member(prompt)); problem != "" && problem != client.WENT {
		finish(r, .Failed, problem, state)
	}
	code := attend_run(r, wire.str(taken, "turn_id"))
	finish(r, code, r.reason, state)
}

// all_of_stdin is false when there is more than a prompt can take. What is not
// text in it is marked.
@(private)
all_of_stdin :: proc() -> (text: string, fits: bool) {
	b := strings.builder_make()
	chunk: [64 * 1024]byte
	for {
		n, err := os.read(os.stdin, chunk[:])
		if n > 0 {
			strings.write_bytes(&b, chunk[:n])
		}
		if strings.builder_len(b) > MOST_PIPED {
			return "", false
		}
		if n <= 0 || err != nil {
			break
		}
	}
	return strings.to_valid_utf8(strings.to_string(b), "\ufffd"), true
}

// attend_run waits for the turn, or for what is to stop it, and stops it.
@(private)
attend_run :: proc(r: ^Run, taken: string) -> Code {
	most := time.Duration(r.flags.seconds) * time.Second
	turn: string
	code: Code
	{
		sync.guard(&r.lock)
		for r.state == "" && !r.unread && !r.interrupted {
			if most == 0 {
				sync.cond_wait(&r.changed, &r.lock)
			} else if left := most - time.tick_since(r.began); left > 0 {
				sync.cond_wait_with_timeout(&r.changed, &r.lock, left)
			} else {
				break
			}
		}
		switch {
		case r.state == "completed":
			return .Done
		case r.state != "":
			return .Limit if gateway.is_limit(r.reason) else .Failed
		case r.unread:
			code = .Done
		case r.interrupted:
			code, r.reason = .Stopped, "it was stopped"
		case:
			code, r.reason = .Late, fmt.aprintf("it took longer than %d second%s", r.flags.seconds, "" if r.flags.seconds == 1 else "s")
		}
		turn = r.turn
	}
	// It may wait behind another turn of the session.
	if turn != "" {
		client.send(r.link, client.command("cancel_turn", r.link.session, {"turn_id", turn}))
	} else {
		client.send(r.link, client.command("withdraw_prompt", r.link.session, {"prompt_id", taken}))
		client.send(r.link, client.command("cancel_turn", r.link.session, {"turn_id", taken}))
	}
	asked := time.tick_now()
	sync.guard(&r.lock)
	for r.state == "" && turn != "" {
		left := RUN_ENDS_IN - time.tick_since(asked)
		if left <= 0 {
			break
		}
		sync.cond_wait_with_timeout(&r.changed, &r.lock, left)
	}
	r.state = "cancelled"
	return code
}

// finish says how it went and leaves. state is the session's from before.
@(private)
finish :: proc(r: ^Run, code: Code, reason: string, state: wire.Value = nil) -> ! {
	f := &r.flags
	session := r.link.session if r.link != nil else ""
	now: wire.Value
	if f.json && r.turn != "" {
		// Without the lock: the link's thread needs it to hear the answer.
		now, _ = client.ask(r.link, "get_state", session)
	}
	sync.lock(&r.lock)
	if r.unread {
		os.exit(0)
	}
	if r.open {
		sys.write_all(sys.STDOUT, "\n")
	}
	if f.json {
		b := strings.builder_make()
		strings.write_byte(&b, '{')
		wire.str_member(&b, "session", session)
		wire.str_member(&b, "turn", r.turn)
		wire.str_member(&b, "state", r.state if r.state != "" else "failed")
		wire.str_member(&b, "answer", r.answer)
		wire.str_member(&b, "reason", reason)
		strings.write_string(&b, `,"usage":{`)
		for key in ([]string{"input", "output", "cache_read", "cache_write"}) {
			wire.raw_member(&b, key, fmt.tprint(max(wire.integer(now, "usage", key) - wire.integer(state, "usage", key), 0)))
		}
		cost := wire.number(now, "usage", "dollars") - wire.number(state, "usage", "dollars")
		wire.raw_member(&b, "dollars", fmt.tprintf("%.6f", max(cost, 0)))
		fmt.sbprintf(&b, `}},"seconds":%.1f}}`, time.duration_seconds(time.tick_since(r.began)))
		strings.write_byte(&b, '\n')
		sys.write_all(sys.STDOUT, strings.to_string(b))
	}
	if reason != "" {
		fmt.eprintfln("nodecode: %s", plain(reason))
	}
	if r.turn != "" && !f.ephemeral {
		of := fmt.tprintf(" -p %s", f.profile) if f.profile != "" else ""
		fmt.eprintfln("session %s; nodecode-odin%s run --session %s goes on with it", session, of, session)
	}
	os.exit(int(code))
}

@(private)
stop_on_interrupt :: proc(r: ^Run) {
	rings: bool
	if interrupts, rings = sys.make_bell(); !rings {
		finish(r, .Failed, "the system has no pipe to give")
	}
	sys.on_signal({.Interrupt}, proc "c" () {
		sys.ring(interrupts)
	})
	sys.apart(r, proc(r: ^Run) {
		for {
			sys.wait({interrupts.from}, -1)
			sys.hush(interrupts)
			sync.guard(&r.lock)
			if r.interrupted {
				os.exit(130)
			}
			r.interrupted = true
			sync.cond_broadcast(&r.changed)
		}
	})
}

// On the link's thread.
@(private)
on_run_event :: proc(data: rawptr, event: client.Event) {
	r := (^Run)(data)
	context.allocator = runtime.heap_allocator()
	sync.guard(&r.lock)
	defer sync.cond_broadcast(&r.changed)
	if event.kind == .Started && event.command != "" && event.command == r.command {
		r.turn = strings.clone(event.turn)
	}
	mine := event.turn != "" && event.turn == r.turn
	#partial switch event.kind {
	case .Ready:
		if client.untaken(r.link, event, r.command) {
			r.state, r.reason = "failed", "the organism stopped before it took the prompt"
		}
	case .Gone:
		r.state, r.reason = "failed", strings.clone(event.text)
	case .Note:
		if r.turn != "" {
			tell_aside(event.text)
		}
	}
	if !mine {
		return
	}
	#partial switch event.kind {
	case .Text:
		tell_answer(r, client.unsent(&r.shown, event.text))
	case .Voided:
		client.voided(&r.shown)
	case .Answer:
		tell_answer(r, client.unsent_of(&r.shown, event.text))
		if r.open && !event.goes_on {
			tell_answer(r, "\n")
		}
		if event.text != "" {
			whole := strings.concatenate({r.answer if r.goes_on else "", event.text})
			delete(r.answer)
			r.answer = whole
		}
		r.goes_on = event.goes_on
	case .Call:
		tell_aside(call_told(event.text))
	case .Result:
		tell_aside(preview(event.text, 6))
	case .Completed:
		r.state = "completed"
	case .Failed:
		r.state, r.reason = "failed", strings.clone(event.text)
	case .Cancelled:
		r.state = "cancelled"
		if r.reason == "" {
			r.reason = "it was stopped"
		}
	}
}

@(private)
tell_answer :: proc(r: ^Run, text: string) {
	if text == "" || r.flags.json || r.unread {
		return
	}
	r.open = text[len(text) - 1] != '\n'
	r.unread = !sys.write_all(sys.STDOUT, plain(text))
}

@(private)
tell_aside :: proc(text: string) {
	rest := strings.trim_space(plain(text))
	for line in strings.split_lines_iterator(&rest) {
		fmt.eprintfln("  %s", line)
	}
}
