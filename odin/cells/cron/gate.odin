package cron

import "core:fmt"
import "core:odin/tokenizer"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "nodecode:cell"
import "nodecode:nc"
import "nodecode:wire"

// What a wake may do: look. The tests go by what is known to only read, and refuse the
// rest, so that what nobody thought of is refused too. It holds a wake that drifts, not one
// that sets out to get around it: it runs in the same process.

// A job's session is held from the jobs, and a wake to looking.
@(on = "call")
judge :: proc(call: cell.Call) -> string {
	context.allocator = context.temp_allocator
	arguments, _ := wire.parse(call.arguments)
	if call.tool == "cron" {
		switch wire.str(arguments, "action") {
		case "add", "edit", "resume", "run", "remove":
			if is_of_a_job(root_session(nc.session())) {
				return "a job's own session cannot add, edit, resume, run or remove jobs"
			}
		}
	}
	session := nc.session()
	{
		sync.guard(&lock)
		job := job_of(WAKE)
		if job == nil || !is_wake(job) || job.session != session || job.fire.began == 0 {
			return ""
		}
		job.wake.made += 1
		if job.wake.made > job.wake.calls {
			return fmt.tprintf("this wake has made the %d calls it may; answer now, with what you have", job.wake.calls)
		}
	}
	if why := call_refusal(call.tool, arguments, cell.settings(Settings).wake_tools); why != "" {
		return fmt.tprintf("a wake may only look: %s. Say in your answer what should be changed", why)
	}
	return ""
}

// call_refusal is why a call does more than read, or "".
call_refusal :: proc(tool: string, arguments: wire.Value, others: []string) -> string {
	switch tool {
	case "eval":
		if strings.trim_space(wire.str(arguments, "define")) != "" {
			return "define keeps what it defines"
		}
		return code_refusal(wire.str(arguments, "run"), wire.at(arguments, "strings"))
	case "cron":
		switch action := wire.str(arguments, "action"); action {
		case "list", "show", "runs", "next_wake":
			return ""
		case:
			return fmt.tprintf("the action %s changes the jobs", action)
		}
	}
	return "" if slice.contains(others, tool) else fmt.tprintf("the tool %s is not in the setting wake_tools", tool)
}

// The packages that only compute.
@(private)
PURE := []string{"core:bytes", "core:encoding/base64", "core:encoding/csv", "core:encoding/hex", "core:encoding/json", "core:fmt", "core:math", "core:slice", "core:sort", "core:strconv", "core:strings", "core:text/regex", "core:time", "core:unicode", "core:unicode/utf8", "nodecode:nc", "nodecode:wire"}

@(private)
NC_READS := []string{"print", "printf", "text", "read_file", "state_get", "eval_status", "eval_await", "recall", "recall_entry", "recall_search", "look", "window", "session", "session_about", "sessions", "turn_about", "index", "help", "cells", "generations", "sh", "sh_status"}

// What a name that stands alone may be, beside those the code gives itself.
@(private)
KNOWN := []string {
	"true", "false", "nil", "_",
	"bool", "byte", "rune", "string", "int", "uint", "i8", "i16", "i32", "i64", "u8", "u16", "u32", "u64", "f32", "f64",
	"len", "cap", "make", "append", "clear", "delete", "delete_key", "pop", "min", "max", "abs", "clamp", "copy", "reserve", "resize", "ordered_remove", "unordered_remove", "assert", "size_of",
}

code_refusal :: proc(code: string, texts: wire.Value) -> string {
	tokens := make([dynamic]tokenizer.Token, context.temp_allocator)
	t: tokenizer.Tokenizer
	tokenizer.init(&t, code, "", proc(pos: tokenizer.Pos, message: string, args: ..any) {})
	for token := tokenizer.scan(&t); token.kind != .EOF; token = tokenizer.scan(&t) {
		if token.kind != .Comment {
			append(&tokens, token)
		}
	}
	// So that what follows a token can be asked for at the end.
	append(&tokens, tokenizer.Token{}, tokenizer.Token{}, tokenizer.Token{}, tokenizer.Token{}, tokenizer.Token{}, tokenizer.Token{})
	all := tokens[:]

	packages := make(map[string]string, context.temp_allocator)
	for path in PURE {
		packages[path[max(strings.last_index_any(path, ":/"), 0) + 1:]] = path
	}
	given := make(map[string]bool, context.temp_allocator)
	for token, i in all {
		if token.kind == .Import {
			named := all[i + 1].kind == .Ident
			path, _, _ := strconv.unquote_string(all[i + 2 if named else i + 1].text, context.temp_allocator)
			if !slice.contains(PURE, path) {
				return fmt.tprintf("it imports %s", path)
			}
			packages[all[i + 1].text if named else path[strings.last_index_any(path, ":/") + 1:]] = path
			continue
		}
		// NAME : and NAME, NAME : give names, as does for NAME, NAME in.
		if token.kind == .Colon || token.kind == .In {
			for at := i - 1; at >= 0 && all[at].kind == .Ident; at -= 2 {
				given[all[at].text] = true
				if at < 2 || all[at - 1].kind != .Comma {
					break
				}
			}
		}
	}
	for name in given {
		if name in packages {
			return fmt.tprintf("it gives the name of the package %s to something else", name)
		}
	}

	for i := 0; i < len(all); i += 1 {
		token := all[i]
		#partial switch token.kind {
		case .Import:
			i += 2 if all[i + 1].kind == .Ident else 1
		case .Foreign, .Asm, .Transmute, .Auto_Cast, .Context, .Hash, .At, .Dollar:
			return fmt.tprintf("%s is not for a wake", token.text)
		case .Ident:
			next := all[i + 1]
			if i > 0 && all[i - 1].kind == .Period {
				// A member, or the name of an enum's.
				if next.kind == .Open_Paren {
					return fmt.tprintf("what .%s(...) calls cannot be told", token.text)
				}
				continue
			}
			if path, is_package := packages[token.text]; is_package && next.kind == .Period {
				member := all[i + 2].text
				if path == "nodecode:nc" {
					if !slice.contains(NC_READS, member) {
						return fmt.tprintf("nc.%s is not among what only reads", member)
					}
					if member == "sh" || member == "sh_status" {
						if why := shell_call_refusal(all[i + 3:], texts); why != "" {
							return why
						}
					}
				}
				i += 2
				continue
			}
			if !given[token.text] && !slice.contains(KNOWN, token.text) && next.kind != .Eq {
				return fmt.tprintf("%s is a name from outside the code", token.text)
			}
		}
	}
	return ""
}

// shell_call_refusal reads ("line"), ("line", "folder") and (nc.text("name")).
@(private)
shell_call_refusal :: proc(tokens: []tokenizer.Token, texts: wire.Value) -> string {
	WANTS :: "the line of nc.sh has to stand in the call"
	if tokens[0].kind != .Open_Paren {
		return WANTS
	}
	line: string
	rest := tokens[1:]
	if rest[0].kind == .String {
		line, _, _ = strconv.unquote_string(rest[0].text, context.temp_allocator)
		rest = rest[1:]
	} else if len(rest) > 6 && rest[0].text == "nc" && rest[2].text == "text" && rest[4].kind == .String && rest[5].kind == .Close_Paren {
		name, _, _ := strconv.unquote_string(rest[4].text, context.temp_allocator)
		line = wire.str(texts, name)
		rest = rest[6:]
	} else {
		return WANTS
	}
	if rest[0].kind != .Close_Paren && rest[0].kind != .Comma {
		return WANTS
	}
	return line_refusal(line)
}

// line_refusal is why a shell line does more than read, or "". Every program of it has to be
// one that is known here, with arguments that only read.
line_refusal :: proc(line: string) -> string {
	text := line
	// Output thrown away is the one redirection that writes nothing.
	for noise in ([]string{"2>&1", "2>/dev/null", "2> /dev/null", ">/dev/null", "> /dev/null"}) {
		text, _ = strings.replace_all(text, noise, " ", context.temp_allocator)
	}
	words := make([dynamic]string, context.temp_allocator)
	word := strings.builder_make(context.temp_allocator)
	open, quote := false, u8(0)
	for i := 0; i <= len(text); i += 1 {
		c := text[i] if i < len(text) else ';'
		if quote != 0 && i < len(text) {
			switch {
			case c == quote:
				quote = 0
			case quote == '"' && (c == '$' || c == '`' || c == '\\'):
				return fmt.tprintf("the shell line has a %c", c)
			case:
				strings.write_byte(&word, c)
			}
			continue
		}
		switch c {
		case '\'', '"':
			quote, open = c, true
		case '>', '<', '$', '`', '(', ')', '{', '}', '\\', '\n', '\r':
			return fmt.tprintf("the shell line has a %q", rune(c))
		case ' ', '\t', ';', '|', '&':
			if open {
				append(&words, strings.clone(strings.to_string(word), context.temp_allocator))
				strings.builder_reset(&word)
				open = false
			}
			if c == ' ' || c == '\t' {
				continue
			}
			if quote != 0 {
				return "the shell line has an open quote"
			}
			doubled := i + 1 < len(text) && text[i + 1] == c && c != ';'
			if c == '&' && !doubled {
				return "the shell line leaves something running"
			}
			if len(words) == 0 {
				return "the shell line has an empty command"
			}
			if why := program_refusal(words[0], words[1:]); why != "" {
				return why
			}
			clear(&words)
			i += 1 if doubled else 0
		case:
			strings.write_byte(&word, c)
			open = true
		}
	}
	return ""
}

@(private)
PLAIN_READERS := []string{"ls", "cat", "head", "wc", "grep", "cut", "tr", "uptime", "free", "df", "du", "ps", "jq", "stat", "file", "basename", "dirname", "realpath", "readlink", "echo", "true", "nproc", "id", "pwd", "md5sum", "sha256sum"}

@(private)
program_refusal :: proc(program: string, args: []string) -> string {
	// option finds a long option, shortened or not, or a letter among short ones.
	option :: proc(args: []string, letters: string, names: ..string) -> bool {
		for arg in args {
			if strings.has_prefix(arg, "--") {
				said, _, _ := strings.partition(arg, "=")
				for name in names {
					if len(said) > 2 && strings.has_prefix(name, said) {
						return true
					}
				}
			} else if len(arg) > 1 && arg[0] == '-' && letters != "" && strings.contains_any(arg, letters) {
				return true
			}
		}
		return false
	}
	plain :: proc(args: []string) -> []string {
		found := make([dynamic]string, context.temp_allocator)
		for arg in args {
			if !strings.has_prefix(arg, "-") {
				append(&found, arg)
			}
		}
		return found[:]
	}
	acts :: proc(program, how: string) -> string {
		return fmt.tprintf("%s %s does more than read", program, how)
	}
	bare := plain(args)
	first := bare[0] if len(bare) > 0 else ""
	switch program {
	case "cd":
		return "" if len(args) == 1 else "cd takes one folder"
	case "date":
		return acts(program, "-s") if option(args, "s", "--set") || first != "" && first[0] != '+' else ""
	case "hostname":
		return acts(program, first) if first != "" || option(args, "Fb", "--file", "--boot") else ""
	case "tail":
		return "tail -f never ends" if option(args, "fF", "--follow", "--retry") else ""
	case "sort":
		return acts(program, "with an output or a program") if option(args, "o", "--output", "--compress-program") else ""
	case "uniq":
		return acts(program, "with a second file") if len(bare) > 1 else ""
	case "sed":
		// Only as sed -n '1,20p': its script can write and run.
		if len(args) >= 2 && args[0] == "-n" && len(args[1]) > 1 && strings.trim_left(args[1], "0123456789,") == "p" && !option(args[2:], "eisf", "--expression", "--in-place", "--file") {
			return ""
		}
		return "sed runs only as sed -n '1,20p' FILE"
	case "rg":
		return acts(program, "with a program") if option(args, "", "--pre", "--hostname-bin") else ""
	case "find":
		for arg in args {
			for act in ([]string{"-exec", "-ok", "-delete", "-fprint", "-fls"}) {
				if strings.has_prefix(arg, act) {
					return acts(program, arg)
				}
			}
		}
		return ""
	case "gh":
		if len(args) >= 2 && slice.contains([]string{"pr", "issue", "run", "release", "repo"}, args[0]) && slice.contains([]string{"view", "list", "checks", "diff", "status"}, args[1]) && !option(args, "w", "--web") {
			return ""
		}
		return acts(program, strings.join(args[:min(2, len(args))], " ", context.temp_allocator))
	case "journalctl":
		return acts(program, "so") if option(args, "f", "--follow", "--rotate", "--vacuum-size", "--vacuum-time", "--vacuum-files", "--flush", "--sync", "--relinquish-var", "--smart-relinquish-var", "--setup-keys", "--update-catalog") else ""
	case "systemctl":
		return "" if slice.contains([]string{"status", "is-active", "is-enabled", "is-failed", "list-units", "list-timers", "list-unit-files", "show", "cat"}, first) else acts(program, first)
	case "docker":
		switch first {
		case "ps", "images", "inspect", "version", "info":
			return ""
		case "logs":
			return "docker logs -f never ends" if option(args, "f", "--follow") else ""
		case "stats":
			return "" if slice.contains(args, "--no-stream") else "docker stats never ends"
		}
		return acts(program, first)
	case "git":
		return git_refusal(args)
	}
	return "" if slice.contains(PLAIN_READERS, program) else fmt.tprintf("%s is not a program a wake may run", program)
}

@(private)
git_refusal :: proc(args: []string) -> string {
	rest := args
	for len(rest) > 0 && strings.has_prefix(rest[0], "-") {
		if rest[0] == "-C" && len(rest) > 1 {
			rest = rest[1:]
		} else if rest[0] != "--no-pager" {
			return fmt.tprintf("git %s is not for a wake", rest[0])
		}
		rest = rest[1:]
	}
	verb := rest[0] if len(rest) > 0 else ""
	switch verb {
	case "log", "status", "diff", "show", "rev-parse", "ls-files", "blame", "shortlog", "describe", "rev-list", "show-ref", "cat-file", "grep":
		for arg in rest[1:] {
			if arg == "-o" || strings.has_prefix(arg, "-O") || strings.has_prefix(arg, "--o") || strings.has_prefix(arg, "--ext") || strings.has_prefix(arg, "--textconv") {
				if arg != "--oneline" && arg != "--only-matching" {
					return fmt.tprintf("git %s %s does more than read", verb, arg)
				}
			}
		}
		return ""
	case "branch":
		for arg in rest[1:] {
			if !slice.contains([]string{"-a", "-r", "-v", "-vv", "-l", "--list", "--all", "--remotes", "--show-current"}, arg) {
				return "git branch with a name makes or moves one"
			}
		}
		return ""
	}
	return fmt.tprintf("git %s does more than read", verb)
}
