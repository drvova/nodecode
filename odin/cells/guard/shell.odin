package guard

import "core:strings"

// cut_commands cuts what a shell is given into its commands: a ; & | or newline
// outside of quotes begins the next.
cut_commands :: proc(text: string) -> []string {
	found := make([dynamic]string)
	add :: proc(found: ^[dynamic]string, command: string) {
		if line := one_line(command); line != "" {
			append(found, line)
		}
	}
	start := 0
	quote: byte
	for i := 0; i < len(text); i += 1 {
		switch c := text[i]; {
		case c == '\\' && quote != '\'':
			i += 1
		case quote != 0:
			if c == quote {
				quote = 0
			}
		case c == '"' || c == '\'':
			quote = c
		case c == ';' || c == '&' || c == '|' || c == '\n':
			add(&found, text[start:i])
			start = i + 1
		}
	}
	add(&found, text[start:])
	return found[:]
}

// one_line keeps a newline inside a command, quoted or escaped, from looking like
// the start of another.
@(private)
one_line :: proc(command: string) -> string {
	joined, _ := strings.replace_all(command, "\\\n", " ")
	joined, _ = strings.replace_all(joined, "\r", " ")
	joined, _ = strings.replace_all(joined, "\n", " ")
	return strings.trim_space(joined)
}

// shell_script is what a program that is itself a shell is told to run:
// {"bash", "-lc", SCRIPT} or {"cmd", "/c", WORDS...}. Nothing else than such a
// list gives os.process_exec a shell.
@(private)
shell_script :: proc(words: []string) -> (script: string, found: bool) {
	name := strings.to_lower(words[0][strings.last_index_any(words[0], "/\\") + 1:])
	switch strings.trim_suffix(name, ".exe") {
	case "sh", "bash", "dash", "zsh":
		for word, i in words[:len(words) - 1] {
			if i > 0 && strings.has_prefix(word, "-") && !strings.has_prefix(word, "--") && strings.has_suffix(word, "c") {
				return words[i + 1], true
			}
		}
	case "cmd":
		for word, i in words {
			if strings.equal_fold(word, "/c") {
				return strings.join(words[i + 1:], " "), true
			}
		}
	}
	return
}
