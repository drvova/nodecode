package main

import "../history"
import "../home"
import "../organism"
import "../profiles"
import "../store"
import "../sys"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:sync"
import "core:time"

// Completion on Tab. A shell's script only asks `__complete` with the words so
// far, so that nothing in it can age.

// A person waits for it behind a key. Nearly all is there in a few milliseconds;
// the catalog of models alone takes some 150 on a fast machine, and a slow one is
// to offer them too.
@(private)
COMPLETE_WITHIN :: 900 * time.Millisecond

@(private)
SESSIONS_OFFERED :: 20

@(private)
Shell_Script :: struct {
	shell, script: string,
}

@(private)
SHELL_SCRIPTS := [?]Shell_Script {
	{"bash", BASH_SCRIPT},
	{"zsh", ZSH_SCRIPT},
	{"fish", FISH_SCRIPT},
	{"powershell", POWERSHELL_SCRIPT},
}

// Readline takes a ':' for the end of a word, so what is ahead of it is typed
// already, and is not said again.
@(private)
BASH_SCRIPT :: `# nodecode-odin completions bash > ~/.local/share/bash-completion/completions/nodecode-odin
_nodecode_odin() {
  local line=${COMP_LINE:0:COMP_POINT} words word about typed
  read -r -a words <<<"$line"
  [[ $line != *[[:space:]] ]] || words+=("")
  typed=${words[${#words[@]}-1]}
  if [[ $COMP_WORDBREAKS == *:* && $typed == *:* ]]; then typed=${typed%"${typed##*:}"}; else typed=; fi
  COMPREPLY=()
  while IFS=$'\t' read -r word about; do
    COMPREPLY+=("${word#"$typed"}")
  done < <(nodecode-odin __complete "${words[@]:1}" 2>/dev/null)
}
complete -o default -F _nodecode_odin nodecode-odin
`

@(private)
ZSH_SCRIPT :: `#compdef nodecode-odin
# nodecode-odin completions zsh > a folder of your $fpath/_nodecode-odin
# or in ~/.zshrc, after compinit: source <(nodecode-odin completions zsh)
_nodecode_odin() {
  local -a before found
  local word about
  (( CURRENT > 2 )) && before=("${(@Q)words[2,CURRENT-1]}")
  while IFS=$'\t' read -r word about; do
    found+=("${word//:/\\:}:$about")
  done < <(nodecode-odin __complete "${before[@]}" "$PREFIX" 2>/dev/null)
  if (( ${#found} )); then _describe nodecode-odin found; else _files; fi
}
if [[ ${funcstack[1]} == _nodecode-odin ]]; then _nodecode_odin; else compdef _nodecode_odin nodecode-odin; fi
`

@(private)
FISH_SCRIPT :: `# nodecode-odin completions fish > ~/.config/fish/completions/nodecode-odin.fish
function __nodecode_odin
  set -l before (commandline -opc)
  set -l typed (commandline -ct)
  set -e before[1]
  nodecode-odin __complete $before "$typed" 2>/dev/null
end
complete -c nodecode-odin -f -a '(__nodecode_odin)'
`

// Windows PowerShell drops an empty argument, so one goes as two quotes.
@(private)
POWERSHELL_SCRIPT :: `# In your $PROFILE: nodecode-odin completions powershell | Out-String | Invoke-Expression
Register-ArgumentCompleter -Native -CommandName nodecode-odin, nodecode-odin.exe -ScriptBlock {
  param($typed, $line, $cursor)
  $before = @($line.CommandElements | Select-Object -Skip 1 |
    Where-Object { $_.Extent.EndOffset -lt $cursor } | ForEach-Object { $_.Extent.Text.Trim("'", '"') })
  $last = if ("$typed") { "$typed" } else { '""' }
  nodecode-odin __complete @before $last 2>$null | ForEach-Object {
    $word, $about = $_ -split "` + "`" + `t", 2
    if (-not $about) { $about = $word }
    [System.Management.Automation.CompletionResult]::new($word, $word, 'ParameterValue', $about)
  }
}
`

@(private)
print_completions :: proc(words: []string) -> ! {
	if len(words) == 1 {
		for s in SHELL_SCRIPTS {
			if s.shell == words[0] {
				fmt.print(s.script)
				os.exit(0)
			}
		}
	}
	quit(2, "completions takes the name of a shell: bash, zsh, fish or powershell")
}

// What a flag takes behind it.
@(private)
Takes :: enum {
	Nothing,
	Text,
	Profile,
	Model,
	Effort,
	Session,
}

@(private)
Flag :: struct {
	// Empty for one that goes ahead of a command.
	command, name, short: string,
	takes:                Takes,
	about:                string,
}

@(private)
FLAGS := [?]Flag {
	{"", "--profile", "-p", .Profile, "use this profile"},
	{"", "--continue", "-c", .Nothing, "go on with the session last used in this folder"},
	{"", "--ephemeral", "", .Nothing, "keep the session in memory only"},
	{"", "--line", "", .Nothing, "the shell line by line"},
	{"", "--version", "", .Nothing, "print the version"},
	{"", "--help", "-h", .Nothing, "print the usage"},
	{"run", "--model", "-m", .Model, "PROVIDER/MODEL, for its session alone"},
	{"run", "--effort", "-e", .Effort, "how hard the model is to think"},
	{"run", "--session", "", .Session, "go on with a session"},
	{"run", "--seconds", "", .Text, "the longest it may take"},
	{"run", "--json", "", .Nothing, "one object at the end, in place of the answer"},
	{"run", "--profile", "-p", .Profile, "use this profile"},
	{"run", "--ephemeral", "", .Nothing, "keep the session in memory only"},
	{"rpc", "--cursor", "", .Text, "resume past a log position"},
	{"add", "--yes", "", .Nothing, "install it without asking"},
	{"web", "--print", "", .Nothing, "print the link and end"},
	{"import", "--yes", "", .Nothing, "do what it said it would"},
	{"update", "--check", "", .Nothing, "only look for a newer release"},
}

@(private)
Candidate :: struct {
	word, about: string,
}

// complete_words prints what can stand where the last of the words is, and
// leaves. Nothing at all is its answer to any trouble, and to a lack of time.
@(private)
complete_words :: proc(words: []string) -> ! {
	@(static)
	said: sync.Mutex
	late: int
	sys.apart(&late, proc(_: ^int) {
		time.sleep(COMPLETE_WITHIN)
		// Never let go: whoever has it is the one that ends the process.
		sync.lock(&said)
		os.exit(0)
	})
	b := strings.builder_make()
	for c in candidates_for(words) {
		fmt.sbprintf(&b, "%s\t%s\n", one_line(c.word), one_line(c.about))
	}
	sync.lock(&said)
	sys.write_all(sys.STDOUT, strings.to_string(b))
	os.exit(0)
}

@(private)
one_line :: proc(text: string) -> string {
	line, _ := strings.replace_all(plain(text), "\n", " ")
	line, _ = strings.replace_all(line, "\t", " ")
	return line
}

@(private)
candidates_for :: proc(words: []string) -> []Candidate {
	found := make([dynamic]Candidate)
	typed := words[len(words) - 1] if len(words) > 0 else ""
	if typed == `""` {
		typed = ""
	}
	profile, provider, model, command: string
	behind := 0
	takes := Takes.Nothing
	for word in words[:max(len(words) - 1, 0)] {
		was := takes
		takes = .Nothing
		switch {
		case was == .Profile:
			profile = word
		case was == .Model:
			provider, _, model = strings.partition(word, "/")
		case was != .Nothing:
		case word == "--":
			return nil
		case len(word) > 1 && word[0] == '-':
			for f in FLAGS {
				if f.command == command && (word == f.name || word == f.short) {
					takes = f.takes
				}
			}
		case command == "":
			command = word
		case:
			behind += 1
		}
	}

	add :: proc(found: ^[dynamic]Candidate, typed, word, about: string) {
		if strings.has_prefix(word, typed) {
			append(found, Candidate{word, about})
		}
	}
	switch {
	case takes == .Nothing && strings.has_prefix(typed, "-"):
		for f in FLAGS {
			if f.command == command {
				add(&found, typed, f.name, f.about)
				if f.short != "" {
					add(&found, typed, f.short, f.about)
				}
			}
		}
		return found[:]
	case takes == .Nothing && command == "":
		for c in commands_of(USAGE) {
			add(&found, typed, c.word, c.about)
		}
		return found[:]
	case takes == .Nothing && command == "completions" && behind == 0:
		for s in SHELL_SCRIPTS {
			add(&found, typed, s.shell, "")
		}
		return found[:]
	case takes == .Nothing && behind == 0 && (command == "resume" || command == "rpc"):
		takes = .Session
	}

	if takes == .Profile {
		for name in profiles.names() {
			add(&found, typed, name, "a profile")
		}
		return found[:]
	}
	root, problem := home.locate(profile)
	if problem != "" || !os.is_directory(root) {
		return nil
	}
	h: home.Home
	if h, problem = home.open(root); problem != "" {
		return nil
	}
	switch takes {
	case .Model:
		for o in home.offers(h) {
			add(&found, typed, fmt.tprintf("%s/%s", o.provider, o.model), o.name)
		}
	case .Effort:
		rungs := home.EFFORTS[:]
		about: string
		if p, unknown := home.described(h, provider, model); unknown == "" {
			rungs, about = home.ladder(p), fmt.tprintf("%s/%s", p.id, p.model)
		}
		for rung in rungs {
			add(&found, typed, rung, about)
		}
	case .Session:
		log, log_problem := store.peek(home.path(h, "odin/history.db"))
		if log_problem != "" {
			return nil
		}
		entries, _ := history.list(log, "", SESSIONS_OFFERED, own = true)
		for e in entries {
			add(&found, typed, e.id, e.title)
		}
	case .Nothing:
		if command == "cells" && behind == 0 {
			for c in organism.cells_in(h.root) {
				add(&found, typed, c.name, c.about)
			}
		}
	case .Text, .Profile:
	}
	return found[:]
}

// commands_of reads the commands out of the usage, each once: two spaces, the
// command and what it takes, then two spaces or more and what it is for.
@(private)
commands_of :: proc(usage: string) -> []Candidate {
	found := make([dynamic]Candidate)
	rest := usage[:max(strings.index(usage, "In the shell:"), 0)]
	next: for line in strings.split_lines_iterator(&rest) {
		if len(line) < 3 || line[:2] != "  " || line[2] == ' ' || line[2] == '-' {
			continue
		}
		name, _, _ := strings.partition(line[2:], " ")
		for c in found {
			if c.word == name {
				continue next
			}
		}
		_, _, about := strings.partition(line[2:], "  ")
		about = strings.trim_space(about)
		// The first words are enough beside a candidate.
		for end in ([]string{"; ", ": "}) {
			about, _, _ = strings.partition(about, end)
		}
		append(&found, Candidate{name, strings.trim_suffix(about, ";")})
	}
	return found[:]
}
