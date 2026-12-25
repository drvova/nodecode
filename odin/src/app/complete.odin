package main

import "../commands"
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

// A person waits for it behind a key.
@(private)
COMPLETE_WITHIN :: 180 * time.Millisecond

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
print_completions :: proc(l: ^Launch) {
	if len(l.rest) == 1 {
		for s in SHELL_SCRIPTS {
			if s.shell == l.rest[0] {
				fmt.print(s.script)
				os.exit(0)
			}
		}
	}
	quit(2, "completions takes the name of a shell: bash, zsh, fish or powershell")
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
	profile, provider, model: string
	command: commands.Name
	// What can stand where the word is: a command or the flags ahead of one, or what the
	// command takes.
	ahead := true
	flags := commands.LAUNCH
	behind := 0
	takes := commands.Takes.Nothing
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
			if flag, known := commands.flag_named(word); known && flag in commands.flags_in(flags) {
				takes = commands.FLAGS[flag].takes
			}
		case ahead:
			known: bool
			if command, known = commands.named(word); !known || WORDS[command] == nil {
				return nil
			}
			ahead, flags = false, commands.COMMANDS[command].word.flags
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
		for o in flags {
			if o.about != "" {
				add(&found, typed, commands.FLAGS[o.flag].name, in_short(o.about))
				if short := commands.FLAGS[o.flag].short; short != "" {
					add(&found, typed, short, in_short(o.about))
				}
			}
		}
		return found[:]
	case takes == .Nothing && ahead:
		for c, name in commands.COMMANDS {
			if c.word.about != "" {
				add(&found, typed, commands.name_of(name), in_short(c.word.about))
			}
		}
		return found[:]
	case takes == .Nothing && command == .completions && behind == 0:
		for s in SHELL_SCRIPTS {
			add(&found, typed, s.shell, "")
		}
		return found[:]
	case takes == .Nothing && behind == 0 && (command == .resume || command == .rpc):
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
		if command == .cells && behind == 0 {
			for c in organism.cells_in(h.root) {
				add(&found, typed, c.name, c.about)
			}
		}
	case .Text, .Profile:
	}
	return found[:]
}

// in_short is the first words of what something is for, which are enough beside a candidate.
@(private)
in_short :: proc(about: string) -> string {
	short := about
	for end in ([]string{"; ", ": ", ". "}) {
		short, _, _ = strings.partition(short, end)
	}
	return short
}
