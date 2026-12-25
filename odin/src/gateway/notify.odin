package gateway

import "../history"
import "../home"
import "../programs"
import "../sys"
import "../wire"
import "core:encoding/base64"
import "core:fmt"
import "core:strings"
import "core:unicode/utf16"

// A desktop notice for a person who looked away: a turn ended, or a question
// waits. The config's `notify` section turns it on by being there; `enabled`
// says otherwise. A turn that was stopped sends none: the person did that.

// Whether a notice that could not start was said: once is enough.
@(private)
notice_failed: bool

// A toast by the id of Windows PowerShell, for one of an app that is not
// installed is dropped. The texts are in base64: a failed turn's is a
// provider's, and would run as script.
@(private)
TOAST :: `$d = { param($s) [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($s)) }
$m = [Windows.UI.Notifications.ToastNotificationManager, Windows.UI.Notifications, ContentType = WindowsRuntime]
$x = $m::GetTemplateContent([Windows.UI.Notifications.ToastTemplateType]::ToastText02)
$t = $x.GetElementsByTagName('text')
[void]$t.Item(0).AppendChild($x.CreateTextNode((& $d '~title~')))
[void]$t.Item(1).AppendChild($x.CreateTextNode((& $d '~body~')))
$m::CreateToastNotifier('{1AC14E77-02E7-4E5D-B744-2EB1AE5198B7}\WindowsPowerShell\v1.0\powershell.exe').Show([Windows.UI.Notifications.ToastNotification]::new($x))`

@(private)
NOTICE_TITLE :: "Nodecode"

// notice_command is what shows a notice: the config's own command with its
// marks filled in, else the desktop's.
@(private)
notice_command :: proc(own: []wire.Value, body: string, toast: bool) -> []string {
	context.allocator = context.temp_allocator
	words := make([dynamic]string)
	switch {
	case len(own) > 0:
		for word in own {
			// One pass over each word: a body may have a mark's look itself.
			for part, i in strings.split(word.(string) or_else "", "{body}") {
				filled, _ := strings.replace_all(part, "{title}", NOTICE_TITLE)
				if i == 0 {
					append(&words, filled)
				} else {
					last := &words[len(words) - 1]
					last^ = strings.concatenate({last^, body, filled})
				}
			}
		}
	case toast:
		text :: proc(s: string) -> string {
			return base64.encode(transmute([]byte)s)
		}
		script, _ := strings.replace_all(TOAST, "~title~", text(NOTICE_TITLE))
		script, _ = strings.replace_all(script, "~body~", text(body))
		units := make([]u16, len(script))
		n := utf16.encode_string(units, script)
		append(&words, "powershell.exe", "-NoProfile", "-NonInteractive", "-EncodedCommand", base64.encode(([^]byte)(raw_data(units))[:n * 2]))
	case:
		append(&words, "notify-send", "--app-name=" + NOTICE_TITLE, NOTICE_TITLE, body)
	}
	return words[:]
}

// pop shows a notice where the config asks for it. attached is whether a
// person's shell is there to have heard of it. warning is what to tell them
// when it cannot be shown.
@(private)
pop :: proc(g: ^Gateway, body: string, attached: bool) -> (warning: string) {
	context.allocator = context.temp_allocator
	h, problem := home.open(g.root)
	section := wire.at(h.config, "notify")
	enabled, said := wire.at(section, "enabled").(bool)
	if problem != "" || !wire.is_object(section) || said && !enabled || !attached && wire.str(section, "scope") != "all" {
		return ""
	}
	// Under Windows' own Linux the desktop is Windows'.
	toast := ODIN_OS == .Windows || strings.contains(strings.to_lower(sys.machine().release), "microsoft")
	argv := notice_command(wire.array(section, "command"), body, toast)
	nowhere := sys.nowhere()
	defer sys.close(nowhere)
	if programs.detach(argv, g.root, nowhere, nowhere, nowhere) || notice_failed {
		return ""
	}
	notice_failed = true
	return fmt.tprintf("notify: %s cannot be started", argv[0])
}

// pop_end says that a turn is over, but for a fork's, which is a part of
// another's. The caller holds the session's lock.
@(private)
pop_end :: proc(live: ^Live, kind, detail: string) {
	if kind == history.CANCELLED || history.is_fork(live.past.id) {
		return
	}
	body := fmt.tprintf("Ready for input — %s", labelled(live))
	if kind == history.FAILED {
		first, _, _ := strings.partition(strings.trim_space(detail), "\n")
		body = fmt.tprintf("Turn failed — %s: %s", labelled(live), strings.cut(first, 0, 120))
	}
	if warning := pop(live.g, body, len(live.followers) > 0); warning != "" {
		broadcast(live, typed("organism.notice", "", {"text", warning}, {"level", LEVELS[.Warning]}))
	}
}

// pop_question says that a question waits. A shell that puts it to the person
// is always there, or it would not be asked.
@(private)
pop_question :: proc(g: ^Gateway, live: ^Live, title: string) {
	of := fmt.tprintf(" — %s", labelled(live)) if live != nil else ""
	if warning := pop(g, fmt.tprintf("A question waits%s: %s", of, title), true); warning != "" {
		notice(g, live, {text = warning, level = .Warning})
	}
}

// labelled is a session as a notice names it: by its folder.
@(private)
labelled :: proc(live: ^Live) -> string {
	folder := strings.trim_right(live.past.folder, "/")
	name := folder[strings.last_index_byte(folder, '/') + 1:]
	return name if name != "" else live.past.id
}
