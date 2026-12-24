package port

import "core:fmt"
import "core:slice"
import "core:strings"

// Helpers of the Lisp build cells call most, and what does the same here.
@(private, rodata)
HELPERS := [?][2]string {
	{"nlk:json-value", "`wire.at(v, \"a\", \"b\")`, or by type `wire.str`, `wire.integer`, `wire.number`, `wire.array`, `wire.object`; what is absent or of another type reads as nothing"},
	{"nlk:json-array", "`wire.array(v, \"a\")`"},
	{"nlk:json-object", "a `strings.Builder` with `wire.str_member`, `wire.member` and `wire.quote`"},
	{"nlk:make-json-object", "as `nlk:json-object`"},
	{"nlk:copy-json-object", "as `nlk:json-object`"},
	{"nlk:encode-json-object", "`wire.encode(&b, value)` for a `wire.Value`"},
	{"nlk:decode-json", "`wire.parse(text)`, which answers a value and whether it was JSON"},
	{"nlk:pretty-json", "`wire.encode`; there is no layout"},
	{"nlk:http", "`nc.http(url, \"POST\", headers, body, seconds)`; it does not fail, but answers status 0 and why in `failure`"},
	{"nlk:body-text", "`r.body` of what `nc.http` answered"},
	{"nle:transport-failure-label", "`r.failure` of what `nc.http` answered"},
	{"nlk:trimmed", "`strings.trim_space`"},
	{"nlk:one-line", "`strings.join(strings.fields(text), \" \")`"},
	{"nlk:clip", "a slice up to a whole character, and `…` after it"},
	{"nlk:split-words", "`strings.fields`"},
	{"nlk:lines", "`strings.split_lines`"},
	{"nlk:when-let", "`if x := ...; x != \"\" {`"},
	{"nlk:if-let", "`if x := ...; x != \"\" {`"},
	{"nlk:config-error", "a line of `cell.json` where that can say it (type, enum, minimum, required); else answer the sentence as text"},
	{"nlk:home", "`nc.data()`, the cell's own folder"},
	{"nlk:expand-home", "`nc.read_file` and `nc.write_file` take `~/`"},
	{"nlk:read-text", "`nc.read_file(path)`"},
	{"nlk:write-file-atomically", "`nc.write_file(path, text)`, which is atomic"},
	{"nlk:run-bounded", "`nc.sh_status(command, folder)`"},
	{"nlk:sha", "`core:crypto/hash`"},
	{"nlk:unix-now", "`time.to_unix_seconds(time.now())`"},
	{"nlk:iso-now", "`time.time_to_rfc3339(time.now())`"},
	{"nlk:iso-time", "`time.time_to_rfc3339`"},
	{"nlk:spawn", "`core:thread`; it speaks as the cell. End it in `stop`"},
	{"nlk:worker-start", "a loop in `run` that sleeps, or a `core:thread`"},
	{"nlk:worker-stop", "`run`'s own thread is ended for you; end others in `stop`"},
	{"nlk:session-state-get", "`nc.state_get(key)`"},
	{"nlk:with-handlers", "answers with an `ok` or a problem text"},
	{"nle:failure", "answer the text itself, beginning with `ERROR: `"},
	{"nle:notice", "`nc.notice(text, .Warning, key)`"},
	{"nle:status-row", "`nc.row(key, text, session)`"},
	{"nle:submit", "`nc.submit(prompt, session)`"},
	{"nle:turn", "`nc.session()` for the session; there is nothing on the turn"},
	{"nle:on-stop", "`stop :: proc()`"},
	{"nle:list-dialog", "text: a command answers no dialog. `nc.ask(title, ..choices)` asks one question"},
	{"nle:run-row", "as `nle:list-dialog`"},
	{"nle:ask-row", "as `nle:list-dialog`"},
	{"nle:bare-args-p", "`strings.trim_space(args) == \"\"`"},
	{"nle::credential-env", "a setting of the type secret"},
	{"ppcre:scan", "`core:text/regex`"},
	{"ppcre:regex-replace-all", "`core:text/regex`"},
	{"ppcre:register-groups-bind", "`core:text/regex`"},
	{"ppcre:do-matches-as-strings", "`core:text/regex`"},
	{"setting", "a field of `own.settings()`, with `_` for `-`"},
	{"fail", "answer the sentence as text, beginning with `ERROR: `"},
	{"define-verb", "a procedure: evaluated code calls it once it has imported `cells:NAME`"},
}

// instructions is PORT.md: what was written, what is not here, and each piece
// left, those first that others are built on.
@(private)
instructions :: proc(p: ^Port, folder: string) -> string {
	order := make([dynamic]int)
	for i in 0 ..< len(p.items) {
		visit(p, i, &order)
	}
	for item in p.items {
		p.result.left += 1
		p.result.lines += strings.count(item.source, "\n") + 1
	}
	base := folder[strings.last_index_byte(strings.trim_right(folder, "/"), '/') + 1:]
	b := strings.builder_make()
	fmt.sbprintf(&b, "# %s, from %s\n\n", p.name, base)
	fmt.sbprintf(&b, "Written: cell.json (%d settings, %d tools, %d commands), %d constants, and the procedures nodecode calls.\n", p.result.settings, p.result.tools, p.result.commands, p.result.constants)
	fmt.sbprintf(&b, "Left: %d definitions, %d lines, below in the order they build on one another. The cell does not build until each that is used is there.\n\n", p.result.left, p.result.lines)
	strings.write_string(&b, "To finish it: translate them into this folder, run `nc.cell_on(\"")
	fmt.sbprintf(&b, "%s\")`, which names what is missing, and try each tool and command. `nc.help(\"cells\")` is the manual. Then delete this file.\n", p.name)
	strings.write_string(&b, "The generated types are in `own`: `own.settings()`, and `own.Name_Call` for a tool. A member that need not be given is a `Maybe`.\n")
	if len(p.notes) > 0 {
		strings.write_string(&b, "\n## Different here\n\n")
		for each in p.notes {
			fmt.sbprintf(&b, "- %s\n", each)
		}
	}
	calls := make(map[string]int)
	for item in p.items {
		count_calls(item.form, &calls)
	}
	table := strings.builder_make()
	for helper in HELPERS {
		if calls[helper[0]] > 0 {
			fmt.sbprintf(&table, "| `%s` | %s |\n", helper[0], helper[1])
			delete_key(&calls, helper[0])
		}
	}
	if strings.builder_len(table) > 0 {
		fmt.sbprintf(&b, "\n## What it calls\n\n| Lisp | Here |\n| --- | --- |\n%s", strings.to_string(table))
	}
	unknown := make([dynamic]string)
	for symbol in calls {
		if strings.has_prefix(symbol, "nl") && strings.contains(symbol, ":") || strings.has_prefix(symbol, "nck:") {
			append(&unknown, fmt.tprintf("`%s`", symbol))
		}
	}
	slice.sort(unknown[:])
	if len(unknown) > 0 {
		fmt.sbprintf(&b, "\nIt also uses these parts of the Lisp build, for which nothing is noted: %s\n", strings.join(unknown[:], ", "))
	}
	strings.write_string(&b, "\n## Left to translate\n")
	for at in order {
		item := p.items[at]
		fence := "```"
		for strings.contains(item.source, fence) {
			fence = fmt.tprintf("%s`", fence)
		}
		title := item.name if item.name != "" else item.kind
		fmt.sbprintf(&b, "\n### %s", identifier(title))
		fmt.sbprintf(&b, "\n\n%s `%s`, in %s\n\n%slisp\n%s\n%s\n", item.kind, title, item.file, fence, item.source, fence)
	}
	return strings.to_string(b)
}

@(private)
visit :: proc(p: ^Port, at: int, order: ^[dynamic]int) {
	item := &p.items[at]
	if item.seen {
		return
	}
	item.seen = true
	below(p, item.form, order)
	append(order, at)
}

@(private)
below :: proc(p: ^Port, form: Form, order: ^[dynamic]int) {
	if form.kind == .Symbol {
		if at, found := p.index[bare(form.text)]; found {
			visit(p, at, order)
		}
	}
	for item in form.items {
		below(p, item, order)
	}
}

@(private)
count_calls :: proc(form: Form, calls: ^map[string]int) {
	if form.kind == .Symbol && form.text[0] != ':' && form.text[0] != '&' {
		calls[form.text] += 1
	}
	for item in form.items {
		count_calls(item, calls)
	}
}
