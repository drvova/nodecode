package chrome

import "core:encoding/json"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:unicode/utf8"
import "nodecode:wire"

// What the extension answers, as text for the model: the uids and places that the
// next action needs, and little more. All of it is in temporary memory. A member
// that is missing, or not of its type, is passed over, so that an older or newer
// extension can still be read.

USUAL_LIMIT :: 6000

// clip cuts a text, and says that it did and how to see less of more.
clip :: proc(text: string, limit: int) -> string {
	if len(text) <= limit {
		return text
	}
	at := limit
	for at > 0 && !utf8.rune_start(text[at]) {
		at -= 1
	}
	return fmt.tprintf("%s\n[truncated: %d of %d bytes; zoom in with mode, query or nearUid, or raise limit]", text[:at], at, len(text))
}

// one_line has every run of whitespace and control characters as one blank.
one_line :: proc(text: string, most := 120) -> string {
	b := strings.builder_make(context.temp_allocator)
	count, gap := 0, false
	for c in text {
		if strings.is_space(c) || c < ' ' || c == 0x7f {
			gap = count > 0
			continue
		}
		if count + int(gap) >= most {
			strings.write_string(&b, "...")
			break
		}
		if gap {
			strings.write_byte(&b, ' ')
			count += 1
		}
		strings.write_rune(&b, c)
		count, gap = count + 1, false
	}
	return strings.to_string(b)
}

// json_text writes numbers as short as they can be, as a page would show them.
json_text :: proc(value: wire.Value) -> string {
	write :: proc(b: ^strings.Builder, value: wire.Value) {
		#partial switch v in value {
		case json.Float:
			fmt.sbprint(b, v)
		case json.Array:
			strings.write_byte(b, '[')
			for item in v {
				wire.comma(b)
				write(b, item)
			}
			strings.write_byte(b, ']')
		case json.Object:
			strings.write_byte(b, '{')
			keys, _ := slice.map_keys(v, context.temp_allocator)
			slice.sort(keys)
			for key in keys {
				wire.member(b, key)
				write(b, v[key])
			}
			strings.write_byte(b, '}')
		case:
			wire.encode(b, value)
		}
	}
	b := strings.builder_make(context.temp_allocator)
	write(&b, value)
	return strings.to_string(b)
}

quoted :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	wire.quote(&b, text)
	return strings.to_string(b)
}

@(private)
number :: proc(value: wire.Value, path: ..string) -> string {
	#partial switch v in wire.at(value, ..path) {
	case json.Integer:
		return fmt.tprint(v)
	case json.Float:
		return fmt.tprint(v)
	}
	return "0"
}

@(private)
yes :: proc(value: wire.Value, key: string) -> bool {
	return wire.at(value, key).(bool) or_else false
}

// no is false also where nothing is said.
@(private)
no :: proc(value: wire.Value, key: string) -> bool {
	said, is := wire.at(value, key).(bool)
	return is && !said
}

// first is the first of some members that has a text.
@(private)
first :: proc(value: wire.Value, keys: ..string) -> string {
	for key in keys {
		if text := wire.str(value, key); text != "" {
			return text
		}
	}
	return ""
}

@(private)
place :: proc(value: wire.Value) -> string {
	rect := wire.at(value, "rect")
	if !wire.is_object(rect) {
		return "?"
	}
	return fmt.tprintf("%s,%s %sx%s", number(rect, "x"), number(rect, "y"), number(rect, "width"), number(rect, "height"))
}

@(private)
head :: proc(values: []wire.Value, most: int) -> []wire.Value {
	return values[:min(most, len(values))]
}

@(private)
off :: proc(value: wire.Value) -> string {
	return " disabled" if yes(value, "disabled") else ""
}

@(private)
flags :: proc(element: wire.Value) -> string {
	occluded := wire.at(element, "occluded")
	covered := wire.is_object(occluded)
	by := first(occluded, "tag")
	switch {
	case yes(element, "disabled") && covered:
		return fmt.tprintf(" [disabled,occluded-by-%s]", by if by != "" else "?")
	case covered:
		return fmt.tprintf(" [occluded-by-%s]", by if by != "" else "?")
	case yes(element, "disabled"):
		return " [disabled]"
	}
	return ""
}

@(private)
kind :: proc(value: wire.Value, otherwise := "element") -> string {
	said := first(value, "role", "tag")
	return said if said != "" else otherwise
}

@(private)
label :: proc(value: wire.Value, most := 120) -> string {
	return one_line(first(value, "label", "selector"), most)
}

@(private)
element_line :: proc(b: ^strings.Builder, element: wire.Value) {
	within := ""
	if around := wire.at(element, "context"); wire.str(around, "label") != "" {
		within = fmt.tprintf(" in %s %s", wire.str(around, "uid"), one_line(wire.str(around, "label"), 60))
	}
	fmt.sbprintfln(b, "- %s %s%s %s%s @ %s", wire.str(element, "uid"), kind(element), flags(element), label(element), within, place(element))
}

@(private)
field_value :: proc(field: wire.Value, most: int) -> string {
	if value := wire.str(field, "value"); value != "" {
		return fmt.tprintf(" value=%s", one_line(value, most))
	}
	return " value=[redacted]" if yes(field, "valueRedacted") else ""
}

format_snapshot :: proc(snapshot: wire.Value, limit := USUAL_LIMIT) -> string {
	mode := wire.str(snapshot, "mode")
	if !wire.is_object(snapshot) || mode == "full" {
		return clip(json_text(snapshot), limit)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintfln(&b, "# Chrome snapshot%s", fmt.tprintf(" (%s)", mode) if mode != "" else "")
	title := wire.str(snapshot, "title")
	fmt.sbprintln(&b, one_line(title, 200) if title != "" else "(untitled)")
	if url := wire.str(snapshot, "url"); url != "" {
		fmt.sbprintln(&b, url)
	}
	if view := wire.at(snapshot, "viewport"); wire.is_object(view) {
		fmt.sbprintfln(&b, "viewport=%sx%s scroll=%s,%s", number(view, "width"), number(view, "height"), number(view, "scrollX"), number(view, "scrollY"))
	}
	if modal := wire.at(snapshot, "summary", "modal"); wire.is_object(modal) {
		fmt.sbprintfln(&b, "modal: %s %s", wire.str(modal, "uid"), label(modal))
	}
	if focused := wire.at(snapshot, "summary", "focused"); wire.is_object(focused) {
		fmt.sbprintfln(&b, "focused: %s %s %s", wire.str(focused, "uid"), wire.str(focused, "role"), label(focused))
	}
	if hints := wire.array(snapshot, "summary", "hints"); len(hints) > 0 {
		fmt.sbprintln(&b, "\n## Hints")
		for hint in head(hints, 6) {
			fmt.sbprintfln(&b, "- %s", one_line(hint.(string) or_else "", 200))
		}
	}
	format_changes(&b, wire.at(snapshot, "diff"))
	if matches := wire.array(snapshot, "matches"); len(matches) > 0 {
		fmt.sbprintfln(&b, "\n## Matches for %s", quoted(wire.str(snapshot, "query")))
		for m in head(matches, 12) {
			switch wire.str(m, "kind") {
			case "text":
				fmt.sbprintfln(&b, "- %s text %s @ %s", wire.str(m, "uid"), one_line(wire.str(m, "text")), place(m))
			case "region":
				fmt.sbprintf(&b, "- %s region %s headings=", wire.str(m, "uid"), label(m))
				for heading, i in wire.array(m, "headings") {
					fmt.sbprintf(&b, "%s%s", " | " if i > 0 else "", one_line(heading.(string) or_else "", 50))
				}
				fmt.sbprintln(&b)
			case:
				fmt.sbprintfln(&b, "- %s %s%s %s @ %s", wire.str(m, "uid"), kind(m), off(m), label(m), place(m))
			}
		}
	}
	is_map := mode == "pageMap"
	if is_map {
		format_map(&b, wire.at(snapshot, "pageMap"))
	}
	if layout := wire.array(snapshot, "layout"); len(layout) > 0 && mode != "changes" {
		fmt.sbprintln(&b, "\n## Layout / context")
		for part in head(layout, 18 if is_map else 6) {
			said := first(part, "label", "text")
			fmt.sbprintfln(&b, "- %s %s %s @ %s", wire.str(part, "uid"), kind(part, "section"), one_line(said if said != "" else "(unnamed section)", 110), place(part))
			for list in ([]struct{key: string, most: int}{{"fields", 4}, {"actions", 5}}) {
				for item, i in head(wire.array(part, list.key), list.most) {
					fmt.sbprintf(&b, "%s%s%s %s", fmt.tprintf("  %s: ", list.key) if i == 0 else "; ", wire.str(item, "uid"), off(item), one_line(first(item, "label", "role"), 40))
				}
				if len(wire.array(part, list.key)) > 0 {
					fmt.sbprintln(&b)
				}
			}
		}
	}
	fields, submits := wire.array(snapshot, "forms", "fields"), wire.array(snapshot, "forms", "submits")
	if !is_map && (len(fields) > 0 || mode == "forms" && len(submits) > 0) {
		fmt.sbprintln(&b, "\n## Forms")
		for f in head(fields, 40 if mode == "forms" else 10) {
			fmt.sbprintfln(&b, "- %s %s%s%s%s %s%s @ %s", wire.str(f, "uid"), kind(f, "field"), " required" if yes(f, "required") else "", " invalid" if yes(f, "invalid") else "", off(f), label(f, 90), field_value(f, 50), place(f))
		}
		for submit in head(submits, 8) {
			fmt.sbprintfln(&b, "- %s submit/action%s %s @ %s", wire.str(submit, "uid"), off(submit), label(submit), place(submit))
		}
	}
	if elements := wire.array(snapshot, "elements"); len(elements) > 0 && !is_map {
		fmt.sbprintln(&b, "\n## Visible actions")
		most := 60 if mode == "interactive" else 25
		for element in head(elements, most) {
			element_line(&b, element)
		}
		if len(elements) > most {
			fmt.sbprintfln(&b, "- ... %d more; retry with mode interactive or a query", len(elements) - most)
		}
	}
	if snippets := wire.array(snapshot, "textSnippets"); len(snippets) > 0 && (mode == "text" || mode == "auto") {
		fmt.sbprintln(&b, "\n## Text snippets")
		for snippet in head(snippets, 40 if mode == "text" else 12) {
			fmt.sbprintfln(&b, "- %s %s", wire.str(snippet, "uid"), one_line(wire.str(snippet, "text"), 240 if mode == "text" else 140))
		}
		if yes(snapshot, "textTruncated") {
			fmt.sbprintln(&b, "- ... page text truncated; retry with mode text or maxTextChars")
		}
	}
	return clip(strings.trim_space(strings.to_string(b)), limit)
}

@(private)
format_changes :: proc(b: ^strings.Builder, diff: wire.Value) {
	if !wire.is_object(diff) || yes(diff, "firstSnapshot") {
		return
	}
	lines := make([dynamic]string, context.temp_allocator)
	plain :: proc(value: wire.Value) -> string {
		#partial switch v in value {
		case nil, json.Null:
			return ""
		case string:
			return one_line(v, 50)
		}
		return one_line(json_text(value), 50)
	}
	for change in wire.array(diff, "changes") {
		what := wire.str(change, "kind")
		append(&lines, "text changed" if what == "textChanged" else fmt.tprintf("%s: %s -> %s", what, plain(wire.at(change, "before")), plain(wire.at(change, "after"))))
	}
	for added in head(wire.array(diff, "added"), 4) {
		append(&lines, fmt.tprintf("added %s %s %s", wire.str(added, "uid"), wire.str(added, "role"), label(added)))
	}
	for updated in head(wire.array(diff, "updated"), 4) {
		now := wire.str(updated, "after", "label")
		append(&lines, fmt.tprintf("updated %s %s", wire.str(updated, "uid"), one_line(now if now != "" else wire.str(updated, "before", "label"))))
	}
	if len(lines) == 0 {
		return
	}
	fmt.sbprintln(b, "\n## Changed since last snapshot")
	for line in lines[:min(10, len(lines))] {
		fmt.sbprintfln(b, "- %s", line)
	}
}

@(private)
format_map :: proc(b: ^strings.Builder, page: wire.Value) {
	fmt.sbprintln(b, "\n## Page map")
	for region in head(wire.array(page, "regions"), 18) {
		fmt.sbprintfln(b, "- %s %s: %s", wire.str(region, "uid"), wire.str(region, "kind"), label(region))
		for action in head(wire.array(region, "actions"), 5) {
			fmt.sbprintfln(b, "  - %s %s%s %s", wire.str(action, "uid"), wire.str(action, "role"), off(action), label(action))
		}
	}
	if headings := wire.array(page, "headings"); len(headings) > 0 {
		fmt.sbprintln(b, "\nHeadings:")
		for heading in head(headings, 20) {
			fmt.sbprintfln(b, "- %s h%s %s", wire.str(heading, "uid"), number(heading, "level"), one_line(wire.str(heading, "text")))
		}
	}
}

format_inspect :: proc(found: wire.Value, limit := USUAL_LIMIT) -> string {
	if !wire.is_object(found) {
		return clip(json_text(found), limit)
	}
	b := strings.builder_make(context.temp_allocator)
	target := wire.at(found, "target")
	fmt.sbprintfln(&b, "# Chrome inspect %s", wire.str(target, "uid"))
	fmt.sbprintfln(&b, "%s%s %s", kind(target), flags(target), label(target))
	if selector := wire.str(target, "selector"); selector != "" {
		fmt.sbprintfln(&b, "selector: %s", selector)
	}
	if wire.at(target, "rect") != nil {
		fmt.sbprintfln(&b, "rect: %s", place(target))
	}
	if advice := wire.at(found, "clickSuggestion"); wire.is_object(advice) {
		fmt.sbprintfln(&b, "suggested click: uid %s, or x %s and y %s", wire.str(advice, "uid"), number(advice, "x"), number(advice, "y"))
	}
	if texts := wire.array(found, "nearbyText"); len(texts) > 0 {
		fmt.sbprintln(&b, "\n## Nearby text")
		for text in head(texts, 12) {
			fmt.sbprintfln(&b, "- %s %s", wire.str(text, "uid"), one_line(wire.str(text, "text"), 180))
		}
	}
	if form := wire.at(found, "formContext"); wire.is_object(form) {
		fmt.sbprintln(&b, "\n## Form context")
		for f in head(wire.array(form, "fields"), 20) {
			fmt.sbprintfln(&b, "- %s %s%s %s%s", wire.str(f, "uid"), kind(f, "field"), off(f), label(f), field_value(f, 60))
		}
		for action in head(wire.array(form, "actions"), 10) {
			fmt.sbprintfln(&b, "- %s action%s %s", wire.str(action, "uid"), off(action), label(action))
		}
	}
	if actions := wire.array(found, "nearbyActions"); len(actions) > 0 {
		fmt.sbprintln(&b, "\n## Nearby actions")
		for action in head(actions, 18) {
			element_line(&b, action)
		}
	}
	if above := wire.array(found, "ancestors"); len(above) > 0 {
		fmt.sbprintln(&b, "\n## Ancestors")
		for each in head(above, 6) {
			fmt.sbprintfln(&b, "- %s %s %s", wire.str(each, "uid"), kind(each), label(each))
		}
	}
	return clip(strings.trim_space(strings.to_string(b)), limit)
}

format_tabs :: proc(tabs: wire.Value, limit := USUAL_LIMIT) -> string {
	list, is_list := tabs.(json.Array)
	switch {
	case !is_list:
		return clip(json_text(tabs), limit)
	case len(list) == 0:
		return "(no tabs)"
	}
	b := strings.builder_make(context.temp_allocator)
	for tab in list {
		group := wire.str(tab, "group", "title")
		title := wire.str(tab, "title")
		fmt.sbprintfln(&b, "- %s%s%s %s  %s", json_text(wire.at(tab, "id")), "*" if yes(tab, "active") else "", fmt.tprintf(" [%s]", one_line(group, 80)) if group != "" else "", one_line(title if title != "" else "(untitled)", 80), one_line(wire.str(tab, "url")))
	}
	return clip(strings.trim_space(strings.to_string(b)), limit)
}

// remarks is what an action's result says that the model should know of. That the
// page did not change is a rough guess, never a verdict.
remarks :: proc(result: wire.Value) -> string {
	said := make([dynamic]string, context.temp_allocator)
	switch wire.str(result, "input") {
	case "dom", "dom-fallback":
		// Some sites pass over what is not trusted input.
		why := wire.str(result, "reason")
		append(&said, fmt.tprintf("page-level events, not trusted input%s", fmt.tprintf(" (%s)", one_line(why, 160)) if why != "" else ""))
	}
	if no(result, "pageMutated") {
		append(&said, "no coarse DOM change detected (may still have taken effect; verify with snapshot true)")
	}
	if yes(result, "defaultPrevented") {
		append(&said, "defaultPrevented=true")
	}
	if no(result, "elementVisible") {
		append(&said, "element NOT visible")
	}
	if over := wire.at(result, "occludedBy"); wire.is_object(over) {
		id := wire.str(over, "id")
		append(&said, fmt.tprintf("occluded by <%s%s>", kind(over, "?"), fmt.tprintf("#%s", id) if id != "" else ""))
	}
	if no(result, "valueMatches") {
		append(&said, "input value did not stick")
	}
	if wire.str(result, "autoplayHint") != "" {
		append(&said, "autoplay-gated affordance")
	}
	return strings.join(said[:], "; ", context.temp_allocator)
}

// format_action tells what was done, and the snapshot after it when one was asked for.
format_action :: proc(done: string, answer: wire.Value, limit := USUAL_LIMIT) -> string {
	snapshot := wire.at(answer, "snapshot")
	has_snapshot := wire.is_object(snapshot)
	said := remarks(wire.at(answer, "result") if has_snapshot else answer)
	line := fmt.tprintf("%s - %s", done, said) if said != "" else done
	return clip(fmt.tprintf("%s\n\n%s", line, format_snapshot(snapshot, limit)), limit) if has_snapshot else line
}
