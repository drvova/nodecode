package knowledge

import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "core:time"

@(test)
a_file_reads_back_as_it_was_kept :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	kept := Entry{name = "tabs", about = "Use \"tabs\": never\nspaces.", kind = .Memory, type = "feedback", project = "/a b", body = "Why: --- the linter.\n\nmore", model = "a/b:c", effort = "high"}
	read_back, ok := parse(text(kept), "x")
	testing.expect(t, ok)
	kept.about = "Use \"tabs\": never spaces."
	testing.expect_value(t, read_back, kept)

	// As other agents write one.
	theirs: Entry
	theirs, ok = parse("---\nname: Deploy App\ndescription: >-\n  Ship it\n  to staging.\nlicense: 'it''s MIT'\n---\n# Steps\n", "folder")
	testing.expect(t, ok && theirs.name == "deploy-app" && theirs.about == "Ship it to staging." && theirs.kind == .Skill && theirs.body == "# Steps", fmt.tprint(theirs))
	theirs, _ = parse("---\nname: ¿Qué?\n---\n", "folder")
	testing.expect_value(t, theirs.name, "folder")
	for bad in ([]string{"", "no frontmatter", "---\nname: x\n", "---\ndescription: x\n---\n"}) {
		_, ok = parse(bad, "x")
		testing.expect(t, !ok, bad)
	}
	testing.expect(t, !is_name("../x") && !is_name(".x") && !is_name("A") && is_name("a-1.b"))
}

@(test)
the_index_keeps_to_its_budget_and_puts_the_used_first :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	root, _ := os.make_directory_temp("", "nc-knowledge-*", context.allocator)
	defer os.remove_all(root)
	ledger := fmt.aprintf("%s/usage.jsonl", root)
	now := time.now()
	old := time.time_add(now, -100 * 24 * time.Hour)
	entries := []Entry{
		{name = "old-memory", about = "It still holds. And more.", kind = .Memory, type = "reference", label = "memory", written = old},
		{name = "old-skill", about = "How it was done.", kind = .Skill, label = "memory", written = old},
		{name = "revived", about = "How it is done.", kind = .Skill, label = "memory", written = old},
		{name = "twice", about = "twice :: proc(n: int) -> int", kind = .Definition, label = "layer", written = now},
	}
	testing.expect_value(t, index(nil, ledger, {8192, 30}), "")
	note_use(ledger, "view", "s", "revived")
	said := index(entries, ledger, {8192, 30})
	testing.expect_value(t, said, `What you keep. nc.help(name) reads one; read a memory or a skill before you follow it. nc.index(text) finds 1 more.
[memory]
revived: How it is done.
old-memory: It still holds.
[layer]
twice :: proc(n: int) -> int`)
	// Too small for all: the best are described, the next named, the rest counted.
	said = index(entries, ledger, {60, 30})
	testing.expect(t, strings.contains(said, "\nrevived: ") && strings.contains(said, "\nalso: twice old-memory"), said)
	testing.expect_value(t, search(entries, "WAS done", ledger, {8192, 30}), "[memory] old-skill: How it was done.")
	testing.expect(t, strings.contains(search(entries, "absent", ledger, {8192, 30}), "nothing kept mentions"))
}
