package organism

import "../home"
import "../programs"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:strings"
import "core:testing"
import "core:time"

// A path of this system, which is no secret.
@(private = "file")
KEY_FILE :: "C:/some/key-file" when ODIN_OS == .Windows else "/tmp/some/key-file"
@(private = "file")
PEM_BODY :: "MIIEvQIBADANBgkqhkiG9w0BAQEFAASCBKcwggSjAgEAAoIBAQC7VJTUt9Us8cKB"

// The table is the process's, so one test has it to itself, and the rest of the
// package's tests print nothing that is in it.
@(test)
secrets_are_hidden_and_marks_not_written :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	names := [][2]string {
		{"NC_TEST_API_KEY", "swordfish-and-more"},
		{"NC_TEST_TOKEN", "swordfish"},
		{"NC_TEST_KEYBOARD", "dvorak-layout"},
		{"NC_TEST_PASSWORD", "short77"},
		{"NC_TEST_KEY_FILE", KEY_FILE},
		{"NC_TEST_SECRET", "123456789012"},
		{"NC_TEST_CREDENTIAL", "/9j4AAQSkZJRgABAQ"},
		{"NC_TEST_DATABASE_PASSWORD", "postgres"},
		{"NC_TEST_WAREHOUSE_PASSWORD", "WareHouse"},
	}
	for pair in names {
		os.set_env(pair[0], pair[1])
	}
	defer for pair in names {
		os.unset_env(pair[0])
	}
	home.note_secret("HELD_API_KEY", "held-by-nodecode")
	home.note_secret("LOCAL_API_KEY", "lm-studio")
	gather(environment(), home.noted_secrets())

	LONG :: "abcdefghijklmnopqrstuvwxyz0123456789"
	for pair in ([][2]string{
		{"a=swordfish-and-more.", "a=[secret NC_TEST_API_KEY]."},
		{"swordfish swordfish-and-more", "[secret NC_TEST_TOKEN] [secret NC_TEST_API_KEY]"},
		{"x held-by-nodecode", "x [secret HELD_API_KEY]"},
		{"/9j4AAQSkZJRgABAQ", "[secret NC_TEST_CREDENTIAL]"},
		{"sk-ant-" + LONG, "[secret: an Anthropic key]"},
		{"k: \"sk-proj-" + LONG + "\"", "k: \"[secret: an OpenAI key]\""},
		{"ghp_" + LONG, "[secret: a GitHub token]"},
		{"gho_" + LONG, "[secret: a GitHub token]"},
		{"ghs_" + LONG, "[secret: a GitHub token]"},
		{"github_pat_" + LONG, "[secret: a GitHub token]"},
		{"glpat-" + LONG, "[secret: a GitLab token]"},
		{"xoxb-" + LONG, "[secret: a Slack token]"},
		{"xoxp-" + LONG, "[secret: a Slack token]"},
		{"id AKIAABCDEFGHIJKLMNOP\n", "id [secret: an AWS key]\n"},
		{"AIza" + LONG[:35], "[secret: a Google key]"},
		{"postgres://me:h%40rd!@db/x?y", "postgres://me:[secret: a password]@db/x?y"},
		{"\x1b[32mghp_" + LONG + "\x1b[0m", "\x1b[32m[secret: a GitHub token]\x1b[0m"},
		{"redis://:hunter2@db", "redis://:[secret: a password]@db"},
		{"https://ghp_" + LONG + ":hunter2@git", "https://[secret: a GitHub token]:[secret: a password]@git"},
		{"a\n-----BEGIN PRIVATE KEY-----\n" + PEM_BODY + "\nAAAA\n-----END PRIVATE KEY-----\nb", "a\n[secret: a private key]\nb"},
		{"1\t-----BEGIN RSA PRIVATE KEY-----\n     2\t" + PEM_BODY + "\n     3\tAAAA\nrest of it", "1\t[secret: a private key]\nrest of it"},
		{`"key": "-----BEGIN PRIVATE KEY-----\n` + PEM_BODY + `\n-----END PRIVATE KEY-----\n", "x"`, `"key": "[secret: a private key]\n", "x"`},
	}) {
		testing.expect_value(t, hidden(pair[0]), pair[1])
		// What is hidden stays as it is.
		testing.expect_value(t, hidden(pair[1]), pair[1])
	}
	for left in ([]string{
		// A word that anybody would guess is no secret, and stands in every other text.
		"image: postgres", "password", "the warehouse, a WareHouse", "point it at lm-studio",
		"", "s", "dvorak-layout", "short77", KEY_FILE, "123456789012",
		"an sk- key, sk-ant-short, task-sk-ant-" + LONG, "xghp_" + LONG, "AKIAABCDEFGHIJKLMNOPQ", "AIza" + LONG,
		"http://host:80/a@b", "postgres://user:password@host", "x://$U:$P@h", "x://%s:%s@h", "x://u:${P}@h", "x://me@h", "://",
		`if strings.has_prefix(x, "-----BEGIN PRIVATE KEY-----") { return "-----END PRIVATE KEY-----" }`,
		"-----BEGIN PUBLIC KEY-----\n" + PEM_BODY + "\n-----END PUBLIC KEY-----",
	}) {
		testing.expect_value(t, raw_data(hidden(left)), raw_data(left))
	}
	hide_secrets(false)
	testing.expect_value(t, hidden("swordfish"), "swordfish")
	hide_secrets(true)
	testing.expect_value(t, strings.join(marks_in("[secret NC_TEST_TOKEN] [secret: a GitHub token] [secret OTHER]"), ","), "NC_TEST_TOKEN,a GitHub token")

	// Every way a call's text leaves: printed whole, over the cut, failed, as a step, while it runs.
	root, _ := os.make_directory_temp("", "nc-organism-*", context.allocator)
	defer os.remove_all(root)
	o, _, problem := create(root)
	testing.expect_value(t, problem, "")
	seat := sit(o, root)
	KEY :: "swordfish-and-more"
	run :: proc(seat: ^Seat, code: string) -> string {
		return eval(seat, {run = code})
	}
	_ = os.write_entire_file(fmt.tprintf("%s/.env", root), "A=" + KEY + "\nB=1\n")
	testing.expect_value(t, run(seat, `nc.print(nc.read_file(".env"))`), "A=[secret NC_TEST_API_KEY]\nB=1\n\n")
	// The first part of a long text ends in the middle of the key.
	said := run(seat, fmt.tprintf(`fill := make([]u8, 200_000); for _, i in fill do fill[i] = 'x'; nc.print(string(fill[:%d]), nc.read_file(".env"), string(fill))`, RESULT_LIMIT * 3 / 4 - 10))
	testing.expect(t, strings.contains(said, "bytes cut") && strings.contains(said, "A=[") && !strings.contains(said, "swordfish") && !strings.contains(said, "and-more"), "the cut lost the key")
	said = run(seat, `panic(nc.read_file(".env"))`)
	testing.expect(t, strings.has_prefix(said, "ERROR") && !strings.contains(said, "swordfish"), said)
	stepped(seat)
	run(seat, `nc.write_file("copy", nc.read_file(".env")); nc.sh(fmt.tprintf("echo %s", nc.read_file(".env")[2:20]))`)
	copied, _ := os.read_entire_file(fmt.tprintf("%s/copy", root), context.temp_allocator)
	testing.expect_value(t, string(copied), "A=" + KEY + "\nB=1\n")
	steps := stepped(seat)
	testing.expect(t, strings.contains(steps, "+A=[secret NC_TEST_API_KEY]") && strings.contains(steps, "echo [secret NC_TEST_API_KEY]") && !strings.contains(steps, "swordfish"), steps)

	// A mark is not written over the key.
	REFUSED :: "the text holds [secret NC_TEST_API_KEY], which stands for a value that was hidden; write the file with a command that reads the value itself"
	for code in ([]string{
		`nc.write_file(".env", "A=[secret NC_TEST_API_KEY]\nB=2\n")`,
		`nc.edit(".env", "B=1", "B=2 [secret NC_TEST_API_KEY]")`,
		`nc.edit(".env", "A=[secret NC_TEST_API_KEY]\nB=1", "B=2")`,
	}) {
		said = run(seat, code)
		testing.expect(t, strings.contains(said, REFUSED), said)
	}
	kept, _ := os.read_entire_file(fmt.tprintf("%s/.env", root), context.temp_allocator)
	testing.expect_value(t, string(kept), "A=" + KEY + "\nB=1\n")
	// One that was never made is a text like any other, and one that stands there may stay.
	testing.expect_value(t, run(seat, `nc.write_file("doc", "[secret OTHER]")`), "[done, nothing printed]")
	_ = os.write_entire_file(fmt.tprintf("%s/doc", root), "see [secret NC_TEST_API_KEY] here")
	testing.expect_value(t, run(seat, `nc.edit("doc", "[secret NC_TEST_API_KEY] here", "[secret NC_TEST_API_KEY] there")`), "[done, nothing printed]")

	// Nor does it get out where a file keeps what is too long, where a write or an
	// edit that is refused shows the file, or where a colour stands inside it.
	in_file :: proc(said: string) -> string {
		_, mark, path := strings.partition(said, "all of it is in ")
		path, _, _ = strings.partition(path, " ...]")
		data, err := os.read_entire_file(path, context.temp_allocator)
		return string(data) if mark != "" && err == nil else "no file"
	}
	spared :: proc(t: ^testing.T, text: string, loc := #caller_location) {
		testing.expect(t, strings.contains(text, "[secret NC_TEST_API_KEY]") && !strings.contains(text, "swordfish") && !strings.contains(text, "and-more"), text[:min(len(text), 2000)], loc = loc)
	}
	spared(t, in_file(run(seat, `for i in 0 ..< 20_000 do nc.print(i); nc.print(nc.read_file(".env"))`)))
	spared(t, run(seat, `key := nc.read_file(".env")[2:20]; nc.print(strings.concatenate({key[:5], "\x1b[1m", key[5:]}))`))
	// The first part that a command gives back would end in the middle of the key.
	said = run(seat, fmt.tprintf(`said := nc.sh("head -c %d /dev/zero | tr '\\0' x; cat .env; head -c 2000000 /dev/zero | tr '\\0' y"); nc.print(said[255_900:256_400])`, programs.SPILL_ENDS - 8))
	testing.expect(t, strings.contains(said, "A=[s") && !strings.contains(said, "sword"), "the end of the first part lost the key")
	spared(t, in_file(said))
	stands := fmt.tprintf("%s/seen", root)
	_ = os.write_entire_file(stands, "one\n")
	run(seat, `_ = nc.read_file("seen")`)
	long := strings.repeat("x", DIFF_COLUMNS - 5, context.temp_allocator)
	_ = os.write_entire_file(stands, fmt.tprintf("one\n%s%s\ntwo\n", long, KEY))
	said = run(seat, `nc.write_file("seen", "mine")`)
	testing.expect(t, strings.contains(said, "changed since you last saw it (+2 -0)") && !strings.contains(said, "sword"), said)
	said = run(seat, `nc.edit("seen", "two\nthree", "")`)
	testing.expect(t, strings.contains(said, "The nearest place, line 3") && strings.contains(said, "\n3: two") && !strings.contains(said, "sword"), said)

	// Two hundred values in a megabyte.
	many := make([]home.Secret, MOST_VALUES + 5)
	for &s, i in many {
		s = {"MANY_KEY", fmt.aprintf("the %d value to hide", i)}
	}
	b := strings.builder_make()
	for i := 0; strings.builder_len(b) < 1 << 20; i += 1 {
		fmt.sbprintf(&b, "%d the quick brown fox sk-1 gh_2 https://example.test/%d jumps\n", i, i)
	}
	fastest :: proc(values: []home.Secret, text: string) -> time.Duration {
		least := time.MAX_DURATION
		for _ in 0 ..< 5 {
			gather(values, nil)
			began := time.tick_now()
			hidden(text)
			least = min(least, time.tick_since(began))
		}
		return least
	}
	// Against one value, since how fast a megabyte goes is the machine's. All of
	// them begin alike and the text is full of that; looked for one by one they
	// would take a hundred times as long.
	one, all := fastest(many[:1], strings.to_string(b)), fastest(many, strings.to_string(b))
	testing.expectf(t, all < one * 8 && all < time.Second, "one took %v, all %v", one, all)
	gather(environment(), home.noted_secrets())
}
