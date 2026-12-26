package organism

import "../home"
import "base:intrinsics"
import "base:runtime"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"

// What the model reads holds no secret that can be told for one: neither the
// value of a variable that is named like one, nor a key nodecode holds, nor what
// has the form of one. A mark stands there instead, and nothing puts the secret
// back. It is no wall: what is encoded, split up or in a picture gets past.

// The shortest value looked for, and the most of them.
@(private)
LEAST_SECRET :: 8
@(private)
MOST_VALUES :: 200

@(private)
Shape :: struct {
	begins: string,
	// How many letters, digits, - and _ follow at least; exact: no more and no fewer.
	least:  int,
	exact:  bool,
	what:   string,
}

@(private, rodata)
SHAPES := [?]Shape{
	{"sk-ant-", 20, false, "an Anthropic key"},
	{"sk-proj-", 20, false, "an OpenAI key"},
	{"ghp_", 30, false, "a GitHub token"},
	{"gho_", 30, false, "a GitHub token"},
	{"ghs_", 30, false, "a GitHub token"},
	{"github_pat_", 30, false, "a GitHub token"},
	{"glpat-", 20, false, "a GitLab token"},
	{"xoxb-", 20, false, "a Slack token"},
	{"xoxp-", 20, false, "a Slack token"},
	{"AKIA", 16, true, "an AWS key"},
	{"AIza", 35, true, "a Google key"},
}
@(private)
PEM :: "-----BEGIN "

// Values is what hidden looks for: the longest first, each linked to the next
// that begins with the same two bytes.
@(private)
Values :: struct {
	list:   []home.Secret,
	begins: []u64,
	next:   []u16,
	// By the first two bytes, the place of the first, from 1. SHAPED: only what
	// has a form of its own can begin so.
	first:  [65536]u16,
}
@(private)
SHAPED :: max(u16)

@(private)
values_lock: sync.RW_Mutex
@(private)
values: Values
// One more than what home had noted when they were gathered. Read atomically.
@(private)
gathered: int

@(private)
marks_lock: sync.RW_Mutex
// Every mark made in this process, with what it says.
@(private)
marks: map[string]string

@(private)
not_hiding: bool

// hide_secrets turns hiding on or off for the process, which begins with it on.
hide_secrets :: proc(on: bool) {
	sync.atomic_store(&not_hiding, !on)
}

// hidden is the text with a mark in the place of each secret. It is the text
// itself when there is none.
hidden :: proc(text: string) -> string {
	if len(text) < LEAST_SECRET || sync.atomic_load(&not_hiding) {
		return text
	}
	if now := home.secrets_moved() + 1; sync.atomic_load(&gathered) != now {
		gather(environment(), home.noted_secrets())
		sync.atomic_store(&gathered, now)
	}
	sync.shared_guard(&values_lock)
	b: strings.Builder
	copied := 0
	// The password of the address that is being read.
	from, to: int
	scan: for at := 0; at < len(text) - 1; {
		found: u16
		#no_bounds_check for {
			found = values.first[u16(text[at]) << 8 | u16(text[at + 1])]
			if found != 0 || at == from && to > 0 {
				break
			}
			if at += 1; at == len(text) - 1 {
				break scan
			}
		}
		what, size := secret_at(text, at, found)
		if size == 0 && at == from && to > 0 {
			what, size = "a password", to - from
		}
		if size == 0 {
			if strings.has_prefix(text[at:], "://") {
				from, to = password_in(text, at)
			}
			at += 1
			continue
		}
		if what != "" {
			if strings.builder_cap(b) == 0 {
				b = strings.builder_make(0, len(text) + 64)
			}
			strings.write_string(&b, text[copied:at])
			strings.write_string(&b, marked(what))
			copied = at + size
		}
		at += size
	}
	if strings.builder_len(b) == 0 {
		return text
	}
	strings.write_string(&b, text[copied:])
	return strings.to_string(b)
}

// marks_in is the marks made in this process that a text holds, by what they
// say. It is the temp allocator's.
marks_in :: proc(text: string) -> []string {
	if !strings.contains(text, "[secret") {
		return nil
	}
	found := make([dynamic]string, context.temp_allocator)
	sync.shared_guard(&marks_lock)
	for mark, what in marks {
		if strings.contains(text, mark) {
			append(&found, what)
		}
	}
	slice.sort(found[:])
	return found[:]
}

// smuggled says why a text cannot be written where `was` stood; "" when it can.
// A mark in it would take the place of the real value.
@(private)
smuggled :: proc(text: string, was := "") -> string {
	if !strings.contains(text, "[secret") {
		return ""
	}
	sync.shared_guard(&marks_lock)
	for mark in marks {
		if strings.count(text, mark) > strings.count(was, mark) {
			return fmt.aprintf("the text holds %s, which stands for a value that was hidden; write the file with a command that reads the value itself", mark)
		}
	}
	return ""
}

// marked is the mark for a secret: a variable's name, or what kind of thing it is.
@(private)
marked :: proc(what: string) -> string {
	mark := fmt.tprintf("[secret: %s]" if strings.contains(what, " ") else "[secret %s]", what)
	{
		sync.shared_guard(&marks_lock)
		if mark in marks {
			return mark
		}
	}
	sync.guard(&marks_lock)
	context.allocator = runtime.heap_allocator()
	if marks == nil {
		marks = make(map[string]string)
	}
	if mark not_in marks {
		marks[strings.clone(mark)] = strings.clone(what)
	}
	return mark
}

// secret_at is what begins at a place, and how long it is; 0 is nothing. What
// has no name is to be left as it is.
@(private)
secret_at :: proc(text: string, at: int, found: u16) -> (what: string, size: int) {
	rest := text[at:]
	if strings.has_prefix(rest, "[secret") {
		// What a mark says may itself be a value.
		sync.shared_guard(&marks_lock)
		for mark in marks {
			if strings.has_prefix(rest, mark) {
				return "", len(mark)
			}
		}
	}
	if len(rest) >= LEAST_SECRET {
		begins := eight(rest)
		all, next := raw_data(values.begins), raw_data(values.next)
		for i := found; i != 0 && i != SHAPED; i = next[i - 1] {
			if all[i - 1] == begins {
				if s := values.list[i - 1]; strings.has_prefix(rest, s.value) {
					return s.name, len(s.value)
				}
			}
		}
	}
	if at > 0 && of_a_key(text[at - 1]) && !ends_colour(text[:at]) {
		return
	}
	if strings.has_prefix(rest, PEM) {
		return "a private key", private_key(rest)
	}
	for shape in SHAPES {
		if !strings.has_prefix(rest, shape.begins) {
			continue
		}
		end := len(shape.begins)
		for end < len(rest) && of_a_key(rest[end]) {
			end += 1
		}
		if long := end - len(shape.begins); long == shape.least || long > shape.least && !shape.exact {
			return shape.what, end
		}
	}
	return
}

// ends_colour says whether a text ends in an escape sequence such as a colour,
// whose last letter is none of what follows.
@(private)
ends_colour :: proc(text: string) -> bool {
	from := len(text) - 1
	for from > 0 && text[from - 1] >= 0x20 && text[from - 1] < 0x40 {
		from -= 1
	}
	return from >= 2 && text[from - 1] == '[' && text[from - 2] == 0x1b
}

// eight is the first eight bytes, which every value has.
@(private)
eight :: proc(text: string) -> u64 {
	return intrinsics.unaligned_load((^u64)(raw_data(text)))
}

@(private)
of_a_key :: proc(c: u8) -> bool {
	switch c {
	case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '_', '-':
		return true
	}
	return false
}

// password_in finds the password of scheme://user:password@host, whose "://" is
// at `at`. What only holds its place, as ${PASSWORD} does, is none.
@(private)
password_in :: proc(text: string, at: int) -> (from, to: int) {
	begin := at + 3
	end := begin
	for end < len(text) && end - begin < 1024 && text[end] > ' ' && !strings.contains_rune("/?#\"'`<>{}[]()|\\^", rune(text[end])) {
		end += 1
	}
	login := text[begin:end]
	host := strings.last_index_byte(login, '@')
	colon := strings.index_byte(login, ':')
	if host < 0 || colon < 0 || colon + 1 >= host || host + 1 == len(login) {
		return
	}
	password := login[colon + 1:host]
	if password[0] == '$' || strings.trim(password, "*") == "" || strings.trim(password, "xX") == "" {
		return
	}
	for c, i in transmute([]byte)password {
		if c == '%' && !(i + 2 < len(password) && is_hex(password[i + 1]) && is_hex(password[i + 2])) {
			return
		}
	}
	for word in ([]string{"password", "passwd", "pass", "pwd"}) {
		if strings.equal_fold(password, word) {
			return
		}
	}
	return begin + colon + 1, begin + host
}

@(private)
is_hex :: proc(c: u8) -> bool {
	return c >= '0' && c <= '9' || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F'
}

// private_key is how long a PEM block of one is; 0 when it is none. Where its
// end is missing, it goes as far as the lines are of its kind. Line ends may be
// written as \n, and the lines may be numbered, quoted or signed.
@(private)
private_key :: proc(text: string) -> int {
	head := strings.index(text[len(PEM):], "-----")
	if head < 0 || head > 60 || !strings.contains(text[len(PEM):][:head], "PRIVATE KEY") {
		return 0
	}
	at := len(PEM) + head + 5
	end, longest := at, 0
	for at < len(text) {
		line := text[at:]
		size := len(line)
		if stop := strings.index_byte(line, '\n'); stop >= 0 {
			line, size = line[:stop], stop + 1
		}
		if stop := strings.index(line, "\\n"); stop >= 0 {
			line, size = strings.trim_suffix(line[:stop], "\\r"), stop + 2
		}
		if close := strings.index(line, "-----END "); close >= 0 {
			if tail := strings.index(line[close + 9:], "-----"); tail >= 0 {
				end = at + close + 9 + tail + 5
			}
			break
		}
		bare := strings.trim(line, " \t\r\"'`,;+-|>\\")
		// The number that cat -n or grep -n puts ahead.
		for sign in ([]string{"\t", ":", "|", "-", " "}) {
			if number, mark, rest := strings.partition(bare, sign); mark != "" && number != "" && strings.trim(number, "0123456789") == "" {
				bare = strings.trim(rest, " \t|:+")
				break
			}
		}
		if bare != "" && !strings.contains(bare, ": ") {
			if strings.trim_left(bare, "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/=") != "" {
				break
			}
			longest = max(longest, len(bare))
			end = at + int(uintptr(raw_data(bare)) - uintptr(raw_data(line))) + len(bare)
		}
		at += size
	}
	return end if longest >= 40 else 0
}

// environment is the variables that are named like a secret and hold what may be one.
@(private)
environment :: proc() -> []home.Secret {
	found := make([dynamic]home.Secret, context.temp_allocator)
	all, _ := os.environ(context.temp_allocator)
	for each in all {
		if name, mark, value := strings.partition(each, "="); mark != "" && named_secret(name) {
			append(&found, home.Secret{name, strings.trim_space(value)})
		}
	}
	return found[:]
}

@(private)
named_secret :: proc(name: string) -> bool {
	for word in strings.split(strings.to_upper(name, context.temp_allocator), "_", context.temp_allocator) {
		switch word {
		case "KEY", "TOKEN", "SECRET", "PASSWORD", "PASSWD", "CREDENTIAL":
			return true
		}
	}
	return false
}

// What stands in for a secret where none is needed. To hide such a word would
// take it out of every text that only speaks of it.
@(private, rodata)
STAND_INS := [?]string{"password", "postgres", "changeme", "minioadmin", "lm-studio", "not-needed", "undefined"}

@(private)
may_be_secret :: proc(name, value: string) -> bool {
	if len(value) < LEAST_SECRET || strings.trim(value, "0123456789.,+-") == "" {
		return false
	}
	for word in STAND_INS {
		if strings.equal_fold(value, word) {
			return false
		}
	}
	// So does a word of its own name, as in POSTGRES_PASSWORD=postgres.
	for word in strings.split(name, "_", context.temp_allocator) {
		if strings.equal_fold(value, word) {
			return false
		}
	}
	switch {
	case strings.has_prefix(value, "~/"), strings.has_prefix(value, "./"), strings.has_prefix(value, "../"):
		return false
	case len(value) > 2 && value[1] == ':' && (value[2] == '/' || value[2] == '\\'):
		return false
	case value[0] == '/':
		// A key may begin so too.
		first, _, _ := strings.partition(value[1:], "/")
		return first == "" || !os.exists(fmt.tprintf("/%s", first))
	}
	return true
}

// gather makes the table that hidden looks in.
@(private)
gather :: proc(environment, held: []home.Secret) {
	all := make([dynamic]home.Secret, context.temp_allocator)
	for each in ([][]home.Secret{environment, held}) {
		next: for s in each {
			if !may_be_secret(s.name, s.value) {
				continue
			}
			for had in all {
				if had.value == s.value {
					continue next
				}
			}
			append(&all, s)
		}
	}
	slice.stable_sort_by(all[:], proc(a, b: home.Secret) -> bool {
		return len(a.value) > len(b.value)
	})
	resize(&all, min(len(all), MOST_VALUES))

	context.allocator = runtime.heap_allocator()
	sync.guard(&values_lock)
	for s in values.list {
		delete(s.name)
		delete(s.value)
	}
	delete(values.list)
	delete(values.begins)
	delete(values.next)
	values.first = {}
	starts :: proc(text: string) -> ^u16 {
		return &values.first[u16(text[0]) << 8 | u16(text[1])]
	}
	for shape in SHAPES {
		starts(shape.begins)^ = SHAPED
	}
	starts(PEM)^, starts("://")^, starts("[s")^ = SHAPED, SHAPED, SHAPED
	values.list, values.begins, values.next = make([]home.Secret, len(all)), make([]u64, len(all)), make([]u16, len(all))
	// From the end, so that the longest comes first in its chain.
	#reverse for s, i in all {
		values.list[i] = {strings.clone(s.name), strings.clone(s.value)}
		values.begins[i] = eight(s.value)
		first := starts(s.value)
		values.next[i] = first^
		first^ = u16(i + 1)
	}
}
