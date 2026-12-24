package hub

import "base:runtime"
import "core:strings"
import "core:testing"

@(test)
an_index_that_names_a_moving_or_outside_target_is_refused :: proc(t: ^testing.T) {
	context.allocator = runtime.heap_allocator()
	COMMIT :: "0123456789abcdef0123456789abcdef01234567"
	index :: proc(entry: string) -> string {
		return strings.concatenate({`{"format":1,"cells":[`, entry, `]}`})
	}
	entry, found, problem := listed(index(`{"name":"lsp","git":"https://x/y","commit":"` + COMMIT + `","path":"tools/a-b","depends_on":["kit"]}`), "lsp")
	testing.expect(t, found && problem == "" && entry.path == "tools/a-b" && entry.depends[0] == "kit", problem)
	_, found, problem = listed(index(`{"name":"lsp","git":"https://x/y","commit":"` + COMMIT + `","platforms":["plan9"]}`), "lsp")
	testing.expect(t, !found && problem == "")
	for bad in ([]string{
		`{"name":"lsp","git":"https://x/y","commit":"main"}`,
		`{"name":"lsp","git":"ssh://x/y","commit":"` + COMMIT + `"}`,
		`{"name":"lsp","git":"https://x/y","commit":"` + COMMIT + `","path":"../up"}`,
		`{"name":"lsp","git":"https://x/y","commit":"` + COMMIT + `","path":"a/.git"}`,
		`{"name":"../lsp","git":"https://x/y","commit":"` + COMMIT + `"}`,
	}) {
		// Though another entry is the one looked for.
		_, _, problem = listed(index(bad), "other")
		testing.expect(t, problem != "", bad)
	}
}
