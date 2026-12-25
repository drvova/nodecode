package gateway

import "../history"
import "../organism"
import "../wire"
import "core:fmt"
import "core:strings"

// The generations, as a page that browses them asks for them.

@(private)
list_generations :: proc(g: ^Gateway) -> Answer {
	changes := organism.changes(g.body)
	known: map[string]history.Told
	for c in changes {
		if c.session != "" {
			known, _ = history.told(g.log)
			break
		}
	}
	b := strings.builder_make(context.temp_allocator)
	wire.str_member(&b, "version", g.version)
	strings.write_string(&b, `,"generations":[`)
	for c in changes {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.raw_member(&b, "number", fmt.tprint(c.number))
		wire.str_member(&b, "at", c.at)
		wire.str_member(&b, "title", c.title)
		wire.str_member(&b, "kind", fmt.tprint(c.kind))
		if c.session != "" {
			title := known[c.session].title
			wire.str_member(&b, "session", title if title != "" else c.session)
		}
		strings.write_string(&b, `,"paths":[`)
		for path in c.paths {
			wire.comma(&b)
			wire.quote(&b, path)
		}
		fmt.sbprintf(&b, `],"added":%d,"removed":%d}}`, c.added, c.removed)
	}
	strings.write_byte(&b, ']')
	return accepted("generations", strings.to_string(b))
}

@(private)
way_back :: proc(g: ^Gateway, number: int) -> Answer {
	moves, problem := organism.way_back(g.body, number)
	if problem != "" {
		return rejected("not_done", problem)
	}
	b := strings.builder_make(context.temp_allocator)
	fmt.sbprintf(&b, `"number":%d,"moves":[`, number)
	for move in moves {
		wire.comma(&b)
		wire.quote(&b, move)
	}
	strings.write_byte(&b, ']')
	return accepted("way back", strings.to_string(b))
}

@(private)
go_back :: proc(g: ^Gateway, number: int) -> Answer {
	said, problem := organism.rollback(g.body, number)
	return answered(said) if problem == "" else rejected("not_done", problem)
}
