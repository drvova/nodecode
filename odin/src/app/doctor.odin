package main

import "../home"
import "../organism"
import "../programs"
import "../release"
import "core:fmt"
import "core:strings"
import "core:time"

// Patient is what the checks look at, and what one of them leaves for those behind it.
@(private)
Patient :: struct {
	home:             home.Home,
	// Why the home cannot be used.
	problem:          string,
	body:             ^organism.Organism,
	warning:          string,
	provider:         string,
	no_key:           bool,
}

@(private)
Check :: enum {
	home,
	release,
	git,
	compiler,
	eval,
	layer,
	model,
	key,
}

@(private)
CHECKS := [Check]struct #all_or_none {
	// Those that must have gone well for this one to be made at all.
	needs: bit_set[Check],
	look:  proc(p: ^Patient) -> (detail: string, ok: bool),
} {
	.home = {{}, proc(p: ^Patient) -> (string, bool) {
		return p.problem if p.problem != "" else p.home.root, p.problem == ""
	}},
	.release = {{}, proc(p: ^Patient) -> (string, bool) {return release.state(p.home)}},
	.git = {{}, proc(p: ^Patient) -> (string, bool) {
		said := programs.run({argv = {"git", "--version"}, timeout = 10 * time.Second})
		if said.exit_code != 0 {
			return "not found: the layer would have no history", false
		}
		return strings.trim_space(said.output), true
	}},
	.compiler = {{.home}, proc(p: ^Patient) -> (string, bool) {
		problem: string
		p.body, p.warning, problem = organism.create(p.home.root)
		return problem if problem != "" else p.body.compiler_version, problem == ""
	}},
	.eval = {{.compiler}, proc(p: ^Patient) -> (string, bool) {
		said := organism.eval(organism.sit(p.body, "/"), {run = `nc.print("evaluated")`})
		return strings.trim_space(said), said == "evaluated\n"
	}},
	.layer = {{.compiler}, proc(p: ^Patient) -> (string, bool) {
		if p.warning != "" {
			return p.warning, false
		}
		return fmt.tprintf("%d kept", len(organism.definitions(p.body))), true
	}},
	.model = {{.home}, proc(p: ^Patient) -> (string, bool) {
		chosen, problem := home.chosen(p.home)
		p.provider, p.no_key = chosen.id, chosen.key == "public"
		if problem != "" {
			return problem, false
		}
		return fmt.tprintf("%s/%s at %s", chosen.id, chosen.model, chosen.endpoint), true
	}},
	.key = {{.model}, proc(p: ^Patient) -> (string, bool) {
		return fmt.tprintf("none found for %s", p.provider) if p.no_key else "set", !p.no_key
	}},
}

// doctor makes the checks, a line for each, and says whether all went well.
@(private)
doctor :: proc(p: Patient) -> bool {
	p := p
	well: bit_set[Check]
	healthy := true
	for check, name in CHECKS {
		if check.needs - well != {} {
			continue
		}
		detail, ok := check.look(&p)
		if ok {
			well += {name}
		}
		healthy &= ok
		fmt.printfln("%s %-9v %s", "ok  " if ok else "FAIL", name, detail)
	}
	return healthy
}
