package gateway

import "../engine"
import "../history"
import "../home"
import "../organism"
import "../wire"
import "base:runtime"
import "core:fmt"
import "core:slice"
import "core:strings"
import "core:sync"

// Which model a session's turns run on: the prompt's own, else the session's,
// else the default the session started with.

// wanted is the model a turn is to run on, given what its prompt asked for.
@(private)
wanted :: proc(live: ^Live, asked: history.Target) -> (target: history.Target) {
	target = history.picked(live.past)
	if target.provider == "" {
		effort := target.effort
		{
			sync.guard(&live.lock)
			target = live.base
		}
		target.effort = effort
	}
	if asked.model != "" && (asked.model != target.model || (asked.provider != "" && asked.provider != target.provider)) {
		// How hard one model was to think says nothing about another.
		target.model, target.effort = asked.model, ""
		if asked.provider != "" {
			target.provider = asked.provider
		}
	}
	if asked.effort != "" {
		target.effort = asked.effort
	}
	return
}

// described is a target as the settings have it now, all but its key. problem
// says why it cannot be chosen. Both are the temp allocator's.
@(private)
described :: proc(g: ^Gateway, target: history.Target) -> (p: home.Provider, problem: string) {
	context.allocator = context.temp_allocator
	h: home.Home
	if h, problem = home.open(g.root); problem != "" {
		return
	}
	if p, problem = home.described(h, target.provider, target.model); problem != "" {
		return
	}
	problem = admit(&p, target.effort)
	return
}

// admit sets the effort a person picked, unless the model has no such rung.
@(private)
admit :: proc(p: ^home.Provider, effort: string) -> (problem: string) {
	switch effort {
	case "":
		return ""
	case "auto":
		p.effort = ""
		return ""
	}
	rungs := home.ladder(p^)
	if len(rungs) == 0 {
		return fmt.aprintf("%s/%s does not reason: it has no effort to pick", p.id, p.model)
	}
	if !slice.contains(rungs, effort) {
		return fmt.aprintf("%q is not a reasoning effort %s/%s offers; the ladder: %s", effort, p.id, p.model, strings.join(rungs, ", ", context.temp_allocator))
	}
	p.effort = effort
	return ""
}

// resolve readies the conversation for a turn on a target. The settings are
// read again when the model changes, after a failure, and when the catalog
// came anew. The caller holds the session's work.
@(private)
resolve :: proc(live: ^Live, target: history.Target) -> (problem: string) {
	context.allocator = runtime.heap_allocator()
	home.keep_catalog()
	news := home.catalog_count()
	if !live.stale && live.now == target && live.catalog == news {
		return ""
	}
	h: home.Home
	if h, problem = home.open(live.g.root); problem != "" {
		return
	}
	fresh: home.Provider
	if fresh, problem = home.chosen(h, target.provider, target.model); problem != "" {
		return
	}
	// What was picked for another state of the settings must not stop the turn.
	if why := admit(&fresh, target.effort); why != "" {
		on_notice(live, why)
	}
	if problem = history.learned_window(live.g.log, &fresh); problem != "" {
		return
	}
	behind, warning := home.failover(h)
	if warning != "" {
		on_notice(live, warning)
	}
	for &p in behind.chain {
		if problem = history.learned_window(live.g.log, &p); problem != "" {
			return
		}
	}
	c := &live.conversation
	if len(c.messages) == 0 {
		if c.instructions, warning = instructions(h, c.folder); warning != "" {
			on_notice(live, warning)
		}
	}
	{
		// An evaluation may be asking how large the window is.
		sync.guard(&c.lock)
		c.provider, c.failover = fresh, behind
	}
	{
		sync.guard(&live.lock)
		if live.base.provider == "" {
			live.base = {provider = fresh.id, model = fresh.model}
		}
	}
	live.stale, live.catalog = false, news
	live.now = {strings.clone(target.provider), strings.clone(target.model), strings.clone(target.effort)}
	if target.provider == "" {
		// The default was asked for, and is now the session's by name.
		live.now.provider, live.now.model = fresh.id, fresh.model
	}
	return ""
}

@(private)
target_member :: proc(p: home.Provider) -> string {
	b := strings.builder_make(context.temp_allocator)
	strings.write_string(&b, `"target":{`)
	wire.str_member(&b, "provider", p.id)
	wire.str_member(&b, "model", p.model)
	wire.str_member(&b, "effort", p.effort)
	wire.member(&b, "efforts")
	strings.write_byte(&b, '[')
	for rung in home.ladder(p) {
		wire.comma(&b)
		wire.quote(&b, rung)
	}
	strings.write_string(&b, "]}")
	return strings.to_string(b)
}

// choose makes a target the session's from its next turn on.
@(private)
choose :: proc(live: ^Live, target: history.Target) -> (p: home.Provider, problem: string) {
	if p, problem = described(live.g, target); problem != "" {
		return
	}
	context.allocator = runtime.heap_allocator()
	return p, history.select(live.past, target, wanted(live, {}))
}

// LARGE is how many tokens a request reads that a person is to know of when
// another model has none of them in its cache.
@(private)
LARGE :: 20_000

@(private)
read_anew :: proc(live: ^Live) -> string {
	c := &live.conversation
	occupied: int
	{
		sync.guard(&c.lock)
		occupied = engine.occupancy(c, c.system)
	}
	return fmt.tprintf(" · the next request reads %dk tokens anew", occupied / 1000) if occupied >= LARGE else ""
}

// instructions is what the rules files say, those they name too, with no secret.
@(private)
instructions :: proc(h: home.Home, folder: string) -> (text, warning: string) {
	text, warning = home.instructions(h, folder)
	return organism.hidden(text), warning
}

// previous_model goes back to the model the session had before, for this session
// alone. Asked again it returns.
@(private)
previous_model :: proc(live: ^Live) -> Answer {
	target := history.earlier_model(live.past)
	if target.model == "" {
		return answered("this session has had no other model")
	}
	p, problem := choose(live, target)
	if problem != "" && target.effort != "" {
		// It may only think in other steps by now.
		target.effort = ""
		p, problem = choose(live, target)
	}
	if problem != "" {
		return rejected("not_done", fmt.tprintf("%s/%s can no longer be used", target.provider, target.model))
	}
	engine.try_anyway(p.id, p.model)
	return answered(fmt.tprintf("now %s/%s%s", p.id, p.model, read_anew(live)))
}

@(private)
select_model :: proc(live: ^Live, provider, model, effort: string) -> Answer {
	if provider == "" || model == "" {
		return rejected("invalid_request", "session_id, provider and model are required")
	}
	p, problem := choose(live, wanted(live, {provider, model, effort}))
	if problem != "" {
		return rejected("invalid_request", problem)
	}
	engine.try_anyway(p.id, p.model)
	return accepted("model selected", target_member(p))
}

@(private)
select_effort :: proc(live: ^Live, effort: string) -> Answer {
	target := wanted(live, {})
	target.effort = effort
	p, problem := choose(live, target)
	if problem != "" {
		return rejected("invalid_request", problem)
	}
	return accepted("effort selected", target_member(p))
}

@(private)
offers :: proc(g: ^Gateway) -> (found: []home.Offer, problem: string) {
	context.allocator = context.temp_allocator
	h: home.Home
	if h, problem = home.open(g.root); problem == "" {
		home.keep_listings(h)
		found = home.offers(h)
	}
	return
}

@(private)
list_models :: proc(g: ^Gateway) -> Answer {
	found, problem := offers(g)
	if problem == "" && len(found) == 0 && !home.has_catalog() {
		// A machine that never ran a turn has no catalog, and a key alone names no
		// model. Only then: what else this client asks waits for the download.
		if problem = home.fetch_catalog(); problem == "" {
			found, problem = offers(g)
		}
	}
	if problem != "" {
		return rejected("invalid_request", problem)
	}
	context.allocator = context.temp_allocator
	used: []history.Used
	if used, problem = history.used(g.log); problem != "" {
		return rejected("not_done", problem)
	}
	b := strings.builder_make()
	strings.write_string(&b, `"models":[`)
	for offer in found {
		wire.comma(&b)
		strings.write_byte(&b, '{')
		wire.str_member(&b, "provider", offer.provider)
		wire.str_member(&b, "model", offer.model)
		wire.str_member(&b, "name", offer.name)
		if offer.window > 0 {
			wire.raw_member(&b, "window", fmt.tprint(offer.window))
		}
		if price, known := offer.price.?; known {
			// Dollars for a million tokens.
			wire.raw_member(&b, "input_price", fmt.tprint(price.input))
			wire.raw_member(&b, "output_price", fmt.tprint(price.output))
		}
		for u in used {
			if u.provider == offer.provider && u.model == offer.model {
				// When it gave its newest answer.
				wire.str_member(&b, "used_at", u.at)
			}
		}
		strings.write_byte(&b, '}')
	}
	strings.write_byte(&b, ']')
	return accepted("models", strings.to_string(b))
}

// models_text is /models: a model by its name chooses it, here and for new
// sessions, or with "here" behind it for this session alone; anything else is
// looked for among those there is a key for.
@(private)
models_text :: proc(live: ^Live, asked: string) -> string {
	LIMIT :: 60
	args, here := asked, false
	if whole := strings.trim_space(strings.trim_suffix(asked, " here")); whole != asked && !strings.contains(whole, " ") {
		if of, slash, name := strings.partition(whole, "/"); of != "" && slash != "" && name != "" {
			args, here = whole, true
		}
	}
	found, problem := offers(live.g)
	if problem != "" {
		return problem
	}
	b := strings.builder_make(context.temp_allocator)
	look := strings.to_lower(args, context.temp_allocator)
	matches := 0
	named := false
	for offer in found {
		name := fmt.tprintf("%s/%s", offer.provider, offer.model)
		named |= name == args
		if !strings.contains(strings.to_lower(name, context.temp_allocator), look) {
			continue
		}
		if matches += 1; matches <= LIMIT {
			fmt.sbprintf(&b, "\n  %s", name)
		}
	}
	provider, slash, model := strings.partition(args, "/")
	if named || (matches == 0 && slash != "" && model != "") {
		p, why := choose(live, wanted(live, {provider = provider, model = model}))
		if why != "" {
			return why
		}
		engine.try_anyway(p.id, p.model)
		h: home.Home
		if here {
			start: home.Provider
			if h, why = home.open(live.g.root); why == "" {
				start, why = home.described(h)
			}
			others := fmt.tprintf("still begin with %s/%s", start.id, start.model) if why == "" else "have no model to begin with"
			return fmt.tprintf("this session now uses %s/%s; new ones %s%s", p.id, p.model, others, read_anew(live))
		}
		if h, why = home.open(live.g.root); why == "" {
			why = home.choose_default(h, p.id, p.model)
		}
		if why != "" {
			return fmt.tprintf("this session goes on with %s/%s. New ones do not: %s", p.id, p.model, why)
		}
		return fmt.tprintf("%s/%s from the next turn on, and in new sessions", p.id, p.model)
	}
	if matches > LIMIT {
		fmt.sbprintf(&b, "\n  and %d more: /models TEXT looks for one", matches - LIMIT)
	}
	now := wanted(live, {})
	if matches == 0 {
		return fmt.tprintf("on %s/%s. No model there is a key for has %q in its name", now.provider, now.model, args) if args != "" else fmt.tprintf("on %s/%s. No provider has a key and a list of models", now.provider, now.model)
	}
	return fmt.tprintf("on %s/%s. /models PROVIDER/MODEL chooses:%s", now.provider, now.model, strings.to_string(b))
}

@(private)
effort_text :: proc(live: ^Live, args: string) -> string {
	if args != "" {
		target := wanted(live, {})
		target.effort = "" if args == "default" else args
		p, problem := choose(live, target)
		if problem != "" {
			return problem
		}
		return fmt.tprintf("effort %s from the next turn on", p.effort if p.effort != "" else "as the model has it")
	}
	p, problem := described(live.g, wanted(live, {}))
	if problem != "" {
		return problem
	}
	rungs := home.ladder(p)
	if len(rungs) == 0 {
		return fmt.tprintf("%s/%s does not reason: it has no effort to pick", p.id, p.model)
	}
	return fmt.tprintf("effort %s. %s/%s takes: %s, or default", p.effort if p.effort != "" else "as the model has it", p.id, p.model, strings.join(rungs, ", ", context.temp_allocator))
}
