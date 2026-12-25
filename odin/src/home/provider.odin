package home

import "../http"
import "../programs"
import "../wire"
import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strconv"
import "core:strings"
import "core:sync"
import "core:time"

// Which model a turn runs on and how to reach it. The rules are docs/models.mdx's.

@(private)
Lane :: struct {
	name:            string,
	// Another id that stands for the vendor behind the dialect.
	family:          string,
	path, endpoint:  string,
	// The key its vendor's SDK reads. It goes to that vendor alone.
	sdk_key, vendor: string,
	// The packages models.dev names for providers that speak it.
	npm:             []string,
}

@(private)
LANES := [Dialect]Lane {
	.Openai_Completions = {
		name = "openai-completions", path = "/chat/completions", endpoint = "https://opencode.ai/zen/v1/chat/completions",
		sdk_key = "OPENAI_API_KEY", vendor = "https://api.openai.com/", npm = {CHAT, "@openrouter/ai-sdk-provider", "@ai-sdk/mistral", "@ai-sdk/amazon-bedrock/mantle"},
	},
	.Openai_Responses = {
		name = "openai-responses", family = "openai", path = "/responses", endpoint = "https://api.openai.com/v1/responses",
		sdk_key = "OPENAI_API_KEY", vendor = "https://api.openai.com/", npm = {RESPONSES},
	},
	.Anthropic = {
		name = "anthropic", path = "/messages", endpoint = "https://api.anthropic.com/v1/messages",
		sdk_key = "ANTHROPIC_API_KEY", vendor = "https://api.anthropic.com/", npm = {MESSAGES, VERTEX_CLAUDE},
	},
	.Google = {
		name = "google", endpoint = "https://generativelanguage.googleapis.com/v1beta",
		sdk_key = "GOOGLE_API_KEY", vendor = "https://generativelanguage.googleapis.com/", npm = {"@ai-sdk/google"},
	},
	.Converse = {
		name = "bedrock-converse", npm = {"@ai-sdk/amazon-bedrock"},
	},
	.Xai = {
		name = "xai-grpc", path = "/xai_api.Chat/GetCompletionChunk", endpoint = "https://api.x.ai/xai_api.Chat/GetCompletionChunk",
	},
	.Acp = {
		name = ACP, npm = {ACP},
	},
}

@(private)
SDKS :: "openai-completions, openai-responses, anthropic, google, bedrock-converse, xai-grpc or acp"

@(private)
lane_named :: proc(name: string) -> (d: Dialect, ok: bool) {
	for lane, dialect in LANES {
		if name == lane.name || (lane.family != "" && name == lane.family) {
			return dialect, true
		}
	}
	return
}

// provider resolves a model and its provider; empty ones are the defaults. As
// a stand_in for another it is reached by its own settings alone: what the
// environment says of the address, the key and the window is the other's.
// Its texts live as long as the home's do.
provider :: proc(home: Home, id := "", model := "", stand_in := false) -> (p: Provider, problem: string) {
	if p, problem = described(home, id, model, stand_in); problem == "" && p.dialect != .Acp {
		p.key, problem = credential(home, p, stand_in)
	}
	return
}

// chosen is provider for a process that may dial: a provider that only the
// catalog can name has it fetched first, on a machine that never had one.
chosen :: proc(home: Home, id := "", model := "") -> (p: Provider, problem: string) {
	named := id if id != "" else first_set(env("NODECODE_PROVIDER"), wire.str(home.config, "general", "default_model", "provider"))
	_, written := wire.at(home.config, "providers", named).(json.Object)
	if _, own := lane_named(named); named != "" && !written && !own && !has_catalog() {
		if why := fetch_catalog(); why != "" {
			return {}, fmt.aprintf("%s is a provider that only models.dev can tell of: %s", named, why)
		}
	}
	return provider(home, id, model)
}

// names_model says whether the settings name a model to begin with, right or not.
names_model :: proc(home: Home) -> bool {
	id, model := default_model(home)
	return id != "" && model != ""
}

@(private)
default_model :: proc(home: Home) -> (id, model: string) {
	named := wire.at(home.config, "general", "default_model")
	return first_set(env("NODECODE_PROVIDER"), wire.str(named, "provider")), first_set(env("NODECODE_MODEL"), wire.str(named, "model"))
}

// described is provider without the key, which a command may have to be run for.
described :: proc(home: Home, id := "", model := "", stand_in := false) -> (p: Provider, problem: string) {
	p.id, p.model = default_model(home)
	if id != "" {
		p.id = strings.clone(id)
	}
	if model != "" {
		p.model = strings.clone(model)
	}
	if p.id == "" || p.model == "" {
		return {}, fmt.aprintf(
			"no model is set. `nodecode-odin login` signs in to nodecode.ai, or name one in %s/config.jsonc:\n  {{\"general\": {{\"default_model\": {{\"provider\": \"anthropic\", \"model\": \"MODEL\"}}}}}}",
			home.root,
		)
	}
	entry := wire.at(home.config, "providers", p.id)
	pinned: wire.Value
	for listed in wire.array(entry, "models") {
		if wire.str(listed, "id") == p.model {
			pinned = listed
		}
	}

	api, family: string
	{
		sync.guard(&catalog_lock)
		c := catalog()
		sold_by := vendor(c, p.id)
		if p.dialect, problem = dialect_of(p.id, entry, pinned, sold_by); problem != "" {
			return {}, problem
		}
		if sold_by != nil {
			api = strings.clone(sold_by.api, context.temp_allocator)
			if wire.str(entry, "base_url") == "" {
				p.way = sold_by.way
				p.named = name_asked(sold_by, model_row(sold_by, p.model))
			}
		}
		its := model_row(sold_by, p.model)
		if _, first := lane_named(p.id); its != nil && !first && first_set(wire.str(pinned, "sdk"), wire.str(entry, "sdk")) == "" {
			if p.dialect, problem = own_dialect(p, its, p.dialect); problem != "" {
				return {}, problem
			}
			if its.api != "" {
				api = strings.clone(its.api, context.temp_allocator)
			}
		}
		if row, own := about(c, p.id, p.model); row != nil {
			p.window, p.output = row.window, row.output
			p.images, p.reasons = row.images, row.reasons
			family = strings.clone(row.family, context.temp_allocator)
			rungs := row.efforts if own else agreed(c, row.id)
			p.efforts = slice.clone(rungs)
		}
		if its != nil && its.window > 0 {
			p.window = its.window
		}
	}
	if p.dialect == .Acp {
		// Its window, its limits and its loop are its own.
		if p.command = command_of(p.id, entry); len(p.command) == 0 {
			return {}, fmt.aprintf(`providers.%s names no command: set providers.%s.command to the words that start it, such as ["my-agent", "acp"]`, p.id, p.id)
		}
		p.window, p.output, p.watch = 0, 0, .Off
		if effort := first_set(env("NODECODE_REASONING_EFFORT"), wire.str(home.config, "general", "default_model", "effort")); effort != "auto" {
			p.effort = effort
		}
		return p, ""
	}
	// What the person wrote of the model stands ahead of what the catalog says.
	if tokens := wire.integer(pinned, "context_window"); tokens > 0 {
		p.window = tokens
	}
	if options := wire.array(pinned, "reasoning_options"); len(options) > 0 {
		p.efforts, p.reasons = effort_rungs(options), .Yes
	}

	if p.endpoint, p.project, problem = endpoint_of(home, p, entry, api, stand_in); problem != "" {
		return {}, problem
	}
	if asked := env("NODECODE_CONTEXT_TOKENS"); asked != "" && !stand_in {
		tokens, ok := strconv.parse_int(asked)
		if !ok || tokens <= 0 {
			return {}, fmt.aprintf("NODECODE_CONTEXT_TOKENS is %q, not a number of tokens", asked)
		}
		p.window = tokens
	}
	if effort := first_set(env("NODECODE_REASONING_EFFORT"), wire.str(home.config, "general", "default_model", "effort")); effort != "auto" {
		p.effort = fitting(p, effort)
	}
	p.watch = watch_of(entry, family, p.model)
	p.summary = "auto"
	if said, found := setting(entry, "reasoning_summary"); found {
		p.summary = "" if is_off(said) else said
	}
	p.proxy = strings.clone(wire.str(entry, "proxy"))
	p.websocket = p.dialect == .Openai_Responses && (wire.at(entry, "websocket").(bool) or_else false)
	p.idle = time.Duration(wire.integer(entry, "stream_idle_timeout_ms") or_else DEFAULT_IDLE_MS) * time.Millisecond
	p.request_retries = max(0, wire.integer(entry, "request_max_retries") or_else DEFAULT_REQUEST_RETRIES)
	p.stream_retries = max(0, wire.integer(entry, "stream_max_retries") or_else DEFAULT_STREAM_RETRIES)
	return p, ""
}

@(private)
dialect_of :: proc(id: string, entry, pinned: wire.Value, sold_by: ^Vendor) -> (d: Dialect, problem: string) {
	sdk := first_set(wire.str(pinned, "sdk"), wire.str(entry, "sdk"))
	ok: bool
	if sdk != "" {
		for lane, dialect in LANES {
			if lane.name == sdk {
				return dialect, ""
			}
		}
		return {}, fmt.aprintf("providers.%s.sdk is %q: set it to %s", id, sdk, SDKS)
	}
	if d, ok = lane_named(id); ok {
		return d, ""
	}
	if _, written := entry.(json.Object); written {
		return {}, fmt.aprintf("providers.%s names no sdk: set providers.%s.sdk to %s", id, id, SDKS)
	}
	if sold_by == nil {
		return {}, fmt.aprintf("no provider named %s is known: models.dev has none, and config.jsonc has no providers.%s with an sdk and a base_url", id, id)
	}
	if d, ok = package_lane(sold_by.npm); !ok {
		return {}, fmt.aprintf("%s speaks a protocol nodecode does not (%s). If it also has a compatible address, set providers.%s.sdk and base_url", id, sold_by.npm, id)
	}
	return d, ""
}

// own_dialect is a model's, where it is not that of its seller's others.
@(private)
own_dialect :: proc(p: Provider, row: ^Model, usual: Dialect) -> (d: Dialect, problem: string) {
	switch row.shape {
	case "responses":
		return .Openai_Responses, ""
	case "completions":
		return .Openai_Completions, ""
	}
	if row.npm == "" {
		return usual, ""
	}
	ok: bool
	if d, ok = package_lane(row.npm); !ok {
		return {}, fmt.aprintf("%s/%s speaks a protocol nodecode does not (%s)", p.id, p.model, row.npm)
	}
	return
}

// asked_name is what a request calls the model.
asked_name :: proc(p: Provider) -> string {
	return p.named if p.named != "" else p.model
}

@(private)
package_lane :: proc(npm: string) -> (d: Dialect, ok: bool) {
	for lane, dialect in LANES {
		if slice.contains(lane.npm, npm) {
			return dialect, true
		}
	}
	return
}

@(private)
endpoint_of :: proc(home: Home, p: Provider, entry: wire.Value, api: string, stand_in: bool) -> (endpoint, project, problem: string) {
	if said := env("NODECODE_ENDPOINT"); said != "" && !stand_in {
		return said, "", ""
	}
	lane := LANES[p.dialect]
	base := first_set(wire.str(entry, "base_url"))
	if base == "" && api != "" {
		if base, problem = filled(home, p.id, api); problem != "" {
			return
		}
	}
	if p.way == .Watsonx {
		// The project is said in the request, not in its address.
		base, _, project = strings.partition(base, "#")
	}
	base = strings.trim_right(base, "/")
	if p.dialect == .Xai {
		// The version stands in the service's name instead.
		base = strings.trim_suffix(base, "/v1")
	}
	if base != "" {
		return strings.concatenate({base, path_of(p, base)}), project, ""
	}
	if own, ok := lane_named(p.id); ok && own == p.dialect {
		return strings.clone(lane.endpoint), "", ""
	}
	return "", "", fmt.aprintf("%s has no address: set providers.%s.base_url in %s/config.jsonc", p.id, p.id, home.root)
}

// filled puts the person's own values into the ${NAME} blanks of an address
// from the catalog: those saved with the key, else the environment's.
@(private)
filled :: proc(home: Home, id, template: string) -> (address, problem: string) {
	b := strings.builder_make()
	missing := make([dynamic]string, context.temp_allocator)
	rest := template
	for {
		open := strings.index(rest, "${")
		length := strings.index_byte(rest[max(open, 0):], '}')
		if open < 0 || length < 0 {
			break
		}
		name := rest[open + 2:open + length]
		strings.write_string(&b, rest[:open])
		value := strings.trim_right(blank_value(home, id, name), "/")
		if strings.has_suffix(strings.to_string(b), "://") {
			// A host copied from a console comes with its scheme.
			if _, mark, host := strings.partition(value, "://"); mark != "" {
				value = host
			}
			// And whole, where only its first part was asked for.
			tail, _, _ := strings.partition(rest[open + length + 1:], "/")
			value = strings.trim_suffix(value, tail)
		}
		if value == "" {
			append(&missing, name)
		}
		strings.write_string(&b, value)
		rest = rest[open + length + 1:]
	}
	strings.write_string(&b, rest)
	if len(missing) > 0 {
		return "", fmt.aprintf("%s's address needs %s: set it in the environment nodecode runs in, or set providers.%s.base_url", id, strings.join(missing[:], " and ", context.temp_allocator), id)
	}
	return strings.to_string(b), ""
}

// credential takes the first key found, in the order docs/models.mdx lists.
@(private)
credential :: proc(home: Home, p: Provider, stand_in: bool) -> (key, problem: string) {
	defer if !strings.has_prefix(key, AWS_PROFILE) {
		note_secret(key_name(p.id), key)
	}
	configured := first_set("" if stand_in else env("NODECODE_API_KEY"), wire.str(home.config, "providers", p.id, "api_key"))
	if strings.has_prefix(configured, "!") {
		r := programs.run({argv = {"sh", "-lc", configured[1:]}, timeout = 10 * time.Second, stdout_only = true})
		found := strings.trim_space(r.output)
		if r.ending != .Exited || r.exit_code != 0 || found == "" {
			// The command is not repeated: it may itself hold a secret.
			return "", fmt.aprintf("the command that prints %s's key failed (%v, exit %d)", p.id, r.ending, r.exit_code)
		}
		return found, ""
	}
	if configured == "" {
		if configured, problem = secret(home, p.id); problem != "" {
			return
		}
	}
	if key = first_set(configured, wire.str(home.auth, "api_keys", p.id, "key")); key == "" {
		key = held_by(environment_key(home, p))
	}
	if key == "" {
		sync.guard(&catalog_lock)
		key, _ = lying_about(home, vendor(catalog(), p.id))
	}
	return key if key != "" else NO_KEY, ""
}

// environment_key is the variable that holds a provider's key, empty when none does.
@(private)
environment_key :: proc(home: Home, p: Provider) -> string {
	lane := LANES[p.dialect]
	names := make([dynamic]string, context.temp_allocator)
	append(&names, key_name(p.id), lane.sdk_key if same_origin(p.endpoint, lane.vendor) else "", "ANTHROPIC_AUTH_TOKEN" if p.id == "anthropic" else "")
	if wire.str(home.config, "providers", p.id, "base_url") == "" {
		// An address of the person's own is not the vendor's, whose key it would get.
		sync.guard(&catalog_lock)
		for name in key_variables(catalog(), p.id) {
			append(&names, strings.clone(name, context.temp_allocator))
		}
	}
	for name in names {
		if name != "" && held_by(name) != "" {
			return strings.clone(name)
		}
	}
	return ""
}

// key_variables are those a provider's key is read from: the one named after it,
// and what the catalog names, but for the blanks of its address. The caller
// holds the catalog's lock.
@(private)
key_variables :: proc(c: ^Catalog, id: string) -> []string {
	names := make([dynamic]string, context.temp_allocator)
	append(&names, key_name(id))
	if v := vendor(c, id); v != nil {
		for name in v.env {
			if !strings.contains(v.api, fmt.tprintf("${{%s}}", name)) {
				append(&names, name)
			}
		}
	}
	return names[:]
}

// key_from_environment is the variable the default model's key comes from,
// empty when the home's own files hold one or none is found.
key_from_environment :: proc(home: Home) -> string {
	p, problem := described(home, "", "", false)
	if problem != "" || wire.str(home.config, "providers", p.id, "api_key") != "" || wire.str(home.auth, "api_keys", p.id, "key") != "" {
		return ""
	}
	if key, _ := secret(home, p.id); key != "" {
		return ""
	}
	return "NODECODE_API_KEY" if env("NODECODE_API_KEY") != "" else environment_key(home, p)
}

// secret is a provider's key from a file of its own, its first line.
@(private)
secret :: proc(home: Home, id: string) -> (key, problem: string) {
	if strings.contains_any(id, "/\\") {
		return
	}
	file := path(home, fmt.tprintf("secrets/providers.%s.api_key", id), context.temp_allocator)
	if !os.is_file(file) {
		return
	}
	data, err := os.read_entire_file(file, context.temp_allocator)
	line, _, _ := strings.partition(string(data), "\n")
	if key = first_set(line); err != nil || key == "" {
		return "", fmt.aprintf("%s holds no key that can be read", file)
	}
	return
}

@(private)
key_name :: proc(id: string) -> string {
	upper, _ := strings.replace_all(strings.to_upper(id, context.temp_allocator), "-", "_", context.temp_allocator)
	return fmt.tprintf("%s_API_KEY", upper)
}

@(private)
same_origin :: proc(a, b: string) -> bool {
	one, one_ok := http.parse_url(a)
	two, two_ok := http.parse_url(b)
	return one_ok && two_ok && one.secure == two.secure && one.port == two.port && strings.equal_fold(one.host, two.host)
}

// setting is a member that is a word, or false for "off".
@(private)
setting :: proc(entry: wire.Value, name: string) -> (word: string, found: bool) {
	#partial switch v in wire.at(entry, name) {
	case json.Boolean:
		return "off", !v
	case json.String:
		word = first_set(v)
		return word, word != ""
	}
	return
}

@(private)
is_off :: proc(word: string) -> bool {
	return word == "off" || word == "none" || word == "false"
}

@(private)
watch_of :: proc(entry: wire.Value, family, model: string) -> Watch {
	if said, found := setting(entry, "loop_guard"); found {
		switch {
		case is_off(said):
			return .Off
		case said == "semantic":
			return .Semantic
		case said == "exact":
			return .Exact
		}
	}
	for name in ([]string{family, model}) {
		lower := strings.to_lower(name, context.temp_allocator)
		if strings.contains(lower, "claude") {
			// Its summaries repeat themselves over work that goes on.
			return .Off
		}
		for loops in ([]string{"gemini", "deepseek", "grok"}) {
			if strings.contains(lower, loops) {
				return .Semantic
			}
		}
	}
	return .Exact
}

// ladder is the efforts a person can pick for a model, off first. It is empty
// for one that is known not to reason.
ladder :: proc(p: Provider) -> []string {
	if p.reasons == .No {
		return nil
	}
	if len(p.efforts) == 0 {
		return EFFORTS[:]
	}
	rungs := make([dynamic]string)
	append(&rungs, EFFORTS[0])
	for rung in p.efforts {
		if rung != EFFORTS[0] {
			append(&rungs, rung)
		}
	}
	return rungs[:]
}

// fitting is an effort as a model takes it: a rung it lacks is the next one
// down that it has.
fitting :: proc(p: Provider, effort: string) -> (rung: string) {
	if p.reasons != .No && len(p.efforts) == 0 {
		return effort
	}
	rungs := ladder(p)
	for name in EFFORTS {
		if slice.contains(rungs, name) {
			rung = name
		}
		if name == effort {
			return
		}
	}
	return ""
}

// Offer is a model a person can pick.
Offer :: struct {
	provider, model, name: string,
	// How many tokens it reads at once; 0 is not known.
	window:                int,
	price:                 Maybe(Price),
}

// offers is the models of every provider there is a key for: those the config
// lists and those the catalog does, by provider and then as they are listed.
offers :: proc(home: Home) -> []Offer {
	ids := make([dynamic]string, context.temp_allocator)
	add :: proc(ids: ^[dynamic]string, id: string) {
		if id != "" && !slice.contains(ids[:], id) {
			append(ids, id)
		}
	}
	for id, entry in wire.object(home.config, "providers") {
		// One with an address of its own may need no key.
		if wire.str(entry, "sdk") == ACP || wire.str(entry, "api_key") != "" || wire.str(entry, "base_url") != "" || env(key_name(id)) != "" {
			add(&ids, id)
		}
	}
	for id, saved in wire.object(home.auth, "api_keys") {
		if wire.str(saved, "key") != "" {
			add(&ids, id)
		}
	}
	for file in listed_secrets(home) {
		add(&ids, file)
	}
	found := make([dynamic]Offer)
	sync.guard(&catalog_lock)
	c := catalog()
	for &v in c.vendors {
		for name in key_variables(c, v.id) {
			if held_by(name) != "" {
				add(&ids, v.id)
			}
		}
		if key, _ := lying_about(home, &v); key != "" || (v.npm == ACP && agent_offers(home, v.id)) {
			add(&ids, v.id)
		}
	}
	slice.sort(ids[:])
	for id in ids {
		entry := wire.at(home.config, "providers", id)
		sold_by := vendor(c, id)
		if _, problem := dialect_of(id, entry, nil, sold_by); problem != "" {
			continue
		}
		listed := wire.array(entry, "models")
		for m in listed {
			if model := wire.str(m, "id"); model != "" {
				row, _ := about(c, id, model)
				window := wire.integer(m, "context_window")
				if window <= 0 && row != nil {
					window = row.window
				}
				append(&found, Offer{strings.clone(id), strings.clone(model), strings.clone(model), window, offered_price(c, id, model)})
			}
		}
		if sold_by == nil {
			if len(listed) == 0 && wire.str(entry, "sdk") == ACP {
				append(&found, Offer{provider = strings.clone(id), model = strings.clone(AGENT_MODEL), name = strings.clone(AGENT_MODEL)})
			}
			continue
		}
		next: for m in models_of(sold_by) {
			for l in listed {
				if wire.str(l, "id") == m.id {
					continue next
				}
			}
			if m.works {
				window := m.window
				if m.bare && window == 0 {
					row, _ := about(c, id, m.id)
					window = row.window
				}
				append(&found, Offer{strings.clone(id), strings.clone(m.id), strings.clone(m.name if m.name != "" else m.id), window, offered_price(c, id, m.id)})
			}
		}
	}
	return found[:]
}

@(private)
offered_price :: proc(c: ^Catalog, provider, model: string) -> Maybe(Price) {
	price, known := asked_price(c, provider, model)
	return price if known else nil
}

// listed_secrets is the providers whose key is a file of its own.
@(private)
listed_secrets :: proc(home: Home) -> []string {
	ids := make([dynamic]string, context.temp_allocator)
	files, _ := os.read_all_directory_by_path(path(home, "secrets", context.temp_allocator), context.temp_allocator)
	for file in files {
		if strings.has_prefix(file.name, "providers.") && strings.has_suffix(file.name, ".api_key") {
			append(&ids, file.name[len("providers."):len(file.name) - len(".api_key")])
		}
	}
	return ids[:]
}

// What may move a turn on to the next model of the chain.
Trouble :: enum {
	Rate_Limit,
	Outage,
	Slow_Start,
	Broken_Answer,
	Refusal,
}

@(private)
TROUBLES := [Trouble]string{.Rate_Limit = "rate_limit", .Outage = "outage", .Slow_Start = "slow_start", .Broken_Answer = "broken_answer", .Refusal = "refusal"}

DEFAULT_FIRST_TOKEN :: 60 * time.Second

Failover :: struct {
	chain:       []Provider,
	on:          bit_set[Trouble],
	// How long the first word of an answer may take; 0 is for ever.
	first_token: time.Duration,
}

// failover reads the models that stand behind the chosen one. warning is what
// of it was passed over, and why.
failover :: proc(home: Home) -> (f: Failover, warning: string) {
	said := wire.at(home.config, "failover")
	warnings := make([dynamic]string, context.temp_allocator)
	chain := make([dynamic]Provider)
	for link, i in wire.array(said, "chain") {
		id, model := first_set(wire.str(link, "provider")), first_set(wire.str(link, "model"))
		if id == "" || model == "" {
			append(&warnings, fmt.tprintf("failover.chain[%d] names no provider or no model", i))
			continue
		}
		p, problem := provider(home, id, model, true)
		if problem != "" {
			append(&warnings, fmt.tprintf("failover.chain[%d] is passed over: %s", i, problem))
			continue
		}
		append(&chain, p)
	}
	f.chain = chain[:]
	f.on = {.Rate_Limit, .Outage, .Slow_Start, .Broken_Answer, .Refusal}
	if listed, is_list := wire.at(said, "on").(json.Array); is_list {
		f.on = {}
		next: for word in listed {
			for name, trouble in TROUBLES {
				if wire.str(word) == name {
					f.on += {trouble}
					continue next
				}
			}
			append(&warnings, fmt.tprintf("failover.on has no %q", wire.str(word)))
		}
	}
	f.first_token = DEFAULT_FIRST_TOKEN
	#partial switch v in wire.at(said, "first_token_seconds") {
	case json.Integer:
		f.first_token = time.Duration(max(v, 0)) * time.Second
	case json.Float:
		f.first_token = time.Duration(max(v, 0) * f64(time.Second))
	}
	return f, strings.join(warnings[:], "; ")
}
