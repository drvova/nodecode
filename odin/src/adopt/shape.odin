package adopt

import "../home"
import "../wire"
import "core:fmt"
import "core:slice"
import "core:strings"

// What a settings file holds, by shape: every agent spells these few things
// its own way, and none of them is an agent's invention.

@(private)
Origin :: struct {
	// The source's name, and where in it this was read.
	world, at: string,
}

// Reached is a key, an endpoint, or both, under the id of a provider.
@(private)
Reached :: struct {
	using origin:      Origin,
	id:                string,
	// The name the source had for it, when its endpoint is not that provider's.
	claimed:           string,
	sdk, base, key:    string,
	// The variable the key is to be read from, and the one it was read as.
	key_env, variable: string,
	models:            []string,
}

// Named is what is only told of: a sign-in, a server, a job, a bot.
@(private)
Named :: struct {
	using origin: Origin,
	id:           string,
}

// Pick is a model set to be used, or the one that was.
@(private)
Pick :: struct {
	using origin:    Origin,
	provider, model: string,
	// How far from the top of its file.
	depth:           int,
	// The name the source wrote, when the provider sells it under another.
	written:         string,
	// Every provider that sells it, when it named none.
	sellers:         []string,
	ran:             ^Ran,
}

@(private)
Facts :: struct {
	reached:       [dynamic]Reached,
	grants:        [dynamic]Named,
	picks:         [dynamic]Pick,
	servers:       [dynamic]Named,
	jobs:          [dynamic]Named,
	bots:          [dynamic]Named,
	rules:         [dynamic]Rules,
	memories:      [dynamic]Remembered,
	// The memories an index of the source's lists.
	hot:           [dynamic]string,
	skills:        [dynamic]Skill,
	conversations: [dynamic]Conversation,
	ran:           [dynamic]Ran,
}

@(private)
Member :: struct {
	key:   string,
	value: wire.Value,
}

// members is an object's, by name, so that a file is read the same twice.
@(private)
members :: proc(value: wire.Value) -> []Member {
	all := make([dynamic]Member)
	for key, inner in wire.object(value) {
		append(&all, Member{key, inner})
	}
	slice.sort_by(all[:], proc(a, b: Member) -> bool {return a.key < b.key})
	return all[:]
}

// folded_key is a name without its spelling: api_key, apiKey and API-KEY are one.
@(private)
folded_key :: proc(key: string) -> string {
	b := strings.builder_make()
	for c in key {
		switch c {
		case 'A' ..= 'Z':
			strings.write_rune(&b, c + 32)
		case 'a' ..= 'z', '0' ..= '9':
			strings.write_rune(&b, c)
		}
	}
	return strings.to_string(b)
}

@(private)
Index :: map[string]wire.Value

@(private)
index_of :: proc(value: wire.Value) -> Index {
	index := make(Index)
	for member in members(value) {
		if key := folded_key(member.key); key not_in index {
			index[key] = member.value
		}
	}
	return index
}

// first is the first of the folded names that is a text.
@(private)
first :: proc(index: Index, names: ..string) -> string {
	for name in names {
		if text := strings.trim_space(wire.str(index[name])); text != "" {
			return text
		}
	}
	return ""
}

@(private)
is_url :: proc(text: string) -> bool {
	return strings.has_prefix(text, "http://") || strings.has_prefix(text, "https://")
}

// looks_secret says whether a text may be a key: `key: seven_day` in a settings
// file is none, and neither is a command or the name of where a key is.
@(private)
looks_secret :: proc(text: string) -> bool {
	return len(text) >= 16 && !is_url(text) && !strings.contains_any(text, " \t\r\n") && strings.index_byte("/~!$", text[0]) < 0 && variable_in(text) == ""
}

// variable_in is the variable a value stands for: $NAME, ${NAME} or {env:NAME}.
@(private)
variable_in :: proc(text: string) -> string {
	name := ""
	switch {
	case strings.has_prefix(text, "{env:") && strings.has_suffix(text, "}"):
		name = text[5:len(text) - 1]
	case strings.has_prefix(text, "${") && strings.has_suffix(text, "}"):
		name = text[2:len(text) - 1]
	case strings.has_prefix(text, "$"):
		name = text[1:]
	}
	return name if is_variable(name) else ""
}

@(private)
is_variable :: proc(text: string) -> bool {
	for c in text {
		switch c {
		case 'A' ..= 'Z', '0' ..= '9', '_':
		case:
			return false
		}
	}
	return text != ""
}

// is_key_shaped says whether a name is itself a key: no provider's holds twenty
// letters and digits in a row.
@(private)
is_key_shaped :: proc(text: string) -> bool {
	run, digit := 0, false
	for i in 0 ..= len(text) {
		c := text[i] if i < len(text) else 0
		switch c {
		case '0' ..= '9':
			digit = true
			run += 1
		case 'a' ..= 'z', 'A' ..= 'Z':
			run += 1
		case:
			if run >= 20 && digit {
				return true
			}
			run, digit = 0, false
		}
	}
	return false
}

// provider_id is a text as an id of the settings, empty when it can be none.
@(private)
provider_id :: proc(text: string) -> string {
	b := strings.builder_make()
	for c in strings.trim_prefix(strings.trim_space(text), "custom:") {
		switch c {
		case 'A' ..= 'Z':
			strings.write_rune(&b, c + 32)
		case 'a' ..= 'z', '0' ..= '9', '-', '_', '.':
			strings.write_rune(&b, c)
		}
	}
	return strings.to_string(b)
}

// Names that hold things, and say nothing of which provider is inside.
@(private)
CONTAINERS := []string {
	"providers", "provider", "apikeys", "apikey", "keys", "auth", "credentials", "credentialpool", "custom", "customproviders",
	"profiles", "accounts", "models", "config", "settings", "modelproviders", "llm", "llms", "agents", "agent", "env",
	"environment", "default", "options", "tokens", "token", "rows", "data", "items", "entries", "cache", "cached", "utilization",
}

// Names under which a key is a key. Anywhere else in a settings file it is a coincidence.
@(private)
KEY_PLACES := []string {
	"providers", "provider", "auth", "authprofiles", "credentials", "credentialpool", "apikeys", "keys", "secrets", "accounts",
	"customproviders", "modelproviders", "endpoints", "profiles", "llm", "llms", "services", "models", "modelsstore",
}

@(private)
KEY_FILES := []string{"auth", "credentials", "authprofiles", "keys", "secrets", "apikeys", "env"}

@(private)
Tree :: struct {
	facts: ^Facts,
	world: string,
	// The file, from the source's first root.
	file:  string,
	trail: [dynamic]string,
	// Objects left to look at: one odd file must not take the whole read.
	left:  int,
}

// classify adds what a file's tree holds to the facts.
@(private)
classify :: proc(facts: ^Facts, value: wire.Value, world, file: string) {
	tree := Tree {
		facts = facts,
		world = world,
		file  = file,
		left  = 4000,
	}
	descend(&tree, value)
}

@(private)
descend :: proc(tree: ^Tree, value: wire.Value) {
	// Deep enough for agents.NAME.auth.profiles.ID, and not for a transcript.
	if tree.left <= 0 || len(tree.trail) > 6 {
		return
	}
	for item in wire.array(value) {
		descend(tree, item)
	}
	if !wire.is_object(value) {
		return
	}
	tree.left -= 1
	if visit(tree, value) {
		return
	}
	for member in members(value) {
		append(&tree.trail, member.key)
		descend(tree, member.value)
		pop(&tree.trail)
	}
}

@(private)
origin_of :: proc(tree: ^Tree) -> Origin {
	parts := make([]string, len(tree.trail))
	for key, i in tree.trail {
		parts[i] = "(its key)" if is_key_shaped(key) else key
	}
	return {tree.world, strings.trim_right_space(fmt.aprintf("%s %s", tree.file, strings.join(parts, ".")))}
}

// visit reads an object. true when it was read whole, so that a server's
// variables are not taken for keys, nor a sign-in's token.
@(private)
visit :: proc(tree: ^Tree, value: wire.Value) -> bool {
	if is_servers(tree, value) {
		for member in members(value) {
			append(&tree.facts.servers, Named{origin_of(tree), member.key})
		}
		return true
	}
	index := index_of(value)
	signed := strings.equal_fold(first(index, "type", "mode", "authtype", "method"), "oauth")
	for name in ([]string{"refresh", "refreshtoken", "idtoken", "oauth", "oauthtoken"}) {
		signed ||= looks_secret(first(index, name))
	}
	if first(index, "accesstoken") != "" {
		for name in ([]string{"expires", "expiresat", "expiry"}) {
			signed ||= name in index
		}
	}
	if signed {
		append(&tree.facts.grants, Named{origin_of(tree), id_of(tree, index)})
		return true
	}
	reach(tree, index)
	read_variables(tree, value)
	read_pick(tree, index)
	read_job(tree, index)
	read_bots(tree, value, index)
	return false
}

@(private)
address_in :: proc(index: Index) -> string {
	base := first(index, "baseurl", "api", "apibase", "endpoint", "url", "host")
	return base if is_url(base) else ""
}

// id_of is the provider an entry is for: what it says, the nearest name above
// it that can be one, its own name, or whose its endpoint is. The names above
// come before its own because that is often the key's and not the provider's.
@(private)
id_of :: proc(tree: ^Tree, index: Index) -> string {
	if id := provider_id(first(index, "provider", "providerid")); id != "" {
		return id
	}
	#reverse for key in tree.trail {
		folded := folded_key(key)
		if strings.trim_left(folded, "0123456789") == "" || slice.contains(CONTAINERS, folded) {
			continue
		}
		end := strings.index_any(key, ":/ ")
		if id := provider_id(key[:end] if end >= 0 else key); id != "" {
			return id
		}
	}
	if id := provider_id(first(index, "name", "id")); id != "" {
		return id
	}
	return home.sold_at(address_in(index))
}

@(private)
reach :: proc(tree: ^Tree, index: Index) {
	key := first(index, "key", "apikey", "token", "authtoken", "secretkey", "accesskey")
	key_env := first(index, "envkey", "keyenv", "apikeyenv", "apikeyenvvar")
	if name := variable_in(key); name != "" {
		key_env = name
	}
	if !looks_secret(key) {
		key = ""
	}
	base := address_in(index)
	if key == "" && key_env == "" {
		return
	}
	stem := tree.file[strings.last_index_byte(tree.file, '/') + 1:]
	stem = strings.trim_left(stem, ".")
	if dot := strings.index_byte(stem, '.'); dot >= 0 {
		stem = stem[:dot]
	}
	placed := base != "" || slice.contains(KEY_FILES, folded_key(stem))
	for part in tree.trail {
		placed ||= slice.contains(KEY_PLACES, folded_key(part))
	}
	if !placed {
		return
	}

	// An endpoint under a provider's name that is not that provider's is another
	// one, filed under the name of its protocol. It gets an id of its own, so
	// that nothing here is sent elsewhere than it was.
	claimed := id_of(tree, index)
	id := claimed
	if is_key_shaped(claimed) {
		id = own_id(base, tree.world) if base != "" else ""
		claimed = ""
	} else if own := home.address_of(claimed); base != "" && own != "" && !strings.equal_fold(host_of(base), host_of(own)) {
		id = own_id(base, tree.world)
	}
	if id == "" {
		return
	}
	models := make([dynamic]string)
	for member in members(index["models"]) {
		append(&models, member.key)
	}
	for item in wire.array(index["models"]) {
		name := wire.str(item)
		if name == "" {
			name = first(index_of(item), "id", "name", "model")
		}
		if name != "" {
			append(&models, name)
		}
	}
	append(&tree.facts.reached, Reached{origin = origin_of(tree), id = id, claimed = claimed if claimed != id else "", sdk = sdk_of(index, id, base), base = base, key = key, key_env = key_env, models = models[:]})
}

// sdk_of is the protocol an entry names, else its provider's, else what its
// address suggests.
@(private)
sdk_of :: proc(index: Index, id, base: string) -> string {
	said := strings.to_lower(first(index, "sdk", "wireapi", "apimode", "npm", "protocol", "format", "type"))
	if sdk := home.protocol_named(said); sdk != "" {
		return sdk
	}
	WORDS := [][2]string {
		{"anthropic", "anthropic"}, {"responses", "openai-responses"}, {"gemini", "google"}, {"google", "google"},
		{"openai", "openai-completions"}, {"chat", "openai-completions"}, {"completions", "openai-completions"}, {"compatible", "openai-completions"},
	}
	for word in WORDS {
		if strings.contains(said, word[0]) {
			return word[1]
		}
	}
	if sdk := home.protocol_of(id); sdk != "" || base == "" {
		return sdk
	}
	plain := home.plain_address(base)
	return "anthropic" if strings.has_suffix(plain, "/anthropic") || strings.has_suffix(plain, "/messages") else "openai-completions"
}

// host_of is an address's host, with its port when it has one.
@(private)
host_of :: proc(url: string) -> string {
	_, _, rest := strings.partition(url, "://")
	if end := strings.index_any(rest, "/?#"); end >= 0 {
		rest = rest[:end]
	}
	return rest[strings.last_index_byte(rest, '@') + 1:]
}

// own_id is an id for an endpoint that no provider of the catalog has: its
// host's words, with the source's name when they are taken.
@(private)
own_id :: proc(base, world: string) -> string {
	if id := home.sold_at(base); id != "" {
		return id
	}
	host, _, port := strings.partition(strings.to_lower(host_of(base)), ":")
	words := make([dynamic]string)
	parts := strings.split(host, ".")
	if strings.trim_left(host, "0123456789.") != "" && len(parts) > 1 {
		for part in parts[:len(parts) - 1] {
			if part != "api" && part != "www" {
				append(&words, part)
			}
		}
	}
	if len(words) == 0 {
		append(&words, ..parts)
		if port != "" {
			append(&words, port)
		}
	}
	id := provider_id(strings.join(words[:], "-"))
	if home.address_of(id) != "" || home.is_sold(id) {
		return fmt.aprintf("%s-%s", id, "own" if world_named(world) == nil else world)
	}
	return id
}

@(private)
KEY_ENDINGS := []string{"_API_KEY", "_AUTH_TOKEN", "_APIKEY", "_KEY", "_TOKEN", "_SECRET"}

// stem_of is a key's variable without the part that says it is one.
@(private)
stem_of :: proc(variable: string) -> string {
	for ending in KEY_ENDINGS {
		if strings.has_suffix(variable, ending) {
			return strings.trim_suffix(variable, ending)
		}
	}
	return variable
}

// read_variables reads the keys of an environment file, or of a map like one.
@(private)
read_variables :: proc(tree: ^Tree, value: wire.Value) {
	for member in members(value) {
		text := strings.trim_space(wire.str(member.value))
		if !is_variable(member.key) || !looks_secret(text) || strings.has_suffix(member.key, "_BOT_TOKEN") {
			continue
		}
		id := home.sold_by(member.key)
		if id == "" {
			if stem := stem_of(member.key); stem != member.key {
				dashed, _ := strings.replace_all(stem, "_", "-")
				id = provider_id(dashed)
			}
		}
		if id != "" {
			one := Reached {
				origin   = {tree.world, fmt.aprintf("%s %s", tree.file, member.key)},
				id       = id,
				sdk      = home.protocol_of(id),
				key      = text,
				variable = member.key,
			}
			// A relay's token is no key of the provider whose name its variable has.
			if base := wire.str(value, fmt.tprintf("%s_BASE_URL", stem_of(member.key))); is_url(base) && !strings.equal_fold(host_of(base), host_of(home.address_of(id))) {
				one.id, one.claimed, one.base = own_id(base, tree.world), id, strings.trim_right(base, "/")
				if one.sdk == "openai-responses" {
					// What relays speak.
					one.sdk = "openai-completions"
				}
				if one.sdk == "anthropic" && !strings.has_suffix(one.base, "/v1") {
					// Said this way, it is without the version.
					one.base = fmt.aprintf("%s/v1", one.base)
				}
			}
			append(&tree.facts.reached, one)
		}
	}
}

@(private)
SERVER_MEMBERS := []string {
	"command", "args", "env", "url", "headers", "type", "transport", "enabled", "disabled", "timeout", "timeoutms", "startuptimeoutsec",
	"tooltimeoutsec", "cwd", "description", "name", "alwaysallow", "autoapprove", "trust", "icon", "note", "tools", "envfile",
	"startuptimeoutms", "roots", "oauth", "headersenv", "workingdirectory", "environment", "scope", "disabledtools", "instructions",
}

// is_servers says whether an object is a map of MCP servers: each has nothing
// but what a server has, and a command or an address.
@(private)
is_servers :: proc(tree: ^Tree, value: wire.Value) -> bool {
	object := wire.object(value)
	if len(object) == 0 {
		return false
	}
	for _, entry in object {
		if !wire.is_object(entry) {
			return false
		}
		index := index_of(entry)
		for name in index {
			if !slice.contains(SERVER_MEMBERS, name) {
				return false
			}
		}
		if first(index, "command") == "" && len(wire.array(index["command"])) == 0 && !is_url(first(index, "url")) {
			return false
		}
	}
	last := folded_key(tree.trail[len(tree.trail) - 1]) if len(tree.trail) > 0 else ""
	return len(object) > 1 || slice.contains([]string{"mcpservers", "mcp", "servers", "mcpserver", "contextservers", "mcpservermap"}, last)
}

@(private)
read_pick :: proc(tree: ^Tree, index: Index) {
	model := first(index, "model", "defaultmodel", "modelid", "selectedmodel")
	named := first(index, "provider", "modelprovider", "providerid")
	depth := len(tree.trail)
	if model == "" && wire.is_object(index["model"]) {
		// The same, one level in.
		inner := index_of(index["model"])
		model = first(inner, "default", "id", "name")
		if said := first(inner, "provider", "modelprovider", "providerid"); said != "" {
			named = said
		}
		depth += 1
	}
	if model == "" {
		return
	}
	// anthropic/claude-x names both. A provider said beside a model has the whole
	// name, unless the name begins with that provider's own.
	id := provider_id(named)
	if at := strings.index_any(model, "/:"); at >= 0 && at + 1 < len(model) {
		ahead := provider_id(model[:at])
		if id == "" || ahead == id {
			id, model = ahead, model[at + 1:]
		}
	}
	append(&tree.facts.picks, Pick{origin = origin_of(tree), provider = id, model = model, depth = depth})
}

@(private)
read_job :: proc(tree: ^Tree, index: Index) {
	timed := wire.is_object(index["schedule"]) || first(index, "schedule", "cron", "cronexpression") != "" || wire.integer(index["intervalminutes"]) > 0
	if timed && first(index, "prompt", "message", "task", "instruction", "text", "script", "skill", "command", "workflow") != "" {
		name := first(index, "name", "id", "title")
		append(&tree.facts.jobs, Named{origin_of(tree), name if name != "" else "a job"})
	}
}

@(private)
read_bots :: proc(tree: ^Tree, value: wire.Value, index: Index) {
	if len(tree.trail) > 2 {
		return
	}
	for platform in ([]string{"telegram", "discord"}) {
		section := index_of(index[platform])
		token := wire.str(value, fmt.tprintf("%s_BOT_TOKEN", strings.to_upper(platform, context.temp_allocator)))
		if token != "" || first(section, "token", "bottoken", "tokenfile") != "" {
			append(&tree.facts.bots, Named{origin_of(tree), platform})
		}
	}
}
