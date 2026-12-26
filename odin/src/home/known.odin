package home

import "../sys"
import "../wire"
import "core:fmt"
import "core:os"
import "core:slice"
import "core:strings"

// What is known here of providers beside what models.dev says: how those are
// reached for which it names a package of their own, and those it does not have.

// Way is how a request says whose it is, and what else sets its address apart.
Way :: enum {
	// As the dialect has it.
	Plain,
	// A bearer in every dialect.
	Bearer,
	Azure,
	Cloudflare,
	// AWS: a bearer, or a signature made with a pair of keys.
	Aws,
	Vertex,
	Watsonx,
	Gitlab,
	Sap,
}

@(private)
Known_Vendor :: struct {
	id:     string,
	way:    Way,
	npm:    string,
	api:    string,
	// Where the vendor's Claude models are instead, when not with the others.
	claude: string,
	// The variables a key is read from, in the place of the catalog's.
	env:    []string,
	// Set for those the catalog does not have.
	name:   string,
	page:   string,
	// What it sells, when it has no list to ask for.
	models: []string,
	// What the key is, when it is more than a word to copy.
	key:    string,
}

@(private)
CHAT :: "@ai-sdk/openai-compatible"
@(private)
RESPONSES :: "@ai-sdk/openai"
@(private)
MESSAGES :: "@ai-sdk/anthropic"
@(private)
VERTEX_CLAUDE :: "@ai-sdk/google-vertex/anthropic"
@(private)
VERTEX :: "https://${GOOGLE_VERTEX_ENDPOINT}/v1/projects/${GOOGLE_VERTEX_PROJECT}/locations/${GOOGLE_VERTEX_LOCATION}/publishers/"
@(private)
VERTEX_KEY :: "a Google Cloud API key, which is good for Gemini alone, or the path of a credentials file"

// The service key says which address stands in its place.
@(private)
SAP_ANY :: "https://api.ai.sap"

@(private)
KNOWN := []Known_Vendor {
	{id = "aihubmix", npm = CHAT, api = "https://aihubmix.com/v1"},
	{
		id = "amazon-bedrock", way = .Aws, npm = "@ai-sdk/amazon-bedrock", api = "https://bedrock-runtime.${AWS_REGION}.amazonaws.com",
		env = {"AWS_BEARER_TOKEN_BEDROCK", AWS_PAIR}, key = "a Bedrock API key, ACCESS_KEY_ID:SECRET_ACCESS_KEY, or profile:NAME for one of the AWS CLI",
	},
	{id = "azure", way = .Azure, npm = RESPONSES, api = "https://${AZURE_RESOURCE_NAME}.openai.azure.com/openai/v1"},
	{id = "azure-cognitive-services", way = .Azure, npm = RESPONSES, api = "https://${AZURE_COGNITIVE_SERVICES_RESOURCE_NAME}.cognitiveservices.azure.com/openai/v1"},
	{id = "cerebras", npm = CHAT, api = "https://api.cerebras.ai/v1"},
	{id = "cloudflare-ai-gateway", way = .Cloudflare, npm = CHAT, api = "https://gateway.ai.cloudflare.com/v1/${CLOUDFLARE_ACCOUNT_ID}/${CLOUDFLARE_GATEWAY_ID}/compat"},
	{id = "cohere", npm = CHAT, api = "https://api.cohere.ai/compatibility/v1"},
	{id = "deepinfra", npm = CHAT, api = "https://api.deepinfra.com/v1/openai"},
	{id = "github-copilot", way = .Bearer},
	{
		id = "gitlab", way = .Gitlab, npm = RESPONSES, api = "https://cloud.gitlab.com/ai/v1/proxy/openai/v1", claude = "https://cloud.gitlab.com/ai/v1/proxy/anthropic/v1",
		key = "a personal access token with the api scope",
	},
	{id = "google-vertex", way = .Vertex, npm = "@ai-sdk/google", api = VERTEX + "google", env = {"GOOGLE_APPLICATION_CREDENTIALS"}, key = VERTEX_KEY},
	{id = "google-vertex-anthropic", way = .Vertex, npm = VERTEX_CLAUDE, api = VERTEX + "anthropic", env = {"GOOGLE_APPLICATION_CREDENTIALS"}, key = "the path of a credentials file"},
	{id = "groq", npm = CHAT, api = "https://api.groq.com/openai/v1"},
	{id = "merge-gateway", npm = CHAT, api = "https://api-gateway.merge.dev/v1/openai"},
	{id = "mistral", npm = CHAT, api = "https://api.mistral.ai/v1"},
	{id = "qvac", npm = CHAT, api = "http://localhost:11435/v1", key = "what the server was started with, or any word"},
	{id = "salad-cloud", npm = CHAT, api = "https://ai.salad.cloud/v1"},
	{
		id = "sap-ai-core", way = .Sap, npm = CHAT, api = SAP_ANY + "/v2",
		key = "the path of a service key of SAP AI Core, a JSON file",
	},
	{id = "togetherai", npm = CHAT, api = "https://api.together.xyz/v1"},
	{id = "venice", npm = CHAT, api = "https://api.venice.ai/api/v1"},
	{id = "vercel", npm = CHAT, api = "https://ai-gateway.vercel.sh/v1"},
	{
		id = "watsonx", way = .Watsonx, npm = CHAT, api = "https://${WATSONX_AI_REGION}.ml.cloud.ibm.com/ml/v1/text#${WATSONX_AI_PROJECT_ID}",
		env = {"WATSONX_AI_APIKEY"}, key = "an IBM Cloud API key",
	},
	{id = "xai", npm = CHAT, api = "https://api.x.ai/v1"},

	// Not in the catalog. Their models are asked for with the key.
	{id = "abstract", name = "Abstract", npm = CHAT, api = "https://api.abstract.inc/v1", page = "https://platform.abstract.inc/"},
	{id = "acedatacloud", name = "Ace Data Cloud", npm = CHAT, api = "https://api.acedata.cloud/openai", page = "https://platform.acedata.cloud/console/applications"},
	{id = "anyrouter", name = "AnyRouter", npm = CHAT, api = "https://anyrouter.dev/api/v1", page = "https://anyrouter.dev"},
	{id = "belive-aihub", name = "BeLive AI Hub", npm = CHAT, api = "https://tokenhub-api.belive.sg/api/v1", env = {"BELIVE_TOKENHUB_API_KEY"}, page = "https://aihub.belive.sg/"},
	{id = "cloudgpu", name = "CloudGPU", npm = CHAT, api = "https://cloudgpu.app/v1", page = "https://cloudgpu.app"},
	{id = "coreweave", name = "CoreWeave Inference", npm = CHAT, api = "https://api.inference.wandb.ai/v1", page = "https://wandb.ai/authorize"},
	{id = "crowbot", name = "Crowbot", npm = CHAT, api = "https://api.crowbot.sh/v1", page = "https://crowbot.sh/"},
	{id = "experientiallabs", name = "Experiential Labs", npm = CHAT, api = "https://api.experientiallabs.ai/v1", env = {"EXPLABS_API_KEY"}, page = "https://platform.experientiallabs.ai/settings/api-keys"},
	{id = "gondola", name = "Gondola", npm = CHAT, api = "https://api.gondola-ai.com/v1", page = "https://gondola-ai.com/wallet?tab=keys"},
	{id = "hashference", name = "Hashference", npm = CHAT, api = "https://hashference.com/v1", page = "https://hashference.com/keys"},
	{id = "hostyourai", name = "HostYourAI", npm = CHAT, api = "https://hostyourai.com/api/v1", page = "https://hostyourai.com/app/docs"},
	{id = "lightning-ai", name = "Lightning AI", npm = CHAT, api = "https://platform.lightning.ai/api/v1", env = {"LIGHTNING_API_KEY"}, page = "https://lightning.ai"},
	{id = "llmapi", name = "LLM API", npm = CHAT, api = "https://api.llmapi.ai/v1", page = "https://app.llmapi.ai/dashboard/api-keys"},
	{id = "netmind", name = "NetMind", npm = CHAT, api = "https://api.netmind.ai/inference-api/v1", page = "https://www.netmind.ai/"},
	{id = "ngrok-ai-gateway", name = "ngrok AI Gateway", npm = CHAT, api = "https://gateway.ngrok.ai/v1", env = {"NGROK_AI_GATEWAY_KEY"}, page = "https://app.ngrok.ai/keys"},
	{id = "openpaths", name = "OpenPaths", npm = CHAT, api = "https://openpaths.io/v1", page = "https://openpaths.io/"},
	{id = "otari", name = "Otari", npm = CHAT, api = "https://api.otari.ai/api/v1", page = "https://otari.ai"},
	{id = "sabi", name = "Sabi (on this machine)", npm = CHAT, api = "http://127.0.0.1:8787/v1", key = "any word"},
	{
		id = "snowflake", name = "Snowflake Cortex", way = .Bearer, npm = CHAT,
		api = "https://${SNOWFLAKE_ACCOUNT}.snowflakecomputing.com/api/v2/cortex/v1", claude = "https://${SNOWFLAKE_ACCOUNT}.snowflakecomputing.com/api/v2/cortex/v1",
		env = {"SNOWFLAKE_PAT"}, page = "https://docs.snowflake.com/en/user-guide/snowflake-cortex/cortex-rest-api", key = "a programmatic access token",
		models = {
			"claude-haiku-4-5", "claude-opus-4-5", "claude-opus-4-6", "claude-opus-4-7", "claude-opus-4-8", "claude-opus-5", "claude-opus-5-5", "claude-sonnet-4-5",
			"claude-sonnet-4-6", "claude-sonnet-5", "openai-gpt-4.1", "openai-gpt-5", "openai-gpt-5-mini", "openai-gpt-5-nano", "openai-gpt-5.1",
		},
	},
	{id = "telnyx", name = "Telnyx", npm = CHAT, api = "https://api.telnyx.com/v2/ai/openai", page = "https://portal.telnyx.com/#/app/api-keys"},
	{id = "zerosignal", name = "ZeroSignal (its proxy on this machine)", npm = CHAT, api = "http://127.0.0.1:9376/v1", page = "https://docs.zerosignal.ai", key = "any word"},
}

@(private)
known_vendor :: proc(id: string) -> ^Known_Vendor {
	for &k in KNOWN {
		if k.id == id {
			return &k
		}
	}
	return nil
}

// complete puts what is known here into a vendor's row, complete_models into
// those of its models. In the arena of the catalog, as all of it.
@(private)
complete :: proc(v: ^Vendor) {
	v.own_npm = v.npm
	k := known_vendor(v.id)
	if k == nil {
		return
	}
	_, spoken := package_lane(v.npm)
	if k.api != "" && (!spoken || v.api == "") {
		v.api = k.api
	}
	if !spoken && k.npm != "" {
		v.npm = k.npm
	}
	v.way = k.way
	if k.env != nil {
		v.env = k.env
	}
}

@(private)
complete_models :: proc(v: ^Vendor) {
	k := known_vendor(v.id)
	_, spoken := package_lane(v.own_npm)
	for &m in v.models {
		if !spoken && m.npm == v.own_npm {
			m.npm = ""
		} else if !spoken && m.npm == "" && m.api != "" {
			// An address that only that package knows how to speak to.
			m.works = false
		}
		if m.npm != "" && m.shape == "" {
			_, speaks := package_lane(m.npm)
			m.works &= speaks
		}
		if k == nil {
			continue
		}
		if v.id == "google-vertex" && m.npm == VERTEX_CLAUDE {
			m.api = VERTEX + "anthropic"
		} else if k.claude != "" && (strings.contains(m.name, "Claude") || strings.has_prefix(m.id, "claude-")) {
			m.npm, m.api = MESSAGES, k.claude
		} else if v.way == .Gitlab && slice.contains(GITLAB_CHAT, m.id) {
			m.npm = CHAT
		}
	}
}

@(private)
GITLAB_CHAT := []string{"duo-chat-gpt-5-1", "duo-chat-gpt-5-2", "duo-chat-gpt-5-mini"}

// name_asked is a model's name as the provider's own requests have it.
@(private)
name_asked :: proc(v: ^Vendor, m: ^Model) -> string {
	if m == nil {
		return ""
	}
	#partial switch v.way {
	case .Cloudflare:
		// Behind a maker's own address it goes by the name that maker gives it.
		if strings.has_suffix(m.api, "/openai") {
			return strings.clone(strings.trim_prefix(m.id, "openai/"))
		}
		if strings.has_suffix(m.api, "/anthropic/v1") {
			name, _ := strings.replace_all(strings.trim_prefix(m.id, "anthropic/"), ".", "-", context.temp_allocator)
			return strings.clone(name)
		}
	case .Gitlab:
		for known in ([][2]string {
				{"duo-chat-opus-4-5", "claude-opus-4-5-20251101"},
				{"duo-chat-haiku-4-5", "claude-haiku-4-5-20251001"},
				{"duo-chat-gpt-5-1", "gpt-5.1-2025-11-13"},
				{"duo-chat-gpt-5-2", "gpt-5.2-2025-12-11"},
				{"duo-chat-gpt-5-mini", "gpt-5-mini-2025-08-07"},
			}) {
			if known[0] == m.id {
				return strings.clone(known[1])
			}
		}
		name := strings.trim_prefix(m.id, "duo-chat-")
		if m.npm == MESSAGES {
			return strings.concatenate({"claude-", name})
		}
		// gpt-5-4-mini is gpt-5.4-mini.
		if len(name) > 6 && strings.has_prefix(name, "gpt-") && name[5] == '-' && name[6] >= '0' && name[6] <= '9' {
			return strings.concatenate({name[:5], ".", name[6:]})
		}
		return strings.clone(name)
	}
	return ""
}

// path_of is what of a request's address stands behind the provider's.
@(private)
path_of :: proc(p: Provider, base: string) -> string {
	name := asked_name(p)
	#partial switch p.way {
	case .Vertex:
		if p.dialect == .Anthropic {
			return fmt.tprintf("/models/%s:streamRawPredict", name)
		}
		if strings.has_suffix(base, "/publishers/mistralai/models") {
			return fmt.tprintf("/%s:streamRawPredict", name)
		}
	case .Aws:
		if p.dialect == .Converse {
			return fmt.tprintf("/model/%s/converse-stream", escaped(name))
		}
	case .Azure:
		if strings.has_suffix(base, ".azure.com/models") {
			return "/chat/completions?api-version=2024-05-01-preview"
		}
	case .Watsonx:
		return "/chat_stream?version=2024-10-10"
	case .Sap:
		return "/completion"
	}
	return LANES[p.dialect].path
}

// escaped has every byte that is not plain in a path's part as %XX.
@(private)
escaped :: proc(text: string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for i in 0 ..< len(text) {
		switch c := text[i]; c {
		case 'a' ..= 'z', 'A' ..= 'Z', '0' ..= '9', '-', '_', '.', '~':
			strings.write_byte(&b, c)
		case:
			fmt.sbprintf(&b, "%%%02X", c)
		}
	}
	return strings.to_string(b)
}

// What else a blank of an address is read from.
@(private)
BLANK_ALSO := [][2]string {
	{"AWS_REGION", "AWS_DEFAULT_REGION"},
	{"GOOGLE_VERTEX_LOCATION", "GOOGLE_CLOUD_LOCATION"},
	{"GOOGLE_VERTEX_PROJECT", "GOOGLE_CLOUD_PROJECT"},
}

@(private)
VERTEX_HOST :: "GOOGLE_VERTEX_ENDPOINT"

// blank_value is what goes into a blank: what was saved with the key, else the
// environment's. Vertex's host follows from the location.
@(private)
blank_value :: proc(home: Home, id, name: string) -> string {
	value := first_set(saved_blank(home, id, name), env(name))
	if strings.has_prefix(name, "AZURE_") {
		// Often copied as the whole of one of the resource's addresses.
		_, _, host := strings.partition(value, "://")
		value, _, _ = strings.partition(host if host != "" else value, ".")
	}
	for also in BLANK_ALSO {
		if value == "" && also[0] == name {
			value = env(also[1])
		}
	}
	if value == "" && name == VERTEX_HOST {
		switch place := blank_value(home, id, "GOOGLE_VERTEX_LOCATION"); place {
		case "":
		case "global":
			value = "aiplatform.googleapis.com"
		case "eu", "us":
			value = fmt.tprintf("aiplatform.%s.rep.googleapis.com", place)
		case:
			value = fmt.tprintf("%s-aiplatform.googleapis.com", place)
		}
	}
	return value
}

// lying_about is a key the vendor's own tools left on this machine, and where.
// It counts only when the address can be told as well.
@(private)
lying_about :: proc(home: Home, v: ^Vendor) -> (key, from: string) {
	if v == nil || (v.way != .Aws && v.way != .Vertex) {
		return
	}
	for name in blanks_of(v.api, context.temp_allocator) {
		if blank_value(home, v.id, name) == "" {
			return
		}
	}
	#partial switch v.way {
	case .Aws:
		file := env("AWS_SHARED_CREDENTIALS_FILE")
		if file == "" {
			file = fmt.tprintf("%s/.aws/credentials", sys.own_home())
		}
		profile := first_set(env("AWS_PROFILE"), "default")
		if pair := aws_profile(file, profile); pair != "" {
			return pair, file
		}
		file = env("AWS_CONFIG_FILE")
		if file == "" {
			file = fmt.tprintf("%s/.aws/config", sys.own_home())
		}
		if aws_signs_in(file, profile) {
			return strings.concatenate({AWS_PROFILE, profile}), file
		}
	case .Vertex:
		file := fmt.tprintf("%s/.config/gcloud/%s", sys.own_home(), GCLOUD_KEY)
		when ODIN_OS == .Windows {
			file = fmt.tprintf("%s/gcloud/%s", env("APPDATA"), GCLOUD_KEY)
		}
		if os.is_file(file) {
			return strings.clone(file), file
		}
	}
	return
}

@(private)
GCLOUD_KEY :: "application_default_credentials.json"

// AWS_PAIR stands for three variables: a key made of two, and of a third for
// one that lasts a while.
@(private)
AWS_PAIR :: "AWS_ACCESS_KEY_ID"

// held_by is the key a variable holds.
@(private)
held_by :: proc(name: string) -> string {
	if name != AWS_PAIR {
		return env(name)
	}
	return aws_pair(env(name), env("AWS_SECRET_ACCESS_KEY"), env("AWS_SESSION_TOKEN"))
}

@(private)
aws_pair :: proc(id, secret, token: string) -> string {
	if id == "" || secret == "" {
		return ""
	}
	return strings.join({id, secret, token}, ":") if token != "" else strings.join({id, secret}, ":")
}

// AWS_PROFILE begins a key that is a profile of the AWS CLI: its keys are had by
// signing in, from a role or from a program, and the CLI is asked for them.
@(private)
AWS_PROFILE :: "profile:"

// aws_profile reads a profile's keys, where the file has them.
@(private)
aws_profile :: proc(file, profile: string) -> string {
	lines := aws_section(file, profile)
	return aws_pair(lines["aws_access_key_id"], lines["aws_secret_access_key"], lines["aws_session_token"])
}

// aws_signs_in says whether the CLI knows how to come by a profile's keys.
@(private)
aws_signs_in :: proc(file, profile: string) -> bool {
	lines := aws_section(file, profile if profile == "default" else fmt.tprintf("profile %s", profile))
	for name in ([]string{"sso_session", "sso_start_url", "login_session", "role_arn", "credential_process"}) {
		if lines[name] != "" {
			return true
		}
	}
	return false
}

// aws_section is what one section of a file of the AWS CLI says.
@(private)
aws_section :: proc(file, section: string) -> map[string]string {
	lines := make(map[string]string, context.temp_allocator)
	data, _ := os.read_entire_file(file, context.temp_allocator)
	within := false
	text := string(data)
	for row in strings.split_lines_iterator(&text) {
		line := strings.trim_space(row)
		if strings.has_prefix(line, "[") {
			within = strings.trim_space(strings.trim_suffix(line[1:], "]")) == section
		} else if name, _, value := strings.partition(line, "="); within {
			lines[strings.to_lower(strings.trim_space(name), context.temp_allocator)] = strings.trim_space(value)
		}
	}
	return lines
}

@(private)
saved_blank :: proc(home: Home, id, name: string) -> string {
	return wire.str(home.auth, "api_keys", id, "vars", name)
}
