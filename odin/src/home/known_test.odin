package home

import "../http"
import "../wire"
import "core:crypto/rsa"
import "core:crypto/x509"
import "core:encoding/base64"
import "core:encoding/pem"
import "core:fmt"
import "core:strings"
import "core:sync"
import "core:testing"
import "core:time"

@(private = "file")
ROWS :: `{
	"mall": {"npm": "@ai-sdk/openai-compatible", "api": "https://mall.test/v1", "models": {
		"plain": {"tool_call": true},
		"claude": {"tool_call": true, "provider": {"npm": "@ai-sdk/anthropic"}},
		"gem": {"tool_call": true, "provider": {"npm": "@ai-sdk/google", "api": "https://mall.test/g"}},
		"new": {"tool_call": true, "provider": {"shape": "responses"}},
		"strange": {"tool_call": true, "provider": {"npm": "@ai-sdk/strange"}}}},
	"amazon-bedrock": {"npm": "@ai-sdk/amazon-bedrock", "env": ["AWS_REGION"], "models": {
		"eu.anthropic.claude-x-v1:0": {"tool_call": true},
		"openai.gpt": {"tool_call": true, "provider": {"npm": "@ai-sdk/amazon-bedrock/mantle", "api": "https://bedrock-mantle.${AWS_REGION}.api.aws/v1", "shape": "responses"}}}},
	"azure": {"npm": "@ai-sdk/azure", "models": {
		"gpt": {"tool_call": true},
		"old": {"tool_call": true, "provider": {"npm": "@ai-sdk/azure", "shape": "completions"}},
		"claude": {"tool_call": true, "provider": {"npm": "@ai-sdk/anthropic", "api": "https://${AZURE_RESOURCE_NAME}.services.ai.azure.com/anthropic/v1"}},
		"deep": {"tool_call": true, "provider": {"npm": "@ai-sdk/openai-compatible", "api": "https://${AZURE_RESOURCE_NAME}.services.ai.azure.com/models"}}}},
	"cloudflare-ai-gateway": {"npm": "ai-gateway-provider", "models": {
		"alibaba/q": {"tool_call": true},
		"anthropic/claude-4.5": {"tool_call": true, "provider": {"npm": "@ai-sdk/anthropic", "api": "https://cf.test/${CLOUDFLARE_ACCOUNT_ID}/anthropic/v1"}}}},
	"gitlab": {"npm": "gitlab-ai-provider", "models": {
		"duo-chat-opus-4-6": {"name": "Agentic Chat (Claude Opus 4.6)", "tool_call": true},
		"duo-chat-gpt-5-4-mini": {"name": "Agentic Chat (GPT-5.4 Mini)", "tool_call": true}}},
	"google-vertex": {"npm": "@ai-sdk/google-vertex", "models": {
		"gemini": {"tool_call": true},
		"claude@1": {"tool_call": true, "provider": {"npm": "@ai-sdk/google-vertex/anthropic"}}}},
	"watsonx": {"npm": "watsonx-ai-provider", "models": {"granite": {"tool_call": true}}}
}`

// Each way to a model, as its request's address and the headers that say whose
// it is.
@(test)
each_model_is_reached_its_own_way :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	sync.guard(&catalog_borrowed)
	{
		sync.guard(&catalog_lock)
		root, ok := wire.parse(ROWS)
		assert(ok)
		vendors := make([dynamic]Vendor)
		for id in ([]string{"amazon-bedrock", "azure", "cloudflare-ai-gateway", "gitlab", "google-vertex", "mall"}) {
			append(&vendors, vendor_of(id, wire.at(root, id)))
		}
		append(&vendors, listed_vendor(known_vendor("snowflake")^), vendor_of("watsonx", wire.at(root, "watsonx")))
		catalog_read.vendors = vendors[:]
	}
	defer {
		sync.guard(&catalog_lock)
		catalog_read.vendors = nil
	}
	h := with(`{}`, `{"api_keys": {"mall": {"key": "k"},
		"amazon-bedrock": {"key": "bear", "vars": {"AWS_REGION": "eu-west-1"}},
		"azure": {"key": "k", "vars": {"AZURE_RESOURCE_NAME": "https://mine.openai.azure.com/"}},
		"cloudflare-ai-gateway": {"key": "k", "vars": {"CLOUDFLARE_ACCOUNT_ID": "a", "CLOUDFLARE_GATEWAY_ID": "g"}},
		"gitlab": {"key": "k"},
		"snowflake": {"key": "k", "vars": {"SNOWFLAKE_ACCOUNT": "org-me"}},
		"google-vertex": {"key": "k", "vars": {"GOOGLE_VERTEX_PROJECT": "p", "GOOGLE_VERTEX_LOCATION": "eu"}},
		"watsonx": {"key": "k", "vars": {"WATSONX_AI_REGION": "eu-de", "WATSONX_AI_PROJECT_ID": "proj"}}}}`)

	Way_Case :: struct {
		id, model: string,
		dialect:   Dialect,
		endpoint, named, header: string,
	}
	for c in ([]Way_Case{
			{"mall", "plain", .Openai_Completions, "https://mall.test/v1/chat/completions", "plain", "Authorization: Bearer k"},
			{"mall", "claude", .Anthropic, "https://mall.test/v1/messages", "claude", "x-api-key: k"},
			{"mall", "gem", .Google, "https://mall.test/g", "gem", "x-goog-api-key: k"},
			{"mall", "new", .Openai_Responses, "https://mall.test/v1/responses", "new", "Authorization: Bearer k"},
			{"amazon-bedrock", "eu.anthropic.claude-x-v1:0", .Converse, "https://bedrock-runtime.eu-west-1.amazonaws.com/model/eu.anthropic.claude-x-v1%3A0/converse-stream", "eu.anthropic.claude-x-v1:0", "Authorization: Bearer bear"},
			{"amazon-bedrock", "openai.gpt", .Openai_Responses, "https://bedrock-mantle.eu-west-1.api.aws/v1/responses", "openai.gpt", "Authorization: Bearer bear"},
			{"azure", "gpt", .Openai_Responses, "https://mine.openai.azure.com/openai/v1/responses", "gpt", "api-key: k"},
			{"azure", "old", .Openai_Completions, "https://mine.openai.azure.com/openai/v1/chat/completions", "old", "api-key: k"},
			{"cloudflare-ai-gateway", "alibaba/q", .Openai_Completions, "https://gateway.ai.cloudflare.com/v1/a/g/compat/chat/completions", "alibaba/q", "cf-aig-authorization: Bearer k"},
			{"cloudflare-ai-gateway", "anthropic/claude-4.5", .Anthropic, "https://cf.test/a/anthropic/v1/messages", "claude-4-5", "cf-aig-authorization: Bearer k"},
			{"gitlab", "duo-chat-opus-4-6", .Anthropic, "https://cloud.gitlab.com/ai/v1/proxy/anthropic/v1/messages", "claude-opus-4-6", ""},
			{"gitlab", "duo-chat-gpt-5-4-mini", .Openai_Responses, "https://cloud.gitlab.com/ai/v1/proxy/openai/v1/responses", "gpt-5.4-mini", ""},
			{"snowflake", "claude-opus-5", .Anthropic, "https://org-me.snowflakecomputing.com/api/v2/cortex/v1/messages", "claude-opus-5", "Authorization: Bearer k"},
			{"snowflake", "openai-gpt-5", .Openai_Completions, "https://org-me.snowflakecomputing.com/api/v2/cortex/v1/chat/completions", "openai-gpt-5", "Authorization: Bearer k"},
			{"google-vertex", "gemini", .Google, "https://aiplatform.eu.rep.googleapis.com/v1/projects/p/locations/eu/publishers/google", "gemini", "x-goog-api-key: k"},
			{"google-vertex", "claude@1", .Anthropic, "https://aiplatform.eu.rep.googleapis.com/v1/projects/p/locations/eu/publishers/anthropic/models/claude@1:streamRawPredict", "claude@1", ""},
			{"watsonx", "granite", .Openai_Completions, "https://eu-de.ml.cloud.ibm.com/ml/v1/text/chat_stream?version=2024-10-10", "granite", ""},
		}) {
		p, problem := provider(h, c.id, c.model)
		testing.expectf(t, problem == "", "%s/%s: %s", c.id, c.model, problem)
		testing.expect_value(t, p.dialect, c.dialect)
		testing.expect_value(t, p.endpoint, c.endpoint)
		testing.expect_value(t, asked_name(p), c.named)
		if c.header != "" {
			headers: [dynamic]http.Header
			_, refusal := authorize(p, p.endpoint, "", &headers)
			testing.expect_value(t, refusal.why, "")
			testing.expect_value(t, fmt.tprintf("%s: %s", headers[0].name, headers[0].value), c.header)
		}
	}

	_, problem := provider(h, "mall", "strange")
	testing.expect(t, strings.contains(problem, "@ai-sdk/strange"), problem)
	for o in offers(h) {
		testing.expect(t, o.model != "strange", "a model that cannot be reached is offered")
	}

	p: Provider
	p, _ = provider(h, "azure", "claude")
	testing.expect_value(t, p.endpoint, "https://mine.services.ai.azure.com/anthropic/v1/messages")
	p, _ = provider(h, "watsonx", "granite")
	testing.expect_value(t, p.project, "proj")
	// Gemini with a key alone goes to the address that has no project in it.
	p, _ = provider(h, "google-vertex", "gemini")
	headers: [dynamic]http.Header
	address, _ := authorize(p, fmt.tprintf("%s/models/gemini:x", p.endpoint), "", &headers)
	testing.expect_value(t, address, "https://aiplatform.googleapis.com/v1/publishers/google/models/gemini:x")
	p, _ = provider(h, "google-vertex", "claude@1")
	_, refusal := authorize(p, p.endpoint, "", &headers)
	testing.expect(t, strings.contains(refusal.why, "credentials file"), refusal.why)
}

// The signatures are those botocore makes of the same requests.
@(test)
aws_requests_are_signed :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	now, _ := time.components_to_time(2026, 1, 2, 3, 4, 5)
	for c in ([][2]string{
			{"AKIDEXAMPLE:wJalrXUtnFEMI/K7MDENG", "0c1c43fc04da6352303b39a99172583177b9f600dced7e583949a59cfd2ceac7"},
			{"AKIDEXAMPLE:wJalrXUtnFEMI/K7MDENG:TOK/en==", "875bf3422e5119ef339a19aab85d15ef41e5e157a4be994943d5c66080ce2a49"},
		}) {
		headers: [dynamic]http.Header
		refusal := sign_aws(c[0], "POST", "https://bedrock-runtime.eu-west-1.amazonaws.com/model/eu.anthropic.claude-x-v1%3A0/converse-stream", `{"a":1}`, &headers, now)
		testing.expect_value(t, refusal.why, "")
		testing.expect_value(t, headers[0].value, "20260102T030405Z")
		signed := headers[len(headers) - 1].value
		testing.expect(t, strings.has_suffix(signed, c[1]), signed)
	}
}

@(test)
a_service_account_signs_its_claim :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	key: rsa.Private_Key
	testing.expect(t, rsa.private_key_generate(&key))
	part :: proc(key: ^rsa.Private_Key, read: proc(key: ^rsa.Private_Key, dst: []byte) -> int) -> []byte {
		whole := make([]byte, 512)
		return whole[:read(key, whole)]
	}
	e := rsa.private_key_e(&key)
	der, err := x509.marshal_pkcs8({
		algorithm = .RSA, rsa_n = part(&key, rsa.private_key_n), rsa_e = {byte(e >> 16), byte(e >> 8), byte(e)}, rsa_d = part(&key, rsa.private_key_d),
		rsa_p = part(&key, rsa.private_key_p), rsa_q = part(&key, rsa.private_key_q), rsa_dp = part(&key, rsa.private_key_dp),
		rsa_dq = part(&key, rsa.private_key_dq), rsa_iq = part(&key, rsa.private_key_iq),
	})
	testing.expect_value(t, err, nil)
	text, _ := pem.encode(pem.LABEL_PRIVATE_KEY, der)
	b := strings.builder_make()
	strings.write_byte(&b, '{')
	wire.str_member(&b, "client_email", "me@p.test")
	wire.str_member(&b, "private_key", string(text))
	strings.write_byte(&b, '}')
	card, _ := wire.parse(strings.to_string(b))
	claim, problem := google_claim(card, "https://tokens.test", 1000)
	testing.expect_value(t, problem, "")
	parts := strings.split(claim, ".")
	testing.expect_value(t, len(parts), 3)
	says, _ := base64.decode(parts[1], base64.DEC_URL_TABLE)
	testing.expect_value(t, string(says), `{"iss":"me@p.test","scope":"https://www.googleapis.com/auth/cloud-platform","aud":"https://tokens.test","iat":1000,"exp":4600}`)
	signature, _ := base64.decode(parts[2], base64.DEC_URL_TABLE)
	public: rsa.Public_Key
	rsa.public_key_set_priv(&public, &key)
	testing.expect(t, rsa.verify_pkcs1(&public, .SHA256, transmute([]byte)claim[:strings.last_index_byte(claim, '.')], signature))

	_, problem = google_claim(wire.at(card, "none"), "", 0)
	testing.expect(t, strings.contains(problem, "private_key"), problem)
}

@(test)
a_list_says_which_models_run_a_turn :: proc(t: ^testing.T) {
	context.allocator = context.temp_allocator
	for c in ([]struct {row: string, works: bool}{
			{`{"id": "a"}`, true},
			{`{"id": "a", "supports_tools": false}`, false},
			{`{"id": "a", "supported_parameters": ["seed"]}`, false},
			{`{"id": "a", "supported_parameters": ["seed", "tools"], "architecture": {"output_modalities": ["text"]}}`, true},
			{`{"id": "a", "architecture": {"output_modalities": ["image"]}}`, false},
			{`{"id": "a", "type": "transcription"}`, false},
			{`{"id": "text-embedding-3"}`, false},
		}) {
		row, _ := wire.parse(c.row)
		testing.expect_value(t, listed_model(wire.str(row, "id"), row).works, c.works)
	}
	row, _ := wire.parse(`{"id": "a", "context_window": 9, "display_name": "A", "protocol": "responses"}`)
	m := listed_model("a", row)
	testing.expect_value(t, m.window, 9)
	testing.expect_value(t, m.name, "A")
	testing.expect_value(t, m.shape, "responses")
}
