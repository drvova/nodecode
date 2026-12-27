package home

import "../http"
import "../programs"
import "../sys"
import "../wire"
import "base:runtime"
import "core:crypto/hash"
import "core:crypto/hmac"
import "core:crypto/rsa"
import "core:encoding/asn1"
import "core:encoding/base64"
import "core:encoding/hex"
import "core:encoding/pem"
import "core:fmt"
import "core:net"
import "core:os"
import "core:slice"
import "core:strings"
import "core:sync"
import "core:time"

// How a request proves whose it is. Most carry the key; some sign with it, and
// some trade it for a token that lasts a while, which is kept in memory alone.

// NO_KEY goes where there is no key: some providers let anybody in.
NO_KEY :: "public"

// Refusal is why a request cannot be made. A status of 0 may pass.
Refusal :: struct {
	why:    string,
	status: int,
}

@(private)
unfit :: proc(format: string, args: ..any) -> Refusal {
	return {fmt.aprintf(format, ..args), 401}
}

// authorize puts on a request who makes it, and answers the address it goes to.
// The headers' texts are the temp allocator's.
authorize :: proc(p: Provider, url, body: string, headers: ^[dynamic]http.Header, method := "POST", cancel: ^http.Cancel = nil) -> (address: string, refusal: Refusal) {
	bearer :: proc(headers: ^[dynamic]http.Header, token: string) {
		append(headers, http.Header{"Authorization", fmt.tprintf("Bearer %s", token)})
	}
	address = url
	switch p.way {
	case .Plain:
		#partial switch p.dialect {
		case .Anthropic:
			append(headers, http.Header{"x-api-key", p.key})
		case .Google:
			append(headers, http.Header{"x-goog-api-key", p.key})
		case:
			bearer(headers, p.key)
		}
	case .Bearer:
		bearer(headers, p.key)
	case .Azure:
		append(headers, http.Header{"x-api-key" if p.dialect == .Anthropic else "api-key", p.key})
	case .Cloudflare:
		append(headers, http.Header{"cf-aig-authorization", fmt.tprintf("Bearer %s", p.key)})
	case .Aws:
		if strings.has_prefix(p.key, AWS_PROFILE) {
			held: Held
			if held, refusal = traded(p, p.key, cancel, aws_keys); refusal.why == "" {
				refusal = sign_aws(held.token, method, url, body, headers, time.now())
			}
		} else if strings.contains(p.key, ":") {
			refusal = sign_aws(p.key, method, url, body, headers, time.now())
		} else if p.key == NO_KEY {
			refusal = unfit("%s has no key: /login takes a Bedrock API key, or ACCESS_KEY_ID:SECRET_ACCESS_KEY", p.id)
		} else {
			bearer(headers, p.key)
		}
	case .Vertex:
		file := sys.from_home(p.key)
		if !os.is_file(file) {
			if p.dialect != .Google || p.key == NO_KEY || strings.contains_any(p.key, "/\\") {
				return "", unfit("%s needs a credentials file of Google Cloud: %q is none", p.id, p.key if strings.contains_any(p.key, "/\\") else "the key")
			}
			// A key says itself whose project it is.
			if _, mark, asked := strings.partition(url, "/publishers/"); mark != "" {
				address = fmt.tprintf("https://aiplatform.googleapis.com/v1/publishers/%s", asked)
			}
			append(headers, http.Header{"x-goog-api-key", p.key})
			return
		}
		held: Held
		if held, refusal = traded(p, file, cancel, google_token); refusal.why == "" {
			bearer(headers, held.token)
		}
	case .Sap:
		if p.key == NO_KEY {
			return "", unfit("%s has no key: /login takes %s", p.id, known_vendor("sap-ai-core").key)
		}
		held: Held
		if held, refusal = traded(p, p.key, cancel, sap_token); refusal.why == "" {
			bearer(headers, held.token)
			append(headers, ..held.headers)
			if strings.has_prefix(url, SAP_ANY) {
				address = strings.concatenate({held.address, url[len(SAP_ANY):]}, context.temp_allocator)
			}
		}
	case .Watsonx, .Gitlab:
		if p.key == NO_KEY {
			return "", unfit("%s has no key: /login takes one", p.id)
		}
		held: Held
		if held, refusal = traded(p, p.key, cancel, ibm_token if p.way == .Watsonx else gitlab_token); refusal.why == "" {
			bearer(headers, held.token)
			append(headers, ..held.headers)
		}
	}
	return
}

@(private)
Held :: struct {
	token:   string,
	headers: []http.Header,
	// Where it is good, when the key alone says that.
	address: string,
	until:   time.Tick,
}

@(private)
held_lock: sync.Mutex
@(private)
held_tokens: map[string]Held

// traded is the token a key buys, bought again a minute before it ends. Two that
// need one at once may each buy it.
@(private)
traded :: proc(p: Provider, key: string, cancel: ^http.Cancel, buy: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (Held, Refusal)) -> (held: Held, refusal: Refusal) {
	name := fmt.tprintf("%s\x00%s", p.id, key)
	copied :: proc(h: Held, allocator := context.allocator) -> (c: Held) {
		c = {strings.clone(h.token, allocator), make([]http.Header, len(h.headers), allocator), strings.clone(h.address, allocator), h.until}
		for header, i in h.headers {
			c.headers[i] = {strings.clone(header.name, allocator), strings.clone(header.value, allocator)}
		}
		return
	}
	{
		sync.guard(&held_lock)
		if had, there := held_tokens[name]; there && time.tick_diff(time.tick_now(), had.until) > 0 {
			return copied(had, context.temp_allocator), {}
		}
	}
	if held, refusal = buy(p, key, cancel); refusal.why != "" {
		return
	}
	note_secret(fmt.tprintf("the %s login", p.id), held.token)
	sync.guard(&held_lock)
	if held_tokens == nil {
		held_tokens = make(map[string]Held, allocator = runtime.heap_allocator())
	}
	if had, there := &held_tokens[name]; there {
		delete(had.token, runtime.heap_allocator())
		delete(had.address, runtime.heap_allocator())
		for header in had.headers {
			delete(header.name, runtime.heap_allocator())
			delete(header.value, runtime.heap_allocator())
		}
		delete(had.headers, runtime.heap_allocator())
		had^ = copied(held, runtime.heap_allocator())
	} else {
		held_tokens[strings.clone(name, runtime.heap_allocator())] = copied(held, runtime.heap_allocator())
	}
	return
}

@(private)
lasting :: proc(seconds: int) -> time.Tick {
	return time.tick_add(time.tick_now(), time.Duration(max(seconds - 60, 0)) * time.Second)
}

// exchange asks for a token, or with no body for what goes with one.
@(private)
exchange :: proc(p: Provider, url, kind, body: string, cancel: ^http.Cancel, more: ..http.Header) -> (answer: wire.Value, refusal: Refusal) {
	headers := make([dynamic]http.Header, context.temp_allocator)
	append(&headers, http.Header{"Content-Type", kind}, http.Header{"Accept", "application/json"}, http.Header{"User-Agent", "nodecode-odin"})
	append(&headers, ..more)
	text := strings.builder_make(context.temp_allocator)
	response := http.send({
		method = "POST" if body != "" else "GET", url = url, headers = headers[:], body = body, proxy = p.proxy, idle = 30 * time.Second, cancel = cancel, data = &text,
		on_body = proc(data: rawptr, piece: []byte) -> bool {
			b := (^strings.Builder)(data)
			strings.write_bytes(b, piece)
			return strings.builder_len(b^) <= MAX_AUTH_BYTES
		},
	})
	defer delete(response.headers)
	if response.failure != .None {
		return nil, {fmt.aprintf("no token for %s: %s", p.id, response.detail), 0}
	}
	if response.status < 200 || response.status > 299 {
		said, _ := wire.parse(response.body, false, context.temp_allocator)
		why := first_set(wire.str(said, "error_description"), wire.str(said, "errorMessage"), wire.str(said, "message"), wire.str(said, "error"), "no reason given")
		return nil, {fmt.aprintf("no token for %s: %s answered HTTP %d: %s", p.id, host_of(url), response.status, why), response.status}
	}
	answer, _ = wire.parse(strings.to_string(text), false, context.temp_allocator)
	return
}

@(private)
host_of :: proc(url: string) -> string {
	at, _ := http.parse_url(url)
	return at.host
}

@(private)
FORM :: "application/x-www-form-urlencoded"

@(private)
form :: proc(pairs: ..[2]string) -> string {
	b := strings.builder_make(context.temp_allocator)
	for pair in pairs {
		if strings.builder_len(b) > 0 {
			strings.write_byte(&b, '&')
		}
		fmt.sbprintf(&b, "%s=%s", pair[0], net.percent_encode(pair[1], context.temp_allocator))
	}
	return strings.to_string(b)
}

@(private)
oauth_token :: proc(p: Provider, url, body: string, cancel: ^http.Cancel, more: ..http.Header) -> (held: Held, refusal: Refusal) {
	answer: wire.Value
	if answer, refusal = exchange(p, url, FORM, body, cancel, ..more); refusal.why != "" {
		return
	}
	held = {token = wire.str(answer, "access_token"), until = lasting(wire.integer(answer, "expires_in"))}
	if held.token == "" {
		refusal = unfit("no token for %s: %s sent none", p.id, host_of(url))
	}
	return
}

// Where an IBM Cloud key is traded.
@(private)
ibm_tokens := "https://iam.cloud.ibm.com/identity/token"

@(private)
ibm_token :: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (Held, Refusal) {
	return oauth_token(p, ibm_tokens, form({"grant_type", "urn:ibm:params:oauth:grant-type:apikey"}, {"apikey", key}), cancel)
}

@(private)
gitlab_token :: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (held: Held, refusal: Refusal) {
	instance := strings.trim_right(first_set(env("GITLAB_INSTANCE_URL"), "https://gitlab.com"), "/")
	answer: wire.Value
	answer, refusal = exchange(
		p, fmt.tprintf("%s/api/v4/ai/third_party_agents/direct_access", instance), "application/json", `{"feature_flags":{"DuoAgentPlatformNext":true}}`, cancel,
		{"Authorization", fmt.tprintf("Bearer %s", key)},
	)
	if refusal.why != "" {
		return
	}
	headers := make([dynamic]http.Header, context.temp_allocator)
	for name, value in wire.object(answer, "headers") {
		// The dialects' own headers say these.
		if !strings.equal_fold(name, "authorization") && !strings.equal_fold(name, "x-api-key") {
			append(&headers, http.Header{name, wire.str(value)})
		}
	}
	// It says no end; half an hour is what others reckon with.
	held = {token = wire.str(answer, "token"), headers = headers[:], until = lasting(26 * 60)}
	if held.token == "" {
		refusal = unfit("no token for %s: %s sent none. Is Duo turned on for the account?", p.id, host_of(instance))
	}
	return
}

// sap_token trades a service key for a token, and has the address of the
// orchestration service that runs in the resource group.
@(private)
sap_token :: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (held: Held, refusal: Refusal) {
	text := key
	if !strings.has_prefix(strings.trim_space(key), "{") {
		data, err := os.read_entire_file(sys.from_home(key), context.temp_allocator)
		if err != nil {
			return {}, unfit("%s cannot be read; %s takes %s", key, p.id, known_vendor("sap-ai-core").key)
		}
		text = string(data)
	}
	card, _ := wire.parse(text, false, context.temp_allocator)
	id, secret := wire.str(card, "clientid"), wire.str(card, "clientsecret")
	signs, serves := strings.trim_right(wire.str(card, "url"), "/"), strings.trim_right(wire.str(card, "serviceurls", "AI_API_URL"), "/")
	if id == "" || secret == "" || signs == "" || serves == "" {
		return {}, unfit("the key of %s is no service key: that has clientid, clientsecret, url and serviceurls.AI_API_URL", p.id)
	}
	pair := base64.encode(transmute([]byte)fmt.tprintf("%s:%s", id, secret), allocator = context.temp_allocator)
	if held, refusal = oauth_token(p, fmt.tprintf("%s/oauth/token", signs), form({"grant_type", "client_credentials"}), cancel, {"Authorization", fmt.tprintf("Basic %s", pair)}); refusal.why != "" {
		return
	}
	group := http.Header{"AI-Resource-Group", first_set(env("AICORE_RESOURCE_GROUP"), "default")}
	held.headers = slice.clone([]http.Header{group}, context.temp_allocator)
	answer: wire.Value
	answer, refusal = exchange(p, fmt.tprintf("%s/v2/lm/deployments?scenarioId=orchestration&status=RUNNING", serves), "application/json", "", cancel, group, {"Authorization", fmt.tprintf("Bearer %s", held.token)})
	if refusal.why != "" {
		return
	}
	for one in wire.array(answer, "resources") {
		if held.address = strings.trim_right(wire.str(one, "deploymentUrl"), "/"); held.address != "" {
			return
		}
	}
	return {}, unfit("%s runs no orchestration deployment in the resource group %s; start one there, or set AICORE_RESOURCE_GROUP to another", p.id, group.value)
}

@(private)
GOOGLE_TOKENS :: "https://oauth2.googleapis.com/token"

@(private)
google_token :: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (held: Held, refusal: Refusal) {
	data, err := os.read_entire_file(key, context.temp_allocator)
	card, ok := wire.parse(string(data), false, context.temp_allocator)
	if err != nil || !ok || !wire.is_object(card) {
		return {}, unfit("%s cannot be read as a credentials file of Google Cloud", key)
	}
	url := first_set(wire.str(card, "token_uri"), GOOGLE_TOKENS)
	switch kind := wire.str(card, "type"); kind {
	case "service_account":
		claim, problem := google_claim(card, url, time.to_unix_seconds(time.now()))
		if problem != "" {
			return {}, unfit("%s: %s", key, problem)
		}
		return oauth_token(p, url, form({"grant_type", "urn:ietf:params:oauth:grant-type:jwt-bearer"}, {"assertion", claim}), cancel)
	case "authorized_user":
		return oauth_token(
			p, url,
			form({"grant_type", "refresh_token"}, {"client_id", wire.str(card, "client_id")}, {"client_secret", wire.str(card, "client_secret")}, {"refresh_token", wire.str(card, "refresh_token")}),
			cancel,
		)
	case:
		// Another cloud's sign-in, or a role taken on: Google's own tool knows them all.
		held, refusal = told_by(p, {"gcloud", "auth", "application-default", "print-access-token"}, fmt.tprintf("GOOGLE_APPLICATION_CREDENTIALS=%s", key))
		// It says no end. One lasts an hour, and it makes a new one each time.
		held.until = lasting(45 * 60)
		return
	}
}

// aws_keys is the pair a profile of the AWS CLI has now, as sign_aws takes it.
@(private)
aws_keys :: proc(p: Provider, key: string, cancel: ^http.Cancel) -> (held: Held, refusal: Refusal) {
	if held, refusal = told_by(p, {"aws", "configure", "export-credentials", "--profile", key[len(AWS_PROFILE):], "--format", "process"}); refusal.why != "" {
		return
	}
	said, _ := wire.parse(held.token, false, context.temp_allocator)
	held.token = aws_pair(wire.str(said, "AccessKeyId"), wire.str(said, "SecretAccessKey"), wire.str(said, "SessionToken"))
	if held.token == "" {
		return {}, unfit("the AWS CLI gave no keys for %s", key)
	}
	// Those without an end are asked for again now and then all the same.
	seconds := 3600
	if end, read := time.rfc3339_to_time_utc(wire.str(said, "Expiration")); read > 0 {
		seconds = int(time.duration_seconds(time.diff(time.now(), end)))
	}
	held.until = lasting(seconds)
	return
}

// told_by is what a vendor's own tool says, which holds a sign-in that is not read here.
@(private)
told_by :: proc(p: Provider, words: []string, environment: ..string) -> (held: Held, refusal: Refusal) {
	quiet := programs.run({argv = words, environment = environment, timeout = time.Minute, stdout_only = true}, context.temp_allocator)
	if said := strings.trim_space(quiet.output); quiet.ending == .Exited && quiet.exit_code == 0 && said != "" {
		return {token = said}, {}
	}
	return {}, unfit("no key for %s from `%s`: %s has to be there, and signed in", p.id, strings.join(words, " ", context.temp_allocator), words[0])
}

// google_claim is what a service account trades for a token: who it is and what
// for, signed with its key.
@(private)
google_claim :: proc(card: wire.Value, url: string, now: i64) -> (claim, problem: string) {
	head, says := strings.builder_make(context.temp_allocator), strings.builder_make(context.temp_allocator)
	strings.write_string(&head, `{"alg":"RS256","typ":"JWT"`)
	if id := wire.str(card, "private_key_id"); id != "" {
		wire.str_member(&head, "kid", id)
	}
	strings.write_byte(&head, '}')
	strings.write_byte(&says, '{')
	wire.str_member(&says, "iss", wire.str(card, "client_email"))
	wire.str_member(&says, "scope", "https://www.googleapis.com/auth/cloud-platform")
	wire.str_member(&says, "aud", url)
	wire.raw_member(&says, "iat", fmt.tprint(now))
	wire.raw_member(&says, "exp", fmt.tprint(now + 3600))
	strings.write_byte(&says, '}')
	text := fmt.tprintf("%s.%s", unpadded(head.buf[:]), unpadded(says.buf[:]))

	key: rsa.Private_Key
	defer rsa.private_key_clear(&key)
	if !read_rsa_key(wire.str(card, "private_key"), &key) {
		return "", "its private_key is no RSA key that can be read"
	}
	signature := make([]byte, rsa.private_key_size(&key), context.temp_allocator)
	if !rsa.sign_pkcs1(&key, .SHA256, transmute([]byte)text, signature) {
		return "", "its private_key does not sign"
	}
	return fmt.tprintf("%s.%s", text, unpadded(signature)), ""
}

@(private)
unpadded :: proc(data: []byte) -> string {
	return base64.encode(data, base64.ENC_URL_TABLE, context.temp_allocator, {.No_Padding})
}

// read_rsa_key reads PEM, of PKCS #8 or of PKCS #1.
@(private)
read_rsa_key :: proc(text: string, key: ^rsa.Private_Key) -> bool {
	block, _, err := pem.decode(transmute([]byte)text, context.temp_allocator)
	if err != nil || block == nil {
		return false
	}
	c, whole: asn1.Cursor
	asn1.cursor_init(&whole, pem.block_bytes(block))
	fail: asn1.Error
	if c, fail = asn1.read_sequence(&whole); fail != nil {
		return false
	}
	if _, fail = asn1.read_unsigned_integer_bytes(&c); fail != nil {
		return false
	}
	if tag, _ := asn1.peek_tag(&c); tag == asn1.universal(.Sequence, true) {
		// What kind of key it is; another kind does not read as this one.
		asn1.skip(&c)
		inner: []byte
		if inner, fail = asn1.read_octet_string(&c); fail != nil {
			return false
		}
		asn1.cursor_init(&whole, inner)
		if c, fail = asn1.read_sequence(&whole); fail != nil {
			return false
		}
		if _, fail = asn1.read_unsigned_integer_bytes(&c); fail != nil {
			return false
		}
	}
	// n, e, d, p, q, dp, dq, iq
	parts: [8][]byte
	for &part in parts {
		if part, fail = asn1.read_unsigned_integer_bytes(&c); fail != nil {
			return false
		}
	}
	return rsa.private_key_set_bytes(key, parts[0], parts[1], parts[2], parts[3], parts[4], parts[5], parts[6], parts[7])
}

// sign_aws signs a request without a query the way AWS has it (Signature
// Version 4). The key is ID:SECRET, with :TOKEN for one that lasts a while.
@(private)
sign_aws :: proc(key, method, url, body: string, headers: ^[dynamic]http.Header, now: time.Time) -> Refusal {
	id, _, rest := strings.partition(key, ":")
	secret, _, token := strings.partition(rest, ":")
	note_secret("AWS_SECRET_ACCESS_KEY", secret)
	note_secret("AWS_SESSION_TOKEN", token)
	at, ok := http.parse_url(url)
	// bedrock-runtime.REGION.amazonaws.com, bedrock-mantle.REGION.api.aws
	host := strings.split(at.host, ".", context.temp_allocator)
	if !ok || len(host) < 3 {
		return unfit("%q does not name an AWS region", url)
	}
	service := "bedrock-mantle" if host[0] == "bedrock-mantle" else "bedrock"
	year, month, day := time.date(now)
	hour, minute, second := time.clock(now)
	date := fmt.tprintf("%04d%02d%02d", year, int(month), day)
	stamp := fmt.tprintf("%sT%02d%02d%02dZ", date, hour, minute, second)

	named := at.host if at.port == (443 if at.secure else 80) else fmt.tprintf("%s:%d", at.host, at.port)
	names, listed := "host;x-amz-date", fmt.tprintf("host:%s\nx-amz-date:%s\n", named, stamp)
	if token != "" {
		names, listed = "host;x-amz-date;x-amz-security-token", fmt.tprintf("%sx-amz-security-token:%s\n", listed, token)
	}
	// The path is escaped once more than it is sent.
	path := strings.builder_make(context.temp_allocator)
	parts := strings.split(at.path, "/", context.temp_allocator)
	for part, i in parts {
		if i > 0 {
			strings.write_byte(&path, '/')
		}
		strings.write_string(&path, net.percent_encode(part, context.temp_allocator))
	}
	asked := fmt.tprintf("%s\n%s\n\n%s\n%s\n%s", method, strings.to_string(path), listed, names, digest(body))
	scope := fmt.tprintf("%s/%s/%s/aws4_request", date, host[1], service)
	signing: [32]byte
	mac :: proc(key: []byte, text: string) -> (tag: [32]byte) {
		hmac.sum(.SHA256, tag[:], transmute([]byte)text, key)
		return
	}
	signing = mac(transmute([]byte)fmt.tprintf("AWS4%s", secret), date)
	for word in ([]string{host[1], service, "aws4_request", fmt.tprintf("AWS4-HMAC-SHA256\n%s\n%s\n%s", stamp, scope, digest(asked))}) {
		signing = mac(signing[:], word)
	}
	append(headers, http.Header{"X-Amz-Date", stamp})
	if token != "" {
		append(headers, http.Header{"X-Amz-Security-Token", token})
	}
	append(headers, http.Header{"Authorization", fmt.tprintf("AWS4-HMAC-SHA256 Credential=%s/%s, SignedHeaders=%s, Signature=%s", id, scope, names, string(hex.encode(signing[:], context.temp_allocator)))})
	return {}
}

@(private)
digest :: proc(text: string) -> string {
	return string(hex.encode(hash.hash_string(.SHA256, text, context.temp_allocator), context.temp_allocator))
}
