# google-gemini-cli -- Google Cloud Code Assist, the backend the Gemini CLI
# signs in to, among the organism's providers: Gemini models on a Google
# account's free tier, or on a Google Cloud project.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-google-gemini-cli in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's google-gemini-cli provider (see NOTICE).
#
#   provider google-gemini-cli  the bundled rows (models.json), on this
#                               cell's dialect; its key is the Google token
#                               the sign-in kept, refreshed within a minute of
#                               expiry, its project beside it -- a key /connect
#                               saved answers first (omp's {token, projectId}
#                               form names its project); no other provider's
#                               key (GOOGLE_API_KEY among them) is ever sent
#   dialect google-gemini-cli   the core's Gemini request and fold with what
#                               differs put around them (wire.janet): the
#                               request wrapped with the project and the model
#                               it names, POSTed to
#                               <base>/v1internal:streamGenerateContent?alt=sse
#                               with the Gemini CLI's identity; each event's
#                               {"response": ...} unwrapped for the fold, an
#                               in-band error said, a Flash model's leaked
#                               planning dropped, a stream without a finish
#                               reason a truncated one
#   listing                     the bundled rows, asked of no one
#   /google-gemini-cli          login, code ADDRESS, logout, status
#
# The sign-in: Google's authorization code with the Gemini CLI's OAuth
# client (no PKCE, a hex state), its redirect caught at
# http://127.0.0.1:8085/oauth2callback (another port when that one is
# taken), or pasted. The account's email comes from Google's userinfo, its
# Cloud Code Assist project from loadCodeAssist: the one it has, else the
# free tier onboarded (onboardUser, polled), or GOOGLE_CLOUD_PROJECT for a
# paid tier. Kept in auth.json under oauth_tokens.google-gemini-cli:
# access_token, refresh_token, expires_at (five minutes inside Google's),
# project_id, email.
#
# Config, a top-level section:
#   "google-gemini-cli": {"base_url": "https://cloudcode-pa.googleapis.com"}

(def id "The provider id, the dialect's name, and the key the sign-in is kept under." "google-gemini-cli")

(def endpoints
  "Where Google is reached (a test points these at a stand-in), and the
  sign-in's port and patience."
  @{:base "https://cloudcode-pa.googleapis.com"
    :authorize "https://accounts.google.com/o/oauth2/v2/auth"
    :token "https://oauth2.googleapis.com/token"
    :userinfo "https://www.googleapis.com/oauth2/v1/userinfo?alt=json"
    :callback-port 8085
    :login-seconds 300
    :operation-poll-seconds 5})

# The Gemini CLI's OAuth client (an installed app's, which the Gemini CLI
# ships in its own source) is not carried here: GitHub's push protection
# refuses it in a repository. The operator gives it, from the Gemini CLI's
# source or their own Google Cloud OAuth client (Desktop app):
#   GEMINI_CLI_OAUTH_CLIENT_ID / GEMINI_CLI_OAUTH_CLIENT_SECRET, or
#   "google-gemini-cli": {"client_id": "...", "client_secret": "..."}
(def client-env ["GEMINI_CLI_OAUTH_CLIENT_ID" "GEMINI_CLI_OAUTH_CLIENT_SECRET"])
(def missing-client-text
  (string "google-gemini-cli: no OAuth client to sign in with. Set GEMINI_CLI_OAUTH_CLIENT_ID and "
          "GEMINI_CLI_OAUTH_CLIENT_SECRET (the Gemini CLI's own, from its source, or a Desktop-app "
          "OAuth client of your Google Cloud project), or client_id and client_secret in the "
          "google-gemini-cli config section, then sign in again"))
(def scopes ["https://www.googleapis.com/auth/cloud-platform"
             "https://www.googleapis.com/auth/userinfo.email"
             "https://www.googleapis.com/auth/userinfo.profile"])
(def callback-path "/oauth2callback")
(def expiry-skew "Taken off Google's expiry when it is kept: omp's skew." 300)
(def refresh-skew "A kept token this close to its expiry is refreshed before it is sent." 60)
(def operation-polls "How many polls a project's provisioning gets." 24)
(def cli-version "The Gemini CLI version the user agent names." "0.46.0")
(def client-metadata "ideType=IDE_UNSPECIFIED,platform=PLATFORM_UNSPECIFIED,pluginType=GEMINI")

(def settings "The section's base and client, as the cell started with them." @{})

(defn client
  "[ID SECRET] the sign-in and refresh present: the environment's, else the
  section's; a sign-in without them is refused with where to set them."
  []
  (defn pick [env key]
    (let [v (or (os/getenv env) (settings key))] (unless (util/blank? v) (string/trim v))))
  (def cid (pick (client-env 0) :client-id))
  (def secret (pick (client-env 1) :client-secret))
  (unless (and cid secret) (signin/fail missing-client-text))
  [cid secret])
(defn base [] (string/trimr (or (settings :base) (endpoints :base)) "/"))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def model-rows (signin/model-rows (util/path-join cell-dir "models.json") {id id}))
(def wire-rows (let [d (json/decode (slurp (util/path-join cell-dir "wire.json")))]
                 (tabseq [r :in d] (r "id") r)))

(defn model-facts "What the wire knows of MODEL: its bundled row, else facts inferred from its id."
  [model] (or (wire-rows model) (inferred-facts (or model ""))))


# ------------------------------------------------------------ identity

(defn- node-platform [] (case (os/which) :macos "darwin" :windows "win32" :mingw "win32" (string (os/which))))
(defn- node-arch [] (case (os/arch) :x64 "x64" :x86-64 "x64" :aarch64 "arm64" :arm64 "arm64" (string (os/arch))))

(defn cli-user-agent
  "The Gemini CLI's user agent for MODEL: GeminiCLI/VERSION/MODEL (PLATFORM; ARCH; SURFACE)."
  [&opt model]
  (string "GeminiCLI/" (or (get (signin/env-key ["PI_AI_GEMINI_CLI_VERSION"]) 1) cli-version) "/"
          (or model "gemini-3.1-pro-preview") " (" (node-platform) "; " (node-arch) "; terminal)"))

(defn cli-headers [&opt model]
  {"User-Agent" (cli-user-agent model) "Client-Metadata" client-metadata})

# ------------------------------------------------------------- refusals

(defn validation-url
  "The verification page a VALIDATION_REQUIRED refusal TEXT names, or nil."
  [text]
  (when (and (string? text) (string/find "VALIDATION_REQUIRED" text))
    (def start (string/find "{" text))
    (def parsed (when start (try (json/decode (string/slice text start)) ([_] nil))))
    (some |(when (= "VALIDATION_REQUIRED" (get $ "reason")) (get-in $ ["metadata" "validation_url"]))
          (or (get-in parsed ["error" "details"]) []))))

(defn validation-message [url next-action &opt email]
  (string "Account verification required" (if email (string " for " email) "") ". Visit " url
          " to continue, then " next-action "."))

# ------------------------------------------------------------ the token

(defn- excerpt [r] (let [t (string (or (r :text) ""))] (string/slice t 0 (min 500 (length t)))))

(defn token-request
  "POST GRANT with FORM to Google's token endpoint, with the client's id
  and secret: the decoded answer, or the sign-in refused in Google's words."
  [grant form]
  (def r (signin/exchange "POST" (endpoints :token) :seconds 30
                          :form [["grant_type" grant] ;form ["client_id" ((client) 0)]
                                 ["client_secret" ((client) 1)]]))
  (unless (signin/ok? r)
    (signin/fail id " " (if (= grant "refresh_token") "token refresh" "token exchange") " failed: "
                 (r :status) " " (excerpt r)))
  (def j (r :json))
  (unless (and (dictionary? j) (string? (j "access_token")))
    (signin/fail id " token response missing access token: " (excerpt r)))
  j)

(defn expiry [body]
  (def s (body "expires_in"))
  (unless (number? s) (signin/fail id " token response missing expires_in"))
  (- (+ (signin/now) (math/round s)) expiry-skew))

(defn refreshed-entry
  "ENTRY with a fresh access token; the project, the email and (when Google
  sends no new one) the refresh token kept."
  [entry]
  (def refresh (entry "refresh_token"))
  (when (util/blank? refresh)
    (signin/fail id ": the sign-in keeps no refresh token; /" id " signs in again"))
  (def body (token-request "refresh_token" [["refresh_token" refresh]]))
  (def e @{"access_token" (body "access_token") "refresh_token" (or (body "refresh_token") refresh)
           "expires_at" (expiry body)})
  (when (entry "project_id") (put e "project_id" (entry "project_id")))
  (when (entry "email") (put e "email" (entry "email")))
  e)

(defn- due? [e]
  (def at (e "expires_at"))
  (and (number? at) (< (- at (signin/now)) refresh-skew)))

(var- refresh-lock nil)
(defn- lock [] (or refresh-lock (set refresh-lock (ev/lock))))

(defn fresh-entry
  "The kept ENTRY, refreshed and written back first when it is due."
  [entry]
  (if (not (due? entry))
    entry
    (do (ev/acquire-lock (lock))
      (defer (ev/release-lock (lock))
        # another round may have refreshed it while this one waited
        (def current (or (signin/entry id) entry))
        (if (due? current) (signin/save id (refreshed-entry current)) current)))))

(defn credential
  "The key a google-gemini-cli round sends: the kept sign-in's token,
  refreshed first when it is due; else nothing."
  [name spec]
  (when-let [e (signin/entry id)]
    (def e (try (fresh-entry e)
             ([err]
               (def why (signin/failure-text err))
               # stands until a sign-in succeeds
               (notice (string id ": the sign-in could not be refreshed (" why "); /" id " signs in again")
                       :level :warning :key id)
               (signin/fail why "; /" id " signs in again"))))
    (e "access_token")))

(defn connected? [] (truthy? (signin/entry id)))

(defn round-login
  "[TOKEN PROJECT EMAIL] a round sends for KEY: the sign-in's, or a key
  /connect saved in omp's structured form {token, projectId}."
  [key]
  (def e (signin/entry id))
  (cond
    (and e (= key (e "access_token"))) [key (e "project_id") (e "email")]
    (and (string? key) (string/has-prefix? "{" (string/trim key)))
    (let [j (try (json/decode key) ([_] nil))]
      (if (dictionary? j) [(j "token") (or (j "projectId") (j "project_id")) (j "email")] [nil nil nil]))
    [nil nil nil]))

# ------------------------------------------------------------ the dialect

(defn cca-request
  "The Cloud Code Assist request of a round (buildRequest): the core's
  Gemini request, its contents, tools and generation set the way omp sets
  them, wrapped with the project and the model it names."
  [system messages tools t]
  (def [token project email] (round-login (t "key")))
  (unless (and token project)
    (error {:provider-error (string "Google Cloud Code Assist is not signed in: /" id " signs in again")
            :status 401 :retryable false}))
  (def model (t "model"))
  (def facts (model-facts model))
  (def core (json/decode ((provider/google-request system messages tools t) :body)))
  (def ctl (provider/controls))
  (def sampling (not (and (not (nil? (get-in facts ["compat" "sampling"]))) (not (compat facts "sampling")))))
  (def [wire-model thinking max-tokens]
    (thinking-plan facts (t "effort") (or (get-in core ["generationConfig" "maxOutputTokens"]) (facts "output"))))
  (def generation @{})
  (when (and sampling (ctl :temperature)) (put generation "temperature" (ctl :temperature)))
  (when max-tokens (put generation "maxOutputTokens" max-tokens))
  (when (and sampling (ctl :top-p)) (put generation "topP" (ctl :top-p)))
  (when thinking (put generation "thinkingConfig" thinking))
  (def mode (when (and (not (empty? tools)) (ctl :tool-choice))
              ({"none" "NONE" "required" "ANY" "any" "ANY"} (string/ascii-lower (ctl :tool-choice)))))
  (def request @{"contents" (cca-contents messages facts (string (t "provider") "/" model))})
  (unless (empty? (or system "")) (put request "systemInstruction" @{"parts" @[@{"text" system}]}))
  (unless (empty? tools) (put request "tools" (cca-tools tools facts)))
  (when mode (put request "toolConfig" @{"functionCallingConfig" @{"mode" mode}}))
  (unless (empty? generation) (put request "generationConfig" generation))
  (def spec (t "spec"))
  # the fold this round's stream feeds reads the round (cca-folder)
  (setdyn :nc/google-gemini-cli-round
          @{:facts facts :model model :producer (string (t "provider") "/" model) :email email
            :tool-names (map |($ "name") tools)})
  {:url (or (spec "endpoint")
            (string (string/trimr (or (spec "base_url") (base)) "/") "/v1internal:streamGenerateContent?alt=sse"))
   :headers (merge {"content-type" "application/json" "authorization" (string "Bearer " token)
                    "accept" "text/event-stream"}
                   (cli-headers model) (or (spec "headers") {}))
   :body (json/encode @{"project" project "model" wire-model "request" request})
   :email email})

(defn cca-folder
  "The core's Gemini fold handed each event's chunk, readied; the reply's
  blocks keep the signatures they arrived with and the model that made
  them. A stream that ends without a finish reason is a truncated one."
  [on-delta]
  (def round (or (dyn :nc/google-gemini-cli-round) @{:facts @{}}))
  (setdyn :nc/google-gemini-cli-round nil)
  (def inner (provider/google-folder on-delta))
  {:on-event
   (fn [e]
     (def frame (try (json/decode (e :data)) ([_] nil)))
     (when (dictionary? frame)
       (when-let [chunk (ready-frame frame round)]
         ((inner :on-event) {:event (e :event) :data (json/encode chunk)}))))
   :result
   (fn []
     (unless (round :finished)
       (error {:provider-error "Cloud Code Assist stream ended without a finish reason (connection dropped or response truncated)"
               :retryable true}))
     (def r ((inner :result)))
     (def producer (round :producer))
     (each b (or (r "content") [])
       (when producer (put b "producer" producer))
       (case (b "type")
         "thinking" (when-let [s (round :thinking-signature)] (put b "thought_signature" s))
         "text" (when-let [s (round :text-signature)] (put b "thought_signature" s))))
     r)})

(defn cca-send
  "Send REQ and feed ON-EVENT its events; an account Google wants verified
  is said with the page to visit."
  [req t on-event session]
  (def resp (http/stream-sse req on-event))
  (when-let [url (unless (<= 200 (resp :status) 299) (validation-url (resp :body)))]
    (error {:provider-error (validation-message url "retry your request" (req :email))
            :status (resp :status) :retryable false}))
  resp)

(defn listing
  "The bundled chat models, asked of no one: Cloud Code Assist publishes no
  listing."
  [name spec key]
  [(seq [r :in model-rows :when (not= false (get (model-facts (r "id")) "tools"))]
     @{"id" (r "id") "display" (r "name") "context_window" (r "context_window")})
   nil])

(defn spec []
  @{"sdk" id "base_url" (base) "models" model-rows
    "credential" credential "connected" connected? "listing" listing})

# --------------------------------------------------------- the project

(defn- project-headers [access]
  (merge {"Authorization" (string "Bearer " access)} (cli-headers)))

(defn- env-project [] (get (signin/env-key ["GOOGLE_CLOUD_PROJECT" "GOOGLE_CLOUD_PROJECT_ID"]) 1))

(defn- security-policy-refusal? [r]
  (truthy? (some |(= "SECURITY_POLICY_VIOLATED" (get $ "reason")) (or (get-in (r :json) ["error" "details"]) []))))

(defn- project-required []
  (signin/fail "This account requires setting the GOOGLE_CLOUD_PROJECT or GOOGLE_CLOUD_PROJECT_ID environment variable. See https://goo.gle/gemini-cli-auth-docs#workspace-gca"))

(defn- wait-seconds [seconds l]
  (def until (+ (os/clock :monotonic) seconds))
  (while (< (os/clock :monotonic) until)
    (when (l :cancelled) (signin/fail "the sign-in was cancelled"))
    (ev/sleep (min 0.05 (max 0 (- until (os/clock :monotonic))))))
  (when (l :cancelled) (signin/fail "the sign-in was cancelled")))

(defn- poll-operation [name headers l]
  (var out nil)
  (for attempt 0 operation-polls
    (unless out
      (when (pos? attempt) (wait-seconds (endpoints :operation-poll-seconds) l))
      (def r (signin/exchange "GET" (string (endpoints :base) "/v1internal/" name) :headers headers :seconds 30))
      (unless (signin/ok? r) (signin/fail "Failed to poll operation: " (r :status)))
      (when (= true (get (r :json) "done")) (set out (r :json)))))
  (or out (signin/fail "Project provisioning did not complete after " operation-polls " attempts")))

(defn discover-project
  "The Cloud Code Assist project of the account ACCESS signs in: the one it
  has, else the free tier provisioned, else the project the environment names."
  [access l]
  (def env (env-project))
  (def headers (project-headers access))
  (def metadata @{"ideType" "IDE_UNSPECIFIED" "platform" "PLATFORM_UNSPECIFIED" "pluginType" "GEMINI"})
  (when env (put metadata "duetProject" env))
  (def load-body @{"metadata" metadata})
  (when env (put load-body "cloudaicompanionProject" env))
  (def r (signin/exchange "POST" (string (endpoints :base) "/v1internal:loadCodeAssist") :headers headers
                          :json load-body :seconds 30))
  (def data (cond (signin/ok? r) (or (r :json) @{})
                  (security-policy-refusal? r) @{"currentTier" @{"id" "standard-tier"}}
                  (signin/fail "loadCodeAssist failed: " (r :status) " " (r :text))))
  (if (dictionary? (data "currentTier"))
    (or (let [p (data "cloudaicompanionProject")] (unless (util/blank? p) p)) env (project-required))
    (do
      (def preset (find |(= true (get $ "isDefault")) (or (data "allowedTiers") [])))
      (def tier (if preset (or (preset "id") "free-tier") "legacy-tier"))
      (def free (= tier "free-tier"))
      (when (and (not free) (nil? env)) (project-required))
      (when (l :cancelled) (signin/fail "the sign-in was cancelled"))
      (def meta @{"ideType" "IDE_UNSPECIFIED" "platform" "PLATFORM_UNSPECIFIED" "pluginType" "GEMINI"})
      (def onboard @{"tierId" tier "metadata" meta})
      (when (and (not free) env) (put meta "duetProject" env) (put onboard "cloudaicompanionProject" env))
      (def o (signin/exchange "POST" (string (endpoints :base) "/v1internal:onboardUser") :headers headers
                              :json onboard :seconds 30))
      (unless (signin/ok? o) (signin/fail "onboardUser failed: " (o :status) " " (o :text)))
      (var op (or (o :json) @{}))
      (when (and (not= true (op "done")) (string? (op "name")))
        (set op (poll-operation (op "name") headers l)))
      (or (get-in op ["response" "cloudaicompanionProject" "id"])
          env
          (signin/fail "Could not discover or provision a Google Cloud project. Try setting the GOOGLE_CLOUD_PROJECT or GOOGLE_CLOUD_PROJECT_ID environment variable. See https://goo.gle/gemini-cli-auth-docs#workspace-gca")))))

(defn- user-email [access]
  (try (let [r (signin/exchange "GET" (endpoints :userinfo) :headers {"Authorization" (string "Bearer " access)} :seconds 30)]
         (when (signin/ok? r) (get (r :json) "email")))
    ([_] nil)))

# ------------------------------------------------------------ sign-in

(defn authorize-url [state redirect-uri]
  (string (endpoints :authorize) "?"
          (signin/query [["client_id" ((client) 0)] ["response_type" "code"] ["redirect_uri" redirect-uri]
                         ["scope" (string/join scopes " ")] ["state" state] ["access_type" "offline"]
                         ["prompt" "consent"]])))

(defn- sign-in
  "The background half of a sign-in: wait for the code, exchange it, find
  the project, keep the token, and say how it went."
  [l flow]
  (try
    (do
      (def code (signin/await-code flow (endpoints :login-seconds)))
      (def body (token-request "authorization_code" [["code" code] ["redirect_uri" (flow :redirect-uri)]]))
      (def access (body "access_token"))
      (def refresh (body "refresh_token"))
      (def expires (expiry body))
      (def email (user-email access))
      (when (util/blank? refresh) (signin/fail "No refresh token received. Please try again."))
      (when (l :cancelled) (signin/fail "the sign-in was cancelled"))
      (def project (try (discover-project access l)
                     ([e] (if-let [url (validation-url (signin/failure-text e))]
                            (signin/fail (validation-message url "sign in again" email))
                            (error e)))))
      (unless (l :cancelled)
        (def entry @{"access_token" access "refresh_token" refresh "expires_at" expires "project_id" project})
        (when email (put entry "email" email))
        (signin/save id entry)
        # a failure said before stands no longer; the success is said once
        (signin/signed-in id (string id ": signed in" (if email (string " as " email) "") ", project " project) id)))
    ([e] (unless (l :cancelled)
           (notice (string id ": sign-in failed: " (signin/failure-text e)) :level :warning :key id))))
  (signin/close-callback flow))

(defn login
  "Start a sign-in: answer what the operator must do; finish in the background."
  []
  (signin/cancel id)
  (client)
  (def state (signin/random-state))
  (def flow (signin/listen-callback "Google" callback-path :port (endpoints :callback-port) :state state))
  (def url (authorize-url state (flow :redirect-uri)))
  (signin/run-login id (fn [l] (sign-in l flow)) @{:flow flow})
  (signin/open-browser url)
  (string "Open this address in a browser and sign in with Google: " url "\n"
          "Nodecode listens at " (flow :redirect-uri) " for Google's answer, finishes the sign-in and says so in a notice. "
          "If the browser runs on another machine, paste the address it lands on in /" id "."))

(defn paste
  "Hand the pending sign-in the code TEXT carries: the address the browser
  landed on, or the code alone (omp's code#state too)."
  [text]
  (def flow (get (signin/waiting id) :flow))
  (def trimmed (string/trim (or text "")))
  (cond
    (nil? flow) (string id ": no sign-in is waiting; /" id " starts one")
    (empty? trimmed) "paste the address the browser landed on, or its code"
    (let [a (if (string/find "?" trimmed)
              (signin/redirect-answer trimmed)
              (let [[c s] (string/split "#" trimmed)] {:code (unless (empty? c) c) :state s}))]
      (cond (a :error) (do (put flow :failure (string "Google refused the sign-in: " (a :error)))
                         (string id ": Google refused the sign-in: " (a :error)))
            (and (a :state) (not= (a :state) (flow :state))) (string id ": that address is not for the sign-in in progress")
            (nil? (a :code)) (string id ": that address carries no authorization code")
            (do (put flow :code (a :code)) (string id ": code received; finishing the sign-in"))))))

(defn status-text []
  (def e (signin/entry id))
  (def waiting (signin/waiting id))
  (cond e (string id ": signed in" (if (e "email") (string " as " (e "email")) "") ", project " (e "project_id")
                  (if waiting "; a sign-in is in progress" ""))
        waiting (string id ": a sign-in is in progress")
        (string id ": not signed in; /" id " signs in with Google")))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  (string id ": signed out"))

(defn panel [summary]
  (signin/panel "Gemini CLI" summary
                [["Sign in" "/google-gemini-cli login" "in the browser, with a Google account"]
                 ["Paste where the browser landed" "/google-gemini-cli code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on"]
                 ["Sign out" "/google-gemini-cli logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/google-gemini-cli typed alone answers its panel; login, code ADDRESS, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "google-gemini-cli")
      "status" (status-text)
      [(verbs/no-choice-text "google-gemini-cli" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string id ": " (signin/failure-text e)))))

(define-cell google-gemini-cli
  :section ["google-gemini-cli"]
  :command ["google-gemini-cli" command "Sign in to Google Cloud Code Assist (Gemini CLI), or out"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "google-gemini-cli.base_url is " (string/format "%j" b) "; an address")))
           (put settings :base b)
           (each [k key] [["client_id" :client-id] ["client_secret" :client-secret]]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "google-gemini-cli." k " is " (string/format "%j" v) "; a string")))
             (put settings key v))
           (provider/register-dialect id {:request cca-request :folder cca-folder :send cca-send})
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (put provider/dialects id nil)
             (notice nil :key id))))
