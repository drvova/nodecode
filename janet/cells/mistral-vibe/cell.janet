# mistral-vibe -- Mistral Vibe among the organism's providers: the
# console's browser sign-in that mints a key, and the relay's model lane.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-mistral-vibe in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself a rewrite of nebneo's hermes-mistral-vibe (see NOTICE).
#
#   provider mistral-vibe  the OpenAI chat wire at base_url
#                   (https://api.mistral.ai/v1); the fallback model
#                   mistral-vibe-cli-latest and the relay's GLM rows are
#                   published here, the account's own come from GET /models
#   key             a key /connect or the sign-in saved (api_keys.mistral-vibe;
#                   the core reads it first), else MISTRAL_VIBE_API_KEY, else
#                   none: never MISTRAL_API_KEY nor OPENAI_API_KEY
#   prepare         reasoning_effort as the relay takes it per model: GLM-5.3,
#                   GLM-5 and GLM-latest low/high/max, GLM-5.2 adds medium; an
#                   effort is clamped down (xhigh reads max), and a model whose
#                   set was not verified is sent none
#   /mistral-vibe   login, logout, status
#
# The sign-in is the console's PKCE flow with no redirect: one POST opens a
# process and answers a sign-in address, a poll address and a process id
# (both addresses must be on the console's own origin); the browser
# completes it there; the poll turns `completed' and hands an exchange
# token, which with the verifier buys the API key. The key is saved where
# /connect saves one. A sign-in gives up after five minutes.
#
# Config, a top-level section:  "mistral-vibe": {"base_url": "https://api.mistral.ai/v1"}

(def id "The provider id, and the key /connect saves under." "mistral-vibe")

(def endpoints
  "Where Mistral Vibe is reached (a test points these at a stand-in)."
  @{:base "https://api.mistral.ai/v1"
    # the console the sign-in talks to; its addresses must stay on its origin
    :console "https://console.mistral.ai"
    # seconds between two polls, and how long a sign-in waits
    :poll-seconds 2
    :sign-in-seconds 300})

(def env-names "Where a Vibe key is read from: its own variable, never MISTRAL_API_KEY." ["MISTRAL_VIBE_API_KEY"])

(var base "The relay base a round dials." (endpoints :base))

(def models
  "The rows published before any listing: the fallback model and the
  relay-verified GLM models, each with the efforts the relay takes."
  [["mistral-vibe-cli-latest" "Mistral Vibe CLI" nil false]
   ["zai-glm-5-3" "GLM-5.3" ["low" "high" "max"] true]
   ["zai-glm-5" "GLM-5" ["low" "high" "max"] true]
   ["zai-glm-latest" "GLM latest" ["low" "high" "max"] true]
   ["zai-glm-5-2" "GLM-5.2" ["low" "medium" "high" "max"] true]])

(def rows
  (seq [[mid name efforts reasoning] :in models]
    (def r @{"id" mid "name" name "reasoning" reasoning "input" ["text"]})
    (when efforts (put r "reasoning_options" @[@{"type" "effort" "values" (array ;efforts)}]))
    r))

# ------------------------------------------------------------- the key

(defn env-key [] (get (signin/env-key env-names) 1))

(defn credential
  "The key a mistral-vibe round sends after a saved one: MISTRAL_VIBE_API_KEY,
  else none."
  [name spec]
  (env-key))

(defn connected? [] (truthy? (env-key)))

# ---------------------------------------- the relay's reasoning vocabulary

(def glm-efforts ["low" "high" "max"])
(def glm-52-efforts ["low" "medium" "high" "max"])
(def glm-53-tokens ["glm-5.3" "glm-5-3" "glm-5p3"])
(def glm-52-tokens ["glm-5.2" "glm-5-2" "glm-5p2"])

(defn relay-efforts
  "The efforts the relay takes for MODEL, or nil when its GLM version was not
  verified there."
  [model]
  (def m (string/ascii-lower (string/trim (or model ""))))
  (defn token? [t] (truthy? (string/find t m)))
  (cond (some token? glm-53-tokens) glm-efforts
        (some token? glm-52-tokens) glm-52-efforts
        (or (token? "glm-5") (token? "glm-latest")) glm-efforts))

(defn- rank [e] (provider/effort-rank e))

(defn clamp-relay-effort
  "EFFORT as the relay accepts it on LEVELS: the top tier (xhigh) reads max,
  any other rung the highest of LEVELS at or below it (never up), a rung
  with nothing below it the weakest; a word off the ladder passes."
  [effort levels]
  (def ranked (filter rank levels))
  (cond (index-of (string/ascii-lower effort) levels) (string/ascii-lower effort)
        (and (= "xhigh" (string/ascii-lower effort)) (index-of "max" levels)) "max"
        (nil? (rank effort)) effort
        (let [below (filter |(<= (rank $) (rank effort)) ranked)]
          (if (empty? below)
            (first (sort-by rank ranked))
            (last (sort-by rank below))))))

(defn shape-effort
  "BODY, a chat request for MODEL at EFFORT, with reasoning_effort as the
  relay takes it: clamped for a verified model, absent for any other; never
  invented. The clamp starts from the session's EFFORT, not the rung the
  chat lane already narrowed it to, so xhigh still reads max."
  [body model &opt effort]
  (def sent (body "reasoning_effort"))
  (def effort (if (string? effort) effort sent))
  (when (string? sent)
    (if-let [levels (relay-efforts model)]
      (put body "reasoning_effort" (clamp-relay-effort effort levels))
      (put body "reasoning_effort" nil)))
  body)

(defn prepare [req t] (signin/rebody req |(shape-effort $ (t "model") (t "effort"))))

(defn spec []
  @{"sdk" "openai-completions" "base_url" base "models" rows
    "credential" credential "connected" connected? "prepare" prepare})

# ------------------------------------------------------------ sign-in

(defn pkce
  "[VERIFIER CHALLENGE]: 48 random bytes as base64url (64 characters), and its S256."
  []
  (def verifier (signin/base64url (sys/random-bytes 48)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn- origin [url]
  (def u (try (http/parse-url url) ([_] nil)))
  (when u [(string/ascii-lower (or (u :scheme) "")) (string/ascii-lower (or (u :host) "")) (u :port)]))

(defn console-url?
  "Whether URL is an address on the console's own origin: no fragment, no
  space or control character, no backslash."
  [url]
  (and (string? url) (not (empty? url))
       (all |(>= $ 33) url)
       (not (string/find "\\" url))
       (not (string/find "#" url))
       (let [o (origin url)] (and o (deep= o (origin (endpoints :console)))))))

(defn process-id?
  "Whether PID is one the console could have minted: 1 to 128 of [A-Za-z0-9_-]."
  [pid]
  (and (string? pid) (<= 1 (length pid) 128)
       (all |(or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (= $ 95) (= $ 45)) pid)))

(defn start-process
  "Open a sign-in at the console: @{:sign-in-url :poll-url :process-id :verifier}."
  []
  (def [verifier challenge] (pkce))
  (def r (signin/exchange "POST" (string (endpoints :console) "/api/vibe/sign-in")
                          :json {"code_challenge" challenge "code_challenge_method" "S256"}))
  (unless (signin/ok? r) (signin/fail "The console refused a sign-in: HTTP " (r :status)))
  (def j (or (r :json) {}))
  (def sign-in (get j "sign_in_url"))
  (def poll (get j "poll_url"))
  (def pid (get j "process_id"))
  (unless (console-url? sign-in) (signin/fail "The console's sign-in address is not its own: " (string/format "%j" sign-in)))
  (unless (console-url? poll) (signin/fail "The console's poll address is not its own: " (string/format "%j" poll)))
  (unless (process-id? pid) (signin/fail "The console's process id is not one it could have minted: " (string/format "%j" pid)))
  @{:sign-in-url sign-in :poll-url poll :process-id pid :verifier verifier})

(defn exchange
  "The API key the console mints for PROCESS with EXCHANGE-TOKEN."
  [process exchange-token]
  (unless (and (string? exchange-token) (not (empty? exchange-token)))
    (signin/fail "The sign-in carried no exchange token"))
  (def r (signin/exchange "POST" (string (endpoints :console) "/api/vibe/sign-in/" (process :process-id) "/exchange")
                          :json {"exchange_token" exchange-token "code_verifier" (process :verifier)}))
  (unless (signin/ok? r) (signin/fail "The console refused the exchange: HTTP " (r :status)))
  (def key (get (r :json) "api_key"))
  (unless (and (string? key) (not (util/blank? key))) (signin/fail "The exchange answered no API key"))
  key)

(defn identity-of
  "Who KEY belongs to, as the console tells it, or nil."
  [key]
  (def r (try (signin/exchange "GET" (string (endpoints :console) "/api/vibe/whoami")
                               :headers {"authorization" (string "Bearer " key)})
           ([_] nil)))
  (when (and r (signin/ok? r))
    (def j (r :json))
    (when (dictionary? j)
      (some |(when (string? $) $) [(j "name") (j "email") (get-in j ["user" "name"])]))))

(defn await-key
  "Poll PROCESS until the browser completes it: [KEY IDENTITY], or nil once
  LOGIN is cancelled; a refusal, a denial or the five minutes failing it."
  [process login]
  (def deadline (+ (signin/now) (endpoints :sign-in-seconds)))
  (var out nil)
  (while (and (nil? out) (not (login :cancelled)))
    (def r (signin/exchange "GET" (process :poll-url)))
    (unless (signin/ok? r) (signin/fail "The console's poll failed: HTTP " (r :status)))
    (def state (get (r :json) "status"))
    (cond (= state "completed")
          (let [key (exchange process (get (r :json) "exchange_token"))]
            (set out [key (identity-of key)]))
          (not= state "pending") (signin/fail "The browser sign-in was denied"))
    (when (nil? out)
      (when (login :cancelled) (signin/fail "The browser sign-in was cancelled"))
      (when (>= (signin/now) deadline)
        (signin/fail "The browser sign-in expired after " (endpoints :sign-in-seconds) " seconds"))
      (ev/sleep (endpoints :poll-seconds))))
  out)

(defn login
  "Open a sign-in and poll it behind this answer."
  []
  (def process (start-process))
  (def url (process :sign-in-url))
  (notice (string "mistral-vibe: sign in at " url " (five minutes, then /mistral-vibe status)") :level :info)
  (signin/run-login id
    (fn [l]
      (when-let [[key who] (await-key process l)]
        (unless (l :cancelled)
          (account/save-provider-api-key id key)
          (signin/signed-in id (string "mistral-vibe: signed in" (if who (string " as " who) "")
                                       "; pick a model with /models")))))
    @{:process process})
  (signin/open-browser url)
  (string "mistral-vibe: opened a browser sign-in; open " url " if the browser did not, then /mistral-vibe status"))

(defn current-key
  "The key a turn would send, or nil."
  []
  (def spec (get (provider/providers) id))
  (def k (when spec (try (provider/credential id spec) ([_] nil))))
  (unless (or (nil? k) (= k "public")) k))

(defn status-text []
  (if-let [k (current-key)]
    (string "mistral-vibe: a key is set (" (string/slice k 0 (min 4 (length k))) "...), models come from "
            (string/trimr base "/") "/models; pick one with /models")
    (string "mistral-vibe: no key yet — /mistral-vibe login signs in, or set " (first env-names))))

(defn logout []
  (signin/cancel id)
  (account/save-provider-api-key id nil)
  (string "mistral-vibe: the saved key is gone; " (first env-names)
          " in the environment (if set) still answers, and the console's key stays live there until you delete it"))

(defn panel [summary]
  (signin/panel "Mistral Vibe" summary
                [["Sign in" "/mistral-vibe login" "in the browser, at the Mistral console"]
                 ["Sign out" "/mistral-vibe logout" "forget the saved key, or end a sign-in in progress"]]))

(defn command
  "/mistral-vibe: the key's state and its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "login" (login)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "mistral-vibe")
      "status" (status-text)
      (string "mistral-vibe: " verb " is not one of its words — /mistral-vibe, login, logout, status"))
    ([e] (string "mistral-vibe: " (signin/failure-text e)))))

(def manual
  "Mistral Vibe on api.mistral.ai: the provider `mistral-vibe' signs in with
the console's browser flow (/mistral-vibe login) or reads MISTRAL_VIBE_API_KEY,
then serves the account's chat models on the OpenAI wire at
https://api.mistral.ai/v1. Models come from the account's own listing; the
fallback is mistral-vibe-cli-latest. Reasoning effort is the relay's
per-model vocabulary: GLM-5.3, 5 and latest take low/high/max, GLM-5.2 adds
medium, a stronger pick clamps down to one of them, and any other model is
sent none. Billing is not guaranteed to be covered by a Vibe plan.")

(define-cell mistral-vibe
  :section ["mistral-vibe"]
  :help [:mistral-vibe "mistral-vibe: Mistral Vibe models on api.mistral.ai - /mistral-vibe login" manual]
  :command ["mistral-vibe" command "Mistral Vibe: sign in from the browser, or its key's state"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "mistral-vibe.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil))))
