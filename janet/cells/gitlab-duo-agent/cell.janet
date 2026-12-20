# gitlab-duo-agent -- the GitLab Duo Agent Platform among the organism's
# providers. Loaded last in the gitlab-duo-agent cell, after wire.janet and
# workflow.janet.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-gitlab-duo-agent in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT): cell.lisp, provider.lisp and
# signin.lisp, themselves ported from oh-my-pi's gitlab-duo-agent provider
# (see NOTICE).
#
#   provider gitlab-duo-agent  the gitlab-duo-agent dialect (workflow.janet)
#                   at gitlab_url, the models the account's namespace offers
#                   (else omp's fallback row, models.json); its key is a key
#                   /connect saved, else the signed-in GitLab token,
#                   refreshed before it expires, else GITLAB_TOKEN -- never
#                   another vendor's key
#   listing         the models the account's namespace offers, as /models
#                   asks for them
#   /gitlab-duo-agent  login, code TEXT, models, logout, status
#
# The sign-in: GitLab's authorization-code flow with PKCE, scope api,
# through GitLab's own VS Code OAuth application, whose redirect is VS
# Code's scheme (vscode://gitlab.gitlab-workflow/authentication). Nothing
# here can receive that, so the flow is paste-only: the operator copies the
# vscode://... address the browser (or VS Code) is sent to and pastes it
# under /gitlab-duo-agent code. Kept in auth.json under
# oauth_tokens.gitlab-duo-agent: {access_token refresh_token expires_at},
# expires_at five minutes inside what GitLab granted (omp's skew); the token
# is refreshed within a minute of it, the redirect sent again as this
# application's refresh requires, and written back.
#
# Config, a top-level section:
#   "gitlab-duo-agent": {"gitlab_url": "https://gitlab.com", "namespace_id": "",
#                        "project": "", "workflow_definition": "ambient"}

(def client-id "GitLab's VS Code extension OAuth application."
  "36f2a70cddeb5a0889d4fd8295c241b7e9848e89cf9e599d0eed2d8e5350fbf5")
(def redirect-uri "The application's registered redirect: VS Code's scheme."
  "vscode://gitlab.gitlab-workflow/authentication")
(def scope "api")
(def skew-seconds "How far inside GitLab's grant the kept expiry is: omp's skew-ms." 300)
(def refresh-margin-seconds "How close to its expiry a token is refreshed before it is sent." 60)
(def env-names "The environment variables a GitLab token is read from." ["GITLAB_TOKEN"])

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))

# ------------------------------------------------------------- the models

(def default-context-window "The window of a model no rule names: the Duo Workflow Service's own fallback." 200000)

(def context-window-rules
  "omp's context windows by model ref: the catalog GraphQL publishes none."
  [[~(* "claude" (? (set "_-")) "opus") 1000000]
   [~(* "claude" (? (set "_-")) "sonnet") 1000000]
   [~(* "claude" (? (set "_-")) "haiku") 200000]
   ["gemini" 1000000]
   [~(* "gpt" (? (set "_-")) "5") 400000]])

(defn context-window "The window omp gives the model REF." [ref]
  (def r (string/ascii-lower (string ref)))
  (or (some (fn [[p w]] (when (peg/find p r) w)) context-window-rules) default-context-window))

(def fallback-rows "omp's bundled fallback row (models.json)."
  (signin/model-rows (util/path-join cell-dir "models.json") {id id}))

(def discovered
  "The models the account's namespace offers, as discovery last found them:
  @{:refs [[REF NAME] ...]}, empty before it has. Discovery is
  authoritative: once it answers, the fallback row is not listed."
  @{})

(defn model-row
  "A discovered model as a models[] entry: text in, tools, no reasoning
  knob (the Agent Platform fixes model parameters server-side), no price."
  [ref name]
  @{"id" ref "name" name "context_window" (context-window ref) "reasoning" false
    "input" @["text"] "sdk" id
    "cost" @{"input" 0 "output" 0 "cacheRead" 0 "cacheWrite" 0}})

(defn models "The models the provider lists now." []
  (if-let [refs (discovered :refs)]
    (seq [[ref name] :in refs] (model-row ref name))
    fallback-rows))

(def spec "The provider spec registered at start (its models follow discovery)." @{})

(defn- found [refs]
  (put discovered :refs refs)
  (put spec "models" (models)))

# ------------------------------------------------------- the token endpoint

(defn- excerpt [text] (util/truncate (string text) 500))

(defn token-entry
  "The oauth_tokens entry GitLab's token answer J grants: omp's credential
  map (access_token, refresh_token kept from PREVIOUS when not rotated,
  expires_in counted from created_at, less the skew). WHAT names the
  request in a refusal."
  [j previous what]
  (def access (when (dictionary? j) (let [a (j "access_token")] (when (and (string? a) (not (empty? a))) a))))
  (def seconds (when (dictionary? j) (j "expires_in")))
  (def from (when (dictionary? j) (j "created_at")))
  (unless access
    (signin/fail "gitlab-duo-agent " what " response missing access token: " (excerpt (if j (json/encode j) ""))))
  (unless (number? seconds)
    (signin/fail "gitlab-duo-agent " what " response missing expires_in"))
  @{"access_token" access
    "refresh_token" (or (let [r (j "refresh_token")] (when (and (string? r) (not (empty? r))) r))
                        (get previous "refresh_token") "")
    "expires_at" (- (+ (math/round (if (number? from) from (signin/now))) (math/round seconds)) skew-seconds)})

(defn token-request "POST the form PAIRS to GitLab's token endpoint; => the decoded answer." [pairs what]
  (def r (signin/exchange "POST" (string (gitlab-url) "/oauth/token") :form pairs :seconds 30))
  (unless (signin/ok? r)
    (signin/fail "gitlab-duo-agent " what " failed: " (r :status) " " (excerpt (r :text))))
  (r :json))

(defn exchange-code "The oauth_tokens entry CODE signs in to. A `code#state' paste is split." [code verifier]
  (def code (first (string/split "#" code)))
  (token-entry (token-request [["grant_type" "authorization_code"] ["client_id" client-id] ["code" code]
                               ["redirect_uri" redirect-uri] ["code_verifier" verifier]]
                              "token exchange")
               nil "token exchange"))

(defn refresh-entry "ENTRY refreshed at GitLab's token endpoint, the redirect sent again." [entry]
  (token-entry (token-request [["grant_type" "refresh_token"] ["client_id" client-id]
                               ["refresh_token" (or (entry "refresh_token") "")] ["redirect_uri" redirect-uri]]
                              "token refresh")
               entry "token refresh"))

# ------------------------------------------------------------- the key

(def- refresh-lock @{})
(defn- lock [] (or (refresh-lock :lock) (let [l (ev/lock)] (put refresh-lock :lock l) l)))

(defn- fresh? [entry]
  (def at (get entry "expires_at"))
  (or (not (number? at)) (> at (+ (signin/now) refresh-margin-seconds))))

(defn fresh-token
  "ENTRY's access token, refreshed first and written back when it expires
  within a minute; a failed refresh fails the round, saying to sign in again."
  [entry]
  (if (fresh? entry)
    (entry "access_token")
    (do
      (def l (lock))
      (ev/acquire-lock l)
      (defer (ev/release-lock l)
        (def current (or (signin/entry id) entry))
        (if (fresh? current)
          (current "access_token")
          (let [[ok v] (try [true (refresh-entry current)] ([e] [false e]))]
            (if ok
              ((signin/save id v) "access_token")
              (do
                # a state the model should keep seeing until a sign-in
                # clears it: every round on this provider fails until then
                (organism/notice "gitlab-duo-agent: the GitLab sign-in has expired and could not be refreshed; sign in again from /gitlab-duo-agent"
                                 :level :warning :key notice-key)
                (signin/fail "the GitLab Duo Agent sign-in could not be refreshed (" (signin/failure-text v)
                             "): sign in again from /gitlab-duo-agent")))))))))

(defn credential
  "The key a gitlab-duo-agent round sends, after a key /connect saved: the
  signed-in token, refreshed when it is about to expire, else GITLAB_TOKEN.
  Nothing else: the usual variables are another provider's key."
  [name spec]
  (def e (signin/entry id))
  (cond (and e (not (util/blank? (e "access_token")))) (fresh-token e)
        (get (signin/env-key env-names) 1)))

(defn connected? [] (truthy? (or (signin/entry id) (signin/env-key env-names))))

(defn signed-in-token "The GitLab token a round would send, or nil: for discovery outside a round." []
  (def spec (get (provider/providers) id))
  (def k (when spec (try (provider/credential id spec) ([_] nil))))
  (unless (or (nil? k) (= k "public")) k))

# --------------------------------------------- the models the account offers

(defn discover-now
  "[REFS ERROR]: the models TOKEN's namespace offers, found now and listed."
  [token]
  (def refs (discover-models (gitlab-url) token
                             :namespace-id (configured :namespace-id "GITLAB_DUO_NAMESPACE_ID")
                             :project (configured :project "GITLAB_DUO_PROJECT_ID" "GITLAB_DUO_PROJECT_PATH")))
  (if (empty? (or refs []))
    [nil "no namespace offered any model; set namespace_id in the gitlab-duo-agent section"]
    (do (found refs) [refs nil])))

(defn discover
  "Find the models TOKEN's namespace offers in the background, and list
  them; ANNOUNCE says what was found."
  [token &opt announce]
  (ev/spawn
    (try
      (let [[refs err] (discover-now token)]
        (when announce
          (if refs
            (organism/notice (string "gitlab-duo-agent: " (length refs) " model" (if (= 1 (length refs)) "" "s") ": "
                                     (string/join (map first refs) ", ")))
            (organism/notice (string "gitlab-duo-agent: " err) :level :warning))))
      ([e] (when announce
             (organism/notice (string "gitlab-duo-agent: model discovery failed: " (signin/failure-text e))
                              :level :warning))))))

(defn listing
  "The spec's listing: the models the account's namespace offers, as
  /models rows."
  [name spec key]
  (if (or (nil? key) (= key "public"))
    [nil "not signed in: /gitlab-duo-agent signs in, or set GITLAB_TOKEN"]
    (let [[refs err] (discover-now key)]
      (if refs
        [(seq [[ref n] :in refs] @{"id" ref "display" n "context_window" (context-window ref)}) nil]
        [nil err]))))

# ------------------------------------------------------------ the sign-in

(defn parse-callback-input
  "[CODE STATE] out of what the operator pasted: the redirect address, a
  query string, or the bare code with its state after a #. omp's
  parseCallbackInput."
  [input]
  (def value (string/trim (or input "")))
  (cond
    (empty? value) [nil nil]
    (peg/match ~(* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-"))) ":") value)
    (let [q (string/find "?" value)
          h (string/find "#" value)
          p (if (and q (or (nil? h) (< q h))) (signin/query-params (string/slice value (inc q) (or h (length value)))) @{})]
      [(p "code") (p "state")])
    (string/find "code=" value)
    (let [p (signin/query-params (string/triml value "?#"))] [(p "code") (p "state")])
    (let [parts (string/split "#" value)]
      (if (> (length parts) 1) [(parts 0) (parts 1)] [value nil]))))

(defn authorize-url "The address the operator opens: GitLab's standard authorize request with PKCE." [state challenge]
  (string (gitlab-url) "/oauth/authorize?"
          (query-string [["client_id" client-id] ["response_type" "code"] ["redirect_uri" redirect-uri]
                         ["scope" scope] ["code_challenge" challenge] ["code_challenge_method" "S256"]
                         ["state" state]])))

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and its S256
  challenge. omp's generatePKCE."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn- login-minutes [] (math/floor (/ (endpoints :login-seconds) 60)))

(defn start-login
  "Start a sign-in that waits for its pasted code in the background; =>
  what the operator does next."
  []
  (def [verifier challenge] (pkce))
  (def state (signin/random-state))
  (def url (authorize-url state challenge))
  (def flow @{:state state :title "GitLab"})
  (signin/run-login id
    (fn [login]
      (def deadline (+ (os/clock :monotonic) (endpoints :login-seconds)))
      (while (and (nil? (flow :code)) (not (login :cancelled)) (< (os/clock :monotonic) deadline))
        (ev/sleep 0.05))
      (cond
        (login :cancelled) nil
        (nil? (flow :code))
        (organism/notice (string "gitlab-duo-agent: the sign-in timed out after " (login-minutes)
                                 " minutes with no code; start again from /gitlab-duo-agent")
                         :level :warning)
        (let [e (exchange-code (flow :code) verifier)]
          (unless (login :cancelled)
            (signin/save id e)
            (signin/signed-in id "gitlab-duo-agent: signed in to GitLab; pick a Duo Agent model with /models" notice-key)
            (discover (e "access_token"))))))
    @{:flow flow :url url})
  (signin/open-browser url)
  (string "Open this address and sign in to GitLab:\n" url "\n\n"
          "This is GitLab's VS Code application: GitLab then sends the browser to " redirect-uri
          "?code=... (VS Code may open). Copy that whole address (or the code in it) and paste it under Paste where the browser landed, in /gitlab-duo-agent.\n"
          "Or set GITLAB_TOKEN to a personal access token (scope api). The sign-in waits " (login-minutes) " minutes."))

(defn paste "Hand the sign-in in flight the code TEXT carries; => what happened." [text]
  (def flow (get (signin/waiting id) :flow))
  (if (nil? flow)
    "No sign-in is waiting for a code: start one from /gitlab-duo-agent."
    (let [[code state] (parse-callback-input text)]
      (cond (util/blank? code)
            "That carries no code: paste the whole vscode://gitlab.gitlab-workflow/authentication?... address, or the code in it."
            (and state (not (empty? state)) (not= state (flow :state)))
            "That address belongs to another sign-in (its state differs): paste the one this sign-in's page sent."
            (do (put flow :code code)
              "Code received: finishing the sign-in. The outcome follows as a notice.")))))

(defn status-text "Whether GitLab Duo Agent is signed in, and which models it offers." []
  (def e (signin/entry id))
  (string (cond (signin/waiting id) "A sign-in is waiting for its code: paste it in /gitlab-duo-agent."
                e "Signed in to GitLab."
                (signin/env-key env-names) "Not signed in; GITLAB_TOKEN is set and is used."
                "Not signed in: /gitlab-duo-agent signs in, or set GITLAB_TOKEN.")
          (if-let [refs (discovered :refs)] (string " Models: " (string/join (map first refs) ", ") ".") "")))

(defn logout "Forget the GitLab token and every workflow waiting on it." []
  (signin/cancel id)
  (signin/save id nil)
  (organism/notice nil :key notice-key)
  (end-sessions)
  "Signed out: the GitLab token is gone from auth.json.")

(defn models-command "Find the models the account offers again." []
  (if-let [token (signed-in-token)]
    (do (discover token true)
      "Looking for the models your GitLab namespace offers; the list follows as a notice.")
    "Not signed in: /gitlab-duo-agent signs in, or set GITLAB_TOKEN."))

(defn panel [summary]
  (signin/panel "GitLab Duo Agent" summary
                [["Sign in" "/gitlab-duo-agent login" "in the browser, with a GitLab account"]
                 ["The models it offers" "/gitlab-duo-agent models" "what the signed-in account can run"]
                 ["Paste where the browser landed" "/gitlab-duo-agent code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on, or its code"]
                 ["Sign out" "/gitlab-duo-agent logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/gitlab-duo-agent typed alone answers its panel; a row runs one of its lines."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "gitlab-duo-agent")
      "status" (status-text)
      "login" (let [t (start-login)] [t (panel (status-text))])
      "code" (paste rest)
      "models" (models-command)
      "logout" (logout)
      [(verbs/no-choice-text "gitlab-duo-agent" verb ["login" "code" "models" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "gitlab-duo-agent: " (signin/failure-text e)))))

# -------------------------------------------------------------- the cell

(defn- discover-at-start
  "When a sign-in is kept, find the models the account offers in the
  background: a start never waits on GitLab."
  []
  (when-let [e (signin/entry id)]
    (unless (util/blank? (e "access_token"))
      (ev/spawn
        (when-let [token (try (fresh-token e) ([_] nil))]
          (discover token))))))

(define-cell gitlab-duo-agent
  :section ["gitlab-duo-agent"]
  :command ["gitlab-duo-agent" command "GitLab Duo Agent: sign in with GitLab, list the models it offers"]
  :start (fn [cfg]
           (def cfg (or cfg {}))
           (each [k key dflt] [["gitlab_url" :gitlab-url nil] ["namespace_id" :namespace-id ""]
                               ["project" :project ""] ["workflow_definition" :workflow-definition workflow-definition]]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "gitlab-duo-agent." k " is " (string/format "%j" v) "; a string")))
             (put settings key (if (nil? v) dflt v)))
           (put settings :gitlab-url (string/trimr (or (settings :gitlab-url) (endpoints :gitlab)) "/"))
           (put discovered :refs nil)
           (table/clear spec)
           (merge-into spec @{"sdk" id "base_url" (gitlab-url) "models" (models)
                              "credential" credential "connected" connected? "listing" listing})
           (provider/register-dialect id dialect)
           (provider/register-provider id spec)
           (discover-at-start)
           (fn []
             (signin/cancel id)
             (end-sessions)
             (put provider/registered-providers id nil)
             (put provider/dialects id nil)
             (put discovered :refs nil)
             (organism/notice nil :key notice-key))))
