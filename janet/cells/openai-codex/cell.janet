# openai-codex -- a ChatGPT Plus or Pro subscription (the Codex
# subscription) among the organism's providers: sign in with a browser, and
# a turn on openai-codex/<model> goes to the ChatGPT backend the way the
# Codex CLI sends it.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-openai-codex in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# openai-codex provider and sign-in (see NOTICE).
#
#   provider openai-codex   the Codex backend (wire.janet) at base_url's
#                           /codex/responses, the account's own models (its
#                           catalogue, models.json until it answers); its
#                           key is the sign-in's access token, refreshed
#                           before a round when it expires within a minute,
#                           else OPENAI_CODEX_OAUTH_TOKEN -- a key /connect
#                           saved answers before both, and OPENAI_API_KEY is
#                           never sent to it
#   /openai-codex           login, code ADDRESS, logout, status
#
# The sign-in is OpenAI's authorization-code grant with PKCE. OpenAI
# allowlists exactly one redirect for this client,
# http://localhost:1455/auth/callback, so the callback listens on port 1455
# or the sign-in fails: a busy port is said, never worked around with
# another one. A browser on another machine cannot reach this one's
# loopback, so the address it ends on can be pasted back instead
# (/openai-codex code ADDRESS).
#
# The token is kept in auth.json under oauth_tokens.openai-codex:
# access_token, refresh_token, id_token, expires_at (epoch seconds),
# account_id (the ChatGPT workspace), email, org_id, org_name (the plan),
# installation_id. The openai-codex-device cell keeps the same entry and
# serves the same provider; while both run, this cell's provider stands
# in front and the other's stands behind it.
#
# Config, a top-level section:
#   "openai-codex": {"base_url": "https://chatgpt.com/backend-api",
#                    "originator": "codex_cli_rs", "client_version": ""}

(def scopes "What the sign-in asks for, space-joined on the wire."
  ["openid" "profile" "email" "offline_access" "api.connectors.read" "api.connectors.invoke"])
(def callback-path "/auth/callback")
(def login-seconds "How long a sign-in waits for its browser." 300)

(defn- say [text &opt level] (notice text :level (or level :info) :key notice-key))

# ------------------------------------------------- PKCE and the address

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes base64url, and the S256 of it (omp's generatePKCE)."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn redirect-uri [port] (string "http://localhost:" port callback-path))

(defn authorize-url
  "The address the operator opens: the standard parameters, then the rule's own."
  [state challenge redirect]
  (string (endpoints :authorize) "?"
          (signin/query [["client_id" client-id] ["response_type" "code"] ["redirect_uri" redirect]
                         ["scope" (string/join scopes " ")] ["code_challenge" challenge]
                         ["code_challenge_method" "S256"] ["state" state]
                         ["id_token_add_organizations" "true"] ["codex_cli_simplified_flow" "true"]
                         ["originator" (settings :originator)]])))

(defn parse-callback-input
  "[CODE STATE] out of what the operator pasted: the address the browser
  ended on, its query alone, or the bare code with the state after a #."
  [text]
  (def value (string/trim (or text "") " \t\r\n"))
  (defn from-query [q] (let [p (signin/query-params q)] [(p "code") (p "state")]))
  (cond (empty? value) [nil nil]
        (peg/match ~(* (range "az" "AZ") (any (+ (range "az" "AZ" "09") (set "+.-"))) "://") value)
        (let [q (string/find "?" value)]
          (if q (from-query (string/slice value (inc q) (or (string/find "#" value q) (length value)))) [nil nil]))
        (string/find "code=" value) (from-query (string/triml value "?#"))
        (if-let [h (string/find "#" value)]
          [(string/slice value 0 h) (string/slice value (inc h))]
          [value nil])))

# ------------------------------------------------------------ sign-in

(defn- login-answer [l]
  (string "Open this address in a browser to sign in to ChatGPT:\n\n" (l :url) "\n\n"
          "This machine waits " (math/floor (/ login-seconds 60)) " minutes for the browser to return to "
          (l :redirect) ". If the browser runs elsewhere, copy the address it ends on (a page that does "
          "not load) and paste it in /openai-codex."))

(defn- sign-in [l]
  (def flow (l :flow))
  (var code (signin/await-code flow login-seconds))
  (when (l :cancelled) (break))
  # a code echoed as CODE#STATE: the fragment is not part of the code
  (when-let [h (string/find "#" code)] (set code (string/slice code 0 h)))
  (def previous (stored-entry))
  (def entry (exchange-code code (l :verifier) (l :redirect)
                            # a new sign-in keeps only the installation id
                            (when-let [i (get previous "installation_id")] @{"installation_id" i})))
  (when (l :cancelled) (break))
  (signin/save id entry)
  (say (string "openai-codex: signed in" (if-let [e (entry "email")] (string " as " e) "")
               (if-let [p (entry "org_name")] (string " (" p ")") "")
               "; /models lists the Codex models under openai-codex/")))

(defn- finish-login
  "L's sign-in run to its end, a failure said under this cell's key."
  [l]
  (try (sign-in l)
    ([e] (unless (l :cancelled) (say (string "openai-codex: sign-in failed: " (signin/failure-text e)) :warning)))))

(defn login
  "Open the callback and answer what the operator does next; the rest runs
  in the background. A sign-in still waiting for its browser is answered
  again, its address unchanged."
  []
  (when-let [w (signin/waiting id)]
    (when (and (w :flow) (get-in w [:flow :listener]) (not (w :cancelled)))
      (break (login-answer w))))
  (signin/cancel id)
  (def [verifier challenge] (pkce))
  (def state (signin/random-state))
  (def port (endpoints :callback-port))
  (def flow (try (signin/listen-callback "ChatGPT" callback-path :port port :required true :host (endpoints :callback-host)
                                         :redirect-host "localhost" :state state)
              ([_] (signin/fail "OAuth callback port " port " is in use. OpenAI accepts only http://localhost:"
                                port callback-path " as this sign-in's redirect, so falling back to another port "
                                "would be refused. Free port " port " (stop the process holding it) and retry, "
                                "or sign in with a device code instead (the openai-codex-device cell)"))))
  (def redirect (redirect-uri (flow :port)))
  (put flow :redirect-uri redirect)
  (def l @{:flow flow :verifier verifier :state state :redirect redirect
           :url (authorize-url state challenge redirect)})
  (signin/run-login id finish-login l)
  (signin/open-browser (l :url))
  (login-answer l))

(defn paste-code
  "Hand the waiting sign-in the code the operator pasted."
  [text]
  (def l (signin/waiting id))
  (unless (and l (l :flow)) (signin/fail "no sign-in is waiting; start one from /openai-codex"))
  (def [code state] (parse-callback-input text))
  (cond (util/blank? code)
        (signin/fail "no authorization code in that; paste the whole address the browser ended on")
        (and state (not= state (l :state)))
        (signin/fail "that address belongs to another sign-in; paste the one this sign-in's browser ended on"))
  (put (l :flow) :code code)
  "openai-codex: code received, finishing the sign-in")

# ------------------------------------------------------------ the command

(defn status-text []
  (def e (stored-entry))
  (if (nil? e)
    (string "openai-codex: not signed in; /openai-codex signs in with a browser"
            (if-let [[n] (signin/env-key env-names)] (string ", " n " holds a token") ""))
    (let [expiry (entry-expiry e) now (signin/now)]
      (string "openai-codex: signed in"
              (if-let [m (e "email")] (string " as " m) "")
              (if-let [p (e "org_name")] (string " (" p ")") "")
              (if-let [a (e "account_id")] (string ", workspace " a) "")
              (cond (nil? expiry) ""
                    (> expiry now) (string "; the token is good for " (math/floor (/ (- expiry now) 60))
                                           " more minutes, then refreshes")
                    "; the token has expired and refreshes at the next round")))))

(defn panel [summary]
  (signin/panel "ChatGPT (Codex)" summary
                [["Sign in" "/openai-codex login" "in the browser, with a ChatGPT Plus or Pro account"]
                 ["Paste where the browser landed" "/openai-codex code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on"]
                 ["Sign out" "/openai-codex logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/openai-codex typed alone answers its panel; login, code ADDRESS, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste-code rest)
      "logout" (do (signin/cancel id) (signin/save id nil) (forget-catalogue id) (say nil)
                 "openai-codex: signed out; the token is gone from auth.json")
      "accounts" (let [answer (signin/accounts-command id (get (signin/verb-and-rest args) 1) "openai-codex")]
                   # another account may be offered another catalogue
                   (forget-catalogue id)
                   answer)
      "status" (string (status-text) "\n" (catalogue-status))
      "" (let [t (status-text)] [t (panel t)])
      (let [t (status-text)] [(verbs/no-choice-text "openai-codex" verb ["login" "code" "logout" "accounts" "status"]) (panel t)]))
    ([e] (string "openai-codex: " (signin/failure-text e)))))

# ------------------------------------------------------------- the cell

(defn spec []
  @{"name" "ChatGPT Plus/Pro (Codex Subscription)" "cell" cell-mark
    "sdk" dialect-name "base_url" (codex-base (settings :base)) "models" (model-entries bundled)
    "credential" credential "connected" connected? "prepare" prepare "listing" listing})

(defn- install-provider
  "Stand this cell's SPEC in front: a spec the device cell registered first
  stands behind it, and comes back when this one goes."
  [s]
  (def before (get provider/registered-providers id))
  (when (and before (not= cell-mark (get before "cell"))) (put s "under" before))
  (when (and before (= cell-mark (get before "cell"))) (put s "under" (get before "under")))
  (provider/register-provider id s))

(defn- remove-provider [s]
  (def now (get provider/registered-providers id))
  (cond (= now s) (put provider/registered-providers id (get s "under"))
        (and now (= s (get now "under"))) (put now "under" (get s "under"))))

(define-cell openai-codex
  :section ["openai-codex"]
  :command ["openai-codex" command "Sign in to ChatGPT Plus/Pro in the browser, or out" :session false]
  :start (fn [cfg]
           (each k ["base_url" "originator" "client_version"]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "openai-codex." k " is " (string/format "%j" v) "; a string"))))
           (put settings :base (if (util/blank? (get cfg "base_url")) default-base (cfg "base_url")))
           (put settings :originator (if (util/blank? (get cfg "originator")) "codex_cli_rs" (cfg "originator")))
           (put settings :client-version (or (get cfg "client_version") ""))
           (clear-catalogue)
           (provider/register-dialect dialect-name dialect)
           (def s (spec))
           (set spec-table s)
           (install-provider s)
           (fn []
             (signin/cancel id)
             (remove-provider s)
             (set spec-table nil)
             (put provider/dialects dialect-name nil)
             (clear-catalogue)
             (say nil))))
