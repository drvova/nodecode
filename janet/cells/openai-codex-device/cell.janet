# openai-codex-device -- a ChatGPT Plus or Pro subscription (the Codex
# subscription) signed in with a device code: for a machine with no
# browser, or one whose browser cannot reach its loopback (a server over
# SSH). Once signed in, a turn on openai-codex/<model> goes to the ChatGPT
# backend the way the Codex CLI sends it.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-openai-codex-device in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# openai-codex-device sign-in and the openai-codex provider (see NOTICE).
#
#   provider openai-codex    the Codex backend (wire.janet) at base_url's
#                            /codex/responses, omp's bundled models; its key
#                            is the sign-in's access token, refreshed before
#                            a round when it expires within a minute, else
#                            OPENAI_CODEX_OAUTH_TOKEN -- a key /connect saved
#                            answers before both, and OPENAI_API_KEY is
#                            never sent to it
#   /openai-codex-device     login, logout, status
#
# The sign-in: this machine asks OpenAI for a user code, the operator types
# it at https://auth.openai.com/codex/device on any device, and this machine
# polls (OpenAI's interval plus three seconds, up to 120 times) until OpenAI
# hands back an authorization code and the PKCE verifier it made for it,
# which buy the token as the browser sign-in's code does. Nothing listens
# here.
#
# omp keeps a device sign-in as openai-codex, not under a name of its own:
# the subscription is one however it was signed in. So does this cell, in
# auth.json under oauth_tokens.openai-codex, the entry the openai-codex cell
# keeps. This cell serves the openai-codex provider itself, so it works
# alone; while the openai-codex cell runs too, that cell's provider stands
# in front and this one's behind it, so a round is shaped once.
#
# Config, a top-level section:
#   "openai-codex-device": {"base_url": "https://chatgpt.com/backend-api",
#                           "originator": "codex_cli_rs"}

(def token-seconds-device "How long one exchange with OpenAI may take (omp's TOKEN_REQUEST_TIMEOUT_MS)." 15)

(defn- say [text &opt level] (notice text :level (or level :info) :key notice-key))

# ------------------------------------------------------- the device grant

(defn interval-seconds
  "The poll interval OpenAI's VALUE names (a number or a numeral, else 5),
  with the margin."
  [value]
  (+ (endpoints :poll-margin)
     (or (when (and (number? value) (pos? value)) value)
         (when (string? value) (let [n (scan-number value)] (when (and (number? n) (pos? n) (= n (math/floor n))) n)))
         5)))

(defn request-user-code
  "[DEVICE-AUTH-ID USER-CODE INTERVAL]: OpenAI's answer to a new device sign-in."
  []
  (def r (signin/exchange "POST" (endpoints :usercode) :json {"client_id" client-id} :seconds token-seconds-device))
  (unless (signin/ok? r) (signin/fail "device authorization initiation failed: " (r :status)))
  (def j (r :json))
  (def device (when (dictionary? j) (j "device_auth_id")))
  (def code (when (dictionary? j) (j "user_code")))
  (unless (and (string? device) (not (empty? device)) (string? code) (not (empty? code)))
    (signin/fail "the device authorization response is missing device_auth_id or user_code"))
  [device code (interval-seconds (get j "interval"))])

(defn poll
  "Ask once whether L's code was entered: [CODE VERIFIER] once it was, nil
  while it waits (OpenAI's 403 and 404)."
  [l]
  (def r (signin/exchange "POST" (endpoints :poll) :seconds token-seconds-device
                          :json {"device_auth_id" (l :device) "user_code" (l :code)}))
  (cond
    (index-of (r :status) [403 404]) nil
    (not (signin/ok? r)) (signin/fail "device token polling failed: " (r :status))
    (let [j (r :json)
          code (get j "authorization_code")
          verifier (get j "code_verifier")]
      (unless (and (string? code) (not (empty? code)) (string? verifier) (not (empty? verifier)))
        (signin/fail "the device token response is missing authorization_code or code_verifier"))
      [code verifier])))

(defn- pause
  "Wait SECONDS, or less once L is cancelled."
  [l seconds]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (< (os/clock :monotonic) until) (not (l :cancelled)))
    (ev/sleep (min 0.2 (max 0 (- until (os/clock :monotonic)))))))

(defn- sign-in [l]
  (var done false)
  (var attempt 0)
  (while (and (not done) (< attempt (endpoints :max-polls)))
    (def interval (or (endpoints :poll-seconds) (l :interval)))
    (pause l (if (zero? attempt) (min interval (endpoints :first-poll-cap)) interval))
    (++ attempt)
    (when (l :cancelled) (break))
    (when-let [[code verifier] (poll l)]
      (set done true)
      (def previous (stored-entry))
      (def entry (exchange-code code verifier (endpoints :device-redirect)
                                # a new sign-in keeps only the installation id
                                (when-let [i (get previous "installation_id")] @{"installation_id" i})))
      (unless (l :cancelled)
        (signin/save id entry)
        (say (string "openai-codex-device: signed in" (if-let [e (entry "email")] (string " as " e) "")
                     (if-let [p (entry "org_name")] (string " (" p ")") "")
                     "; /models lists the Codex models under openai-codex/")))))
  (unless (or done (l :cancelled))
    (signin/fail "the code was not entered in time; start again from /openai-codex-device")))

(defn- finish-login
  "L's sign-in run to its end, a failure said under this cell's key."
  [l]
  (try (sign-in l)
    ([e] (unless (l :cancelled) (say (string "openai-codex-device: sign-in failed: " (signin/failure-text e)) :warning)))))

(defn login
  "Ask OpenAI for a user code and answer what the operator does with it;
  the polling runs in the background."
  []
  (signin/cancel login-id)
  (def [device code interval] (request-user-code))
  (def l @{:device device :code code :interval interval})
  (signin/run-login login-id finish-login l)
  (signin/open-browser (endpoints :device-page))
  (string "On any device, open " (endpoints :device-page) " and enter the code\n\n    " code "\n\n"
          "This machine checks every " interval " seconds and finishes the sign-in once the code is entered."))

# ------------------------------------------------------------ the command

(defn status-text []
  (def e (stored-entry))
  (if (nil? e)
    (string "openai-codex-device: not signed in; /openai-codex-device signs in with a device code"
            (if-let [[n] (signin/env-key env-names)] (string ", " n " holds a token") ""))
    (let [expiry (entry-expiry e) now (signin/now)]
      (string "openai-codex-device: signed in"
              (if-let [m (e "email")] (string " as " m) "")
              (if-let [p (e "org_name")] (string " (" p ")") "")
              (if-let [a (e "account_id")] (string ", workspace " a) "")
              (cond (nil? expiry) ""
                    (> expiry now) (string "; the token is good for " (math/floor (/ (- expiry now) 60))
                                           " more minutes, then refreshes")
                    "; the token has expired and refreshes at the next round")))))

(defn panel [summary]
  (signin/panel "ChatGPT (Codex), device code" summary
                [["Sign in" "/openai-codex-device login" "with a device code, with a ChatGPT Plus or Pro account"]
                 ["Sign out" "/openai-codex-device logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/openai-codex-device typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (do (signin/cancel login-id) (signin/save id nil) (say nil)
                 "openai-codex-device: signed out; the openai-codex token is gone from auth.json")
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "openai-codex-device"
                                            :login-id login-id)
      "status" (status-text)
      "" (let [t (status-text)] [t (panel t)])
      (let [t (status-text)] [(verbs/no-choice-text "openai-codex-device" verb ["login" "logout" "accounts" "status"]) (panel t)]))
    ([e] (string "openai-codex-device: " (signin/failure-text e)))))

# ------------------------------------------------------------- the cell

(defn spec []
  @{"name" "ChatGPT Plus/Pro (Codex Subscription)" "cell" cell-mark
    "sdk" dialect-name "base_url" (codex-base (settings :base)) "models" (model-entries bundled)
    "credential" credential "connected" connected? "prepare" prepare})

(defn- install-provider
  "Serve openai-codex with SPEC, unless the openai-codex cell's spec stands
  there: then SPEC stands behind it, and comes forward when that one goes."
  [s]
  (def before (get provider/registered-providers id))
  (cond
    (and before (not= cell-mark (get before "cell")) (get before "cell"))
    (put before "under" s)
    (do (when (and before (= cell-mark (get before "cell"))) (put s "under" (get before "under")))
      (provider/register-provider id s))))

(defn- remove-provider [s]
  (def now (get provider/registered-providers id))
  (cond (= now s) (put provider/registered-providers id (get s "under"))
        (and now (= s (get now "under"))) (put now "under" (get s "under"))))

(define-cell openai-codex-device
  :section ["openai-codex-device"]
  :command ["openai-codex-device" command "Sign in to ChatGPT Plus/Pro with a device code, or out" :session false]
  :start (fn [cfg]
           (each k ["base_url" "originator"]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "openai-codex-device." k " is " (string/format "%j" v) "; a string"))))
           (put settings :base (if (util/blank? (get cfg "base_url")) default-base (cfg "base_url")))
           (put settings :originator (if (util/blank? (get cfg "originator")) "codex_cli_rs" (cfg "originator")))
           (provider/register-dialect dialect-name dialect)
           (def s (spec))
           (install-provider s)
           (fn []
             (signin/cancel login-id)
             (remove-provider s)
             (put provider/dialects dialect-name nil)
             (say nil))))
