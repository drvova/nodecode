# kilo -- Kilo Gateway among the organism's providers: some six hundred
# models from many vendors behind one account, on the OpenAI chat wire.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-kilo in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's kilo provider (see NOTICE).
#
#   provider kilo   the chat wire at base_url (https://api.kilo.ai/api/gateway),
#                   the bundled rows (models.json) as its models; its key is
#                   the token /kilo login kept, while its year holds, else
#                   KILO_API_KEY -- a key /connect saved answers before both,
#                   and OPENAI_API_KEY is never sent to Kilo
#   prepare         a Qwen model is asked to think the Qwen way: enable_thinking
#                   in place of reasoning_effort
#   /kilo           login, logout, status
#
# The sign-in: this machine asks Kilo for a code, the operator approves it
# on the page Kilo names, on any device, and this machine polls every five
# seconds until Kilo hands the token back. Nothing listens here. The token
# has no refresh: it is kept a year in auth.json under oauth_tokens.kilo,
# then the operator signs in again.
#
# Config, a top-level section:  "kilo": {"base_url": "https://api.kilo.ai/api/gateway"}

(def id "The provider id, and the key the sign-in is kept under." "kilo")

(def endpoints
  "Where Kilo is reached (a test points these at a stand-in)."
  @{:base "https://api.kilo.ai/api/gateway"
    :device-auth "https://api.kilo.ai/api/device-auth"
    # seconds between two polls
    :poll-seconds 5})
(def token-seconds "How long a Kilo token is kept before a new sign-in." (* 365 24 60 60))
(def env-names "Where a Kilo key is read from." ["KILO_API_KEY"])
(def expired-text "kilo: the sign-in has expired; sign in again from /kilo")

(var base "The gateway base a round dials." (endpoints :base))

(def cell-dir "This cell's folder." ((dyn :nc/cell) :dir))
(def rows "The bundled models." (signin/model-rows (util/path-join cell-dir "models.json")))
(def by-id (tabseq [r :in rows] (r "id") r))

# ------------------------------------------------------------- the key

(defn credential
  "The key a kilo round sends: the sign-in while its year holds, else
  KILO_API_KEY, else an expired sign-in's token refused with what to do."
  [name spec]
  (def e (signin/entry id))
  (def key (get (signin/env-key env-names) 1))
  (cond (and e (not (signin/expired? e))) (e "access_token")
        key key
        e (do (notice expired-text :level :warning :key id) (signin/fail expired-text))))

(defn connected? [] (truthy? (or (signin/entry id) (signin/env-key env-names))))

# ------------------------------------------------- the Qwen dialect

(def qwen-class "Bundled models in the Qwen class although their id names neither qwen nor qwq."
  ["prism-ml/ternary-bonsai-2-27b"])

(defn qwen-dialect? [model]
  (def m (string/ascii-lower (or model "")))
  (truthy? (or (string/find "qwen" m) (string/find "qwq" m) (index-of m qwen-class))))

(defn prepare
  "A round's request: a reasoning Qwen model is told enable_thinking, never
  reasoning_effort."
  [req t]
  (def model (t "model"))
  (def effort (t "effort"))
  (if (and effort (qwen-dialect? model) (get-in by-id [model "reasoning"]))
    (signin/rebody req (fn [body]
                         (put body "reasoning_effort" nil)
                         (put body "enable_thinking" (not= "off" (string/ascii-lower effort)))))
    req))

(defn spec []
  @{"sdk" "openai-completions" "base_url" base "models" rows
    "credential" credential "connected" connected? "prepare" prepare})

# ------------------------------------------------------------ sign-in

(defn- request-code []
  (def r (signin/exchange "POST" (string (endpoints :device-auth) "/codes") :json {}))
  (cond (= 429 (r :status)) (signin/fail "too many pending authorization requests; try again later")
        (not (signin/ok? r)) (signin/fail "could not start the device sign-in: " (signin/error-text r)))
  (def j (r :json))
  (def code (get j "code"))
  (def url (get j "verificationUrl"))
  (def expires (get j "expiresIn"))
  (unless (and (string? code) (string? url) (number? expires) (pos? expires))
    (signin/fail "Kilo's device authorization answer is missing a field"))
  [code url expires])

(defn- poll [code]
  (fn []
    (def r (signin/exchange "GET" (string (endpoints :device-auth) "/codes/" (signin/form-encode code))))
    (def j (r :json))
    (def state (get j "status"))
    (cond (= 202 (r :status)) :wait
          (= 403 (r :status)) (signin/fail "the sign-in was denied")
          (= 410 (r :status)) (signin/fail "the code expired; sign in again")
          (not (signin/ok? r)) (signin/fail "could not poll the device sign-in: " (signin/error-text r))
          (and (= state "approved") (string? (get j "token"))) (j "token")
          (= state "denied") (signin/fail "the sign-in was denied")
          (= state "expired") (signin/fail "the code expired; sign in again")
          :wait)))

(defn login
  "Ask Kilo for a code, answer where to approve it, and poll in the
  background. A sign-in still waiting answers again, unchanged."
  []
  (when-let [w (signin/waiting id)]
    (when (and (w :answer) (< (signin/now) (w :deadline))) (break (w :answer))))
  (def [code url expires] (request-code))
  (def shown (get (signin/query-params url) "code"))
  (def answer (string "Open " url (if shown (string " and check it shows the code " shown) "")
                      ", then approve the sign-in. This machine checks every " (endpoints :poll-seconds)
                      " seconds for " (math/ceil (/ expires 60)) " minutes and finishes once you approve."))
  (def login @{:answer answer :deadline (+ (signin/now) (math/floor expires))})
  (signin/run-login id
    (fn [l]
      (when-let [token (signin/poll-device l (poll code) (endpoints :poll-seconds) (l :deadline) :at-once true)]
        (signin/save id @{"provider" id "access_token" token "refresh_token" ""
                          "expires_at" (+ (signin/now) token-seconds)})
        (signin/signed-in id "kilo: signed in; /models lists the Kilo Gateway models under kilo/" id)))
    login)
  (signin/open-browser url)
  answer)

(defn status-text []
  (def e (signin/entry id))
  (cond (nil? e) (string "kilo: not signed in; /kilo signs in with a device code"
                         (if-let [[n] (signin/env-key env-names)] (string ", " n " holds a key") ""))
        (signin/expired? e) "kilo: the sign-in has expired; /kilo signs in again"
        (string "kilo: signed in" (if-let [d (signin/days-left e)] (string "; the token is good " d) ""))))

(defn panel [summary]
  (signin/panel "Kilo Gateway" summary
                [["Sign in" "/kilo login" "with a device code, at Kilo"]
                 ["Sign out" "/kilo logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/kilo typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (do (signin/cancel id) (signin/save id nil) (notice nil :key id)
                 "kilo: signed out; the kilo token is gone from auth.json")
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "kilo")
      "status" (status-text)
      "" (let [t (status-text)] [t (panel t)])
      (let [t (status-text)] [(verbs/no-choice-text "kilo" verb ["login" "logout" "accounts" "status"]) (panel t)]))
    ([e] (string "kilo: " (signin/failure-text e)))))

(define-cell kilo
  :section ["kilo"]
  :command ["kilo" command "Sign in to Kilo Gateway with a device code, or out"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "kilo.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (notice nil :key id))))
