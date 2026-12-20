# devin -- Devin among the organism's providers: Codeium's Cascade backend,
# the models a Devin account is entitled to (SWE-1.6 and SWE-1.7, Claude,
# GPT, Gemini, GLM and the rest of the account's roster).
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi's devin provider (see NOTICE).
#
#   provider devin   the devin-agent dialect (wire.janet) at base_url
#                    (https://server.codeium.com): Connect over HTTP/1.1 with
#                    protobuf, which no core dialect speaks, so the cell
#                    registers one whose :send makes the exchanges itself.
#                    Its models are the account's roster once GetCliModelConfigs
#                    answered, omp's two seeds (models.json) before
#   credential       a key /connect saved answers first (core); then the kept
#                    sign-in while it has not expired; then DEVIN_API_KEY; an
#                    expired sign-in is refused with what to do. No other
#                    vendor's key is ever lent to Devin
#   listing          /models asks GetCliModelConfigs, Cascade having no /models
#   /devin           login, code ADDRESS, logout, status; alone, its panel
#
# The files, loaded in order: cascade.janet (the Cascade messages, over pb/),
# roster.janet (identity, seeds, roster normalization), wire.janet (the
# exchanges and the dialect), login.janet (the browser sign-in), this one.
#
# Config, a top-level section:  "devin": {"base_url": "https://server.codeium.com"}

(var base "The Cascade base a round dials." (endpoints :base))

# ------------------------------------------------------------- the key

(defn credential
  "The key a devin round sends: the sign-in while it holds, else
  DEVIN_API_KEY, else an expired sign-in refused with what to do; nil when
  there is nothing to send."
  [name spec]
  (def e (signin/entry id))
  (def key (get (signin/env-key env-names) 1))
  (cond (and e (not (expired? e))) (e "access_token")
        key key
        e (let [text (string "devin: the sign-in expired at " (expiry-text (e "expires_at")) "; /devin signs in again")]
            (notice text :level :warning :key id)
            (signin/fail "the Devin sign-in expired; /devin signs in again"))))

(defn connected? [] (truthy? (or (signin/entry id) (signin/env-key env-names))))

# ------------------------------------------------------------ the listing

(defn listing-rows [specs]
  (seq [s :in specs] @{"id" (s :id) "display" (s :name) "context_window" (s :context)}))

(defn listing
  "Devin's listing is GetCliModelConfigs. Asked with the key a round would
  send, it lists the account's roster and keeps it; asked with another (a
  /connect key check), Devin is asked with that key alone and nothing is kept."
  [name spec key]
  (def b (string/trimr (or (spec "base_url") base) "/"))
  (def own (try (provider/credential name spec) ([_] nil)))
  (def [specs reason]
    (cond (or (util/blank? key) (= key "public")) [nil "not signed in: /devin signs in, or set DEVIN_API_KEY"]
          (= key own) (discover key b)
          (fetch-models key b)))
  (if specs [(listing-rows specs) nil] [nil reason]))

(defn spec []
  @{"sdk" dialect "base_url" base "models" (model-rows)
    "credential" credential "connected" connected? "listing" listing})

(defn- register [] (provider/register-provider id (spec)))

# ---------------------------------------------------------------- /devin

(defn status-text []
  (def e (signin/entry id))
  (def flow (signin/waiting id))
  (cond
    (and e (expired? e)) (string "devin: the sign-in expired at " (expiry-text (e "expires_at")) "; /devin signs in again")
    e (string "devin: signed in" (if (number? (e "expires_at")) (string " until " (expiry-text (e "expires_at"))) "")
              (if flow "; a sign-in is in progress" ""))
    flow "devin: a sign-in is in progress"
    (signin/env-key env-names) "devin: DEVIN_API_KEY is set; /devin signs in with the browser instead"
    "devin: not signed in; /devin signs in with the browser"))

(defn panel [summary]
  (signin/panel "Devin" summary
                [["Sign in" "/devin login" "in the browser, with a Devin account"]
                 ["Paste where the browser landed" "/devin code" "when the browser cannot reach this machine"
                  :ask "Address" "the address the browser landed on, or its code"]
                 ["Sign out" "/devin logout" "forget the kept sign-in, or end one in progress"]]))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (notice nil :key id)
  "devin: signed out")

(defn command
  "/devin typed alone answers its panel; login, code ADDRESS, logout, status."
  [args session-id]
  (def [verb rest] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "login" (let [a (login)] [a (panel (status-text))])
      "code" (paste rest)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "devin")
      "status" (status-text)
      [(verbs/no-choice-text "devin" verb ["login" "code" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string "devin: " (signin/failure-text e)))))

# ------------------------------------------------------------------ cell

(define-cell devin
  :section ["devin"]
  :command ["devin" command "Sign in to Devin, or out"]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "devin.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (forget-roster)
           (provider/register-dialect dialect {:request request-of :folder folder :send send-round})
           (register)
           # a discovered roster replaces the seeds in what the provider lists
           (put roster :on-change register)
           (fn []
             (signin/cancel id)
             (put roster :on-change nil)
             (forget-roster)
             (put provider/registered-providers id nil)
             (put provider/dialects dialect nil)
             (notice nil :key id))))
