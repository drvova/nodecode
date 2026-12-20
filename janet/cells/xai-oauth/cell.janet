# xai-oauth -- xAI Grok on a SuperGrok or X Premium+ subscription among the
# organism's providers: sign in with a device code, and a turn on
# xai-oauth/<model> goes to https://api.x.ai/v1/responses the way oh-my-pi
# sends it.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-xai-oauth in the Nodecode cells hub
# (github.com/nodecode-ai/cells, MIT), itself ported from oh-my-pi's
# xai-oauth provider, whose sign-in oh-my-pi adapted from
# NousResearch/hermes-agent (see NOTICE).
#
#   provider xai-oauth   the Responses wire at base_url, omp's bundled Grok
#                        rows (models.json), the Grok dialect (wire.janet's
#                        prepare); its key is the sign-in's access token,
#                        refreshed before a round when it expires within a
#                        minute, else XAI_OAUTH_TOKEN -- a key /connect
#                        saved answers before both; XAI_API_KEY is not read
#                        and OPENAI_API_KEY is never sent to xAI
#   xai_oauth_image      Grok Imagine: a prompt to a new file in media_root,
#                        on the kept sign-in only (image.janet)
#   /xai-oauth           login (a device code), logout, status
#
# The sign-in is RFC 8628 against https://auth.x.ai with the Grok CLI's
# client and scopes: the device endpoint names a code and a page, the
# operator approves it there, and this machine polls the token endpoint
# (read from xAI's OIDC discovery document, pinned to x.ai) in the
# background; userinfo then names the account's email. The token is kept
# in auth.json under oauth_tokens.xai-oauth: access_token, refresh_token,
# expires_at (epoch seconds), account_id, email.
#
# Config, a top-level section:
#   "xai-oauth": {"base_url": "https://api.x.ai/v1", "media_root": ".",
#                 "image_model": "grok-imagine-image"}

(defn- say [text &opt level] (notice text :level (or level :info) :key notice-key))

# ------------------------------------------------------- the device flow

(defn start-flow
  "Ask for a device code, and find the token endpoint the poll will ask.
  => the flow that polls for it."
  []
  (def r (signin/exchange "POST" (endpoints :device) :seconds exchange-seconds
                          :form [["client_id" client-id] ["scope" scopes]]))
  (unless (ok? r)
    (signin/fail "xai-oauth device authorization failed: " (r :status) " "
                 (let [t (or (r :text) "")] (string/slice t 0 (min 500 (length t))))))
  (def j (let [x (r :json)] (if (dictionary? x) x {})))
  (defn text [k] (let [v (j k)] (when (and (string? v) (not (util/blank? v))) v)))
  (def user-code (text "user_code"))
  (def device-code (text "device_code"))
  (def uri (text "verification_uri"))
  (unless (and user-code device-code uri)
    (signin/fail "xai-oauth device authorization response missing required fields"))
  (def interval (let [v (j "interval")] (if (number? v) v 5)))
  (def expires (let [v (j "expires_in")] (when (number? v) v)))
  @{:user-code user-code :url (or (text "verification_uri_complete") uri) :device-code device-code
    # resolved once, not at every poll
    :token-url (token-url)
    # RFC 8628's five seconds when the answer names none, never under one
    :interval (max 1 (math/floor interval))
    :deadline (when expires (+ (signin/now) expires))
    :slowed 0})

(defn poll-once
  "Ask the token endpoint once: [:complete answer], [:pending], [:slow-down]
  or [:failed why]."
  [flow]
  (def r (post-form (flow :token-url)
                    [["grant_type" "urn:ietf:params:oauth:grant-type:device_code"]
                     ["client_id" client-id] ["device_code" (flow :device-code)]]
                    true))
  (def err (let [j (r :json)] (when (dictionary? j) (j "error"))))
  (cond (and (ok? r) (nil? err)) [:complete r]
        (= err "authorization_pending") [:pending]
        (= err "slow_down") [:slow-down]
        (= err "expired_token") [:failed "xai-oauth device code expired; restart the login"]
        (= err "access_denied") [:failed "xai-oauth device authorization was denied"]
        [:failed (string "xai-oauth device token request failed: " (r :status)
                         (if-let [d (or (let [x (get (r :json) "error_description")] (when (string? x) x))
                                        (when (string? err) err))]
                           (string " " d) ""))]))

(defn- pause [flow seconds]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (< (os/clock :monotonic) until) (not (flow :cancelled)))
    (ev/sleep (min 0.2 (max 0 (- until (os/clock :monotonic)))))))

(defn poll-flow
  "Poll until the grant completes. => the entry, or nil when the sign-in was
  cancelled; a refusal, an expired code or a transport failure fails."
  [flow]
  (var result nil)
  (var done false)
  (while (not done)
    (when (flow :cancelled) (break))
    (when (and (flow :deadline) (>= (signin/now) (flow :deadline)))
      (signin/fail (if (pos? (flow :slowed))
                     "device flow timed out after one or more slow_down responses; this is often clock drift in a VM, so sync its clock and try again"
                     "device flow timed out")))
    (def [state value] (poll-once flow))
    (when (flow :cancelled) (break))
    (case state
      :complete (do (set result (with-userinfo (token-entry value))) (set done true))
      :failed (signin/fail value)
      :slow-down (do (put flow :slowed (inc (flow :slowed))) (put flow :interval (+ (flow :interval) 5)))
      nil)
    (unless done
      (def interval (or (endpoints :poll-seconds) (flow :interval)))
      (pause flow (if (flow :deadline) (max 0 (min interval (- (flow :deadline) (signin/now)))) interval))))
  result)

(defn- finish-flow [flow]
  (try
    (when-let [entry (poll-flow flow)]
      (unless (flow :cancelled)
        (signin/save id entry)
        (say (string "xAI Grok: signed in" (if-let [who (or (entry "email") (entry "account_id"))] (string " as " who) "")))))
    ([e] (unless (flow :cancelled) (say (string "xAI Grok: sign-in failed: " (signin/failure-text e)) :warning)))))

# ------------------------------------------------------------ the command

(defn login
  "Start the device flow and answer what the operator must do; the poll
  runs in the background."
  []
  (signin/cancel id)
  (def flow (start-flow))
  (signin/run-login id finish-flow flow)
  (signin/open-browser (flow :url))
  (string "xAI Grok sign-in (SuperGrok or X Premium+): open " (flow :url) "\nEnter code: " (flow :user-code)
          "\nWaiting in the background; the outcome comes as a notice."))

(defn logout []
  (signin/cancel id)
  (signin/save id nil)
  (say nil)
  "xAI Grok: signed out")

(defn status []
  (def flow (signin/waiting id))
  (def e (stored-entry))
  (cond flow (string "xAI Grok: waiting for the code " (flow :user-code) " at " (flow :url))
        e (let [left (- (or (e "expires_at") 0) (signin/now))]
            (string "xAI Grok: signed in" (if-let [who (or (e "email") (e "account_id"))] (string " as " who) "")
                    "; the token " (if (pos? left) (string "expires in " (math/ceil (/ left 60)) " min")
                                     "expired, and is refreshed at the next round")))
        "xAI Grok: not signed in; /xai-oauth starts the sign-in"))

(defn panel [summary]
  (signin/panel "xAI Grok" summary
                [["Sign in" "/xai-oauth login" "with a device code, with SuperGrok or X Premium+"]
                 ["Sign out" "/xai-oauth logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/xai-oauth typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "login" (login)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "xai-oauth")
      "status" (status)
      "" (let [t (status)] [t (panel t)])
      (let [t (status)] [(verbs/no-choice-text "xai-oauth" verb ["login" "logout" "accounts" "status"]) (panel t)]))
    ([e] (string "xai-oauth: " (signin/failure-text e)))))

# ------------------------------------------------------------- the cell

(defn spec []
  @{"name" "xAI Grok OAuth (SuperGrok or X Premium+)"
    "sdk" "openai-responses" "base_url" (string/trimr (settings :base) "/") "models" rows
    "credential" credential "connected" connected? "prepare" prepare})

(define-cell xai-oauth
  :section ["xai-oauth"]
  :command ["xai-oauth" command "Sign in to xAI Grok (SuperGrok or X Premium+) with a device code" :session false]
  :tool [image-tool image-description image-schema generate-image]
  :start (fn [cfg]
           (each k ["base_url" "media_root" "image_model"]
             (def v (get cfg k))
             (when (and (not (nil? v)) (not (string? v)))
               (error (string "xai-oauth." k " is " (string/format "%j" v) "; a string"))))
           (put settings :base (if (util/blank? (get cfg "base_url")) default-base (cfg "base_url")))
           (put settings :media-root (if (util/blank? (get cfg "media_root")) "." (cfg "media_root")))
           (put settings :image-model (if (util/blank? (get cfg "image_model")) "grok-imagine-image" (cfg "image_model")))
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (say nil))))
