# login.janet -- the Devin browser sign-in, and the kept session token.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): the `oauth-code' login of
# compat/rules/auth/devin.kdl as registry/engine/oauth-code.ts runs it, the
# loopback callback of registry/oauth/callback-server.ts and the PKCE of
# registry/oauth/pkce.ts.
#
# The sign-in is an authorization-code grant with PKCE and no client id: the
# operator opens https://app.devin.ai/auth/cli/continue, Devin redirects the
# browser to http://127.0.0.1:59653/callback (another port when that one is
# taken), and the code it carries is exchanged, as JSON beside the PKCE
# verifier, at https://api.devin.ai/auth/cli/token for a session token. When
# the browser runs on another machine, the address it lands on is pasted
# back with /devin code.
#
# The token is both the access and the refresh token. It is a JWT; it
# expires at its `exp' less five minutes, or a year from the sign-in when it
# names none. Devin has no refresh: an expired sign-in is set aside and a new
# one asked for. auth.json keeps it under oauth_tokens.devin:
#   {"access_token": T, "refresh_token": T, "expires_at": epoch seconds,
#    "api_endpoint": "https://api.devin.ai", "enterprise_url": "https://app.devin.ai"}

(def api-endpoint "The credential's api endpoint, a literal of the rule." "https://api.devin.ai")
(def enterprise-url "The credential's enterprise url, a literal of the rule." "https://app.devin.ai")
(def expiry-skew-seconds "Taken off the JWT's exp when it is kept." 300)
(def fallback-seconds "How long a token naming no exp is kept: a year." (* 365 24 60 60))

(defn expiry-text "SECONDS since the epoch as an ISO date and time, UTC." [seconds]
  (def d (os/date (math/floor seconds)))
  (string/format "%04d-%02d-%02d %02d:%02d:%02d UTC"
                 (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes) (d :seconds)))

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and its S256 (omp's generatePKCE)."
  []
  (def verifier (signin/base64url (sys/random-bytes 96)))
  [verifier (signin/base64url (sys/sha256 verifier))])

(defn token-expiry "When TOKEN is kept as expiring: its exp less the skew, else a year from now." [token]
  (or (signin/expiry-of token nil expiry-skew-seconds) (+ (signin/now) fallback-seconds)))

(defn authorize-url "The address the operator opens: the standard parameters, then the rule's own." [state challenge redirect]
  (signin/with-query (endpoints :authorize)
                     [["response_type" "code"] ["redirect_uri" redirect] ["code_challenge" challenge]
                      ["code_challenge_method" "S256"] ["state" state] ["prompt" "select_account"]]))

(defn token-entry "The auth.json entry of a Devin session TOKEN." [token]
  @{"access_token" token "refresh_token" token "expires_at" (token-expiry token)
    "api_endpoint" api-endpoint "enterprise_url" enterprise-url})

(defn exchange-code
  "POST CODE and the PKCE VERIFIER to Devin's token endpoint as JSON: the session token."
  [code verifier]
  (def r (signin/exchange "POST" (endpoints :token)
                          :headers {"accept" "application/json" "content-type" "application/json"}
                          :body (string "{\"code\":" (json/encode code) ",\"code_verifier\":" (json/encode verifier) "}")))
  (def text (or (r :text) ""))
  (unless (signin/ok? r)
    (signin/fail "devin token exchange failed: " (r :status) " " (util/truncate text 500)))
  (def token (get (r :json) "token"))
  (unless (and (string? token) (not (empty? token)))
    (signin/fail "devin token response missing access token: " (util/truncate text 500)))
  token)

(defn expired? "Whether ENTRY's token has passed the expiry it was kept with." [entry]
  (signin/expired? entry))

(defn callback-answer
  "[CODE STATE ERROR] a redirect TARGET (a URL or its path) carries; the code
  rides `code', or `authCode' (parseNativeCallback)."
  [target]
  (def p (signin/query-params target))
  (def v |(let [x (p $)] (unless (util/blank? x) x)))
  [(or (v "code") (v "authCode")) (v "state") (when-let [e (v "error")] (or (v "error_description") e))])

(defn- sign-in
  "The background half of a sign-in: wait for the code, exchange it, keep
  the token, and say so."
  [l]
  (def flow (l :flow))
  (def code0 (signin/await-code flow (endpoints :callback-seconds)))
  # a code may arrive as code#state; the code is what is exchanged
  (def code (string/slice code0 0 (or (string/find "#" code0) (length code0))))
  (def token (exchange-code code (l :verifier)))
  (unless (l :cancelled)
    (def e (signin/save id (token-entry token)))
    (signin/signed-in id (string "devin: signed in; the session token holds until " (expiry-text (e "expires_at"))) id)))

(defn login
  "Start a sign-in: answer what the operator must do, finish in the background."
  []
  (signin/cancel id)
  (def [verifier challenge] (pkce))
  (def state (signin/uuid))
  (def flow (signin/listen-callback "Devin" (endpoints :callback-path)
                                    :port (endpoints :callback-port) :host (endpoints :callback-host)
                                    :state state))
  (def redirect (flow :redirect-uri))
  (def url (authorize-url state challenge redirect))
  (signin/run-login id sign-in @{:flow flow :verifier verifier :state state})
  (signin/open-browser url)
  (string "Sign in to Devin in your browser: " url "\n"
          "Nodecode listens at " redirect " for Devin's answer, finishes the sign-in and says so in a notice. "
          "If the browser runs on another machine, paste the address it lands on in /devin."))

(defn paste
  "Hand the pending sign-in the code TEXT carries: the address the browser
  landed on, or the code alone (omp's pasted-code path)."
  [text]
  (def l (signin/waiting id))
  (def flow (when l (l :flow)))
  (def trimmed (string/trim (or text "")))
  (cond
    (nil? flow) "devin: no sign-in is waiting; /devin starts one"
    (empty? trimmed) "paste the address the browser landed on, or its code"
    (let [[code state err] (if (string/find "?" trimmed)
                             (callback-answer trimmed)
                             (let [mark (string/find "#" trimmed)]
                               [(string/slice trimmed 0 (or mark (length trimmed)))
                                (when mark (string/slice trimmed (inc mark))) nil]))]
      (cond
        err (do (put flow :failure (string "Devin refused the sign-in: " err))
              (string "devin: Devin refused the sign-in: " err))
        (and state (not (empty? state)) (not= state (flow :state)))
        "devin: that address is not for the sign-in in progress"
        (util/blank? code) "devin: that address carries no authorization code"
        (do (put flow :code code) "devin: code received; finishing the sign-in")))))
