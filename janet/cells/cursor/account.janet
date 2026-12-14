# account.janet -- the Cursor browser sign-in, its refresh, and the kept token.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), its signin.lisp, itself ported from oh-my-pi (see NOTICE):
# ai/src/registry/oauth/cursor.ts, its PKCE helper registry/oauth/pkce.ts,
# and the `custom' login and refresh of the cursor auth rules.
#
# The sign-in is Cursor's own deep-control poll, as the Cursor agent CLI
# runs it: the client mints a PKCE verifier and a UUID, the operator opens
# cursor.com/loginDeepControl with the challenge and the UUID and signs in
# there, and the client polls api2.cursor.sh/auth/poll with the UUID and the
# verifier until Cursor hands back an access token and a refresh token (404
# means not yet). The access token is a JWT: its exp, less omp's five-minute
# skew, is when it expires, an hour from now when it carries none. A refresh
# posts the refresh token to the IDE's OAuth client; Cursor answers an
# access token only (the refresh token is kept), or 200 with shouldLogout
# when it ended the session. The account's email comes from its cursor.com
# profile, read with the token as the web session cookie; a failure leaves
# it unknown.
#
# auth.json keeps the sign-in under oauth_tokens.cursor:
#   {"access_token": T, "refresh_token": R, "expires_at": epoch seconds, "email": E?}

(def client-id "The OAuth client the Cursor IDE renews its login session with."
  "KbZUR41cY7W6zRSdpSUJ7I7mLYBKOCmB")
(def poll-backoff 1.2)
(def expiry-skew-seconds "Taken off the token's own exp when it is kept: omp's skew." 300)
(def refresh-skew-seconds "A kept token this close to its expiry is refreshed before it is sent." 60)

# ------------------------------------------------------ the token's own claims

(defn token-claims "The payload of the JWT TOKEN, or nil when it is not one." [token]
  (when (and (string? token) (= 3 (length (string/split "." token))))
    (signin/jwt-claims token)))

(defn token-expiry
  "When TOKEN is kept as expiring (getTokenExpiry): its exp less the skew,
  else an hour from now."
  [token]
  (def exp (get (token-claims token) "exp"))
  (if (number? exp)
    (- (math/round exp) expiry-skew-seconds)
    (+ (signin/now) 3600)))

(defn token-user-id
  "The Cursor user id TOKEN names (extractCursorAccessTokenUserId): its sub,
  after the `provider|' prefix when it carries one."
  [token]
  (def sub (get (token-claims token) "sub"))
  (when (string? sub)
    (def parts (string/split "|" sub))
    (def uid (string/trim (if (> (length parts) 1) (parts 1) sub)))
    (unless (empty? uid) uid)))

(defn account-email
  "The email of the account TOKEN signs in, read from its cursor.com
  profile with TOKEN as the web session; nil when the profile names another
  user or cannot be read."
  [token]
  (try
    (when-let [user (token-user-id token)]
      (def r (signin/exchange "GET" (endpoints :profile)
                              :headers {"accept" "application/json"
                                        "cookie" (string "WorkosCursorSessionToken="
                                                         (signin/form-encode (string user "::" token)))}
                              :seconds 3))
      (def profile (when (signin/ok? r) (r :json)))
      (when (and (dictionary? profile) (= user (profile "sub")))
        (def email (string/trim (or (profile "email") "")))
        (unless (empty? email) email)))
    ([_] nil)))

# ------------------------------------------------------------ PKCE and the poll

(defn pkce
  "[VERIFIER CHALLENGE]: 96 random bytes as base64url, and that text's
  SHA-256 as base64url (generatePKCE)."
  []
  (def verifier (base64url (sys/random-bytes 96)))
  [verifier (base64url (sys/sha256 verifier))])

(defn login-url "The page the operator signs in on." [challenge uuid]
  (signin/with-query (endpoints :login)
                     [["challenge" challenge] ["uuid" uuid] ["mode" "login"] ["redirectTarget" "cli"]]))

(defn- wait-seconds
  "Sleep SECONDS, looking at LOGIN's :cancelled every twentieth of a
  second. => false when it was cancelled."
  [login seconds]
  (def until (+ (os/clock :monotonic) seconds))
  (while (and (not (login :cancelled)) (< (os/clock :monotonic) until))
    (ev/sleep (min 0.05 (max 0 (- until (os/clock :monotonic))))))
  (not (login :cancelled)))

(defn poll-tokens
  "Poll until Cursor hands over the sign-in's tokens (pollCursorAuth):
  [ACCESS REFRESH], or nil when LOGIN was cancelled. A 404 is not yet, and
  backs off; anything else that is no answer counts against three in a row."
  [login uuid verifier]
  (var delay (endpoints :poll-base-delay))
  (var errors 0)
  (var result nil)
  (var attempts 0)
  (while (and (nil? result) (< attempts (endpoints :poll-max-attempts)))
    (++ attempts)
    (unless (wait-seconds login delay) (break))
    (def r (try (signin/exchange "GET" (string (endpoints :poll) "?uuid=" uuid "&verifier=" verifier))
             ([_] nil)))
    (cond
      (and r (= 404 (r :status)))
      (do (set errors 0) (set delay (min (* delay poll-backoff) (endpoints :poll-max-delay))))
      (and r (signin/ok? r) (dictionary? (r :json)))
      (set result [(get-in r [:json "accessToken"]) (get-in r [:json "refreshToken"])])
      (>= (++ errors) 3)
      (signin/fail "Too many consecutive errors during Cursor auth polling")))
  (cond result result
        (login :cancelled) nil
        (signin/fail "Cursor authentication polling timeout")))

# ----------------------------------------------------------------- auth.json

(defn stored-entry "The kept sign-in, or nil." [] (signin/entry id))

(defn save-entry "Keep ENTRY as the sign-in (nil takes it out). => ENTRY." [entry] (signin/save id entry))

(defn token-entry "The auth.json entry of a sign-in." [access refresh &opt email]
  (def e @{"access_token" access "refresh_token" refresh "expires_at" (token-expiry access)})
  (when email (put e "email" email))
  e)

(defn refreshed-entry
  "ENTRY with a fresh access token from Cursor (refreshCursorToken); the
  refresh token is kept unless Cursor rotated it, and the email too, read
  now when the entry keeps none."
  [entry]
  (def refresh (entry "refresh_token"))
  (when (util/blank? refresh)
    (signin/fail id ": the sign-in keeps no refresh token; /" id " signs in again"))
  (def r (signin/exchange "POST" (endpoints :refresh)
                          :json {"grant_type" "refresh_token" "client_id" client-id "refresh_token" refresh}
                          :seconds 30))
  (unless (signin/ok? r)
    (signin/fail "Cursor token refresh failed: " (if (util/blank? (r :text)) (r :status) (r :text))))
  (def data (r :json))
  # a session Cursor will not renew answers 200, no token, shouldLogout
  (when (and (dictionary? data) (= true (data "shouldLogout")))
    (signin/fail "invalid_grant: Cursor ended this session; /" id " signs in again"))
  (def access (when (dictionary? data) (data "access_token")))
  (when (util/blank? access) (signin/fail "Cursor token refresh returned no access token"))
  (token-entry access
               (let [rt (data "refresh_token")] (if (util/blank? rt) refresh rt))
               (or (entry "email") (account-email access))))

(defn due? "Whether ENTRY's token expires within refresh-skew-seconds." [entry]
  (def at (get entry "expires_at"))
  (and (number? at) (< (- at (signin/now)) refresh-skew-seconds)))

(def- store-lock @{:lock nil})
(defn- the-lock []
  (unless (store-lock :lock) (put store-lock :lock (ev/lock)))
  (store-lock :lock))

(defn fresh-entry
  "ENTRY, refreshed and written back to auth.json first when it is due."
  [entry]
  (if (not (due? entry))
    entry
    (let [l (the-lock)]
      (ev/acquire-lock l)
      (defer (ev/release-lock l)
        # another round may have refreshed it while this one waited
        (def current (or (stored-entry) entry))
        (if (due? current)
          (save-entry (refreshed-entry current))
          current)))))

# ---------------------------------------------------------------- the sign-in

(defn login
  "Start a sign-in: answer what the operator must do, finish in the background."
  []
  (def [verifier challenge] (pkce))
  (def uid (uuid))
  (signin/run-login id
    (fn [l]
      (try
        (when-let [tokens (poll-tokens l uid verifier)]
          (def [access refresh] tokens)
          (unless (and (string? access) (string? refresh) (not (empty? access)) (not (empty? refresh)))
            (signin/fail "Cursor answered the poll without both tokens"))
          (def email (account-email access))
          (unless (l :cancelled)
            (save-entry (token-entry access refresh email))
            # a failure said before stands no longer; the success is said once
            (organism/notice nil :key id)
            (organism/notice (string id ": signed in" (if email (string " as " email) "")))))
        ([e]
          (unless (l :cancelled)
            (organism/notice (string id ": sign-in failed: " (signin/failure-text e)) :level :warning :key id))))))
  (signin/open-browser (login-url challenge uid))
  (string "Open this address in a browser and sign in to Cursor: " (login-url challenge uid)
          "\nNodecode waits for Cursor to confirm it, keeps the token and says so in a notice."))
