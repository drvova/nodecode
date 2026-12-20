# cell.janet -- the cell: Cursor's agent service as a provider with a wire
# of its own.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), its cell.lisp, itself ported from oh-my-pi's cursor provider (see
# NOTICE).
#
# No dialect of the core speaks Cursor's agent protocol, so the cell
# registers one, cursor-agent, whose :send is a whole Cursor run
# (wire.janet), and a provider, cursor, that rides it:
#
#   provider cursor   base_url (https://api2.cursor.sh) and omp's bundled
#                     rows (models.json) as its models
#   credential        a key /connect saved answers first (the core's order);
#                     then the kept sign-in's token, refreshed first when it
#                     is due, else CURSOR_ACCESS_TOKEN or CURSOR_API_KEY; no
#                     other provider's key is lent to Cursor
#   listing           /models asks the account's own roster
#                     (GetUsableModels), which the bundled rows only seed;
#                     asked with a key, it is also /connect's check of it
#   /cursor           login, logout, status
#
# Config, a top-level section:  "cursor": {"base_url": "https://api2.cursor.sh"}
# A vetoed section ("enabled": false) installs nothing.

(var base "The base the provider dials." (endpoints :base))

# ------------------------------------------------------------- the credential

(defn credential
  "The key a cursor round sends: the kept sign-in's token, refreshed first
  when it is due, else a token from the environment, else nil (the core
  sends \"public\")."
  [name spec]
  (if-let [entry (stored-entry)]
    (let [[ok v] (try [true (fresh-entry entry)] ([e] [false e]))]
      (unless ok
        (def refusal (signin/failure-text v))
        # stands until a sign-in succeeds: the operator keeps seeing why rounds cannot go
        (organism/notice (string id ": the sign-in could not be refreshed (" refusal "); /" id " signs in again")
                         :level :warning :key id)
        (signin/fail refusal "; /" id " signs in again"))
      (v "access_token"))
    (env-token)))

(defn connected? "Whether a sign-in or a token is there to send." []
  (truthy? (or (stored-entry) (env-token))))

# --------------------------------------------------------------- the listing

(defn- word-char? [c] (and c (or (<= 48 c 57) (<= 65 c 90) (<= 97 c 122) (= c 95))))

(defn- one-million? "Whether NAME says 1M as a word." [name]
  (def s (string/ascii-lower name))
  (var found false)
  (var i (string/find "1m" s))
  (while (and i (not found))
    (when (and (not (word-char? (get s (dec i)))) (not (word-char? (get s (+ i 2)))))
      (set found true))
    (set i (string/find "1m" s (inc i))))
  found)

(defn listing-rows
  "The /models rows of the roster MODELS (normalizeCursorModels, the
  GetUsableModels half): each id once, its bundled window when it has one,
  1M when its name says so; each model's max-mode marker kept for its rounds."
  [models]
  (def rows @{})
  (each m models
    (def mid (m :id))
    (var window (get-in models-by-id [mid "context"]))
    (put discovered mid (m :max-mode))
    (when (some one-million? [mid ;(m :names)])
      (set window (max (or window 0) 1000000)))
    (put rows mid @{"id" mid "display" (string/trim (m :name)) "context_window" (or window 200000)}))
  (map rows (sort (keys rows))))

(defn refusal-reason
  "The core's reason for a refused listing: `HTTP STATUS CODE', CODE the
  Connect error code the body names when it names one."
  [status body]
  (def d (try (json/decode (or body "")) ([_] nil)))
  (def code (when (dictionary? d) (or (d "code") (get-in d ["error" "code"]))))
  (string "HTTP " status (if (string? code) (string " " code) "")))

(defn listing
  "Cursor lists the account's roster over its own RPC, a protobuf body, not
  a GET of /models. Asked with KEY it is also /connect's check of that key,
  so KEY is what is asked with. => [ROWS ERROR]"
  [name spec key]
  (def url (string (string/trimr (or (get spec "base_url") base) "/") usable-models-path))
  (if (or (util/blank? key) (= key "public"))
    [nil (string "not signed in: /" id " signs in")]
    (let [[ok r] (try [true (http/request {:method "POST" :url url
                                           :headers (merge (client-headers key)
                                                           {"connect-protocol-version" "1" "x-request-id" (uuid)})
                                           :body "" :timeout 5})]
                   ([e] [false e]))]
      (cond
        (not ok) [nil (util/truncate (string url " could not be reached: " (if (dictionary? r) (string/format "%j" r) r)) 120)]
        (<= 200 (r :status) 299)
        (let [bytes (string (or (r :body) ""))]
          [(listing-rows (usable-models (or (pb/unary-body bytes) bytes))) nil])
        [nil (refusal-reason (r :status) (r :body))]))))

(defn spec []
  @{"sdk" dialect "base_url" base "name" "Cursor (Claude, GPT, etc.)" "models" rows
    "credential" credential "connected" connected? "listing" listing})

# -------------------------------------------------------------------- /cursor

(defn status-text "Whether a sign-in is kept, in a line." []
  (def e (stored-entry))
  (def flow (signin/waiting id))
  (cond e (string id ": signed in" (if (e "email") (string " as " (e "email")) "")
                  (if flow "; a sign-in is in progress" ""))
        flow (string id ": a sign-in is in progress")
        (env-token) (string id ": not signed in; a token from the environment is used")
        (string id ": not signed in; /" id " signs in with Cursor")))

(defn logout "Forget the kept sign-in." []
  (signin/cancel id)
  (save-entry nil)
  (organism/notice nil :key id)
  (string id ": signed out"))

(defn panel
  "The dialog bare /cursor answers: SUMMARY, the sign-in as it stands, over
  a row for each thing to do about it."
  [summary]
  (signin/panel "Cursor" summary
                [["Sign in" "/cursor login" "in the browser, with a Cursor account"]
                 ["Sign out" "/cursor logout" "forget the kept sign-in, or end one in progress"]]))

(defn command
  "/cursor typed alone answers its panel; login, logout, status."
  [args session-id]
  (def [verb] (signin/verb-and-rest args))
  (try
    (case verb
      "" (let [t (status-text)] [t (panel t)])
      "login" (login)
      "logout" (logout)
      "accounts" (signin/accounts-command id (get (signin/verb-and-rest args) 1) "cursor")
      "status" (status-text)
      [(verbs/no-choice-text "cursor" verb ["login" "logout" "accounts" "status"]) (panel (status-text))])
    ([e] (string id ": " (signin/failure-text e)))))

(define-cell cursor
  :section ["cursor"]
  :command ["cursor" command "Sign in to Cursor, or out" :session false]
  :start (fn [cfg]
           (def b (get cfg "base_url"))
           (when (and (not (nil? b)) (not (string? b)))
             (error (string "cursor.base_url is " (string/format "%j" b) "; an address")))
           (set base (string/trimr (or b (endpoints :base)) "/"))
           (provider/register-dialect dialect {:request cursor-request :folder cursor-folder :send send-round})
           (provider/register-provider id (spec))
           (fn []
             (signin/cancel id)
             (put provider/registered-providers id nil)
             (put provider/dialects dialect nil)
             (forget-conversations)
             (table/clear discovered)
             (table/clear round-models)
             (organism/notice nil :key id))))
