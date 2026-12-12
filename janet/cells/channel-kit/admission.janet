# channel-kit/admission.janet -- pure inbound admission policy.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (admission.lisp). A policy table
# and a normalized candidate in, [ACTION REASON] out: :answer (addressed to
# us), :observe (a room we may read, not addressed to us: context, not a
# prompt) or :reject (nothing about it may be recorded). The candidate is the
# shared ingress shape every adapter normalizes into: {"text" "attachments"
# "reply" "embed_text" "source" {"platform" "chat_kind" "channel_id"
# "parent_channel_id" "thread_id" "user_id" "user_name" "workspace_id"
# "message_id" "reply_to_message_id" "is_bot" "addressed" "joined" ...}};
# chat_kind is direct_message, group, channel or thread.  Allowlists: an
# empty list restricts nothing, "*" allows everything, else membership.

(defn make-inbound-policy
  "A policy table; every key optional. :allowed-scopes :allowed-channels
  :allowed-thread-ids :allowed-users :allowed-roles :dm-policy :group-policy
  :thread-policy (:enabled/:disabled) :require-mention :free-response-channels
  :require-mention-channels :ignored-channels :mention-target :mention-test
  (fn [text target]) :allow-bots (:none :mentions :all) :self-id
  :channel-match (:exact :discord) :reasons {key wire-reason}."
  [&named allowed-scopes allowed-channels allowed-thread-ids allowed-users allowed-roles
   dm-policy group-policy thread-policy require-mention free-response-channels
   require-mention-channels ignored-channels mention-target mention-test allow-bots
   self-id channel-match reasons]
  @{:allowed-scopes (or allowed-scopes []) :allowed-channels (or allowed-channels [])
    :allowed-thread-ids (or allowed-thread-ids []) :allowed-users (or allowed-users [])
    :allowed-roles (or allowed-roles []) :dm-policy (or dm-policy :enabled)
    :group-policy (or group-policy :enabled) :thread-policy (or thread-policy :enabled)
    :require-mention (if (nil? require-mention) true require-mention)
    :free-response-channels (or free-response-channels [])
    :require-mention-channels (or require-mention-channels [])
    :ignored-channels (or ignored-channels []) :mention-target mention-target
    :mention-test mention-test :allow-bots (or allow-bots :none) :self-id self-id
    :channel-match (or channel-match :exact) :reasons (or reasons {}) :inbound-policy true})

(defn candidate-source [candidate] (or (get candidate "source") @{}))

(defn source-field
  "A string field off the candidate's source, nil for absent or empty."
  [candidate key]
  (def v (get (candidate-source candidate) key))
  (when (and (or (string? v) (buffer? v)) (not (empty? v))) (string v)))

(defn candidate-sent-at
  "When CANDIDATE's message was sent, unix seconds, or nil."
  [candidate]
  (def v (get (candidate-source candidate) "sent_at"))
  (when (int? v) v))

(defn stamp-sent-at
  "Mark CANDIDATE with the time its message was sent, unless its adapter
  did: NOW less source.late_minutes for a message read back late."
  [candidate &opt now]
  (def source (get candidate "source"))
  (when source
    (unless (int? (get source "sent_at"))
      (def late (get source "late_minutes"))
      (put source "sent_at" (- (or now (math/floor (os/time))) (if (int? late) (* 60 late) 0))))
    (candidate-sent-at candidate)))

(def- weekdays ["Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"])

(defn line-time
  "Unix seconds as a room line's bracket carries them, on this machine's
  clock: \"Tue 2026-11-10 15:39\"."
  [seconds]
  (def d (os/date seconds true))
  (string/format "%s %d-%02d-%02d %02d:%02d" (weekdays (d :week-day)) (d :year)
                 (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes)))

(defn line-clock-zone
  "This machine's offset from UTC, as the lane contract names the clock:
  \"UTC+01:00\"."
  []
  (def now (os/time))
  (def l (os/date now true))
  (def u (os/date now))
  (def east (math/round (/ (- (os/mktime l) (os/mktime u)) 60)))
  (string/format "UTC%s%02d:%02d" (if (neg? east) "-" "+") (div (math/abs east) 60) (mod (math/abs east) 60)))

(defn handle-tag
  "The ids the adapter knows about a message and when it was sent:
  \" [m<message> u<user> r<replied-to> Tue 2026-11-10 15:39]\", or \"\"."
  [candidate]
  (def parts (seq [[prefix key] :in [["m" "message_id"] ["u" "user_id"] ["r" "reply_to_message_id"]]
                   :let [v (source-field candidate key)] :when v]
               (string prefix v)))
  (when-let [sent (candidate-sent-at candidate)] (array/push parts (line-time sent)))
  (if (empty? parts) "" (string " [" (string/join parts " ") "]")))

(defn candidate-bot? [c] (truthy? (get (candidate-source c) "is_bot")))
(defn candidate-joined? [c] (= true (get (candidate-source c) "joined")))
(defn candidate-addressed? [c] (= true (get (candidate-source c) "addressed")))
(defn candidate-peer? [c] (= true (get (candidate-source c) "peer")))
(defn candidate-pressed? [c] (= true (get (candidate-source c) "pressed")))

(def- leading-addressee-peg
  (peg/compile ~(* (any (set " \t\n\r")) (? "@") (<- (between 0 39 (if-not (set ",:;-") 1))) (set ",:;-"))))

(defn leading-addressee
  "The lowercase name TEXT opens with -- an optional @, then a word up to a
  , : ; or - within forty characters -- or nil."
  [text]
  (when-let [m (peg/match leading-addressee-peg (or text ""))]
    (def name (string/trim (string/ascii-lower (m 0)) " \t"))
    (unless (empty? name) name)))

(def- leading-mention-peg
  (peg/compile ~(* (any (set " \t\n\r")) "<@" (? "!") (<- (some (range "09"))) ">")))

(defn leading-mention-id
  "The user id TEXT opens by entity-mentioning, <@id> or <@!id>, or nil."
  [text]
  (when-let [m (peg/match leading-mention-peg (or text ""))] (m 0)))

(def other-addressees
  "Platform id -> names, other than the bot's, a room may address."
  @{})

(defn set-other-addressees [platform names]
  (put other-addressees platform (map string/ascii-lower (filter string? (or names [])))))

(defn mention-involves?
  "Whether TEXT addresses the bot under POLICY's mention rule."
  [policy text]
  (def target (policy :mention-target))
  (def test (policy :mention-test))
  (truthy? (and target test (test (or text "") target))))

(defn addressed-elsewhere?
  "Whether TEXT opens by addressing someone who is not the bot."
  [policy candidate text]
  (if-let [id (leading-mention-id text)]
    (let [target (policy :mention-target)] (truthy? (and target (not= id target))))
    (let [name (leading-addressee text)]
      (truthy? (and name (index-of name (or (other-addressees (source-field candidate "platform")) [])))))))

# ------------------------------------------------------------ attachments

(defn candidate-attachments
  "The files the adapter normalized onto CANDIDATE: tables carrying a \"url\"
  to fetch or a \"fetch\" thunk, with \"media_type\" \"filename\" \"size\"
  and, for a recording, \"seconds\"."
  [candidate]
  (seq [a :in (or (get candidate "attachments") [])
        :when (and (dictionary? a) (or (a "url") (function? (a "fetch"))))]
    a))

(def document-extensions
  ["txt" "text" "md" "markdown" "rst" "org" "tex" "log" "csv" "tsv" "json" "jsonl"
   "ndjson" "yaml" "yml" "toml" "ini" "cfg" "conf" "env" "xml" "html" "htm" "css"
   "js" "mjs" "cjs" "ts" "tsx" "jsx" "py" "rb" "go" "rs" "java" "kt" "swift" "c"
   "h" "cc" "cpp" "hpp" "cs" "php" "lua" "lisp" "lsp" "asd" "el" "clj" "scm" "zig"
   "sh" "bash" "zsh" "fish" "ps1" "sql" "diff" "patch" "srt" "vtt" "janet"])

(def- text-type-peg
  (peg/compile ~(+ "text/" (* "application/" (+ "json" "x-ndjson" "ld+json" "xml" "x-yaml" "yaml" "toml"
                                                 "javascript" "x-sh" "x-shellscript" "sql" "x-python" "csv")))))

(defn image-attachment? [a]
  (def t (a "media_type"))
  (truthy? (and (string? t) (string/has-prefix? "image/" (string/ascii-lower t)))))

(defn recording-attachment? [a]
  (def t (and (string? (a "media_type")) (string/ascii-lower (a "media_type"))))
  (truthy? (and t (or (string/has-prefix? "audio/" t)
                      (and (string/has-prefix? "video/" t) (number? (a "seconds")))))))

(defn document-attachment? [a]
  (def t (a "media_type"))
  (def name (a "filename"))
  (and (not (image-attachment? a)) (not (recording-attachment? a))
       (truthy? (or (and (string? t) (peg/match text-type-peg (string/ascii-lower t)))
                    (and (string? name)
                         (when-let [dot (last (string/find-all "." name))]
                           (index-of (string/ascii-lower (string/slice name (inc dot))) document-extensions)))))))

# ------------------------------------------------------------ the gates

(def paired-users
  "Platform id -> the user ids the operator paired."
  @{})

(defn candidate-role-ids [c]
  (def roles (get (candidate-source c) "role_ids"))
  (if (indexed? roles) (filter string? roles) []))

(defn id-passes-user-gate?
  "Whether USER holding ROLE-IDS on PLATFORM passes POLICY's user gate."
  [policy user role-ids platform]
  (def users (policy :allowed-users))
  (def roles (policy :allowed-roles))
  (truthy? (or (and (empty? users) (empty? roles))
               (index-of "*" users)
               (and user (index-of user users))
               (some |(index-of $ roles) role-ids)
               (and user (index-of user (or (paired-users platform) []))))))

(defn user-allowed? [policy c]
  (id-passes-user-gate? policy (source-field c "user_id") (candidate-role-ids c) (source-field c "platform")))

(defn id-allowed? [allowed value]
  (truthy? (or (empty? allowed) (index-of "*" allowed) (and value (index-of value allowed)))))

(defn channel-listed?
  "Whether CANDIDATE matches one of CHANNELS; an empty list matches none."
  [policy candidate channels]
  (def channel (source-field candidate "channel_id"))
  (def parent (source-field candidate "parent_channel_id"))
  (def thread (source-field candidate "thread_id"))
  (truthy? (or (index-of "*" channels)
               (some |(or (= $ channel)
                          (and (= :discord (policy :channel-match)) (or (= $ parent) (= $ thread))))
                     channels))))

(defn room-speaks-freely?
  "Whether CANDIDATE's room reaches the bot without a mention."
  [policy candidate]
  (truthy? (or (not (and (dictionary? policy) (policy :inbound-policy)))
               (= "direct_message" (source-field candidate "chat_kind"))
               (candidate-joined? candidate)
               (channel-listed? policy candidate (policy :free-response-channels))
               (not (or (channel-listed? policy candidate (policy :require-mention-channels))
                        (policy :require-mention))))))

(defn inbound-reason
  "The wire reason POLICY gives KEY: its own spelling, else the key's name
  underscored."
  [policy key]
  (or (get (policy :reasons) key) (string/replace-all "-" "_" (string key))))

(defn decide-inbound
  "[ACTION REASON] for one normalized CANDIDATE under POLICY: :answer with
  nil, :observe or :reject with the wire reason."
  [policy candidate]
  (def chat-kind (source-field candidate "chat_kind"))
  (def self (policy :self-id))
  (def channels (policy :allowed-channels))
  (def text (let [t (get candidate "text")] (if (string? t) t "")))
  (prompt :decided
    (defn decide [action key] (return :decided [action (inbound-reason policy key)]))
    (defn reject [key] (decide :reject key))
    (defn observe [key] (decide :observe key))
    (when (and self (= self (source-field candidate "user_id"))) (reject :self-author))
    (when (and (candidate-bot? candidate) (= :none (policy :allow-bots)) (not (candidate-peer? candidate)))
      (reject :bot-author))
    (unless (id-allowed? (policy :allowed-scopes) (source-field candidate "workspace_id"))
      (reject :scope-not-allowed))
    (unless (or (empty? channels) (channel-listed? policy candidate channels))
      (reject :channel-not-allowed))
    (unless (or (user-allowed? policy candidate) (candidate-peer? candidate))
      (reject :user-not-allowed))
    (when (and (= chat-kind "thread") (= :disabled (policy :thread-policy)))
      (reject :thread-not-supported))
    (unless (id-allowed? (policy :allowed-thread-ids) (source-field candidate "thread_id"))
      (reject :thread-not-allowed))
    (when (and (= chat-kind "direct_message") (= :disabled (policy :dm-policy))) (reject :dm-disabled))
    (when (and (= chat-kind "group") (= :disabled (policy :group-policy))) (reject :group-disabled))
    (when (channel-listed? policy candidate (policy :ignored-channels)) (reject :channel-ignored))
    (when (and (candidate-bot? candidate) (= :mentions (policy :allow-bots))
               (not (candidate-peer? candidate)) (not (mention-involves? policy text)))
      (reject :bot-not-mentioned))
    (when (candidate-peer? candidate)
      (if (or (mention-involves? policy text) (candidate-addressed? candidate))
        (return :decided [:answer nil])
        (observe :peer-not-mentioned)))
    (when (and (not (room-speaks-freely? policy candidate)) (not (candidate-addressed? candidate)))
      (unless (policy :mention-target) (reject :mention-required-without-user))
      (unless (mention-involves? policy text) (observe :mention-required)))
    (when (and (not (candidate-addressed? candidate))
               (not= chat-kind "direct_message")
               (not (mention-involves? policy text))
               (addressed-elsewhere? policy candidate text))
      (observe :addressed-elsewhere))
    [:answer nil]))

# ------------------------------------------------- code, where a mention is text

(defn code-pieces
  "TEXT cut into [code? piece] in order, code as markdown reads it: a run of
  N backticks opens a span, the next run of exactly N closes it; a run
  nothing closes is text; a backslash makes the next character text."
  [text]
  (def n (length text))
  (def pieces @[])
  (var start 0)
  (var i 0)
  (defn run-end [j] (var k j) (while (and (< k n) (= 96 (text k))) (++ k)) k)
  (defn closing-run [from len]
    (var j (string/find "`" text from))
    (var found nil)
    (while (and j (nil? found))
      (def k (run-end j))
      (if (= (- k j) len) (set found j) (set j (string/find "`" text k))))
    found)
  (while (< i n)
    (case (text i)
      92 (+= i 2)
      96 (let [end (run-end i)
               close (closing-run end (- end i))]
           (if (nil? close)
             (set i end)
             (let [after (+ close (- end i))]
               (when (< start i) (array/push pieces [false (string/slice text start i)]))
               (array/push pieces [true (string/slice text i after)])
               (set start after)
               (set i after))))
      (++ i)))
  (when (< start n) (array/push pieces [false (string/slice text start)]))
  pieces)

(defn text-outside-code [text]
  (string/join (map (fn [[code piece]] (if code " " piece)) (code-pieces text))))

(defn discord-mention?
  "<@id>, <@!id> or a role pill <@&role> outside code."
  [text user-id &opt role-ids]
  (and (string? user-id) (not (util/blank? user-id))
       (let [t (text-outside-code text)]
         (truthy? (or (string/find (string "<@" user-id ">") t)
                      (string/find (string "<@!" user-id ">") t)
                      (some |(and (string? $) (not (empty? $)) (string/find (string "<@&" $ ">") t)) (or role-ids [])))))))

(defn telegram-mention?
  "Telegram mentions are case-insensitive @handle substrings."
  [text username]
  (def handle (if (string/has-prefix? "@" username) username (string "@" username)))
  (truthy? (string/find (string/ascii-lower handle) (string/ascii-lower (or text "")))))
