# transcripts.janet -- foreign conversations as exchanges with their own clock.
#
# SPDX-License-Identifier: MIT
#
# Two shapes hold every transcript the ecosystem writes:
#
#   a JSONL transcript   one line per message -- a role, a content, a
#                        timestamp -- or one line per session carrying its
#                        messages (Claude Code, Codex, pi, a Hermes export)
#   a sqlite store       a session table and a message table, joined by a
#                        session column (Hermes, OpenCode, Crush)
#
# The reader matches COLUMNS and MEMBERS by name, never a schema by world.
# Each record's messages fold into exchanges: one user side (the user's
# lines up to the answer, joined) and one assistant side (every assistant
# text before the next user line), stamped with the answer's time.  Tool
# rounds are dropped; a prompt with no answer is dropped and counted.

(import ../util)
(import ../json)
(import ./text)
(import ./shape)
(import ./sqlite)

# --- time ---------------------------------------------------------------------

(defn seconds-from-any
  "VALUE as seconds since 1970: a number (milliseconds when large enough to
  be one), or an ISO-8601 string. Nil for anything else."
  [v]
  (cond (and (number? v) (> v 1e11)) (/ v 1000)
        (number? v) v
        (and (string? v) (>= (length v) 19) (= (v 10) 84)) (text/iso-seconds v)))

(defn iso-from-any [v] (when-let [s (seconds-from-any v)] (text/iso-time s)))

# --- messages -------------------------------------------------------------------

(defn message-text
  "CONTENT as the text the operator saw: a string as it is; an array of
  parts joined over their text members; nothing for the rest."
  [content]
  (defn parts-text [parts]
    (def texts (shape/texts-of parts "text" "content" "input_text"))
    (unless (empty? texts) (string/join texts "\n")))
  (cond
    (string? content)
    (let [t (text/trimmed content)]
      (cond (empty? t) nil
            (and (= (t 0) 91) (string/find "\"type\"" t))
            (let [parts (try (json/decode t) ([_] nil))]
              (if (indexed? parts) (parts-text parts) t))
            t))
    (indexed? content) (parts-text content)
    (dictionary? content)
    (let [index (shape/object-index content)]
      (or (shape/text-of index "text")
          (let [parts (shape/member index "content" "parts")]
            (cond (string? parts) parts
                  (indexed? parts) (parts-text parts)))))))

(defn- note? [s]
  (and (string/has-prefix? "[Note:" s)
       (string/has-suffix? "]" (string/trimr s " \n"))))

(defn record-from-messages
  "ROWS, [{:role :text :at}], folded into one record: {:id :world :source
  :title :model :cwd :started-at :exchanges :dropped :messages}."
  [id world source rows &named title model cwd started]
  (def exchanges @[])
  (var dropped 0)
  (def user-lines @[])
  (var user-at nil)
  (def answer-lines @[])
  (var answer-at nil)
  (defn flush []
    (cond (and (not (empty? user-lines)) (not (empty? answer-lines)))
          (array/push exchanges
                      @{:input (string/join user-lines "\n\n")
                        :answer (string/join answer-lines "\n\n")
                        :at (when answer-at (text/iso-time answer-at))
                        :elapsed-ms (when (and user-at answer-at)
                                      (max 0 (math/round (* 1000 (- answer-at user-at)))))})
          (or (not (empty? user-lines)) (not (empty? answer-lines))) (++ dropped))
    (array/clear user-lines) (set user-at nil) (array/clear answer-lines) (set answer-at nil))
  (each m rows
    (def t (m :text))
    (when (and (string? t) (not (empty? t)))
      (case (m :role)
        "user" (unless (note? t)
                 (unless (empty? answer-lines) (flush))
                 (array/push user-lines t)
                 (unless user-at (set user-at (m :at))))
        "assistant" (if (empty? user-lines)
                      (++ dropped)
                      (do (array/push answer-lines t)
                        (when (m :at) (set answer-at (m :at))))))))
  (flush)
  @{:id id :world world :source source :title title :model model :cwd cwd
    :started-at (or started (when-let [at (get (first rows) :at)] (text/iso-time at)))
    :exchanges exchanges :dropped dropped :messages (length rows)})

# --- the JSONL transcript ---------------------------------------------------

(defn line-message
  "The {:role :text :at} one transcript line carries, :role nil when it names none."
  [object]
  (def index (shape/object-index object))
  (def at (seconds-from-any (or (shape/member index "timestamp" "at" "time") (shape/member index "createdAt"))))
  (def nest (do (var n nil)
              (each name ["message" "payload" "msg" "data"]
                (def v (shape/member index name))
                (when (dictionary? v) (set n (shape/object-index v)) (break)))
              n))
  (defn role-of [ix] (or (shape/text-of ix "role")
                         (let [t (shape/text-of ix "type")] (when (index-of t ["user" "assistant"]) t))))
  (defn content-of [ix] (shape/member ix "content" "text" "parts" "message"))
  {:role (or (role-of index) (and nest (role-of nest)))
   :text (message-text (or (and nest (content-of nest)) (content-of index)))
   :at (or at (and nest (seconds-from-any (shape/member nest "timestamp" "at" "time"))))})

(defn jsonl-records
  "The sessions of the JSONL at PATH: one per line when each line carries
  its own messages, else the whole file as one session named by the file.
  A subagent's sidechain line is never the conversation's."
  [path world source]
  (def objects @[])
  (with [f (file/open path :rb)]
    (var n 0)
    (while (< n 20000)
      (def line (file/read f :line))
      (unless line (break))
      (util/breathe)
      (++ n)
      (def t (string/trim line " \t\r\n"))
      (when (string/has-prefix? "{" t)
        (def o (try (json/decode t) ([_] nil)))
        (when (and (dictionary? o) (not= true (o "isSidechain")))
          (array/push objects o)))))
  (cond
    (empty? objects) @[]
    (indexed? (shape/member (shape/object-index (first objects)) "messages"))
    (seq [o :in objects
          :let [index (shape/object-index o)
                id (or (shape/text-of index "id" "sessionId") (text/short-digest source 10))
                rows (seq [r :in (or (shape/member index "messages") []) :when (dictionary? r)] (line-message r))]]
      (record-from-messages id world source rows
                            :title (shape/text-of index "title") :model (shape/text-of index "model")
                            :cwd (shape/text-of index "cwd")
                            :started (iso-from-any (or (shape/member index "startedAt") (shape/member index "createdAt")))))
    (let [rows (map line-message objects)
          head (shape/object-index (first objects))
          base (util/basename path)
          id (or (shape/text-of head "sessionId" "id")
                 (string/slice base 0 (or (last (string/find-all "." base)) (length base))))
          first-user (find |(= "user" ($ :role)) rows)]
      @[(record-from-messages id world source rows
                              :cwd (some |(shape/text-of (shape/object-index $) "cwd") objects)
                              :title (when first-user (text/one-line-of (first-user :text) 70)))])))

# --- the sqlite store --------------------------------------------------------

(defn column-like
  "The first of COLUMNS whose normalized name is one of WANTED."
  [columns & wanted]
  (var found nil)
  (each w wanted
    (when-let [c (find |(= (shape/normalize-key w) (shape/normalize-key $)) columns)]
      (set found c) (break)))
  found)

(defn column-containing [columns word]
  (find |(string/find word (shape/normalize-key $)) columns))

(defn db-records
  "Every session of the sqlite store at PATH as a record, newest first."
  [path world source]
  (def names (sqlite/tables path))
  (def session-table (column-like names "sessions" "session"))
  (def message-table (column-like names "messages" "message"))
  (unless (and session-table message-table)
    (text/fail path " holds no session and message tables"))
  (def scols (map |(get $ 0) (sqlite/columns path session-table)))
  (def mcols (map |(get $ 0) (sqlite/columns path message-table)))
  (def id (or (column-like scols "id" "session_id") (text/fail path "'s " session-table " table has no id column")))
  (def title (column-like scols "title" "summary" "name"))
  (def model (column-like scols "model" "model_id"))
  (def cwd (column-like scols "cwd" "directory" "path" "workdir"))
  (def started (or (column-like scols "started_at" "created_at" "created" "time" "timestamp")
                   (column-containing scols "created")))
  (def reference (or (column-containing mcols "session") (text/fail path "'s " message-table " table names no session")))
  (def role (or (column-like mcols "role" "sender" "kind" "type") (text/fail path "'s " message-table " table has no role column")))
  (def content (or (column-like mcols "content" "text" "body" "parts" "data")
                   (text/fail path "'s " message-table " table has no content column")))
  (def at (or (column-like mcols "timestamp" "created_at" "created" "time" "at") (column-containing mcols "created")))
  (defn column [name] (if name (sqlite/quoted name) "NULL"))
  (def [sessions messages]
    (sqlite/query-all
      path
      [[(string "select " (sqlite/quoted id) ", " (column title) ", " (column model) ", " (column cwd) ", "
                (column started) " from " (sqlite/quoted session-table)
                " order by " (if started (sqlite/quoted started) (sqlite/quoted id)) " desc")]
       [(string "select " (sqlite/quoted reference) ", " (sqlite/quoted role) ", " (sqlite/quoted content) ", "
                (column at) " from " (sqlite/quoted message-table)
                " order by " (sqlite/quoted reference) ", " (if at (sqlite/quoted at) "rowid"))]]))
  (def by-session @{})
  (each [ref r c a] messages
    (def k (if (number? ref) (shape/number-text ref) (string ref)))
    (unless (by-session k) (put by-session k @[]))
    (array/push (by-session k) {:role (when (string? r) (string/ascii-lower r))
                                :text (message-text c) :at (seconds-from-any a)}))
  (seq [[sid t m w s] :in sessions
        :when (or (string? sid) (and (number? sid) (= sid (math/floor sid))))]
    (def key (if (number? sid) (shape/number-text sid) sid))
    (record-from-messages key world source (or (by-session key) @[])
                          :title t :model m :cwd w :started (iso-from-any s))))

# --- finding the stores ------------------------------------------------------

(defn session-stores
  "[[KIND PATH] ...] for every transcript store under the home's roots:
  :sqlite for a database, :jsonl for a transcript file. SKIP? says which
  directories are not worth entering; hidden ones are entered here."
  [home skip? &opt walk-depth]
  (def found @[])
  (var budget 4000)
  (def enter? (util/folder-gate))
  (defn walk [directory depth]
    (when (and (> budget 0) (<= depth (+ (or walk-depth 5) 2)) (enter? directory))
      (util/breathe)
      (-- budget)
      (def names (try (sort (os/dir directory)) ([_] @[])))
      (each name names
        (def p (string directory name))
        (when (= :file (os/stat p :mode))
          (-- budget)
          (def dot (last (string/find-all "." name)))
          (def type (string/ascii-lower (if (and dot (> dot 0)) (string/slice name (inc dot)) "")))
          (cond (index-of type ["db" "sqlite" "sqlite3"]) (array/push found [:sqlite p])
                (= type "jsonl") (array/push found [:jsonl p]))))
      (each name names
        (def p (string directory name))
        (when (and (= :directory (os/stat p :mode)) (not (skip? home name false)))
          (walk (string p "/") (inc depth))))))
  (each root (home :roots)
    (when (string/has-suffix? "/" root) (walk root 0)))
  found)

(defn session-facts
  "The :sessions facts the home's transcript stores yield, newest store
  first, at most BUDGET conversations over all of them. A store that will
  not read is a note, never a stop."
  [home budget skip?]
  (def world (if-let [w (home :world)] (w :name) (home :name)))
  (def root (let [r (first (home :roots))] (if (string/has-suffix? "/" r) r (string (util/dirname r) "/"))))
  (def stores (map last (sort (seq [[i s] :in (pairs (session-stores home skip?))]
                                [(- (or (os/stat (s 1) :modified) 0)) i s]))))
  (var left budget)
  (def out @[])
  (each [kind path] stores
    (when (<= left 0) (break))
    (def src (if (string/has-prefix? root path) (string/slice path (length root)) path))
    (def records (try (if (= kind :sqlite) (db-records path world src) (jsonl-records path world src))
                   ([e] (array/push (home :notes) (string src ": " (text/error-text e))) @[])))
    (each r records
      (when (and (> left 0) (not (empty? (r :exchanges))))
        (-- left)
        (array/push out (shape/make-fact :sessions (string world "-" (r :id)) world src @{:record r})))))
  out)
