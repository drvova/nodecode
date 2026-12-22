# web -- the page, served from the gateway's own port.
#
# SPDX-License-Identifier: MIT
#
# Ported from the cells hub's rooms/nodecode-web (cell.lisp, tasks.lisp;
# MIT); page/ is its browser page, verbatim.
#
# /web/ answers the files in page/ and nothing else: a name is one path
# segment of the page's own alphabet, so no request reaches outside the
# folder.  The page carries no secret.  The operator token arrives in the
# link's fragment (#t=...), which a browser never sends to a server, and the
# page hands it to the gateway in the handshake it already makes; a page of
# another site cannot read it, and cannot open the socket either (the
# gateway refuses a foreign Origin and any Host that is not loopback).  The
# page's own Cells switch cannot take the page away: this cell hooks the
# question the switch asks first (cell-off-refusal); /cells in a shell can.
#
# The Board's To do list is one JSON file in the home, web/tasks.json, so
# every window and tab shows the same board and a restart keeps it.
# GET /api/web/tasks answers {version, tasks}; PUT sends the whole list back
# with the version it was read at, and a list read at an older version is
# refused (409, the current one in the answer): two windows never overwrite
# each other's edits, the later one merges and sends again.  The route takes
# the operator token like every /api route.
#
# Retention: the board's file is kept until a PUT replaces it.

(def page-directory
  "Where the page's files are."
  (util/path-join ((dyn :nc/cell) :dir) "page"))

(def page-types
  "The media type of each kind of file the page has."
  {"html" "text/html; charset=utf-8" "js" "text/javascript; charset=utf-8"
   "css" "text/css; charset=utf-8" "svg" "image/svg+xml" "woff2" "font/woff2"})

(def page-headers
  "What every file of the page is sent with: never framed, never sniffed,
  nothing loaded from anywhere but here."
  {"cache-control" "no-cache" "x-content-type-options" "nosniff" "referrer-policy" "no-referrer"
   "content-security-policy"
   (string "default-src 'self'; connect-src 'self'; img-src 'self' data: blob:; "
           "style-src 'self'; script-src 'self'; base-uri 'none'; form-action 'none'; "
           "frame-ancestors 'none'")})

(def page-name
  "A name the page has: one segment of letters, digits, - _ and ., not
  starting with a dot."
  (peg/compile ~(* (! ".") (some (+ (range "az" "AZ" "09") (set "-_."))) -1)))

(defn page-file
  "The page's file NAME as [path media-type], or nil for a name it does not have."
  [name]
  (when (peg/match page-name name)
    (def path (util/path-join page-directory name))
    (def dot (last (string/find-all "." name)))
    (def type (when dot (page-types (string/ascii-lower (string/slice name (inc dot))))))
    (when (and type (= :file (os/stat path :mode))) [path type])))

(defn serve-page
  "GET /web/NAME: the page's file NAME, index.html for none."
  [req]
  (def name (string/slice (req :path) (length "/web/")))
  (def found (page-file (if (= name "") "index.html" name)))
  (if (and found (index-of (req :method) ["GET" "HEAD"]))
    (gateway/response 200 (slurp (found 0)) (merge page-headers {"content-type" (found 1)}))
    (gateway/response 404 "not found" {"content-type" "text/plain; charset=utf-8"})))

(defn redirect-to-page
  "GET /web: the page is a directory; the link's fragment rides the redirect."
  [req]
  (gateway/response 302 "" {"location" "/web/"}))

(defn keep-the-page
  "Why the cell NAME stays on (cell-off-refusal): the page the switch is on
  is served from here, so the page cannot turn it off.  The page asks over
  HTTP, here or through the link, its request naming a Host; a shell's
  request comes through its own connection and names none: it can."
  [next name]
  (if (and (= name "web") (get-in (dyn :gateway-request) [:headers "host"]))
    "it serves this page, which would go with it; take it out of the cell folder by hand"
    (next name)))

# ------------------------------------------------------------------ the board

(def tasks-max "The most tasks a board keeps." 500)
(def task-prompt-max "The longest prompt one task carries, in characters." 20000)
(def tasks-body-max "The largest PUT body read, in bytes." (* 4 1024 1024))

(defn tasks-path
  "The board's file in the home."
  []
  (paths/home "web" "tasks.json"))

(defn read-tasks
  "The board as kept: [tasks version]; an empty board at version 0 when there
  is no file, or one that is not the board's JSON."
  []
  (def kept (try (json/decode (or (util/slurp-or (tasks-path)) "")) ([_] nil)))
  [(or (and (dictionary? kept) (indexed? (kept "tasks")) (kept "tasks")) @[])
   (or (and (dictionary? kept) (int? (kept "version")) (kept "version")) 0)])

(defn text-field
  "OBJECT's string KEY when it is one of at most LIMIT characters (UTF-8
  characters counted); :bad when it is not a string, or REQUIRED and absent
  or empty."
  [object key limit &opt required]
  (def v (object key))
  (cond
    (nil? v) (if required :bad nil)
    (not (string? v)) :bad
    (> (util/char-count v) limit) :bad
    (and required (util/blank? v)) :bad
    v))

(defn clean-task
  "OBJECT as the board keeps a task: [task nil], or [nil why]: only the
  fields a task has, each of its type, so the file never carries what the
  page did not mean to keep."
  [object]
  (if (not (dictionary? object))
    [nil "a task is an object"]
    (do
      (var why nil)
      (defn field [key limit &opt required]
        (def v (text-field object key limit required))
        (when (= v :bad)
          (unless why
            (set why (string key " is not a string of at most " (string/format "%d" limit)
                             " characters" (if required " (and is required)" "")))))
        (when (string? v) v))
      (def task @{"id" (field "id" 64 true)
                  "prompt" (field "prompt" task-prompt-max true)
                  "folder" (or (field "folder" 4096) "")
                  "worktree" (= true (object "worktree"))
                  "created_at" (or (field "created_at" 64) "")})
      (each [k n] [["session_id" 128] ["started_at" 64] ["branch" 256]]
        (when-let [v (field k n)] (put task k v)))
      (if why [nil why] [task nil]))))

(defn tasks-refused
  "A refusal the page shows: {error: {code, message}}, MORE beside it."
  [status code message & more]
  (def body @{"error" @{"code" code "message" message}})
  (each [k v] (partition 2 more) (put body k v))
  (gateway/response status body))

(defn board-json [tasks version] @{"version" version "tasks" tasks})

(defn put-tasks
  "BODY, a PUT's {version, tasks}, kept when VERSION is the board's own: the
  answer the route sends."
  [body]
  (def sent (try (json/decode body) ([_] :bad)))
  (def version (when (dictionary? sent) (sent "version")))
  (def tasks (when (dictionary? sent) (sent "tasks")))
  (cond
    (not (dictionary? sent)) (tasks-refused 400 "not_json" "the body is not a JSON object")
    (not (int? version)) (tasks-refused 400 "no_version" "version: the board's version this list was read at")
    (not (indexed? tasks)) (tasks-refused 400 "no_tasks" "tasks: the whole list, as an array")
    (> (length tasks) tasks-max)
    (tasks-refused 413 "too_many" (string "a board keeps at most " tasks-max " tasks"))
    (do
      (def clean @[])
      (def ids @{})
      (var refusal nil)
      (each each-task tasks
        (unless refusal
          (def [task why] (clean-task each-task))
          (cond
            (nil? task) (set refusal (tasks-refused 400 "bad_task" why))
            (ids (task "id")) (set refusal (tasks-refused 400 "bad_task" (string "two tasks are " (task "id"))))
            (do (put ids (task "id") true) (array/push clean task)))))
      (or refusal
          (let [[current-tasks current] (read-tasks)]
            (if (not= version current)
              (tasks-refused 409 "moved" "the board changed since this list was read"
                             "version" current "tasks" current-tasks)
              (do
                (util/write-atomic (tasks-path) (json/encode (board-json clean (inc current))))
                (board-json clean (inc current)))))))))

(defn tasks-route
  "/api/web/tasks: GET the board {version, tasks}; PUT {version, tasks} keeps
  the whole list when VERSION is the board's own, 409 with the current one
  when another window moved it first."
  [req]
  (case (req :method)
    "GET" (let [[tasks version] (read-tasks)] (board-json tasks version))
    "HEAD" (let [[tasks version] (read-tasks)] (board-json tasks version))
    "PUT" (if (> (length (or (req :body) "")) tasks-body-max)
            (tasks-refused 413 "too_large" (string "over the " tasks-body-max "-byte ceiling"))
            (put-tasks (or (req :body) "")))
    (tasks-refused 405 "method" "GET reads the board; PUT sends the whole list back")))

(define-cell web
  :section ["web"]
  :route ["/web/" serve-page :public]
  :route ["/web" redirect-to-page :public]
  :route ["/api/web/tasks" tasks-route]
  :hook ['cell-off-refusal "web" keep-the-page])
