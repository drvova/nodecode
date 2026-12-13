# sqlite.janet -- read a foreign home's SQLite store, read-only.
#
# SPDX-License-Identifier: MIT
#
# Hermes, OpenCode, Codex and Crush keep their sessions and their use in
# SQLite.  The Janet port binds no SQLite library (PORTING.md: no C beyond
# what TLS needs), so a store is read through python3's standard sqlite3
# module in a child process: the database opened read-only by URI, the
# queries given as JSON on stdin, the rows answered as JSON on stdout,
# bytes decoded as UTF-8 with replacement.  A box without python3 cannot
# read these stores, and the import says so in its notes.

(import ../util)
(import ../json)

(def- script ``
import json, sqlite3, sys
path, queries = json.load(sys.stdin)
def plain(v):
    if isinstance(v, bytes):
        return v.decode('utf-8', 'replace')
    return v
try:
    db = sqlite3.connect('file:' + path + '?mode=ro', uri=True, timeout=2)
    out = []
    for sql, params in queries:
        out.append([[plain(v) for v in row] for row in db.execute(sql, params)])
    db.close()
    json.dump({'rows': out}, sys.stdout)
except Exception as e:
    json.dump({'error': str(e)}, sys.stdout)
``)

(var- python-argv-memo nil)

(defn python-argv
  "The argv that starts a Python with sqlite3, or nil: python3 on POSIX; on
  Windows, where python.org installs `py' (the launcher) and `python', and
  `python3' may be the Store's stand-in that installs rather than runs, each
  is tried by importing sqlite3, the first that does taken."
  []
  (when (nil? python-argv-memo)
    (set python-argv-memo
         (or (some (fn [argv]
                     (when (util/which (first argv))
                       (def r (try (util/run [;argv "-I" "-c" "import sqlite3"]) ([_] nil)))
                       (when (and r (zero? (r :code))) argv)))
                   (if util/windows? [["py" "-3"] ["python"] ["python3"]] [["python3"]]))
             false)))
  (when python-argv-memo python-argv-memo))

(defn available? [] (not (nil? (python-argv))))

(defn query-all
  "Run each of QUERIES, [SQL PARAMS] pairs, against the SQLite file PATH
  read-only: one array of rows (arrays) per query. Raises on any failure."
  [path queries]
  (unless (available?)
    (error (string "reading a SQLite store needs " (if util/windows? "Python (py or python)" "python3")
                   " on PATH (the Janet port binds no SQLite library)")))
  (def input (json/encode [path (map |[($ 0) (or (get $ 1) [])] queries)]))
  (def r (util/run [;(python-argv) "-I" "-c" script] :input input))
  (def out (r :out))
  (def answer (try (json/decode (string (or out ""))) ([_] nil)))
  (cond
    (not (dictionary? answer)) (error (string path ": the SQLite reader answered nothing"))
    (answer "error") (error (answer "error"))
    (map |(map |(if (= $ :null) nil $) $) (answer "rows"))))

(defn query
  "The rows of one SQL query with PARAMS against PATH, read-only."
  [path sql & params]
  ((query-all path [[sql params]]) 0))

(defn quoted [name] (string "\"" (string/replace-all "\"" "\"\"" name) "\""))

(defn tables
  "The table names of the store at PATH."
  [path]
  (map first (query path "select name from sqlite_master where type = 'table'")))

(defn columns
  "TABLE's columns at PATH: [[NAME TYPE] ...]."
  [path table]
  (map |[($ 1) ($ 2)] (query path (string "pragma table_info(" (quoted table) ")"))))
