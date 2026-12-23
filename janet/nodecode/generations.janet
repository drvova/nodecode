# generations.janet -- the organism's growth, sealed: each generation names
# the binary's version and the git head of every cell folder (the layer
# included).  `rollback N` puts every folder back to what N recorded, as a
# commit forward (history is kept), then reloads the evolved state live.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./paths)
(import ./git)
(import ./organism)
(import ./store)

(defn- record-fact
  "Append one generation fact (upstream's record-generation-fact) when a
  store is open: TYPE with PAYLOAD, on no session."
  [type payload]
  (when-let [st (organism/state :store)]
    (try (store/append st nil type payload) ([e] (eprint "generation fact: " e)))))

(defn- file [] (paths/home "generations.jsonl"))

(defn all
  "Every generation sealed, oldest first; a line that is none is passed over."
  []
  (def text (util/slurp-or (file) ""))
  (seq [l :in (util/lines text) :when (not (util/blank? l))
        :let [g (try (json/decode l) ([_] nil))]
        :when (and (dictionary? g) (int? (g "n")) (dictionary? (g "heads")))] g))

(defn heads
  "Every cell folder's git head: {folder sha}."
  []
  (def out @{})
  (each name (util/list-dir (paths/cells-dir))
    (def d (util/path-join (paths/cells-dir) name))
    (when (and (not (string/has-prefix? "." name)) (git/repo? d))
      (when-let [h (git/head d)] (put out name h))))
  out)

(defn seal!
  "Record a new generation when anything changed since the last. Returns it."
  [reason]
  (def gens (all))
  (def h (heads))
  (def prev (last gens))
  (if (and prev (deep= (prev "heads") h) (= (prev "version") organism/version))
    prev
    (let [g @{"n" (if prev (inc (prev "n")) 1) "at" (util/iso-time) "version" organism/version
              "heads" h "reason" reason}]
      (util/mkdirp (paths/home))
      (def f (file/open (file) :ab))
      (file/write f (string (json/encode g) "\n"))
      (file/close f)
      (record-fact "organism.generation_sealed"
                   @{"number" (g "n") "binary" organism/version
                     "rows" (seq [[name sha] :in (sort (pairs h))] (string name " " sha))})
      g)))

(defn find-gen [n] (find |(= n ($ "n")) (all)))

(defn restore!
  "Make every cell folder what generation N recorded. Folders N did not know
  go to cells/.trash; folders N knew that were removed come back from it."
  [n]
  (def g (or (find-gen n) (error (string "no generation " n "; (generations) lists them"))))
  (def want (g "heads"))
  (def cells-dir (paths/cells-dir))
  (def trash (util/path-join cells-dir ".trash"))
  (def changed @[])
  (each name (util/list-dir cells-dir)
    (def d (util/path-join cells-dir name))
    (when (and (not (string/has-prefix? "." name)) (git/repo? d) (nil? (want name)))
      (util/mkdirp trash)
      (os/rename d (util/path-join trash (string name "-" (util/now-ms))))
      (array/push changed (string "moved " name " to the trash"))))
  (eachp [name sha] want
    (def d (util/path-join cells-dir name))
    (unless (util/dir? d)
      # Bring a removed folder back from the trash, newest copy that has SHA.
      (def candidates (reverse (filter |(string/has-prefix? (string name "-") $) (util/list-dir trash))))
      (when-let [c (find |(zero? ((git/git (util/path-join trash $) "cat-file" "-e" sha) :code)) candidates)]
        (os/rename (util/path-join trash c) d)))
    (if (and (util/dir? d) (not= sha (git/head d)))
      (do (git/restore-tree d sha (string "rollback to generation " n))
        (array/push changed (string "restored " name)))
      (unless (util/dir? d) (array/push changed (string "could not restore " name ": its history is gone")))))
  (record-fact "organism.generation_restored"
               @{"to" n "from" (or (get (last (all)) "n") :null) "session" :null "lines" changed})
  changed)
