# composer-lanes.janet -- the composer's sigil table and the lanes cells
# offer through the gateway.
#
# SPDX-License-Identifier: MIT
#
# Port of src/tui/composer-lanes.lisp and the sigil table of
# src/tui/composer.lisp.  Which character opens an inline lane is a table,
# not a literal: `sigils.json' in the home holding {"file": "&"} frees @ for
# prose such as mail addresses.  The default sigil keeps its historical
# reading; a moved one, and every cell lane's, opens only at the start of
# the text or after whitespace, so a&b or costs$5 stay text.  The lanes
# cells offer (GET /api/gateway/lanes, cells.janet's :lane clause) join the
# table after the builtin one; a sigil already taken leaves the later lane
# closed.  A lane's rows are fetched off the loop once per typed token
# (POST /api/gateway/lanes) and land on the next frame; tokens the composer
# holds paint as recognised (a row names them) or unresolved.  A start_turn
# carries the open table as "sigils".

(import ../json)
(import ../util)
(import ../paths)
(import ../term/program)
(import ./gateway :as gw)

(def composer-sigils
  "The default sigil table: [LANE CHARACTER].  \"file\" is the lane of
  workspace paths."
  [["file" "@"]])

(var composer-sigils-path
  "Where a profile moves a lane to another sigil (a JSON object of lane name
  to one character); nil disables overrides.  Read once per path and lane
  list, as keybinds.json is."
  :home)

(defn sigils-path [] (if (= composer-sigils-path :home) (paths/home "sigils.json") composer-sigils-path))

(defn composer-sigil-char?
  "Whether the one-character string S can open a lane: printable
  punctuation other than the slash lane's /, never a letter, digit or blank."
  [s]
  (and (bytes? s) (= 1 (length s))
       (let [c (s 0)] (and (< 32 c 127) (not (<= 48 c 57)) (not (<= 65 c 90)) (not (<= 97 c 122)) (not= c (chr "/"))))))

(defn read-composer-sigils
  "The sigil table in force for GATEWAY-LANES: the defaults then the cells'
  lanes, each moved where the override document names a usable character;
  [LANE SIGIL-OR-NIL] in order, nil for a lane whose sigil was taken.  An
  unreadable document or unusable entry leaves the default."
  [gateway-lanes]
  (def path (sigils-path))
  (def document (when path (try (json/decode (slurp path)) ([_] nil))))
  (def taken @{})
  (def seen @{})
  (def table @[])
  (each [lane dflt] [;composer-sigils
                        ;(seq [l :in (or gateway-lanes [])]
                            [(l :name) (when (composer-sigil-char? (l :sigil)) (l :sigil))])]
    (def value (when (dictionary? document) (document (string/ascii-lower lane))))
    (def sigil (if (composer-sigil-char? value) value dflt))
    (unless (seen (string/ascii-lower lane))
      (put seen (string/ascii-lower lane) true)
      (array/push table [lane (when (and sigil (not (taken sigil))) (put taken sigil true) sigil)])))
  table)

(defn sigil-table
  "MODEL's sigil table, read again when the path or the gateway's lanes moved."
  [model]
  (def key [(sigils-path) (model :gateway-lanes)])
  (def read (model :sigils-read))
  (if (and read (= (read 0) (key 0)) (= (read 1) (key 1)))
    (read 2)
    (let [t (read-composer-sigils (model :gateway-lanes))]
      (put model :sigils-read [;key t])
      t)))

(defn composer-sigil "The character that opens LANE now, or nil while it is closed." [model lane]
  (get (find |(= (string/ascii-lower ($ 0)) (string/ascii-lower lane)) (sigil-table model)) 1))

(defn composer-sigil-table "The open lanes as [NAME SIGIL] in table order." [model]
  (seq [[lane sigil] :in (sigil-table model) :when sigil] [(string/ascii-lower lane) sigil]))

(defn composer-sigils-json "The open table as the object a start_turn carries." [model]
  (tabseq [[n s] :in (composer-sigil-table model)] n s))

(defn composer-gateway-sigils "The open lanes cells offer, [LANE SIGIL] in table order." [model]
  (seq [[lane sigil] :in (sigil-table model) :when (and sigil (not= lane "file"))] [lane sigil]))

(defn- blank-byte? [c] (index-of c [32 9 10 13]))

(defn composer-lane-tokens
  "Each lane token in TEXT as [START END LANE NAME]: START at its sigil,
  END past its name, trailing sentence punctuation left to the prose.  Nil
  for a slash command unless PROSE marks an already classified line."
  [model text &named prose]
  (def sigils (composer-gateway-sigils model))
  (when (and (not (empty? sigils)) (or prose (not (string/has-prefix? "/" (string/triml text)))))
    (def len (length text))
    (seq [start :range [0 len]
          :let [lane (get (find |(= ($ 1) (string/from-bytes (text start))) sigils) 0)]
          :when (and lane (or (zero? start) (blank-byte? (text (dec start)))))
          :let [stop (do (var stop (or (find-index blank-byte? (string/slice text start)) (- len start)))
                       (+= stop start)
                       (while (and (> stop (inc start)) (string/find (string/from-bytes (text (dec stop))) ".,;:!?)"))
                         (-- stop))
                       stop)]
          :when (> stop (inc start))]
      [start stop lane (string/slice text (inc start) stop)])))

(defn- lane-rows-of [lane-rows lane]
  (get (find |(= (string/ascii-lower ($ 0)) (string/ascii-lower lane)) (or lane-rows [])) 1))

(defn composer-lane-spans
  "TEXT's lane tokens whose lane has rows in LANE-ROWS, as [START END
  STATE]: :recognised when a row's text is the name, else :unresolved."
  [model text lane-rows &named prose]
  (seq [[start end lane name] :in (or (composer-lane-tokens model text :prose prose) [])
        :let [rows (lane-rows-of lane-rows lane)]
        :when rows]
    [start end (if (find |(= (string/ascii-lower ($ 0)) (string/ascii-lower name)) rows) :recognised :unresolved)]))

(defn composer-lanes-wanting-rows "The lanes with a token in TEXT and no rows yet, first seen first." [model text lane-rows]
  (distinct (seq [[_ _ lane] :in (or (composer-lane-tokens model text) [])
                  :when (nil? (lane-rows-of lane-rows lane))]
              lane)))

(defn lane-span-segs
  "LINE cut at SPANS into the runs MAKE-RUN builds, (MAKE-RUN text tone):
  nil tone between the spans, :lane-recognised or :lane-unresolved on them;
  a span whose third slot is another tone (tui/prompt-highlight.janet's)
  paints in it."
  [line spans make-run]
  (var at 0)
  (def segs @[])
  (each [from to state] spans
    (when (> from at) (array/push segs (make-run (string/slice line at from) nil)))
    (array/push segs (make-run (string/slice line from to) (case state :recognised :lane-recognised :unresolved :lane-unresolved state)))
    (set at to))
  (when (< at (length line)) (array/push segs (make-run (string/slice line at) nil)))
  segs)

# ------------------------------------------------------------- the gateway

(defn- off-loop
  "THUNK off the update loop, THEN (model value) on it once it lands (the
  :off-loop message dialog.janet's calls use).  Nil without a program: a
  model no loop runs fetches nothing, as upstream's ASK-LANE-ROWS."
  [model thunk then]
  (when-let [prog (model :program)]
    (def run (fn [] (try (thunk) ([e] @{:off-loop-failure (string e)}))))
    (ev/go (fn [] (program/send prog @{:type :off-loop :then then :value (run)})))
    true))

(defn- failed? [v] (and (dictionary? v) (v :off-loop-failure)))

(defn- api
  "METHOD PATH BODY on the organism's control surface, from a fiber off the
  loop: the decoded answer, or nil."
  [model method path body]
  (when-let [lane (model :client)]
    (def r (gw/await-command lane {"type" "admin" "op" "api" "args" [method path body]} 10))
    (when (= "accepted" (r "status"))
      (try (json/decode (get-in r ["response" "value"] "null")) ([_] nil)))))

(defn gateway-lane-entries
  "The composer lanes MODEL's gateway offers, @{:name :sigil :description}
  each; empty from a gateway that offers none."
  [model]
  (def v (api model "GET" "/api/gateway/lanes" nil))
  (def lanes (and (dictionary? v) (v "lanes")))
  (seq [l :in (if (indexed? lanes) lanes [])
        :when (and (dictionary? l) (string? (l "name")))]
    {:name (l "name") :sigil (l "sigil") :description (or (l "description") "")}))

(defn fetch-lane-rows "LANE's rows as the gateway answers them now, [text detail] each." [model lane]
  (def v (api model "POST" "/api/gateway/lanes" {"lane" lane}))
  (def rows (and (dictionary? v) (v "rows")))
  (seq [r :in (if (indexed? rows) rows []) :when (and (dictionary? r) (string? (r "text")))]
    [(r "text") (or (r "detail") "")]))

(defn refresh-gateway-lanes
  "Read the gateway's lanes off the loop; they land on MODEL, the lane rows
  read before forgotten."
  [model]
  (off-loop model (fn [] (gateway-lane-entries model))
                   (fn [model v]
                     (unless (failed? v)
                       (put model :gateway-lanes (tuple/slice v))
                       (put model :lane-rows @[])
                       (put model :lane-rows-wanted @[]))
                     [model nil])))

(defn ask-lane-rows
  "Fetch LANE's rows off the loop; they land on MODEL's next frame."
  [model lane]
  (off-loop model (fn [] (fetch-lane-rows model lane))
                   (fn [model rows]
                     (unless (failed? rows)
                       (put model :lane-rows
                            @[[lane rows] ;(filter |(not= (string/ascii-lower ($ 0)) (string/ascii-lower lane)) (or (model :lane-rows) []))]))
                     (put model :lane-rows-wanted @[])
                     [model nil])))

# ------------------------------------------------------------- suggestions

(defn- prefix? [token text] (string/has-prefix? (string/ascii-lower token) (string/ascii-lower text)))

(defn lane-suggestion-rows
  "The rows of ROWS, [text detail] each, that TOKEN answers: those whose
  text starts with it first, then those holding it elsewhere, each group in
  the lane's own order.  An empty TOKEN answers every row."
  [token rows]
  (defn row [[text detail]]
    @{:source :lane :text text :detail detail :alias "" :replace token
      :remainder (if (prefix? token text) (string/slice text (length token)) "")})
  (map row [;(filter |(prefix? token ($ 0)) rows)
            ;(filter |(and (not (prefix? token ($ 0)))
                           (string/find (string/ascii-lower token) (string/ascii-lower ($ 0)))) rows)]))

(defn composer-active-lane
  "The cell lane whose token TEXT ends in, and the token: [LANE TOKEN], the
  sigil at the start of the text or after whitespace; nil for none."
  [model text]
  (unless (string/has-prefix? "/" (string/triml text))
    (var best nil)
    (each [lane sigil] (composer-gateway-sigils model)
      (when-let [at (last (string/find-all sigil text))]
        (def token (string/slice text (inc at)))
        (when (and (or (zero? at) (blank-byte? (text (dec at))))
                   (not (find blank-byte? token))
                   (or (nil? best) (< (length token) (length (best 1)))))
          (set best [lane token]))))
    best))

(defn lane-token-suggestions
  "LANE's rows for TOKEN, the token at the end of TEXT, from the rows MODEL
  holds; a new token asks for the lane's rows again."
  [model lane token text]
  (def asked [lane (- (length text) (length token))])
  (unless (deep= asked (model :lane-asked))
    (put model :lane-asked asked)
    (ask-lane-rows model lane))
  (lane-suggestion-rows token (or (lane-rows-of (model :lane-rows) lane) [])))

(defn visible-lane-spans
  "For each of LINES (the composer's visible rows), its lane spans; the
  first lane wanting rows is asked for them."
  [model lines]
  (def text (string/join lines "\n"))
  (def rows (model :lane-rows))
  (unless (empty? (composer-gateway-sigils model))
    (def wanted (composer-lanes-wanting-rows model text rows))
    (when-let [lane (find |(not (index-of $ (or (model :lane-rows-wanted) []))) wanted)]
      (unless (model :lane-rows-wanted) (put model :lane-rows-wanted @[]))
      (array/push (model :lane-rows-wanted) lane)
      (ask-lane-rows model lane)))
  (def slash (string/has-prefix? "/" (string/triml text)))
  (map |(if (or slash (empty? (or rows []))) [] (composer-lane-spans model $ rows :prose true)) lines))
