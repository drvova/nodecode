# test-footprint.janet -- what every launch and every turn costs: the built
# image stays small (the TUI and the shipped cells' files packed, the
# snapshot dictionary carrying no module environment nothing else holds),
# the models.dev catalog is read for the rows asked and never held whole,
# and turns leave no memory behind.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/catalog)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /test/mock)

(def home (scratch-home "footprint"))

# ------------------------------------------------------------ the image

# The image is what jpm marshals: `main` and all it reaches.  Built here as
# jpm builds it (:build-dir set while main.janet loads), in a process of its
# own.
(def image-script ```
(put root-env :build-dir "build")
(def env (require "/nodecode/main"))
(def lazy (require "/nodecode/lazy"))
(def freeze (require "/nodecode/freeze"))
(def cells (require "/nodecode/cells"))
(defn v [e s] ((e s) :value))
(def mainf (v env 'main))
(def names (invert (env-lookup root-env)))
(eachp [p e] module/cache
  (when (table? e)
    (eachp [k b] e
      (when (and (table? b) (cfunction? (b :value)) (nil? (names (b :value))))
        (put names (b :value) (symbol "native/" k))))))
(def image (marshal mainf names))
(def tui (v env 'tui))
(def reach ((v freeze 'reachable) [mainf] names))
(def tui-values (seq [p :in (tui :modules) [k b] :pairs (module/cache p)
                      :when (and (table? b) (not (string/find "/" (string k)))
                                 ((v freeze 'mutable?) (b :value)))]
                  (b :value)))
(def forward ((v freeze 'state) :forward))
(def dicts-built ((v freeze 'state) :dicts))
(def packed (tui :bytes))
(def run ((v lazy 'resolve) tui 'run))
(def web ((v cells 'shipped) "web"))
(print (string/format "%j"
  {:image (length image) :packed (length packed) :modules (tui :modules)
   :tui-in-image (count |(reach $) tui-values) :tui-values (length tui-values)
   :run (function? run)
   :web-held (sort (keys web)) :web-files (length ((v cells 'shipped-files) "web"))
   :dicts-built (truthy? dicts-built) :kit-env-named (truthy? (forward 'nc:util)) :tui-slash-env-named (truthy? (forward 'nc:tui/slash))}))
```)

(deftest "the built image packs the TUI and the shipped cells, and stays small"
  (def r (util/run ["janet" "-e" image-script]))
  (def line (last (filter |(string/has-prefix? "{" $) (util/lines (r :out)))))
  (check line (string "the image build ran: " (r :err)))
  (when line
    (def x (parse line))
    # 25116ae shipped a 5.2 MB image: every module, every cell's files.
    (check (< (x :image) 4500000) (string "the image is " (x :image) " bytes"))
    (check (> (x :packed) 100000) "the TUI rides the image packed")
    (check (index-of "nodecode/tui/app.janet" (map |(string/slice $ (or (string/find "nodecode/" $) 0)) (x :modules)))
           "the pack holds the TUI's modules")
    (check (pos? (x :tui-values)))
    (check (zero? (x :tui-in-image)) "main reaches none of the TUI's values unpacked")
    (check (not (x :dicts-built)) "building leaves the unmarshal dictionaries unbuilt: they are not in the image")
    (check (x :run) "the pack unpacks to the TUI's run")
    (check (deep= @["cell.jdn"] (x :web-held)) "a shipped cell's files are held packed, its manifest as text")
    (check (= (length (util/walk-files "cells/web")) (x :web-files)) "and unpack whole")
    (check (x :kit-env-named) "the dictionary names a module environment the kit hands out")
    (check (not (x :tui-slash-env-named)) "and no other")))

# ------------------------------------------------------------ the catalog

(def catalog-path (util/path-join home "api.json"))
(os/setenv "NODECODE_MODELS_CATALOG" catalog-path)

(def tricky ```
{"zeta": {"id": "zeta", "models": {"m-1": {"family": "zeta-fam", "cost": {"input": 3, "output": 4.5e0}},
                                   "shared": {"family": "zeta-shared", "cost": {"input": 1, "output": 1}}}},
 "acme": {"name": "Acme \"quoted\" \\ {not a brace}", "env": ["ACME_KEY"],
          "models": {"m-1": {"name": "one", "family": "acme-fast", "limit": {"context": 1000},
                             "description": "escapes é \n [brackets] {braces} \"models\": {}",
                             "cost": {"input": 1, "output": 2, "cache_read": 0.1,
                                      "tiers": [{"tier": {"type": "context", "size": 200000}, "input": 2, "output": 4}]}},
                     "m-2": {"family": null, "cost": {"input": 0, "output": 0}},
                     "m-3": "not an object",
                     "esc/id": {"family": "escaped-key"},
                     "dup": {"family": "first"}, "dup": {"family": "last"},
                     "shared": {"family": "acme-shared", "cost": {"input": -1, "output": 2}}}},
 "broken": {"models": [1, 2, 3]},
 "flat": "a provider that is not an object",
 "agg": {"models": {"shared": {"family": "agg-shared", "cost": {"input": 1, "output": 1}}}}}
```)

(defn reference-rows
  "What the catalog decoded whole answers for ID: the reading this port did
  before it read rows by PEG."
  [text id]
  (def root (json/decode text))
  (def out @[])
  (each pid (sort (keys root))
    (def models (get-in root [pid "models"]))
    (when (dictionary? models)
      (def e (get models id))
      (when (dictionary? e) (array/push out [pid e]))))
  out)

(defn reference [text id provider]
  (def rs (let [r (reference-rows text id)]
            (if (and (empty? r) (string/find "/" id))
              (reference-rows text (string/slice id (inc (string/find "/" id))))
              r)))
  (def e (or (get (find |(= provider ($ 0)) rs) 1) (get (first rs) 1)))
  {:family (when e (let [f (e "family")] (when (and (string? f) (not (empty? f))) f)))
   :price (when e (catalog/entry-price e))})

(deftest "the catalog answers as the whole document decoded would"
  (spit catalog-path tricky)
  (def ids ["m-1" "m-2" "m-3" "esc/id" "dup" "shared" "kr/m-1" "kr/shared" "nope" "kr/nope" ""])
  (each id ids
    (each provider [nil "acme" "zeta" "agg"]
      (def want (reference tricky id provider))
      (check (= (want :family) (catalog/family id provider)) (string "family of " id " at " provider))
      (check (deep= (want :price) (catalog/entry-price (catalog/entry id provider)))
             (string "price of " id " at " provider))))
  (check (= "acme-fast" (catalog/family "m-1")) "provider-id order: acme first")
  (check (= "last" (catalog/family "dup")) "a duplicated key is its last object")
  (check (deep= [200000 2 4 nil nil] (get-in (catalog/price "m-1" "acme") [4 0])) "tiers ride the row"))

(deftest "past a few model ids, one read answers them all"
  (def text (json/encode {"p" {"models" (tabseq [i :range [0 40]] (string "m" i) {"family" (string "f" i)})}}))
  (spit catalog-path text)
  (os/touch catalog-path (+ (os/time) 10))
  (each i (range 40) (check (= (string "f" i) (catalog/family (string "m" i)))))
  (check (nil? (catalog/family "m40"))))

(deftest "a malformed catalog answers nothing"
  (spit catalog-path `{"p": {"models": {"m": {"family": "x"}}}`)
  (os/touch catalog-path (+ (os/time) 20))
  (check (nil? (catalog/family "m")))
  (spit catalog-path `{"p": {"models": {"m": {"family": tru}}}}`)
  (os/touch catalog-path (+ (os/time) 30))
  (check (nil? (catalog/family "m"))))

# ------------------------------------------------------------ turns

(defn rss-kib []
  (def text (util/slurp-or "/proc/self/status" ""))
  (when-let [l (find |(string/has-prefix? "VmRSS:" $) (util/lines text))]
    (scan-number (first (filter |(not (empty? $)) (string/split " " (string/trim (string/slice l 6))))))))

# A catalog of some megabytes, as models.dev's is: decoded whole it held
# tens of megabytes for good.
(defn big-catalog []
  (def models (tabseq [i :range [0 3000]]
                (string "model-" i)
                {"id" (string "model-" i) "name" (string "Model " i) "family" (string "fam-" (% i 50))
                 "description" (string/repeat "a model among many, described at length. " 4)
                 "modalities" {"input" ["text" "image"] "output" ["text"]}
                 "limit" {"context" 200000 "output" 64000} "release_date" "2026-01-01"
                 "cost" {"input" 1 "output" 2 "cache_read" 0.1 "cache_write" 1.25}}))
  (json/encode (tabseq [p :range [0 4]] (string "prov-" p) {"id" (string "prov-" p) "models" models})))

(deftest "turns leave no memory behind, the catalog's included"
  (when (rss-kib)
    (spit catalog-path (big-catalog))
    (os/touch catalog-path (+ (os/time) 40))
    (def m (mock/start))
    (mock-config home (m :url) "anthropic"
                 {"general" {"default_model" {"provider" "mock" "model" "model-7" "effort" "off"}}
                  "providers" {"mock" {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"}}
                  "workspace" {"captures" false} "cache_warming" {"mode" "off"}})
    (config/invalidate)
    (put organism/state :store (store/open (util/path-join home "history.jsonl")))
    (def text (string/join (seq [i :range [0 40]] (string "word" i)) " "))
    (defn turns [n]
      (repeat n
        (array/push (m :script) {:text text})
        (def sid (turn/new-session :cwd home))
        (def r (turn/submit sid (turn/content-of "say something")))
        (turn/await-turn sid (r :turn_id) 20)))
    (gccollect)
    (def before (rss-kib))
    (turns 5)
    (gccollect)
    (def warm (rss-kib))
    (check (= "fam-7" (catalog/family "model-7")) "the turns read the catalog")
    (check (< (- warm before) 16384) (string "the first turns kept " (- warm before) " KiB"))
    (turns 60)
    (gccollect)
    (def after (rss-kib))
    (check (< (- after warm) 8192) (string "sixty turns kept " (- after warm) " KiB"))
    ((m :close))))

(finish)
