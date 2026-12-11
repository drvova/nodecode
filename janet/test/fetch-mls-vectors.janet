# fetch-mls-vectors.janet -- fetch the MLS interop test vectors test-mls.janet
# runs against, from the MLS working group's mls-implementations repository
# at a pinned commit, into test/cache/mls-vectors.json (gitignored).
#
#   janet test/fetch-mls-vectors.janet
#
# The repository carries no license, so its vectors are not shipped here:
# they are downloaded at test time. Each downloaded file is checked against
# its sha256 at that commit; the selection written -- cipher suites 1, 2
# and 3 (DAVE's is 2), a bounded number of cases per file, by index at that
# commit -- is written as canonical JSON (keys sorted) and checked against
# its own sha256. Downloads with curl.
#
# SPDX-License-Identifier: MIT

(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/sys)

(def commit "66e31c515528f7e69c4ad440fcedb733f4b0bf33")
(def base (string "https://raw.githubusercontent.com/mlswg/mls-implementations/" commit "/test-vectors/"))
(def target "test/cache/mls-vectors.json")

(def sources
  "Each vector file at the commit, and its sha256."
  {"crypto-basics" "17cfcf89af9f51d0f2aa7af77f6f9ec99376a039214b6d42a6f11646b83e8c29"
   "key-schedule" "05aa9a68bd2538ace72d8c53375984cc728ef62220ebf314df675708546d97a7"
   "tree-math" "27f04891f56106593b74b674445f01b845e173953770c084deb2f8cf5592e2fc"
   "tree-validation" "b66a432d93b520623f0640835ed43b9dfc95e116b8be081d81581d7c11e67a37"
   "transcript-hashes" "58046b58fbd98519b4e60953a105f550e4b427e2b140ea67dedcb751260eecb8"
   "welcome" "06be9d5c99817ef2545e4b15b8e73fd9b604685a8e55b59ca168eda98e236502"
   "treekem" "d8bbdf78394797f21db7476fd286af6830ebcb18d2e3b2c839fecd4eb11056f8"
   "passive-client-welcome" "92ebb04b67b1aca4290965ae363650921842ceebe275bd79a2733414078d849c"
   "passive-client-handling-commit" "b24949fdf857bf79d511f57504a8bdc7ce3247eb199684745e439c11b1a1da21"
   "passive-client-random" "0095d863e9d316872e237fc708debcd20ba2687ee905a3e831f97dd3e578d3c1"})

(def selection-sha256
  "The sha256 of the selection as written."
  "5ffeb644e0624625f47ac265cd8e0022fc71187ed91a0266e8f092e325aa0083")

(defn hex [s] (string/join (map |(string/format "%02x" $) s)))

(defn- suites-1-2-3 [cases] (filter |(index-of ($ "cipher_suite") [1 2 3]) cases))
(defn- first-of-each-suite [cases]
  (seq [cs :in [1 2 3]] (find |(= cs ($ "cipher_suite")) cases)))
(defn- at [cases indices] (map |(cases $) indices))
(defn- epochs-at-most [n c] (merge c {"epochs" (array/slice (c "epochs") 0 (min n (length (c "epochs"))))}))

(def select
  "File -> the cases kept, by index at the commit: suites 1-3, and for the
  big files the smallest suite-2 cases (and one of suite 1)."
  {"crypto-basics" suites-1-2-3
   "key-schedule" (fn [cs] (map |(epochs-at-most 3 $) (first-of-each-suite cs)))
   "tree-math" (fn [cs] (array/slice cs 0 6))
   "tree-validation" (fn [cs] (at cs [14 19 15 20 23]))
   "transcript-hashes" suites-1-2-3
   "welcome" suites-1-2-3
   "treekem" (fn [cs] (at cs [11 12 0]))
   "passive-client-welcome" (fn [cs] (at cs [8 9 10 11 12 13 14 15]))
   "passive-client-handling-commit" (fn [cs] (at cs [15 16 22 23 13 19 14 24]))
   "passive-client-random" (fn [cs] (map |(epochs-at-most 12 $) (at cs [0])))})

(defn canonical
  "X as JSON with every object's keys sorted: the same bytes for the same
  vectors, whatever order a table keeps."
  [x buf]
  (cond
    (or (nil? x) (= x :null)) (buffer/push buf "null")
    (boolean? x) (buffer/push buf (if x "true" "false"))
    (number? x) (buffer/push buf (string/format "%d" x))
    (or (string? x) (buffer? x)) (buffer/push buf (json/encode (string x)))
    (dictionary? x)
    (do (buffer/push buf "{")
      (eachp [i k] (sort (keys x))
        (when (pos? i) (buffer/push buf ","))
        (buffer/push buf (json/encode (string k)) ":")
        (canonical (x k) buf))
      (buffer/push buf "}"))
    (indexed? x)
    (do (buffer/push buf "[")
      (eachp [i v] x
        (when (pos? i) (buffer/push buf ","))
        (canonical v buf))
      (buffer/push buf "]"))
    (error (string "no JSON for " (type x))))
  buf)

(defn fetch [name dir]
  (def path (util/path-join dir (string name ".json")))
  (def code (os/execute ["curl" "-fsSL" "--retry" "2" "-o" path (string base name ".json")] :p))
  (unless (zero? code) (error (string "curl could not fetch " name ".json (exit " code ")")))
  (def body (slurp path))
  (def digest (hex (sys/sha256 body)))
  (unless (= digest (sources name))
    (error (string name ".json at " commit " has sha256 " digest ", not " (sources name))))
  (json/decode body))

(defn main [&]
  (def dir (util/path-join "test/cache" "mls-download"))
  (util/mkdirp dir)
  (def out @{})
  (each name (sort (keys sources))
    (eprint "fetching " name ".json")
    (put out name ((select name) (fetch name dir))))
  (def text (string (canonical out @"")))
  (def digest (hex (sys/sha256 text)))
  (unless (= digest selection-sha256)
    (error (string "the selection has sha256 " digest ", not " selection-sha256)))
  (spit target text)
  (util/rm-rf dir)
  (print "wrote " target " (" (length text) " bytes, sha256 " digest ")"))
