# util.janet -- small, dependency-free helpers every module leans on.
#
# SPDX-License-Identifier: MIT

(import ./sys)

(def windows? (= :windows (os/which)))

(defn building?
  "Whether this code is being loaded to build the executable (jpm sets
  :build-dir in the root environment while it does), not run from source.
  What only the built image needs packed for it is packed then."
  []
  (truthy? (dyn :build-dir)))
(def sep (if windows? "\\" "/"))

# ------------------------------------------------------------------ strings

(defn trim [s] (string/trim (string s)))

(defn blank? [s] (or (nil? s) (= "" (string/trim (string s)))))

(defn truncate
  "S cut to at most N characters, marking the cut."
  [s n]
  (def s (string s))
  (if (<= (length s) n) s
    (string (string/slice s 0 n) "\n[... " (- (length s) n) " more characters cut]")))

(defn first-line [s]
  (def s (string s))
  (if-let [i (string/find "\n" s)] (string/slice s 0 i) s))

(defn lines [s] (string/split "\n" (string s)))

(defn count-occurrences [haystack needle]
  (if (empty? needle) 0 (length (string/find-all needle haystack))))

(defn hex [bytes]
  (def out @"")
  (each b bytes (buffer/push out (string/format "%02x" b)))
  (string out))

(def- b64-chars "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defn base64-encode [bytes]
  (def out (buffer/new (* 4 (math/ceil (/ (length bytes) 3)))))
  (def n (length bytes))
  (var i 0)
  (while (< i n)
    (def b0 (get bytes i))
    (def b1 (if (< (+ i 1) n) (get bytes (+ i 1)) 0))
    (def b2 (if (< (+ i 2) n) (get bytes (+ i 2)) 0))
    (def v (bor (blshift b0 16) (blshift b1 8) b2))
    (buffer/push-byte out (get b64-chars (band (brshift v 18) 63)))
    (buffer/push-byte out (get b64-chars (band (brshift v 12) 63)))
    (buffer/push-byte out (if (< (+ i 1) n) (get b64-chars (band (brshift v 6) 63)) 61))
    (buffer/push-byte out (if (< (+ i 2) n) (get b64-chars (band v 63)) 61))
    (+= i 3))
  (string out))

(def- b64-index
  (let [t (array/new-filled 256 -1)]
    (eachp [i c] b64-chars (put t c i))
    (put t (chr "-") 62)
    (put t (chr "_") 63)
    t))

(defn base64-decode [s]
  (def out @"")
  (var acc 0)
  (var bits 0)
  (each c s
    (def v (get b64-index c))
    (when (>= v 0)
      (set acc (band (bor (blshift acc 6) v) 0xFFFFFF))
      (+= bits 6)
      (when (>= bits 8)
        (-= bits 8)
        (buffer/push-byte out (band (brshift acc bits) 0xFF)))))
  out)

(defn sha256-hex [s] (hex (sys/sha256 (string s))))

# ---------------------------------------------------------------------- ids

(def- id-alphabet "0123456789ABCDEFGHJKMNPQRSTVWXYZ")

(defn random-id
  "A short, readable, unguessable id: PREFIX followed by N base-32 characters."
  [prefix &opt n]
  (default n 8)
  (def bytes (sys/random-bytes n))
  (def out (buffer prefix))
  (each b bytes (buffer/push-byte out (get id-alphabet (band b 31))))
  (string out))

(defn token [&opt n] (hex (sys/random-bytes (or n 24))))

# --------------------------------------------------------------------- time

(defn now-ms [] (math/floor (* 1000 (os/clock :realtime))))

(defn iso-time
  "UTC timestamp in ISO 8601 with milliseconds."
  [&opt ms]
  (default ms (now-ms))
  (def d (os/date (math/floor (/ ms 1000))))
  (string/format "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
                 (d :year) (inc (d :month)) (inc (d :month-day))
                 (d :hours) (d :minutes) (d :seconds) (% (math/floor ms) 1000)))

(defn monotonic [] (os/clock :monotonic))

# -------------------------------------------------------------------- paths

(defn path-join [& parts]
  (def parts (filter |(not (blank? $)) parts))
  (var out (string (first parts)))
  (each p (slice parts 1)
    (set out (if (or (string/has-suffix? "/" out) (string/has-suffix? "\\" out))
               (string out p) (string out "/" p))))
  out)

(defn dirname [p]
  (def p (string p))
  (def i (or (last (string/find-all "/" p)) (last (string/find-all "\\" p))))
  (cond (nil? i) "." (zero? i) "/" (string/slice p 0 i)))

(defn basename [p]
  (def p (string p))
  (def i (or (last (string/find-all "/" p)) (last (string/find-all "\\" p))))
  (if i (string/slice p (inc i)) p))

(defn absolute? [p]
  (def p (string p))
  (or (string/has-prefix? "/" p)
      (and windows? (> (length p) 2) (= (chr ":") (get p 1)))))

(defn expand-home [p]
  (def p (string p))
  (if (or (= p "~") (string/has-prefix? "~/" p))
    (string (or (os/getenv "HOME") (os/getenv "USERPROFILE") ".") (string/slice p 1))
    p))

(defn resolve-path
  "P made absolute against BASE (default the working directory)."
  [p &opt base]
  (def p (expand-home p))
  (if (absolute? p) p (path-join (or base (os/cwd)) p)))

(defn exists? [p] (not (nil? (os/stat p :mode))))
(defn file? [p] (= :file (os/stat p :mode)))
(defn dir? [p] (= :directory (os/stat p :mode)))

(defn folder-refusal
  "Why no session can work in PATH (resolved), or nil (upstream's
  missing-session-folder)."
  [path]
  (case (os/stat path :mode)
    :directory nil
    nil (string "there is no folder at " path)
    (string path " is a file, not a folder")))

(defn mkdirp [p]
  (def p (string p))
  (unless (or (blank? p) (dir? p))
    (def parent (dirname p))
    (unless (= parent p) (mkdirp parent))
    (unless (dir? p) (os/mkdir p)))
  p)

(defn slurp-or [p &opt dflt]
  (if (file? p) (string (slurp p)) dflt))

(defn write-atomic
  "Write TEXT to P through a temporary file and a rename, so a reader never
  sees half a file."
  [p text]
  (mkdirp (dirname p))
  (def tmp (string p ".tmp-" (os/getpid) "-" (token 4)))
  (spit tmp text)
  (when (and windows? (exists? p)) (os/rm p))
  (os/rename tmp p)
  p)

(defn rm-rf [p]
  (case (os/lstat p :mode)
    :directory (do (each e (os/dir p) (rm-rf (path-join p e))) (os/rmdir p))
    nil nil
    (os/rm p)))

(defn list-dir [p] (if (dir? p) (sort (os/dir p)) @[]))

(defn walk-files
  "Every regular file under ROOT, as paths relative to ROOT, sorted; dot
  entries skipped."
  [root]
  (def out @[])
  (defn walk [rel]
    (def abs (if (= rel "") root (path-join root rel)))
    (each e (list-dir abs)
      (unless (string/has-prefix? "." e)
        (def r (if (= rel "") e (string rel "/" e)))
        (case (os/stat (path-join root r) :mode)
          :directory (walk r)
          :file (array/push out r)))))
  (walk "")
  out)

# -------------------------------------------------------------- processes

(defn run
  "Run ARGV to completion. Returns {:code :out :err}. Never raises on a
  nonzero exit."
  [argv &named cwd env input]
  (def opts @{:out :pipe :err :pipe})
  (when input (put opts :in :pipe))
  (when cwd (put opts :cd cwd))
  (when env (merge-into opts env))
  (def proc (os/spawn argv (if env :pe :p) opts))
  (when input
    (ev/write (proc :in) input)
    (ev/close (proc :in)))
  (def out @"")
  (def err @"")
  (ev/gather
    (ev/read (proc :out) :all out)
    (ev/read (proc :err) :all err))
  (def code (os/proc-wait proc))
  (os/proc-close proc)
  {:code code :out (string out) :err (string err)})

(defn- children-of [pid]
  (def r (try (run ["pgrep" "-P" (string pid)]) ([_] {:code 1 :out ""})))
  (if (zero? (r :code))
    (filter identity (map scan-number (string/split "\n" (string/trim (r :out)))))
    @[]))

(defn kill-tree
  "Kill PROC (an os/spawn process) and every process it started: a shell's
  children outlive a kill of the shell alone."
  [proc]
  (def pid (get proc :pid))
  (if windows?
    (when pid (try (run ["taskkill" "/T" "/F" "/PID" (string pid)]) ([_] nil)))
    (when pid
      (def all @[])
      (defn walk [p] (each c (children-of p) (array/push all c) (walk c)))
      (walk pid)
      (each c (reverse all) (try (os/execute ["kill" "-9" (string c)] :p) ([_] nil)))))
  (try (os/proc-kill proc) ([_] nil)))

(defn which [prog]
  (def path (or (os/getenv "PATH") ""))
  (def exts (if windows? ["" ".exe" ".cmd" ".bat"] [""]))
  (var found nil)
  (each d (string/split (if windows? ";" ":") path)
    (unless found
      (each e exts
        (def p (path-join d (string prog e)))
        (when (and (not found) (file? p)) (set found p)))))
  found)

# ------------------------------------------------------------------- tables

(defn get-path [x path] (reduce (fn [acc k] (when acc (get acc k))) x path))

(defn deep-merge
  "Merge B into a copy of A, recursing through tables and structs."
  [a b]
  (def out (if (dictionary? a) (table/clone (if (struct? a) (struct/to-table a) a)) @{}))
  (eachp [k v] (or b {})
    (def old (get out k))
    (put out k (if (and (dictionary? old) (dictionary? v)) (deep-merge old v) v)))
  out)

(defn distinct-by [f xs]
  (def seen @{})
  (def out @[])
  (each x xs
    (def k (f x))
    (unless (seen k) (put seen k true) (array/push out x)))
  out)

(defn levenshtein [a b]
  (def la (length a))
  (def lb (length b))
  (var prev (range (inc lb)))
  (for i 1 (inc la)
    (def cur @[i])
    (for j 1 (inc lb)
      (array/push cur (min (inc (get prev j)) (inc (get cur (dec j)))
                           (+ (get prev (dec j)) (if (= (get a (dec i)) (get b (dec j))) 0 1)))))
    (set prev cur))
  (get prev lb))

(defn did-you-mean [word candidates]
  (var best nil)
  (var score 3)
  (each c candidates
    (def d (levenshtein word c))
    (when (< d score) (set best c) (set score d)))
  best)

# ------------------------------------------------------------ connecting

# Janet through 1.43.1 mishandles a collection that runs while net/connect
# is pending: the connect callback takes the collector's mark event for
# "writable", schedules the fiber in the middle of the collection (the task
# queue can be reallocated under the marker, so live values go unmarked
# and are freed) and resumes it as connected before it is.  The build
# patches the runtime (patches/janet-net-connect-gc-mark.patch); this guard
# keeps a stock runtime safe too: no collection starts while a connect is
# pending.  Allocation meanwhile is bounded by the raised interval.
(var- connecting 0)
(var- saved-interval nil)

(defn connect
  "net/connect, with collection held off until the connection is made."
  [host port &opt kind]
  (when (zero? connecting)
    (set saved-interval (gcinterval))
    (gcsetinterval (* 1024 1024 1024)))
  (++ connecting)
  (defer (do (-- connecting)
           (when (zero? connecting) (gcsetinterval saved-interval)))
    (net/connect host port kind)))
