# run-windows.janet -- the test files on Windows itself, against the
# Windows build: what test/run-wine.janet does under wine, on a Windows
# machine (GitHub's windows runners, .github/workflows/janet-windows.yml).
#   build\windows\janet.exe test\run-windows.janet [--shard I/N] [NAME ...]
#
# SPDX-License-Identifier: MIT
#
# Run from janet/ after build/windows/janet.exe, build/windows/nodecode.exe
# and build/ncsys.dll are in place (tools/build-windows.sh, or the
# workflow's artifact).  Each test file runs in a process of its own under
# that janet.exe -- the tests' `janet' -- with NODECODE_BIN naming
# nodecode.exe and a test root of its own, bounded by
# NODECODE_WINDOWS_SECONDS (default 900).  With no NAME it runs every test
# file but run-wine's `windows-excluded`; NAME runs the files whose name
# holds it; --shard I/N takes the I-th of N even slices (1-based) of that
# list.  Each file's output lands in build/windows-tests/.  Prints
# run.janet's summary; exits 1 when any check failed.

(import /nodecode/json)
(import /nodecode/util)
(import /test/run-wine :as wine)

(defn- shard-of [files spec]
  (if-let [[i n] (when spec (map scan-number (string/split "/" spec)))]
    (seq [[k f] :pairs files :when (= (dec i) (% k n))] f)
    files))

(defn- logs-under
  "Every *.log file under DIR, at any depth."
  [dir]
  (def found @[])
  (defn walk [d]
    (each n (try (os/dir d) ([_] []))
      (def p (util/path-join d n))
      (case (os/stat p :mode)
        :directory (walk p)
        :file (when (string/has-suffix? ".log" n) (array/push found p)))))
  (walk dir)
  found)

(defn main [_ & args]
  (def root (os/cwd))
  (def exe (util/path-join root "build/windows/janet.exe"))
  (def bin (util/path-join root "build/windows/nodecode.exe"))
  (unless (and (util/file? exe) (util/file? bin) (util/file? (util/path-join root "build/ncsys.dll")))
    (eprint "run-windows: build/windows/janet.exe, build/windows/nodecode.exe and build/ncsys.dll are needed")
    (os/exit 2))
  (var shard nil)
  (def only @[])
  (var i 0)
  (while (< i (length args))
    (if (= "--shard" (args i))
      (do (set shard (get args (inc i))) (+= i 2))
      (do (array/push only (args i)) (++ i))))
  (def files (sort (filter |(and (string/has-prefix? "test-" $) (string/has-suffix? ".janet" $)) (os/dir "test"))))
  (def chosen (shard-of (if (empty? only) (wine/windows-suite) (filter (fn [f] (some |(string/find $ f) only)) files))
                        shard))
  (def seconds (or (scan-number (or (os/getenv "NODECODE_WINDOWS_SECONDS") "")) 900))
  (def capture (util/path-join root "build/windows-tests"))
  (util/mkdirp capture)
  (def roots (util/path-join (util/temp-dir) (string "ncwin-" (os/getpid))))
  # build\windows first on PATH: janet.exe is the tests' `janet'.  Windows
  # spells it Path: that entry is the one changed, never a second beside it
  # (a child would see two, and os/getenv the other).
  (def environ (os/environ))
  (def path-key (or (find |(= "PATH" (string/ascii-upper $)) (keys environ)) "PATH"))
  (def env (merge environ
                  {path-key (string (util/path-join root "build" "windows") ";" (os/getenv "PATH" ""))
                   "NODECODE_SERVICE_MANAGER" "none"
                   "NODECODE_TEST_TRACE" "1"
                   "NODECODE_BIN" bin}))
  (var pass 0)
  (var fail 0)
  (def failures @[])
  (eprint "run-windows: " (length chosen) " files" (if shard (string ", shard " shard) ""))
  (each f chosen
    (eprint f)
    (def t0 (os/clock :monotonic))
    (def out-path (util/path-join capture (string f ".out")))
    (def err-path (util/path-join capture (string f ".err")))
    (def test-root (util/path-join roots (string (index-of f chosen))))
    (util/rm-rf test-root)
    (util/mkdirp test-root)
    # Pipes, read as the test writes them (a full pipe would stall it):
    # Windows will not take a plain file as a child's stream here.  When
    # the test ends, or its bound passes, its job ends with all it left
    # running, which lets go of the pipes.
    (def proc (util/enroll (os/spawn [exe (string "test/" f)] :pe
                                     (merge env {"NODECODE_TEST_ROOT" test-root :out :pipe :err :pipe}))))
    (def out-buf @"")
    (def err-buf @"")
    (def drained (ev/chan 2))
    (each [s b] [[(proc :out) out-buf] [(proc :err) err-buf]]
      (ev/go (fn [] (try (ev/read s :all b) ([_] nil)) (ev/give drained true))))
    (def code (try (ev/with-deadline seconds (os/proc-wait proc)) ([_] :timeout)))
    (util/kill-tree proc)
    (when (= code :timeout) (try (os/proc-wait proc) ([_] nil)))
    (try (ev/with-deadline 30 (ev/take drained) (ev/take drained)) ([_] nil))
    (util/release proc)
    (spit out-path out-buf)
    (spit err-path err-buf)
    # The logs a test's processes left (an organism's own), kept beside its
    # output: what a process that died there said.
    (each lp (logs-under test-root)
      (def name (string/replace-all "\\" "_" (string/replace-all "/" "_" (string/slice lp (inc (length test-root))))))
      (try (spit (util/path-join capture (string f "." name)) (slurp lp)) ([_] nil)))
    (def out (string out-buf))
    (eprint err-buf)
    (def line (last (filter |(string/has-prefix? "{" $) (util/lines (string/replace-all "\r" "" out)))))
    (def res (when line (try (json/decode line) ([_] nil))))
    (if res
      (do (+= pass (res "pass")) (+= fail (res "fail")) (array/concat failures (res "failures")))
      (do (++ fail) (array/push failures (string f ": crashed (" (if (= code :timeout) (string "past " seconds " s") (string "exit " code)) ")\n" out))))
    (eprintf "  => %s in %.1fs" (if (and res (zero? (res "fail"))) "ok" "FAILED") (- (os/clock :monotonic) t0)))
  (try (util/rm-rf roots) ([_] nil))
  (print (string "\n" pass " checks passed, " fail " failed"))
  (each x failures (print "  - " x))
  (os/exit (if (zero? fail) 0 1)))
