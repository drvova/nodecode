# harness.janet -- the test suite's few helpers: named tests, checks, a
# scratch home per test file, the mock provider wired into a config.
#
# SPDX-License-Identifier: MIT

(import /nodecode/util)
(import /nodecode/json)

# Hermetic: no test asks the real service manager for a gateway unit.
(os/setenv "NODECODE_SERVICE_MANAGER" "none")
# A test has no terminal: the shells it drives are the line shell on their
# stdin, which a process with no terminal runs only when asked (main.janet).
(os/setenv "NODECODE_LINE_SHELL" "1")

(def results @{:pass 0 :fail 0 :failures @[]})
(var current "")

(defn scratch-home
  "A fresh, empty home for this test file, exported as NODECODE_HOME."
  [name]
  (def root (or (os/getenv "NODECODE_TEST_ROOT") "/tmp/nodecode-tests"))
  (def h (util/path-join root (string name "-" (os/getpid))))
  (util/rm-rf h)
  (util/mkdirp h)
  (os/setenv "NODECODE_HOME" h)
  # The warm launch cache lives under the account's cache directory: a
  # test's organisms keep theirs inside the scratch home.
  (os/setenv "XDG_CACHE_HOME" (util/path-join h "cache"))
  # Hermetic: no models.dev fetch from tests.
  (os/setenv "NODECODE_MODELS_CATALOG_URL" "")
  # Hermetic: no provider listing or Models API GET from tests that do not
  # name a listing cache.
  (os/setenv "NODECODE_PROVIDER_MODELS_CACHE" "")
  # Hermetic: no cells hub index read from tests that do not stand one up.
  (os/setenv "NODECODE_HUB_INDEX" "")
  (os/setenv "NODECODE_COMMUNITY_INDEX" "")
  h)

(defn write-config [home cfg]
  (spit (util/path-join home "config.jsonc") (json/encode cfg 2)))

(defn mock-config [home url &opt dialect extra]
  (write-config home (merge {"general" {"default_model" {"provider" "mock" "model" "m1" "effort" "off"}}
                             "providers" {"mock" {"sdk" (or dialect "anthropic") "base_url" url "api_key" "k"}}}
                            (or extra {}))))

(defmacro check
  "Record whether X is truthy, naming the check by MSG."
  [x &opt msg]
  ~(let [ok (try ,x ([e] (eprint "  raised: " e) false))]
     (if ok
       (++ (results :pass))
       (do (++ (results :fail))
         (array/push (results :failures) (string current ": " ,(or msg (string/format "%j" x))))
         (eprint "  FAIL " current ": " ,(or msg (string/format "%j" x)))))))

(defn not-on-windows
  "True on Windows, after printing that WHAT is not checked there and WHY
  (a skipped check is said, never passed in silence); false elsewhere."
  [what why]
  (when util/windows?
    (eprint "  (not checked on Windows) " current ": " what " -- " why)
    true))

(defmacro check-mode
  "Check that PATH's permission bits are MODE (8r600, ...), except on
  Windows, which keeps no POSIX modes (upstream sets none there): there the
  check is skipped, saying so."
  [path mode &opt msg]
  ~(unless (,not-on-windows ,(or msg (string/format "mode %o" mode))
             "Windows keeps no POSIX modes, and upstream sets none there")
     (check (= ,mode (band 8r777 (os/stat ,path :int-permissions))) ,msg)))

(defmacro deftest [name & body]
  ~(do
     (set current ,name)
     (def t0 (os/clock :monotonic))
     (try (do ,;body)
       ([e f]
         (++ (results :fail))
         (array/push (results :failures) (string ,name ": raised " e))
         (eprint "  FAIL " ,name " raised: " e)
         (debug/stacktrace f e "    ")))
     (eprint (string/format "  %-48s %6.0f ms" ,name (* 1000 (- (os/clock :monotonic) t0))))))

(defn finish []
  (print (json/encode {"pass" (results :pass) "fail" (results :fail) "failures" (results :failures)}))
  (os/exit (if (zero? (results :fail)) 0 1)))

(defn bin
  "The argv that runs nodecode: the built binary, else the source."
  []
  (def b (or (os/getenv "NODECODE_BIN") (util/path-join (os/cwd) "build/nodecode")))
  (if (util/file? b) [b] ["janet" (util/path-join (os/cwd) "nodecode/main.janet")]))

(defn wait-until [f &opt seconds]
  (def deadline (+ (os/clock :monotonic) (or seconds 10)))
  (var v nil)
  (while (and (not (set v (f))) (< (os/clock :monotonic) deadline)) (ev/sleep 0.05))
  v)
