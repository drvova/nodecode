# harness.janet -- the test suite's few helpers: named tests, checks, a
# scratch home per test file, the mock provider wired into a config.
#
# SPDX-License-Identifier: MIT

(import /nodecode/util)
(import /nodecode/sys)
(import /nodecode/json)
(import /nodecode/store)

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

(defn console-attached
  "True on Windows when this process has a console (a CI runner's, hidden),
  after printing that WHAT is not checked: there a shell has its terminal,
  as a process with a controlling tty has on POSIX, and a check of the
  shell with none cannot run.  False elsewhere, and with no console."
  [what]
  (when (and util/windows? (truthy? (try (sys/console-mode :out) ([_] nil))))
    (eprint "  (not checked: a console is attached) " current ": " what)
    true))

(defn check-owner-only
  "Windows: check that PATH admits its owner alone -- a protected access
  list of one entry, this user's (util/owner-only!) -- what 0600 and 0700
  are on POSIX.  Wine keeps no access lists on its files: there the check is
  skipped, saying so."
  [path msg]
  (def r (try (sys/owner-only? (string path)) ([_] nil)))
  (if (and (not= true r) (os/getenv "NODECODE_UNDER_WINE"))
    (eprint "  (not checked under " (os/getenv "NODECODE_UNDER_WINE") ") " current ": "
            (or msg "owner-only") " -- wine keeps no access list on a file")
    (check (= true r) (or msg (string path " admits its owner alone")))))

(defmacro check-mode
  "Check that PATH's permission bits are MODE (8r600, ...).  On Windows,
  which keeps no POSIX modes, 8r600 and 8r700 are checked as owner-only
  access lists (check-owner-only); any other mode is skipped, saying so."
  [path mode &opt msg]
  ~(if (and util/windows? ,(truthy? (index-of mode [8r600 8r700])))
     (,check-owner-only ,path ,msg)
     (unless (,not-on-windows ,(or msg (string/format "mode %o" mode))
               "Windows keeps no POSIX modes")
       (check (= ,mode (band 8r777 (os/stat ,path :int-permissions))) ,msg))))

(defmacro deftest [name & body]
  ~(do
     (set current ,name)
     # NODECODE_TEST_TRACE: each test named as it starts, so a process that
     # dies in one (no summary, no line) says which.
     (when (os/getenv "NODECODE_TEST_TRACE") (eprint "  > " ,name) (eflush))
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

(var- built-cache nil)
(defn built-version
  "The version the nodecode under test (bin) says it is: what the build
  worked out, never a number written here."
  []
  (or built-cache
      (set built-cache
           (let [r (util/run [;(bin) "--version"])]
             (if-let [m (peg/match ~(* "nodecode " (<- (some (if-not :s 1)))) (r :out))]
               (first m)
               (error (string "no version from " (string/join (bin) " ") ": " (r :out) (r :err))))))))

(defn other-version
  "A version as long as VERSION and not equal to it: its first character
  changed, so a copy of a build's image patched with it is otherwise byte for
  byte the build."
  [version]
  (def c (if (= (chr "1") (version 0)) "2" "1"))
  (string c (string/slice version 1)))

(defn stop-log
  "The session log of the open store ST can be written no more, as when its
  disk is gone. => a function that makes it writable again."
  [st]
  (def path (st :path))
  (when (st :out) (file/close (st :out)))
  (put st :path (string path ".gone/history.jsonl"))
  (fn [] (put st :path path)))

(defn wait-until [f &opt seconds]
  (def deadline (+ (os/clock :monotonic) (or seconds 10)))
  (var v nil)
  (while (and (not (set v (f))) (< (os/clock :monotonic) deadline)) (ev/sleep 0.05))
  v)

(defn serving-port
  "The port STORE-PATH's organism serves once something answers there,
  waited for up to SECONDS (20); nil when none does.  .owner can name a
  port -- or a predecessor's -- before the gateway listens, and a slow
  machine connects in between."
  [store-path &opt seconds]
  (wait-until (fn []
                (when-let [port (and (store/owned-elsewhere? store-path) (get (store/read-owner store-path) "port"))
                           c (try (util/connect "127.0.0.1" port) ([_] nil))]
                  (net/close c)
                  port))
              (or seconds 20)))
