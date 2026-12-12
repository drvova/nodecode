# run-wine.janet -- the test files under wine, against the Windows build.
#   janet test/run-wine.janet [NAME ...]
#
# SPDX-License-Identifier: MIT
#
# Run on Linux after tools/build-windows.sh: each test file runs, in a
# process of its own, under the Windows janet.exe in build/windows/ (wine),
# importing the port's source and build/ncsys.dll, with NODECODE_BIN naming
# build/windows/nodecode.exe -- so what a test starts as `nodecode` is the
# Windows executable.  With no NAME it runs the files `windows-suite` names:
# the ones whose every check holds on Windows (PORTING.md, "Windows", says
# which files are left out and why); NAME runs the files whose name holds
# it, whichever they are.  Prints run.janet's summary.  MinGit, when
# build-windows.sh has unpacked it, is the tests' Git for Windows; after each
# file the prefix's wineserver is stopped (`wineserver -k'), which ends what
# the file left running under wine and nothing else.
#
# Environment: WINE (default wine64 on PATH, else /usr/lib/wine/wine64),
# WINEPREFIX (default build/windows/work/wineprefix), NODECODE_WINE_SECONDS
# (a file's bound, default 600).

(import /nodecode/json)
(import /nodecode/util)

(def windows-suite
  "The test files whose every check holds under wine (PORTING.md, \"Windows\",
  names the others and why)."
  ["test-activity.janet" "test-api-control.janet" "test-cache-warming.janet"
   "test-cell-cyber-security.janet" "test-cell-experience.janet"
   "test-cell-guard.janet" "test-cell-prs.janet" "test-cell-qa.janet"
   "test-cell-slack.janet" "test-cell-telegram.janet" "test-cells.janet"
   "test-channel-boards.janet" "test-core.janet" "test-cron-wake.janet"
   "test-crypto.janet" "test-evolve.janet" "test-footprint.janet"
   "test-knowledge.janet" "test-loop-guard.janet" "test-mls.janet"
   "test-provider.janet" "test-registry.janet" "test-sandbox.janet"
   "test-secrets.janet" "test-session-import.janet" "test-side.janet"
   "test-term.janet"
   "test-tui-animate.janet" "test-tui-cell-panels.janet"
   "test-tui-images.janet" "test-tui-lanes.janet"
   "test-tui-models-backup.janet" "test-tui-select.janet"
   "test-tui-sessions-tree.janet" "test-tui-slash.janet"
   "test-tui-theme.janet" "test-turn.janet" "test-usage.janet"
   "test-websocket.janet" "test-windows.janet"])

(defn- wine []
  (or (os/getenv "WINE") (util/which "wine64") "/usr/lib/wine/wine64"))

(defn main [_ & only]
  (def root (os/cwd))
  (def exe (util/path-join root "build/windows/janet.exe"))
  (unless (and (util/file? exe) (util/file? (util/path-join root "build/windows/nodecode.exe"))
               (util/file? (util/path-join root "build/ncsys.dll")))
    (eprint "run-wine: build the Windows executable first: tools/build-windows.sh")
    (os/exit 2))
  (def files (sort (filter |(and (string/has-prefix? "test-" $) (string/has-suffix? ".janet" $)) (os/dir "test"))))
  (def chosen (if (empty? only) windows-suite (filter (fn [f] (some |(string/find $ f) only)) files)))
  (def env (merge (os/environ)
                  {"WINEPREFIX" (or (os/getenv "WINEPREFIX") (util/path-join root "build/windows/work/wineprefix"))
                   "WINEDLLOVERRIDES" "mscoree,mshtml="
                   "WINEDEBUG" (or (os/getenv "WINEDEBUG") "-all")
                   "NODECODE_SERVICE_MANAGER" "none"
                   "NODECODE_BIN" (util/path-join root "build/windows/nodecode.exe")
                   # Names wine to the tests, which skip what wine cannot do.
                   "NODECODE_UNDER_WINE" (string/trim ((util/run [(wine) "--version"]) :out))}))
  # Git for Windows (build-windows.sh's MinGit): git.exe, and busybox as
  # sh.exe, on the Windows PATH wine gives its programs.
  (def mingit (util/path-join root "build/windows/work/mingit"))
  (when (util/file? (util/path-join mingit "mingw64/bin/sh.exe"))
    (put env "WINEPATH" (string/join (map |(string "Z:" (string/replace-all "/" "\\" (util/path-join mingit $)))
                                          ["cmd" "mingw64/bin"])
                                     ";")))
  # Wine 9 aborts at start with TMPDIR set ("free(): invalid pointer").
  (each k ["TMPDIR" "TMP" "TEMP"] (put env k nil))
  (def seconds (or (scan-number (or (os/getenv "NODECODE_WINE_SECONDS") "")) 600))
  (def wineserver (util/path-join (util/dirname (wine)) "wineserver"))
  (def capture (util/path-join root "build/windows/work/test-output"))
  (util/mkdirp capture)
  (var pass 0)
  (var fail 0)
  (def failures @[])
  (each f chosen
    (eprint f)
    (def t0 (os/clock :monotonic))
    # Into files, not pipes: a process the test leaves running under wine
    # would hold a pipe open past the test's end.
    (def out-path (string capture "/" f ".out"))
    (def err-path (string capture "/" f ".err"))
    (def code
      (with [o (file/open out-path :wb)]
        (with [e (file/open err-path :wb)]
          (def proc (os/spawn ["timeout" (string seconds) (wine) exe (string "test/" f)] :pe
                              (merge env {:out o :err e})))
          (os/proc-wait proc))))
    # What the test left running in this prefix ends with its wineserver.
    (try (util/run [wineserver "-k"] :env env) ([_] nil))
    (def out (string (slurp out-path)))
    (eprint (slurp err-path))
    (def line (last (filter |(string/has-prefix? "{" $) (util/lines (string/replace-all "\r" "" out)))))
    (def res (when line (try (json/decode line) ([_] nil))))
    (if res
      (do (+= pass (res "pass")) (+= fail (res "fail")) (array/concat failures (res "failures")))
      (do (++ fail) (array/push failures (string f ": crashed (exit " code ")\n" out))))
    (eprintf "  => %s in %.1fs" (if (and res (zero? (res "fail"))) "ok" "FAILED") (- (os/clock :monotonic) t0)))
  (print (string "\n" pass " checks passed, " fail " failed"))
  (each x failures (print "  - " x))
  (os/exit (if (zero? fail) 0 1)))
