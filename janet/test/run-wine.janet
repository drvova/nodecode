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
# it, whichever they are.  Prints run.janet's summary.
#
# Environment: WINE (default wine64 on PATH, else /usr/lib/wine/wine64),
# WINEPREFIX (default build/windows/work/wineprefix), NODECODE_WINE_SECONDS
# (a file's bound, default 600).

(import /nodecode/json)
(import /nodecode/util)

(def windows-suite
  "The test files that run whole under wine."
  ["test-windows.janet" "test-term.janet"])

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
  (var pass 0)
  (var fail 0)
  (def failures @[])
  (each f chosen
    (eprint f)
    (def t0 (os/clock :monotonic))
    (def proc (os/spawn ["timeout" (string seconds) (wine) exe (string "test/" f)] :pe
                        (merge env {:out :pipe :err :pipe})))
    (def out @"")
    (def err @"")
    (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all err))
    (def code (os/proc-wait proc))
    (os/proc-close proc)
    (eprint err)
    (def line (last (filter |(string/has-prefix? "{" $) (util/lines (string/replace-all "\r" "" out)))))
    (def res (when line (try (json/decode line) ([_] nil))))
    (if res
      (do (+= pass (res "pass")) (+= fail (res "fail")) (array/concat failures (res "failures")))
      (do (++ fail) (array/push failures (string f ": crashed (exit " code ")\n" out))))
    (eprintf "  => %s in %.1fs" (if (and res (zero? (res "fail"))) "ok" "FAILED") (- (os/clock :monotonic) t0)))
  (print (string "\n" pass " checks passed, " fail " failed"))
  (each x failures (print "  - " x))
  (os/exit (if (zero? fail) 0 1)))
