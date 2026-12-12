# run-wine.janet -- the test files under wine, against the Windows build.
#   janet test/run-wine.janet [NAME ...]
#
# SPDX-License-Identifier: MIT
#
# Run on Linux after tools/build-windows.sh: each test file runs, in a
# process of its own, under the Windows janet.exe in build/windows/ (wine),
# importing the port's source and build/ncsys.dll, with NODECODE_BIN naming
# build/windows/nodecode.exe -- so what a test starts as `nodecode` is the
# Windows executable.  With no NAME it runs every test file but those
# `windows-excluded` names, each with why (PORTING.md, "Windows", says the
# same); NAME runs the files whose name holds it, whichever they are.
# Prints run.janet's summary.  MinGit, when
# build-windows.sh has unpacked it, is the tests' Git for Windows; after each
# file the prefix's wineserver is stopped (`wineserver -k'), which ends what
# the file left running under wine and nothing else.  Run on a terminal
# (or under script(1)), each file has a console, wine's over that terminal:
# the console checks (test-windows' native console calls, test-term's
# process wedged under the watchdog) need one and say so when there is none.
#
# Environment: WINE (default wine64 on PATH, else /usr/lib/wine/wine64),
# WINEPREFIX (default build/windows/work/wineprefix), NODECODE_WINE_SECONDS
# (a file's bound, default 600).

(import /nodecode/json)
(import /nodecode/util)

(def windows-excluded
  "The test files left out of the default run, each with why: what wine 9.0
  or MinGit lacks, or what Windows itself does otherwise (PORTING.md,
  \"Windows\", says the same).  Every other file runs, every check held."
  {"test-backup.janet" "wine's robocopy is a stub (exit 16 for any copy): a profile's folders are not copied"
   "test-tui-home-commands.janet" "/profile copies with wine's stub robocopy; /backup runs tar, which wine has not"
   "test-channel-cards.janet" "its voice note is encoded with ffmpeg, not on wine's PATH"
   "test-discord-voice.janet" "Ogg Opus through ffmpeg, not on wine's PATH"
   "test-channel-peers.janet" "the promote script takes flock, which MinGit's busybox has not"
   "test-import.janet" "its SQLite fixtures are written by python3, not on wine's PATH"
   "test-cell-team.janet" "a team folder holds ./log and LOG, one file where names ignore case"})

(defn windows-suite
  "Every test file but those `windows-excluded` names."
  []
  (sort (seq [f :in (os/dir "test")
              :when (and (string/has-prefix? "test-" f) (string/has-suffix? ".janet" f)
                         (nil? (windows-excluded f)))]
          f)))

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
  (def chosen (if (empty? only) (windows-suite) (filter (fn [f] (some |(string/find $ f) only)) files)))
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
  # The Windows janet.exe is the tests' `janet' (an MCP fixture, a helper).
  (def mingit (util/path-join root "build/windows/work/mingit"))
  (def win-dirs @[(util/path-join root "build/windows")])
  (when (util/file? (util/path-join mingit "mingw64/bin/sh.exe"))
    (array/concat win-dirs (map |(util/path-join mingit $) ["cmd" "mingw64/bin"])))
  (put env "WINEPATH" (string/join (map |(string "Z:" (string/replace-all "/" "\\" $)) win-dirs) ";"))
  # Wine gives every test the same few pids, so each file gets a test root
  # of its own, emptied first: no scratch home is one an earlier file left.
  # It is named from its drive (Z: is wine's /), as every Windows path is,
  # and kept as short as the suite's own (/tmp/nodecode-tests): a test that
  # draws a path into a fixed width expects one about that long.
  (def roots (string "/tmp/ncw-" (os/getpid)))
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
    (def test-root (util/path-join roots (string (index-of f chosen))))
    (util/rm-rf test-root)
    (util/mkdirp test-root)
    (def code
      (with [o (file/open out-path :wb)]
        (with [e (file/open err-path :wb)]
          # In the foreground: on a terminal, wine's console reads it, and
          # from a background process group that read would stop the test.
          (def proc (os/spawn ["timeout" "--foreground" (string seconds) (wine) exe (string "test/" f)] :pe
                              (merge env {"NODECODE_TEST_ROOT" (string "Z:" test-root) :out o :err e})))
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
  (util/rm-rf roots)
  (print (string "\n" pass " checks passed, " fail " failed"))
  (each x failures (print "  - " x))
  (os/exit (if (zero? fail) 0 1)))
