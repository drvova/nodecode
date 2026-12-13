# test-windows.janet -- what the port does on Windows: the console's keys
# (input records, win32-input-mode), the clipboard's picture as Windows'
# own clipboard hands it over, and, run under Windows (test/run-wine.janet
# runs it under wine against the Windows build), the clipboard itself
# (a bitmap, PNG, files, text) and the turn's notice through Windows' own
# calls, junctions and the release
# layout's `current', the workspace journal, processes (detached, a
# successor in this process's place, job objects, pid checks), a rename over
# a file another process holds, the TLS context's system roots, the shell's
# refusal and the paths.  Off Windows the platform checks are skipped and
# said so; the key translation runs everywhere.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/sys)
(import /nodecode/term/terminal)
(import /nodecode/term/watchdog)
(import /nodecode/term/program)
(import /nodecode/term/input)
(import /nodecode/term/message :as msg)
(import /nodecode/workspace-journal :as journal)
(import /nodecode/update)
(import /nodecode/exec)
(import /nodecode/tui/composer)
(import /nodecode/paths)
(import /nodecode/tui/transcript/markdown)
(import /nodecode/image/facts)
(import /nodecode/image/fit)
(import /nodecode/notify)
(import /nodecode/config)
(import /nodecode/profiles)
(import /nodecode/http)
(import /test/mock)

(def home (scratch-home "windows"))

# --- the console's keys -----------------------------------------------------

(defn record
  "One INPUT_RECORD: a key event (TYPE 1) with DOWN, REPEAT, VK and UNIT, or
  another event type with nothing in it."
  [&named type down reps vk unit state]
  (def b (buffer/new-filled terminal/console-record-bytes 0))
  (defn u16 [at v] (put b at (band v 0xFF)) (put b (inc at) (band (brshift v 8) 0xFF)))
  (u16 0 (or type 1))
  (u16 4 (if (= down false) 0 1))
  (u16 8 (or reps 1))
  (u16 10 (or vk 0))
  (u16 14 (or unit 0))
  (u16 16 (or state 0))
  b)

(defn records [& rs] (buffer ;rs))

(deftest "console records carry the characters of key-down events"
  (check (= ["ab" nil] (terminal/console-records-text (records (record :unit 97) (record :unit 98))))
         "each key-down record is its character")
  (check (= ["a" nil] (terminal/console-records-text (records (record :unit 97) (record :unit 98 :down false))))
         "a release carries nothing")
  (check (= ["xxx" nil] (terminal/console-records-text (records (record :unit 120 :reps 3))))
         "a character repeats its record's repeat count")
  (check (= ["" nil] (terminal/console-records-text (records (record :type 2 :unit 97) (record :vk 16))))
         "a mouse record and a bare modifier carry nothing")
  (def [first-half pending] (terminal/console-records-text (records (record :unit 97) (record :unit 0xD83D))))
  (check (and (= "a" first-half) (= 0xD83D pending)) "a high surrogate waits for its low half")
  (check (= ["\xF0\x9F\x98\x80" nil] (terminal/console-records-text (records (record :unit 0xDE00)) pending))
         "the low half read in the next batch completes the character")
  (check (= ["\xC3\xA9" nil] (terminal/console-records-text (records (record :unit 0xE9)))) "UTF-8 out"))

(deftest "win32-input-mode keys go back into their legacy bytes"
  (check (= "\r" (terminal/win32-key-text 13 13 0)) "Enter is CR")
  (check (= "\e[13;2u" (terminal/win32-key-text 13 13 0x10)) "Shift+Enter is the kitty CSI 13;2u")
  (check (= "\n" (terminal/win32-key-text 13 13 0x08)) "Ctrl+Enter is LF")
  (check (= "\e\r" (terminal/win32-key-text 13 13 0x02)) "Alt+Enter is ESC CR")
  (check (= "\e[A" (terminal/win32-key-text 38 0 0)) "Up")
  (check (= "\e[1;5D" (terminal/win32-key-text 37 0 0x08)) "Ctrl+Left")
  (check (= "\eOP" (terminal/win32-key-text 112 0 0)) "F1 is SS3 P")
  (check (= "\e[1;2P" (terminal/win32-key-text 112 0 0x10)) "Shift+F1")
  (check (= "\e[3~" (terminal/win32-key-text 46 0 0)) "Delete")
  (check (= "\e[15;3~" (terminal/win32-key-text 116 0 0x02)) "Alt+F5")
  (check (= "\x7F" (terminal/win32-key-text 8 8 0)) "Backspace is DEL")
  (check (= "\x08" (terminal/win32-key-text 8 8 0x08)) "Ctrl+Backspace is BS")
  (check (= "\e[Z" (terminal/win32-key-text 9 9 0x10)) "Shift+Tab")
  (check (= "\ea" (terminal/win32-key-text 65 97 0x02)) "Alt+a is ESC a")
  (check (= "@" (terminal/win32-key-text 81 64 0x09)) "AltGr's composed character takes no ESC")
  (check (nil? (terminal/win32-key-text 32 32 0x08)) "Ctrl+Space sends nothing")
  (check (nil? (terminal/win32-key-text 16 0 0x10)) "a bare modifier sends nothing"))

(deftest "win32-input-mode reports in a batch"
  (def [t1 tail1 s1] (terminal/win32-input-text "a\e[13;28;13;1;16;1_b"))
  (check (and (= "a\e[13;2ub" t1) (= "" tail1) (nil? s1)) "a Shift+Enter report between plain text")
  (check (= "aaa" (first (terminal/win32-input-text "\e[65;30;97;1;0;3_"))) "a report repeats its count")
  (check (= "" (first (terminal/win32-input-text "\e[65;30;97;0;0;1_"))) "a release sends nothing")
  (def [t2 tail2] (terminal/win32-input-text "x\e[65;30;9"))
  (check (and (= "x" t2) (= "\e[65;30;9" tail2)) "a report cut at the batch's end leads the next")
  (check (= "a" (first (terminal/win32-input-text (string tail2 "7;1;0;1_")))) "and completes there")
  (check (= ["\e[" "" nil] (terminal/win32-input-text "\e[")) "Alt+[ at the end is passed on, not held")
  (check (= "\e[<0;3;4M" (first (terminal/win32-input-text "\e[<0;3;4M"))) "an SGR mouse report passes through")
  (def [_ _ high] (terminal/win32-input-text "\e[0;0;55357;1;0;1_"))
  (check (= 55357 high) "a high surrogate report waits")
  (check (= "\xF0\x9F\x98\x80" (first (terminal/win32-input-text "\e[0;0;56832;1;0;1_" high)))
         "its low half completes the character")
  (check (= "\xC3\xA9" (first (terminal/win32-input-text "\e[0;0;233;1;0;1_"))) "a character with no key")
  (def m (input/read-key (input/string-source (first (terminal/win32-input-text "\e[13;28;13;1;16;1_"))) true))
  (check (and (msg/is? m :key) (= :enter (m :code)) (= msg/mod-shift (m :mod)))
         "the decoder reads the translated Shift+Enter as Shift+Enter"))

(defn- le32 [v] (buffer/push-word @"" v))

(defn bitmap
  "A 2x1 BI_RGB 24-bit DIB, red then blue."
  []
  (buffer (le32 40) (le32 2) (le32 1) "\x01\x00\x18\x00" (le32 0) (le32 8) (le32 0) (le32 0) (le32 0) (le32 0)
          "\x00\x00\xff\xff\x00\x00\x00\x00"))

(deftest "the clipboard's picture as Windows' own clipboard hands it over"
  (def png (fit/pixels-png (fit/pixels 1 1 3 (buffer "\x01\x02\x03"))))
  (check (= ["image/png" (util/base64-encode png)] (composer/clipboard-picture [:png png])) "PNG bytes as they are")
  (check (= ["image/png" (util/base64-encode png)] (composer/clipboard-picture [:png (string png "\0\0\0\0")]))
         "clipboard memory's rounding cut off after IEND")
  (def [kind data] (composer/clipboard-picture [:dib (bitmap)]))
  (check (= "image/png" kind) "a bitmap goes as PNG")
  (def px (fit/png-pixels (util/base64-decode data)))
  (check (and (= 2 (px :width)) (= 1 (px :height)) (= "\xff\x00\x00\x00\x00\xff" (string (px :data))))
         "its pixels, red then blue")
  (def file (util/path-join home "copied.png"))
  (spit file png)
  (check (= ["image/png" (util/base64-encode png)]
            (composer/clipboard-picture [:files [(util/path-join home "notes.txt") file]]))
         "the first image file an Explorer copy names")
  (check (nil? (composer/clipboard-picture [:files [(util/path-join home "notes.txt")]])) "no image file, no picture")
  (check (nil? (composer/clipboard-picture nil)) "an empty clipboard"))

# --- the force-quit watchdog on the console ---------------------------------

(deftest "the watchdog finds Ctrl+C in the console's records"
  (check (= 1 (watchdog/console-ctrl-c-presses (records (record :vk 0x43 :unit 3 :state 0x08))))
         "the C key with Left Ctrl, its character 0x03")
  (check (= 1 (watchdog/console-ctrl-c-presses (records (record :vk 0x43 :state 0x04))))
         "Right Ctrl, no character: the C key still")
  (check (= 1 (watchdog/console-ctrl-c-presses (records (record :unit 3)))) "a character 0x03 alone")
  (check (= 1 (watchdog/console-ctrl-c-presses (records (record :vk 0x43 :unit 3 :state 0x08 :reps 4))))
         "a repeat count is one press")
  (check (zero? (watchdog/console-ctrl-c-presses
                  (records (record :vk 0x43 :unit 3 :state 0x08 :down false) (record :vk 0x43 :state 0x0A)
                           (record :vk 0x43 :unit 99) (record :type 2 :unit 3) (record :vk 0x11 :state 0x08))))
         "a release, Ctrl+Alt+C, a bare c, a mouse record and a bare Ctrl are none")
  (check (= 2 (watchdog/console-ctrl-c-presses
                (records (record :unit 97) (record :vk 0x43 :unit 3 :state 0x08) (record :vk 0x43 :unit 3 :state 0x08))))
         "two in a batch"))

(defn fake-console
  "A console the watchdog thread reads off Windows: records given on the
  thread channel FEED (:gone ends it), every write and mode it is told put
  on the thread channel LOG."
  [feed log]
  @{:records (fn [seconds]
               (if (pos? (ev/count feed))
                 (let [r (ev/take feed)] (unless (= r :gone) r))
                 (do (ev/sleep seconds) @"")))
    :write (fn [bytes] (ev/give log [:write (string bytes)]))
    :set-mode (fn [which mode] (ev/give log [:mode which mode]))
    :set-code-pages (fn [in-cp out-cp] (ev/give log [:code-pages in-cp out-cp]))})

(deftest "the watchdog thread reads the console and puts it back on a forced exit"
  (def feed (ev/thread-chan 64))
  (def log (ev/thread-chan 64))
  (def exited (ev/thread-chan 4))
  (defn taken [ch] (try (ev/with-deadline 2 (ev/take ch)) ([_] nil)))
  (def g (watchdog/start :console (fake-console feed log) :attributes [0x1F7 0x7 437 850]
                         :restore "RESTORE" :force-after 0.3 :window 1
                         :exit (fn [code] (ev/give exited code))))
  (check g "the guard starts on the console")
  (ev/give feed (records (record :unit 104) (record :unit 105) (record :type 2)))
  (check (= [1 "hi"] (watchdog/take-chunk g)) "the records' keys are forwarded as bytes, numbered")
  (ev/give feed (records ;(map |(record :unit $) "\e[13;28;13;1;16;1_")))
  (check (= [2 "\e[13;2u"] (watchdog/take-chunk g)) "a win32-input-mode report in records is its key's bytes")
  (ev/give feed (records (record :vk 0x43 :unit 3 :state 0x08)))
  (def [s1 k1] (watchdog/take-chunk g))
  (check (= "\x03" k1) "Ctrl+C is forwarded as the C0 byte the decoder reads")
  (ev/give feed (records (record :vk 0x43 :unit 3 :state 0x08)))
  (def [s2] (watchdog/take-chunk g))
  (watchdog/ack g s2)
  (check (nil? (try (ev/with-deadline 0.6 (ev/take exited)) ([_] nil))) "an acknowledged pair is the loop's")
  (ev/give feed (records ;(map |(record :unit $) "\e[67;46;3;1;8;1_\e[67;46;3;1;8;1_")))
  (def t0 (os/clock :monotonic))
  (watchdog/take-chunk g)
  (check (= watchdog/forced-exit-code (taken exited)) "two win32-input-mode Ctrl+C reports unacknowledged: forced")
  (check (< (- (os/clock :monotonic) t0) 0.7) "within the window")
  (check (= [[:write "RESTORE"] [:mode :in 0x1F7] [:mode :out 0x7] [:code-pages 437 850]]
            (tuple ;(seq [_ :range [0 4]] (taken log))))
         "the exit bytes to the console, then its modes and code pages as raw mode found them")
  (check (= :ended (watchdog/take-chunk g)) "the input ends with it")
  # A quit the shutdown never finishes, and a console that goes away.
  (def feed2 (ev/thread-chan 8))
  (def log2 (ev/thread-chan 8))
  (def g2 (watchdog/start :console (fake-console feed2 log2) :restore "Q" :force-after 0.3 :window 1
                          :exit (fn [code] (ev/give exited code))))
  (ev/give feed2 :gone)
  (check (= :ended (watchdog/take-chunk g2)) "the console gone, the input ends")
  (watchdog/arm-quit g2 "BYTES")
  (check (= watchdog/forced-exit-code (taken exited)) "an armed quit is forced all the same")
  (check (= [:write "BYTES"] (taken log2)) "with the program's bytes, no modes when none were saved")
  # Paused (a hand-over), the console is not read.
  (def feed3 (ev/thread-chan 8))
  (def g3 (watchdog/start :console (fake-console feed3 (ev/thread-chan 8)) :exit (fn [code] (ev/give exited code))))
  (watchdog/pause g3)
  (ev/give feed3 (records (record :unit 97)))
  (ev/sleep 0.1)
  (check (= 1 (ev/count feed3)) "paused, the records wait")
  (watchdog/resume g3)
  (check (= [1 "a"] (watchdog/take-chunk g3)) "resumed, they come")
  (watchdog/settle g3))

# --- Janet's sockets (patches/janet-windows-connectex.patch, -orphan-read) ----
# Both hold on every platform; on Windows they are the patched paths.

(deftest "a read cut off by its deadline loses nothing to the next read"
  (def s (net/listen "127.0.0.1" 0))
  (def [h p] (net/localname s))
  (ev/spawn (net/accept-loop s (fn [c] (ev/sleep 0.3) (:write c "first line\n")
                                 (ev/sleep 0.1) (:write c "second\n") (ev/sleep 0.3) (:close c))))
  (def c (net/connect h p))
  (def b @"")
  (check (= "timeout" (string (try (net/read c 100 b 0.1) ([e] e)))) "the timed read times out")
  (check (= "first line\n" (string (ev/with-deadline 5 (net/read c 100 b))))
         "the next read gets what arrived after the timeout")
  (check (= "second\n" (string (ev/with-deadline 5 (net/read c 100)))) "and the read after it what came next")
  (check (nil? (ev/with-deadline 5 (net/read c 100))) "then the end of the stream")
  (:close c)
  (:close s))

(deftest "two timed-out reads in a row, then the data"
  (def s (net/listen "127.0.0.1" 0))
  (def [h p] (net/localname s))
  (ev/spawn (net/accept-loop s (fn [c] (ev/sleep 0.4) (:write c "late\n") (ev/sleep 0.3) (:close c))))
  (def c (net/connect h p))
  (check (= "timeout" (string (try (net/read c 100 @"" 0.1) ([e] e)))) "the first times out")
  (check (= "timeout" (string (try (net/read c 100 @"" 0.1) ([e] e)))) "the second too")
  (check (= "late\n" (string (ev/with-deadline 5 (net/read c 100)))) "the third gets the data")
  (:close c)
  (:close s))

(deftest "connect runs on the event loop: refusals reported, connects side by side"
  (def probe (net/listen "127.0.0.1" 0))
  (def [h closed-port] (net/localname probe))
  (:close probe)
  (var ticks 0)
  (var connecting true)
  (ev/spawn (while connecting (ev/sleep 0.02) (++ ticks)))
  (def t0 (os/clock :monotonic))
  (def err (try (do (net/connect h closed-port) nil) ([e] (string e))))
  (def took (- (os/clock :monotonic) t0))
  (set connecting false)
  (check err "a refused connect raises")
  (check (or (< took 0.1) (> ticks 0)) "the loop kept running while the refusal came back")
  (def s (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname s))
  (ev/spawn (net/accept-loop s (fn [c] (:write c "hi") (:close c))))
  (def got (ev/chan 8))
  (for i 0 8 (ev/spawn (def c (net/connect h port)) (ev/give got (string (net/read c 2))) (:close c)))
  (check (all |(= "hi" $) (seq [_ :range [0 8]] (ev/with-deadline 10 (ev/take got)))) "eight connects at once all land")
  (:close s))

(deftest "a closed listener's port is free though a child outlives it"
  # patches/janet-windows-socket-no-inherit.patch: a socket is not handed to
  # spawned processes (SOCK_CLOEXEC's part on POSIX), so a child started
  # while a listener was open does not keep its port bound after it closes.
  (def s (net/listen "127.0.0.1" 0))
  (def [h p] (net/localname s))
  (def child (os/spawn [(dyn :executable) "-e" "(ev/sleep 5)"] :p))
  (ev/sleep 0.2)
  (:close s)
  (check (= :bound (try (do (:close (net/listen h p)) :bound) ([e] e))) "the port binds again")
  (check (try (do (:close (net/connect h p)) false) ([_] true)) "and nothing answers there")
  (os/proc-kill child true))

(deftest "requests cancelled in flight, their streams left to the collector"
  # A cancelled read stays in flight on Windows until its socket closes; its
  # stream is kept until then, so the completion never names a freed one.
  # Unpatched, these four alone in a script crashed janet.exe every time
  # under wine (the completion read a collected stream); here, among the
  # file's other tests, the heap may hide it, so this guards, not proves.
  (def m (mock/start))
  (def gate (ev/chan))
  (defn held [] @{:fn (fn [_] (ev/take gate) {:text "held"})})
  (each size [100 5000 70000 300000]
    (array/insert (m :script) 0 (held))
    (def f (ev/spawn (http/request {:method "POST" :url (string (m :url) "/v1/messages")
                                    :body (string/repeat "x" size)})))
    (ev/sleep 0.5)
    (check (= :suspended (fiber/status f)) (string "the " size "-byte request is held"))
    (ev/cancel f :stop)
    (ev/sleep 0.1))
  (array/clear (m :script))
  (array/push (m :script) {:text "after"})
  (def r (ev/with-deadline 10 (http/request {:method "POST" :url (string (m :url) "/v1/messages") :body "{}"})))
  (check (= 200 (r :status)) "a later request is answered")
  (for _ 0 4 (ev/give gate true))
  ((m :close)))

# --- Windows itself -----------------------------------------------------------

(defn windows-only [name f]
  (if util/windows?
    (deftest name (f))
    (eprint "  (skipped off Windows) " name)))

(def janet-exe (dyn :executable))
(def nodecode-exe (os/getenv "NODECODE_BIN"))

(windows-only "the platform reads as Windows"
  (fn []
    (check (= :windows (os/which)) "a mingw janet built with JANET_OS_NAME=windows says :windows")
    (check (= "\\" util/sep))
    (check (= 0.1 program/size-poll-seconds) "the console is measured every tenth of a second")
    (check (= "C:\\a\\b" (util/dirname "C:\\a\\b/c")) "dirname takes the last separator of either kind")
    (check (= "c" (util/basename "C:\\a/b\\c")))
    (check (string/find "\e[?9001h" (terminal/push-kitty-keyboard @"")) "win32-input-mode beside the kitty flags")
    (check (string/find "\e[?9001l" (terminal/pop-kitty-keyboard @"")))
    (check (empty? terminal/clipboard-helpers) "no helper program: Windows' own clipboard and OSC 52")))

(windows-only "the clipboard through Windows' own calls: a picture, files, text"
  (fn []
    (check (sys/clipboard-put :dib (bitmap)) "a bitmap put, as a screenshot key leaves it")
    (def [kind dib] (sys/clipboard-image))
    (check (= :dib kind) (string/format "read back as a bitmap: %j" kind))
    (def px (sys/dib-pixels dib))
    (check (and (= 2 (px :width)) (= "\xff\x00\x00\x00\x00\xff" (string (px :data)))) "its pixels")
    (def [media-type b64] (composer/read-clipboard-image-base64))
    (check (and (= "image/png" media-type) (deep= px (fit/png-pixels (util/base64-decode b64))))
           "the paste key's read: the bitmap as PNG")
    (def png (fit/pixels-png (fit/pixels 1 1 3 (buffer "\x09\x08\x07"))))
    (check (sys/clipboard-put :dib (bitmap) "PNG" png) "a bitmap and the registered PNG format, as a browser puts them")
    (check (= ["image/png" (util/base64-encode png)] (composer/read-clipboard-image-base64)) "PNG is preferred, as it is")
    (def file (util/path-join home "explorer copy.png"))
    (spit file png)
    (def wide (buffer ;(seq [c :in file] (string/from-bytes c 0))))
    # DROPFILES: pFiles 20, pt 0 0, fNC 0, fWide 1, then the paths, double-NUL ended.
    (def drop (buffer (le32 20) (le32 0) (le32 0) (le32 0) (le32 1) wide "\0\0\0\0"))
    (check (sys/clipboard-put :hdrop drop) "an Explorer file copy")
    (check (deep= [:files [file]] (sys/clipboard-image)) "its paths")
    (check (= ["image/png" (util/base64-encode png)] (composer/read-clipboard-image-base64)) "the file's picture")
    (check (sys/clipboard-set-text "héllo — 😀") "text put")
    (check (= "héllo — 😀" (sys/clipboard-text)) "read back as UTF-8, a surrogate pair whole")
    (check (nil? (sys/clipboard-image)) "text is no picture")
    (check (= "windows" (terminal/copy-text-command "copied")) "the copy command takes Windows' clipboard")
    (check (= "copied" (sys/clipboard-text)))))

(windows-only "a turn's notice is Windows' own: a notification-area balloon, no program"
  (fn []
    (check (nil? (notify/default-command "b")) "no argv: no PowerShell")
    (def shown @[])
    (def real-native notify/show-native)
    (def real-launch notify/launch)
    (set notify/show-native (fn [title body] (array/push shown [title body])))
    (set notify/launch (fn [argv] (error (string "launched " (string/format "%j" argv)))))
    (config/set-in! ["notify"] @{"scope" "all"})
    (def said (notify/turn-end @{"type" "turn.completed" "turn_id" "t-win" "session_id" "s-win"} true))
    (config/set-in! ["notify"] nil)
    (set notify/show-native real-native)
    (set notify/launch real-launch)
    (check (deep= @[["Nodecode" "Ready for input — s-win"]] shown) (string/format "the native notice, no launch: %j" shown))
    (check (= :desktop-notice (first said)))
    (def took (sys/desktop-notice "Nodecode" "Ready for input — test" 1))
    (check (boolean? took) "the shell answers whether it took the balloon")
    (eprint "    (the shell took the balloon: " took ")")
    (ev/sleep 1.5)
    (check (boolean? (sys/desktop-notice (string/repeat "t" 100) (string/repeat "😀" 300) 0.2))
           "a title and body past the balloon's room are cut at a whole character")))

(windows-only "paths: either separator, a drive, the cache under LOCALAPPDATA"
  (fn []
    (check (util/path-within? "C:\\w\\a\\b.txt" "C:\\w") "a step ends at a backslash")
    (check (util/path-within? "C:\\w/a" "C:\\w") "or a slash")
    (check (util/path-within? "C:\\x" "C:\\") "a drive's root keeps its own separator")
    (check (not (util/path-within? "C:\\wx" "C:\\w")) "a longer name is not beneath")
    (check (= (string (or (os/getenv "HOME") (os/getenv "USERPROFILE")) "\\notes") (util/expand-home "~\\notes"))
           "~\\ reads against the home, as ~/ does")
    (def saved-xdg (os/getenv "XDG_CACHE_HOME"))
    (os/setenv "XDG_CACHE_HOME" nil)
    (check (= (util/path-join (os/getenv "LOCALAPPDATA") "nodecode") (paths/cache-dir)) "the cache under LOCALAPPDATA")
    (os/setenv "XDG_CACHE_HOME" saved-xdg)
    (check (= "C:\\x\\y.png" (markdown/file-uri-path "file:///C:/x/y.png")) "a file: URI's path is native")
    (check (= "C:/x.png" (facts/target-path "file:///C:/x.png")) "an answer's file:///C:/ image is C:/")
    (check (= "C:/x.png" (facts/target-path "file://C:/x.png")) "and so is file://C:/")
    (def real (util/real-path home))
    (check (and real (util/dir? real)) (string "real-path names the folder: " real))
    (check (nil? (util/real-path (util/path-join home "nothing-here"))) "nothing there, no path")))

(windows-only "the console watchdog's native calls"
  (fn []
    (def present (sys/console-mode :in))
    (if (nil? present)
      (eprint "  (not checked: no console; under wine, run test/run-wine.janet on a terminal) " current)
      (do
        # In raw mode, as the guard reads it; what the console held is drained.
        (terminal/enter-raw-mode)
        (defer (terminal/exit-raw-mode)
          (sys/console-read)
          (def c (watchdog/native-console))
          (check ((c :present)) "a console is present")
          (def idle ((c :records) 0.05))
          # A focus or buffer-size record may come; no key does.
          (check (and idle (empty? (first (terminal/console-records-text idle))))
                 (string "nothing typed: no keys after the wait, "
                         (when idle (length idle)) " bytes of records"))
          (check (= 2 (sys/console-inject (records (record :unit 97) (record :vk 0x43 :unit 3 :state 0x08))))
                 "records put on the input as if typed")
          (check (= :ready (sys/console-wait 100)) "the wait sees them")
          (def got ((c :records) 0.05))
          (check (and got (= 1 (watchdog/console-ctrl-c-presses got))
                      (= "a\x03" (first (terminal/console-records-text got))))
                 "and they read back whole"))))))

(windows-only "no console here: the line-mode shell"
  (fn []
    # Under test the standard handles are pipes and, unless the tests run
    # on a terminal, no console is attached.
    (if (sys/console-mode :in)
      (eprint "  (not checked: a console is attached) " current)
      (do (check (not (terminal/terminal-present?)) "no console, no full-screen TUI")
        (check (= [80 24] (terminal/terminal-size)) "the size falls back to 80 by 24")))))

(def under-wine
  "The wine version test/run-wine.janet names, when it runs this file."
  (os/getenv "NODECODE_UNDER_WINE"))

(defn junctions-made?
  "Whether this system makes junctions.  Wine (9.0 at least) answers
  FSCTL_SET_REPARSE_POINT with ERROR_NOT_SUPPORTED (Windows error 50); only
  under wine is that a skip rather than a failure."
  []
  (def dir (util/path-join home "junction-probe"))
  (util/mkdirp (util/path-join dir "a"))
  (def made
    (try (do (sys/junction-create (util/path-join dir "j") (util/path-join dir "a")) true)
      ([e] (not (and under-wine (string/find "Windows error 50" (string e)))))))
  (util/rm-rf dir)
  made)

(defn junction-test
  "A Windows test that needs junctions: skipped, and said so, under a wine
  that cannot make them."
  [name f]
  (if (and util/windows? (not (junctions-made?)))
    (eprint "  (skipped: " under-wine " does not implement FSCTL_SET_REPARSE_POINT) " name)
    (windows-only name f)))

(junction-test "junctions: made, read, followed, removed as themselves"
  (fn []
    (def dir (util/path-join home "junctions"))
    (def a (util/path-join dir "a"))
    (def link (util/path-join dir "current"))
    (util/mkdirp a)
    (spit (util/path-join a "file.txt") "in a")
    (sys/junction-create link a)
    (check (= "in a" (string (slurp (util/path-join link "file.txt")))) "a file reads through the junction")
    (def target (sys/link-target link))
    (check (and target (= "a" (util/basename target))) (string "link-target names the folder: " target))
    (check (nil? (sys/link-target a)) "a plain folder is no link")
    (def final (sys/final-path (util/path-join link "file.txt")))
    (check (and final (string/has-suffix? "a\\file.txt" final)) (string "final-path follows it: " final))
    (util/rm-rf dir)
    (check (not (util/exists? dir)) "rm-rf takes the folder")
    (util/mkdirp a)
    (spit (util/path-join a "file.txt") "kept")
    (def holder (util/path-join home "holder"))
    (util/mkdirp holder)
    (sys/junction-create (util/path-join holder "into-a") a)
    (util/rm-rf holder)
    (check (= "kept" (string (slurp (util/path-join a "file.txt"))))
           "rm-rf removes a junction as itself, never what it names")))

(junction-test "the release layout's current is a junction"
  (fn []
    (def account (util/path-join home "account"))
    (util/mkdirp account)
    (def saved-home (os/getenv "HOME"))
    (os/setenv "HOME" account)
    (def root (update/release-directory))
    (each lbl ["aaaaaaa1" "bbbbbbb2"]
      (util/mkdirp (util/path-join root lbl))
      (spit (util/path-join root lbl "nodecode.exe") (slurp nodecode-exe)))
    (check (nil? (update/link-release "aaaaaaa1")) "a first link has no previous release")
    (check (= "aaaaaaa1" (update/current-label)) "current names it")
    (check (sys/link-target (util/path-join root "current")) "current is a junction")
    (check (= "aaaaaaa1" (update/link-release "bbbbbbb2")) "linking again answers the release it named")
    (check (= "bbbbbbb2" (update/current-label)))
    (def r (util/run [(util/path-join root "current" "nodecode.exe") "--version"]))
    (check (string/has-prefix? "nodecode " (r :out)) "the executable runs through current")
    (check (util/dir? (util/path-join root "aaaaaaa1")) "the release current named before is kept")
    (os/setenv "HOME" saved-home)))

(windows-only "the workspace journal counts what moved"
  (fn []
    (def ws (util/path-join home "workspace"))
    (util/mkdirp (util/path-join ws ".git"))
    (util/mkdirp (util/path-join ws "store"))
    (spit (util/path-join ws "a.txt") "one")
    (def e0 (journal/epoch ws :ignored ["store"]))
    (check (= 0 e0) "a fresh journal stands at 0")
    (check (= e0 (journal/epoch ws)) "nothing moved, the same epoch")
    (spit (util/path-join ws "a.txt") "two")
    (ev/sleep 0.2)
    (def e1 (journal/epoch ws))
    (check (> e1 e0) "a write moves it")
    (spit (util/path-join ws ".git" "index") "x")
    (spit (util/path-join ws "store" "obj") "y")
    (ev/sleep 0.2)
    (check (= e1 (journal/epoch ws)) "writes under .git and the snapshot storage do not")
    (util/mkdirp (util/path-join ws "sub"))
    (spit (util/path-join ws "sub" "b.txt") "deep")
    (ev/sleep 0.2)
    (check (> (journal/epoch ws) e1) "the whole tree is watched")
    (check (nil? (journal/epoch (util/path-join home "no-such-folder"))) "no folder, no journal")))

(windows-only "processes: detached, in this process's place, and a tree ended whole"
  (fn []
    (check (util/pid-live? (os/getpid)) "this process is live")
    (check (not (util/pid-live? 4000000)) "no such process")
    (def log (util/path-join home "detached.log"))
    (def pid (sys/spawn-detached [nodecode-exe "--version"] log))
    (check (pos? pid) "a detached child has a pid")
    (check (wait-until |(string/has-prefix? (util/slurp-or log "") "nodecode ") 20)
           "its output lands in the log")
    # A successor in this process's place: a child janet runs nodecode
    # --version through run-in-place and is gone, its successor answering on
    # the same stdout.
    (def r (util/run [janet-exe "-e"
                      (string/format "(import /nodecode/util) (util/run-in-place [%j \"--version\"])" nodecode-exe)]))
    (check (string/find "runs in this process's place as process" (r :out)) (string "the exec says so: " (r :out)))
    (check (zero? (r :code)) "and exits 0")
    (check (wait-until |(string/find "nodecode " (util/slurp-or log "")) 5))
    # A job object holds the tree: the grandchild dies with it.
    (def proc (util/enroll (os/spawn [janet-exe "-e"
                                      (string/format "(def p (os/spawn [%j \"-e\" \"(ev/sleep 60)\"] :p)) (print (p :pid)) (flush) (ev/sleep 60)" janet-exe)]
                                     :p {:out :pipe})))
    (def line @"")
    (ev/with-deadline 20 (while (not (string/find "\n" line)) (ev/read (proc :out) 64 line)))
    (def grandchild (scan-number (util/trim line)))
    (check (and grandchild (util/pid-live? grandchild)) "the grandchild runs")
    (util/kill-tree proc)
    (try (os/proc-wait proc) ([_] nil))
    (check (wait-until |(not (util/pid-live? grandchild)) 10) "kill-tree ends the job: the grandchild too")))

(windows-only "a profile's folders copy in this process"
  (fn []
    (def from (util/path-join home "rc-from"))
    (util/mkdirp (util/path-join from "sub" "deeper"))
    (spit (util/path-join from "sub" "f.txt") "copied")
    (spit (util/path-join from "sub" "deeper" "g.bin") (string/repeat "\x00\xFF" 70000))
    (def to (util/path-join home "rc-to"))
    (util/copy-tree from to)
    (check (= "copied" (util/slurp-or (util/path-join to "sub" "f.txt"))) "the tree arrives")
    (check (= (string/repeat "\x00\xFF" 70000) (util/slurp-or (util/path-join to "sub" "deeper" "g.bin")))
           "a file past one 64 KiB piece, byte for byte")
    (check (= "copied" (util/slurp-or (util/path-join to "sub" "f.txt"))) "nothing left behind")))

(junction-test "a junction inside a copied folder is copied as a junction"
  (fn []
    (def target (util/path-join home "rc-target"))
    (util/mkdirp target)
    (spit (util/path-join target "t.txt") "through the junction")
    (def link (util/path-join home "rc-linked"))
    (util/mkdirp link)
    (sys/junction-create (util/path-join link "j") target)
    (def to (util/path-join home "rc-linked-to"))
    (util/copy-tree link to)
    (check (sys/link-target (util/path-join to "j")) "the copy is a junction again")
    (check (= "through the junction" (util/slurp-or (util/path-join to "j" "t.txt")))
           "reaching the same folder")))

(windows-only "the desktop opener, the process table and file times are Win32's"
  (fn []
    (check (nil? (sys/open-argv "https://example.com")) "Windows opens through no program")
    (check (false? (sys/shell-open (util/path-join home "no-such-file.nodecode-test")))
           "ShellExecuteExW refuses a file that is not there")
    (check (nil? (sys/open-target (util/path-join home "no-such-file.nodecode-test")))
           "and open-target says it could not")
    (def clip (sys/clipboard-image))
    (check (or (nil? clip) (and (tuple? clip) (index-of (first clip) [:png :files :dib])))
           (string/format "the clipboard answers a picture or nothing: %j" clip))
    (each [channels data] [[3 "\xff\x00\x00\x00\x00\xff"] [4 "\xff\x00\x00\x80\x00\x00\xff\xff"]]
      (def png (sys/pixels-png 2 1 channels data))
      (def px (and png (fit/png-pixels png)))
      (check (and px (= 2 (px :width)) (= 1 (px :height)) (= channels (px :channels)) (= data (string (px :data))))
             (string/format "WIC writes %d-channel pixels as a PNG that reads back the same: %j" channels px)))
    (def f (util/path-join home "stamped.txt"))
    (spit f "x")
    (def t (sys/modified f))
    (check (< (math/abs (- t (os/time))) 120) (string "a fresh file's time is now: " t))
    (check (nil? (sys/modified (util/path-join home "nothing-here"))) "nothing there, no time")
    # A tree no job holds: the process table is walked from its root.
    (def proc (os/spawn [janet-exe "-e"
                         (string/format "(def p (os/spawn [%j \"-e\" \"(ev/sleep 60)\"] :p)) (print (p :pid)) (flush) (ev/sleep 60)" janet-exe)]
                        :p {:out :pipe}))
    (def line @"")
    (ev/with-deadline 20 (while (not (string/find "\n" line)) (ev/read (proc :out) 64 line)))
    (def grandchild (scan-number (util/trim line)))
    (check (and grandchild (sys/pid-live? grandchild)) "the grandchild runs")
    (check (>= (sys/pid-kill-tree (proc :pid)) 2) "the walk ends the child and the grandchild")
    (try (os/proc-wait proc) ([_] nil))
    (check (wait-until |(not (sys/pid-live? grandchild)) 10) "the grandchild is gone")
    (check (zero? (sys/pid-kill-tree (os/getpid))) "never this process")))

# --- win-native-rest: what else POSIX reached alone ---------------------------

(deftest "a file's identity, links followed, on every platform"
  (def dir (util/path-join home "identity"))
  (util/mkdirp dir)
  (spit (util/path-join dir "a") "a")
  (spit (util/path-join dir "b") "b")
  (def a (util/file-identity (util/path-join dir "a")))
  (check (and a (not (empty? a))) (string "a file has one: " a))
  (check (= a (util/file-identity (util/path-join dir "a"))) "the same each time")
  (check (not= a (util/file-identity (util/path-join dir "b"))) "two files have two")
  (check (util/file-identity dir) "so has a folder")
  (check (not= (util/file-identity dir) (util/file-identity home)) "two folders have two")
  (check (nil? (util/file-identity (util/path-join dir "none"))) "nothing there has none")
  (util/rm-rf dir))

(windows-only "the console's control events are the port's own to take"
  (fn []
    (def armed (sys/console-ctrl-arm 100))
    (check (boolean? armed) "arming answers whether the handler took")
    (check (= [] (sys/console-ctrl-take)) "nothing came")
    (sys/console-ctrl-done)
    (sys/console-ctrl-disarm)
    (check (= [] (sys/console-ctrl-take)) "disarmed, nothing is counted")
    (when (sys/windows-stdin-kind)
      (check (nil? (sys/console-read-line)) "standard input that is no console reads no console line"))))

(windows-only "links: a folder's always, a file's where Windows grants one"
  (fn []
    (def dir (util/path-join home "links"))
    (def a (util/path-join dir "a"))
    (util/mkdirp a)
    (spit (util/path-join a "file.txt") "in a")
    (def [linked made] (protect (util/link-folder a (util/path-join dir "to-a"))))
    (if (and under-wine (not linked))
      (eprint "  (skipped: " under-wine " makes neither a junction nor a folder's symbolic link) " made)
      (do
        (check (= made (util/path-join dir "to-a")) (string "a folder is linked: " made))
        (check (util/link? made) "and is a link")
        (check (not (util/link? a)) "a plain folder is not")
        (check (= "a" (util/basename (string/trimr (util/read-link made) "\\/"))) (string "read-link names it: " (util/read-link made)))
        (check (= "in a" (string (slurp (util/path-join made "file.txt")))) "a file reads through it")
        (util/rm-rf made)
        (check (and (not (util/exists? made)) (util/file? (util/path-join a "file.txt"))) "rm-rf takes the link, not the folder")))
    (def f (util/link-file (util/path-join a "file.txt") (util/path-join dir "file-link")))
    (if f
      (check (= "in a" (string (slurp f))) "a file's link reads through")
      (eprint "  (Windows grants no unprivileged symbolic link here: Developer Mode is off) a file's link"))
    (util/rm-rf dir)))

(deftest "paths compare as the platform's file system does"
  (check (util/path-within? "/a/b/c" "/a/b") "a path beneath its folder")
  (check (not (util/path-within? "/a/bc" "/a/b")) "a sibling sharing a prefix is not beneath")
  (check (util/same-path? "/a/b/" "/a/b") "a trailing separator aside")
  (if util/windows?
    (do
      (check (util/path-within? "c:/Users/Ann/x.txt" "C:\\users\\ann") "Windows: case and separator ignored")
      (check (util/same-path? "C:\\Work" "c:/work") "the same folder however written")
      (check (util/absolute? "\\\\server\\share\\x") "a share is absolute"))
    (do
      (check (not (util/path-within? "/A/b" "/a")) "POSIX: case is kept")
      (check (= "/a/B" (util/path-key "/a/B")) "a key is the path itself"))))

(windows-only "owner-only files and folders, Windows' per-user folders"
  (fn []
    (def dir (util/path-join home "private"))
    (util/mkdirp dir)
    (util/owner-only! dir 8r700)
    (def f (util/path-join dir "secret"))
    (spit f "s")
    (util/owner-only! f 8r600)
    (check-mode dir 8r700 "a folder admits its owner alone")
    (check-mode f 8r600 "a file admits its owner alone")
    (check (= "s" (string (slurp f))) "and its owner still reads it")
    (def plain (util/path-join home "plain"))
    (spit plain "p")
    (check (not= true (sys/owner-only? plain)) "a file not made private keeps its folder's list")
    (check (util/absolute? (util/home-dir)) (string "the home is a folder: " (util/home-dir)))
    (check (sys/known-folder :local-app-data) "LocalAppData is known")
    (check (sys/known-folder :roaming-app-data) "RoamingAppData is known")
    (check (sys/known-folder :profile) "the profile is known")
    (check (util/dir? (util/temp-dir)) (string "the temporary folder is there: " (util/temp-dir)))
    (util/rm-rf dir)))

(windows-only "a rename over a file waits out its reader"
  (fn []
    (def p (util/path-join home "held.txt"))
    (util/write-atomic p "first")
    (util/write-atomic p "second")
    (check (= "second" (string (slurp p))) "write-atomic replaces a file in one rename")
    (def held (file/open p :r))
    (ev/spawn (ev/sleep 0.3) (file/close held))
    (util/write-atomic p "third")
    (check (= "third" (string (slurp p))) "and waits for a reader that holds it")))

(windows-only "TLS takes Windows' system roots; the shell is Git for Windows'"
  (fn []
    (check (sys/tls-context) "a verifying context loads the system stores")
    (if (exec/windows-shell)
      (do
        (check (string/has-suffix? "sh.exe" (exec/windows-shell)) "Git for Windows' sh.exe")
        (check (string/find "hi there" (string (exec/sh "echo hi there" :directory home))) "a command runs through it"))
      (check (string/find "install Git for Windows" (try (exec/sh "echo hi") ([e] (string e))))
             "no Git for Windows: the shell is refused with the fix"))))

(windows-only "stdin read on a thread is this process's own: a child it starts never waits on the pipe"
  (fn []
    # A synchronous pipe serializes its I/O: a child that inherited the pipe
    # being read blocked in its start-up until the next line came.
    (def code ```
(import /nodecode/stdin)
(import /nodecode/util)
(def lines (stdin/lines nil))
(ev/sleep 1)
(def r (try (ev/with-deadline 20 (util/run [(dyn :executable) "-e" "(print :child-ran)"])) ([e] {:out (string "timed out: " e)})))
(print (string/trim (r :out)))
(flush)
(print "got " (ev/take lines))
(flush)
```)
    (def p (os/spawn ["janet" "-e" code] :p {:in :pipe :out :pipe :err :pipe :cd (os/cwd)}))
    (def out @"")
    (ev/spawn (while (ev/read (p :out) 4096 out)))
    (ev/spawn (while (ev/read (p :err) 4096 out)))
    (check (wait-until |(string/find "child-ran" out) 30)
           (string "the child ran with no line sent: " out))
    (ev/write (p :in) "a line\r\n")
    (check (wait-until |(string/find "got a line" out) 20) (string "and the line still reaches the reader: " out))
    (ev/close (p :in))
    (check (= 0 (ev/with-deadline 20 (os/proc-wait p))) (string out))))

(finish)
