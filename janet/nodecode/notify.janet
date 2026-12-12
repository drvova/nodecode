# notify.janet -- a desktop notice when a turn ends.
#
# SPDX-License-Identifier: MIT
#
# Port of src/gateway/notify.lisp.  The `notify' section of config.jsonc
# (declared in settings.janet) turns it on by being there: COMMAND the argv
# to spawn, {title} and {body} filled into every word -- notify-send under
# the app name when unset, osascript's notice on a Mac, Windows' own
# notification-area balloon (a toast on Windows 10 and 11, through
# native/ncsys.c's desktop-notice; no program is started), a toast through
# Windows PowerShell under WSL, whose Linux has no call into Windows' shell
# -- and SCOPE, attached (the default: only when a client
# received the turn's end) or all.  A turn that completed says "Ready for
# input -- LABEL", one that failed "Turn failed -- LABEL: its first line";
# a cancelled turn is silent.  One notice a turn; a command that cannot
# start is said once, as a warning notice.
#
# Retention: none -- the last turn notified, in memory.

(import ./util)
(import ./config)
(import ./organism)
(import ./store)
(import ./sys)

(def- wsl-toast
  `$d = { param($s) [Text.Encoding]::UTF8.GetString([Convert]::FromBase64String($s)) }
$m = [Windows.UI.Notifications.ToastNotificationManager, Windows.UI.Notifications, ContentType = WindowsRuntime]
$x = $m::GetTemplateContent([Windows.UI.Notifications.ToastTemplateType]::ToastText02)
$t = $x.GetElementsByTagName('text')
[void]$t.Item(0).AppendChild($x.CreateTextNode((& $d '%s')))
[void]$t.Item(1).AppendChild($x.CreateTextNode((& $d '%s')))
$m::CreateToastNotifier('{1AC14E77-02E7-4E5D-B744-2EB1AE5198B7}\WindowsPowerShell\v1.0\powershell.exe').Show([Windows.UI.Notifications.ToastNotification]::new($x))`)

(def state
  "The turn the last notice popped for (a republished end must not pop
  twice) and whether a launch's failure was said."
  @{:turn nil :failure-said false})

(defn- utf16le [text]
  # TEXT (UTF-8) as UTF-16LE bytes, the encoding -EncodedCommand reads.
  (def out @"")
  (var i 0)
  (def b (string text))
  (while (< i (length b))
    (def c (b i))
    (def [cp n] (cond (< c 0x80) [c 1]
                      (< c 0xE0) [(bor (blshift (band c 0x1F) 6) (band (get b (+ i 1) 0) 0x3F)) 2]
                      (< c 0xF0) [(bor (blshift (band c 0x0F) 12) (blshift (band (get b (+ i 1) 0) 0x3F) 6)
                                       (band (get b (+ i 2) 0) 0x3F)) 3]
                      [(bor (blshift (band c 0x07) 18) (blshift (band (get b (+ i 1) 0) 0x3F) 12)
                            (blshift (band (get b (+ i 2) 0) 0x3F) 6) (band (get b (+ i 3) 0) 0x3F)) 4]))
    (defn unit [u] (buffer/push-byte out (band u 0xFF) (band (brshift u 8) 0xFF)))
    (if (< cp 0x10000) (unit cp)
      (let [v (- cp 0x10000)] (unit (+ 0xD800 (brshift v 10))) (unit (+ 0xDC00 (band v 0x3FF)))))
    (+= i n))
  out)

(defn host
  "This platform, :wsl for Linux under Windows' subsystem (its kernel
  release names Microsoft), where the desktop is Windows'."
  []
  (def p (os/which))
  (if (and (= p :linux)
           (string/find "microsoft" (string/ascii-lower (or (util/slurp-or "/proc/sys/kernel/osrelease") ""))))
    :wsl
    p))

(defn default-command
  "The argv an operator who named none gets for BODY on HOST; nil on
  Windows, where the notice is Windows' own call (`show-native')."
  [body &opt on]
  (case (or on (host))
    :windows nil
    :wsl ["powershell.exe" "-NoProfile" "-NonInteractive" "-EncodedCommand"
          (util/base64-encode (utf16le (string/format wsl-toast (util/base64-encode "Nodecode")
                                                      (util/base64-encode body))))]
    :macos ["osascript" "-e" "on run argv"
            "-e" "display notification (item 2 of argv) with title (item 1 of argv)"
            "-e" "end run" "{title}" "{body}"]
    ["notify-send" "--app-name=Nodecode" "{title}" "{body}"]))

(var launch
  "(fn [argv]): spawn ARGV with no stdio and never wait on it -- a fiber of
  its own reaps it. A test stands in."
  (fn [argv]
    (def null (if util/windows? "NUL" "/dev/null"))
    (def sink (file/open null :w))
    (def proc (try (os/spawn argv :p {:in sink :out sink :err sink})
                ([e] (file/close sink) (error e))))
    (file/close sink)
    (ev/spawn (try (os/proc-wait proc) ([_] nil)))))

(var show-native
  "(fn [title body]): Windows' own notice of TITLE and BODY, a balloon from
  the notification area that Windows 10 and 11 show as a toast; raises
  when the shell does not take it. A test stands in."
  (fn [title body]
    (unless (sys/desktop-notice title body)
      (error "the Windows shell took no notification-area notice"))))

(defn settings
  "The notify section's settings, {:command :scope}, or nil when it is
  not there or is turned off."
  []
  (def t (try (config/get-in ["notify"]) ([_] nil)))
  (when (and (dictionary? t) (not= false (t "enabled")))
    {:command (let [c (t "command")] (when (and (indexed? c) (not (empty? c))) (map string c)))
     :scope (or (t "scope") "attached")}))

(defn turn-end
  "Pop the desktop notice for EV, a fact let out to the clients, when it is
  a turn's end the notify section asks for; DELIVERED is whether a client
  received it. => the argv launched ([:desktop-notice TITLE BODY] for
  Windows' own notice), or nil."
  [ev delivered]
  (try
    (when (index-of (ev "type") ["turn.completed" "turn.failed"])
      (when-let [s (settings)]
        (when (and (or delivered (= "all" (s :scope)))
                   (not= (ev "turn_id") (state :turn)))
          (put state :turn (ev "turn_id"))
          (def sid (ev "session_id"))
          (def cwd (when-let [st (organism/state :store) rec (store/session st sid)] (rec "cwd")))
          (def who (if (util/blank? cwd) sid (util/basename (string/trimr cwd "/"))))
          (def p (or (ev "payload") {}))
          (def detail (string (or (p "detail") (p "error") "")))
          (def body (if (= "turn.failed" (ev "type"))
                      (string "Turn failed — " who ": " (let [l (util/first-line detail)] (if (> (length l) 120) (string/slice l 0 120) l)))
                      (string "Ready for input — " who)))
          (if-let [command (or (s :command) (default-command body))]
            (let [argv (map |(string/replace-all "{body}" body (string/replace-all "{title}" "Nodecode" $))
                            command)]
              (launch argv)
              argv)
            (do (show-native "Nodecode" body)
              [:desktop-notice "Nodecode" body])))))
    ([e]
      (unless (state :failure-said)
        (put state :failure-said true)
        (organism/notice (string "notify: " e) :level :warning))
      nil)))
