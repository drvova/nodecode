# exec.janet -- the model's one tool, `eval`, and the helpers inside it.
#
# SPDX-License-Identifier: MIT
#
# An eval runs a cell of Janet forms in the eval environment, in a fiber of
# its own on the event loop.  The call waits up to yield_time_ms; a cell
# still running then continues in the background and the call answers
# {"status":"running","eval_id":N}.  It is never killed by that timeout.
# Its exit is reported to the session (the turn loop wakes the session with
# it), and (eval-status N) / (eval-await N) read it meanwhile.

(import ./util)
(import ./json)
(import ./registry)
(import ./evolve)
(import ./layer)
(import ./paths)
(import ./image/media)
(import ./image/fit)
(import ./image/facts)

(def limits
  @{:result-chars 32000
    :sh-output-chars 1000000
    :default-yield-ms 30000
    :max-yield-ms 600000})

(def state @{:next-id 0 :evals @{}})

(defn ctx [] (or (dyn :nc/ctx) (error "no eval context: this helper runs inside eval")))

(defn- session-cwd [] (or (get (dyn :nc/ctx) :cwd) (os/cwd)))

(defn- session-folder
  "The session's folder for a command run in it, refused when it is not
  there any more, naming the move that brings its sessions to where it went
  (upstream's ambient-session-directory :present): a folder renamed on disk
  strands every session recorded in it, and the spawn's error named the
  program, never the folder."
  []
  (def cwd (session-cwd))
  (when (get (dyn :nc/ctx) :cwd)
    (when-let [why (util/folder-refusal cwd)]
      (error (string "this session's folder cannot be worked in: " why ". If it moved, "
                     "(move-sessions " (describe (let [t (string/trimr cwd "/")] (if (empty? t) "/" t)))
                     " \"NEW-FOLDER\") moves every session recorded there; :directory runs one command elsewhere."))))
  cwd)

(defn- resolve [p] (util/resolve-path (string p) (session-cwd)))

(defn receipt
  "(receipt verb source &opt family) -- stamp what a verb was asked to do on
  the running call's result, under its metadata's \"calls\" (upstream's
  RECEIPT): the transcript names the call by it -- `Read src/x.janet',
  `Searched 'peg'' -- whatever computed the arguments.  A cell's own verb
  names its FAMILY (read, search, list, fetch, recall, poll, wait, edit,
  write, image, define, command).  Outside an eval it does nothing."
  [verb source &opt family]
  (when-let [c (dyn :nc/ctx)]
    (unless (c :calls) (put c :calls @[]))
    (array/push (c :calls) (merge {"verb" (string verb)}
                                  (if (nil? source) {} {"source" (if (number? source) source (string source))})
                                  (if family {"family" (string family)} {}))))
  nil)

# ------------------------------------------------------------------ helpers

(defn $
  "($ \"name\") -- one entry of the call's strings, exact."
  [name]
  (def strings (or (get (dyn :nc/ctx) :strings) {}))
  (def v (get strings (string name)))
  (when (nil? v) (error (string "no strings entry named " name "; the call carried: "
                                (string/join (map string (keys strings)) ", "))))
  v)

(def windows-shell
  "The sh.exe a Windows organism runs command strings through: util/windows-shell."
  util/windows-shell)

(def- shell-argv util/shell-argv)

(defn sh
  "(sh \"cmd\") runs cmd through sh -c in the session's folder; (sh [\"git\" \"status\"])
  runs an argv with no shell. Returns stdout and stderr merged, with [exit N]
  when the status is not 0. :directory runs it elsewhere."
  [cmd &named directory]
  (receipt "sh" (if (indexed? cmd) (string/join (map |(util/shell-word (string $)) cmd) " ") cmd))
  (def cwd (if directory (resolve directory) (session-folder)))
  (def [r w] (os/pipe))
  (def proc (util/enroll (os/spawn (shell-argv cmd) :p {:in :pipe :out w :err w :cd cwd})))
  (ev/close w)
  (ev/close (proc :in))
  (def out @"")
  (def cap (limits :sh-output-chars))
  (var killed false)
  (var exited false)
  (defer (do (unless exited (util/kill-tree proc))
             (try (os/proc-close proc) ([_] nil))
             (util/release proc)
             (ev/close r))
    (while (and (not killed) (ev/read r 65536 out))
      (when (> (length out) cap)
        (set killed true)
        (util/kill-tree proc)))
    (def code (os/proc-wait proc))
    (set exited true)
    # The call reads as failed when its value is a command that failed.
    (when-let [c (dyn :nc/ctx)] (put c :last-sh-exit code))
    (def text (string (if killed (string (buffer/slice out 0 cap) "\n[output past " cap " characters; the command was killed]") out)))
    (if (zero? code) text (string text (if (string/has-suffix? "\n" text) "" "\n") "[exit " code "]"))))

(defn read-file
  "(read-file path) -- the file's text."
  [path]
  (receipt "read-file" path)
  (string (slurp (resolve path))))

(defn- reload-if-live
  "A write to a file this process loads from (a cell or the layer) puts its
  definitions live at once."
  [p]
  (when (and (string/has-suffix? ".janet" p)
             (string/has-prefix? (util/resolve-path (paths/cells-dir)) p))
    (def [ok err] (try (do (evolve/load-text (slurp p)) [true nil]) ([e] [false e])))
    (if ok (string "live here: " (util/basename p))
      (string "not live: " err))))

(registry/defl written-file
  "Told that the file at P was written by write-file or edit: what that
  made live, as the call's words, or nil to let the default say (a cell's
  or the layer's .janet file is loaded).  A made cell hooks it to reload
  itself and commit its folder."
  [p]
  nil)

(defn write-file
  "(write-file path text) -- writes the whole file, creating parent folders."
  [path text]
  (receipt "write-file" path)
  (def p (resolve path))
  (util/mkdirp (util/dirname p))
  (spit p text)
  (def live (or (written-file p) (reload-if-live p)))
  (string "wrote " p " (" (length text) " bytes)" (if live (string "; " live) "")))

(defn edit
  "(edit path old new) -- replaces the one occurrence of old. Zero or several
  occurrences is an error."
  [path old new]
  (receipt "edit" path)
  (def p (resolve path))
  (def text (string (slurp p)))
  (def n (util/count-occurrences text old))
  (case n
    0 (error (string "edit: the text to replace does not occur in " p))
    1 nil
    (error (string "edit: the text to replace occurs " n " times in " p "; give more context")))
  (def i (string/find old text))
  (spit p (string (string/slice text 0 i) new (string/slice text (+ i (length old)))))
  (def live (or (written-file p) (reload-if-live p)))
  (string "edited " p (if live (string "; " live) "")))

(registry/defl look-refusal
  "Why the model SESSION-ID's turns run on cannot be shown an image, or nil.
  eval-verbs.janet hooks it with the session's target: a model models.dev says
  reads text only is refused (upstream's MODEL-READS-IMAGES-P gate); one
  the catalog does not know is tried."
  [session-id]
  nil)

(defn look
  "(look path) -- show yourself the image file at PATH (PNG, JPEG, GIF or
  WebP, by its bytes) and answer a one-line receipt. The image is attached
  to the turn and reaches you at the next round, after this call's result;
  it leaves the window when the turn ends while the receipt stays. An image
  past 2000 pixels a side or a provider's bytes reaches you shrunk
  (`fit-image`), and the receipt says to what, so crop a part with sh first
  when its detail matters."
  [path]
  (receipt "look" path)
  (def p (resolve path))
  (def ceiling (fit/limits :read-max-bytes))
  (def size (try (os/stat p :size) ([e] (error (string "look: cannot read " p ": " e)))))
  (def b (try (with [f (file/open p :rb)] (file/read f (if (> size ceiling) (min size 16) size)))
           ([e] (error (string "look: cannot read " p ": " e)))))
  (def media (media/media-type (or b "")))
  (unless media
    (error (string "look: " p " is not an image this verb can show: its bytes open no PNG, JPEG, GIF or WebP")))
  (when-let [why (look-refusal (get (ctx) :session-id))] (error why))
  (when (> size ceiling)
    (error (string "look: " p " is " (fit/commas size) " bytes, over the " (fit/commas ceiling)
                   "-byte ceiling one image may take; shrink it first")))
  (def [sent sent-type sent-width sent-height]
    (try (fit/fit-image b)
      ([e] (error (string "look: " p " cannot be shown: " (fit/unfit-reason e) "; shrink or convert it first")))))
  (def c (ctx))
  (unless (c :attachments) (put c :attachments @[]))
  (array/push (c :attachments) {:type "image" :media_type sent-type :data (util/base64-encode sent)})
  # The picture's fact rides the call's result as its "image" (upstream's
  # display-fact): a channel card shows the pictures its turn looked at.
  (put c :image (facts/image-fact p b))
  (def dims (media/dimensions b))
  (string "[image: " p ", " media (if dims (string " " (dims 0) "x" (dims 1)) "") ", "
          (fit/commas (length b)) " bytes"
          (if (= sent b) ""
            (string ", sent shrunk to " sent-type " " sent-width "x" sent-height ", " (fit/commas (length sent)) " bytes"))
          "; shown to you from the next round until this turn ends]"))

# ------------------------------------------------------------------ patch

(defn- replace-subform
  "[FORM with every subform deep= OLD replaced by NEW, how many there were]."
  [old new form]
  (var n 0)
  (defn walk [x]
    (cond
      (deep= x old) (do (++ n) new)
      (tuple? x) (let [t (tuple/slice (map walk x))]
                   (if (= :brackets (tuple/type x)) (tuple/brackets ;t) t))
      (array? x) (map walk x)
      (struct? x) (struct ;(mapcat (fn [[k v]] [(walk k) (walk v)]) (pairs x)))
      (table? x) (table ;(mapcat (fn [[k v]] [(walk k) (walk v)]) (pairs x)))
      x))
  (def out (walk form))
  [out n])

(defn- comment-outside-strings?
  "Whether TEXT, Janet source, carries a # comment outside every string."
  [text]
  (var in nil)
  (var i 0)
  (var found false)
  (def n (length text))
  (while (and (not found) (< i n))
    (def c (get text i))
    (cond
      (= in 34) (cond (= c 92) (++ i) (= c 34) (set in nil))
      (= in 96) (when (= c 96) (set in nil))
      (= c 34) (set in 34)
      (= c 96) (set in 96)
      (= c 92) (++ i)
      (= c 35) (set found true))
    (++ i))
  found)

(defn kept-body
  "A layer file's text without the header lines it opens with."
  [text]
  (def ls (string/split "\n" text))
  (def start (or (find-index |(not (string/has-prefix? "# " $)) ls) (length ls)))
  (string/trim (string/join (slice ls start) "\n")))

(defn- source-text [form] (util/truncate (string/format "%j" form) 400))

(defn patch-definition
  "The function behind patch: NAME's kept definition with its one subform
  OLD replaced by NEW, evaluated and kept again. Answers NAME."
  [name old new]
  (receipt "patch" (string name))
  (def path (layer/path-for name))
  (unless (util/file? path)
    (error (string name " has no kept definition to patch; eval the whole definition instead")))
  (def text (kept-body (string (slurp path))))
  (def forms (try (parse-all text) ([e] (error (string name "'s kept definition does not read: " e)))))
  (unless (= 1 (length forms))
    (error (string name " has " (length forms) " kept forms; eval the one you mean whole")))
  (def form (forms 0))
  (when (comment-outside-strings? text)
    (error (string name "'s kept definition carries # prose a patch would erase; (edit "
                   (string/format "%j" path) " old new) changes its file")))
  (when (deep= old form)
    (error (string (source-text old) " is the whole of " name "; eval the new definition itself")))
  (def [patched occurrences] (replace-subform old new form))
  (cond
    (zero? occurrences)
    (error (string (source-text old) " is not a subform of " name "'s kept definition, which reads:\n"
                   (util/truncate text 400)))
    (> occurrences 1)
    (error (string (source-text old) " occurs " occurrences " times in " name
                   "; give a larger subform that names one place")))
  (def new-text (string/format "%j" patched))
  (def c (ctx))
  (evolve/eval-form (evolve/rewrite patched new-text c))
  (print "[patched " name "]")
  name)

(defn patch
  "(patch name old new) -- change one subform of NAME's kept definition and
  keep the result: OLD, written as it stands in the definition, is replaced
  by NEW -- both forms, neither evaluated -- and the patched definition is
  evaluated and kept again, as if written whole.  Zero occurrences errors
  showing the definition, several error with the count: widen OLD until it
  names one place."
  [name old new]
  (patch-definition name old new))

(defn- quote-patch
  "A snippet's top-level (patch name old new), its three forms quoted, so
  none is evaluated.  A function, not a macro, in the shared environment:
  a macro named patch would capture every cell's local `patch'."
  [form]
  (if (and (tuple? form) (= 'patch (get form 0)) (= 4 (length form)))
    (tuple 'patch ;(map |(tuple 'quote $) (slice form 1)))
    form))

# ------------------------------------------------------------- formatting

(defn text-block
  "TEXT, a string with a newline in it, as the model reads a file (upstream's
  TEXT-BLOCK): a header naming it as text with its size, then the text itself,
  no quotes and no escapes -- an escaped OLD pasted into (edit ...) would not
  match."
  [text]
  (def n (count |(= 10 $) text))
  (def lines (+ n (if (= 10 (last text)) 0 1)))
  (string "[text: " (fit/commas lines) " line" (if (= 1 lines) "" "s") ", "
          (fit/commas (util/char-count text)) " characters]\n" text))

(defn- multi-line-text? [x] (and (bytes? x) (not (symbol? x)) (not (keyword? x)) (string/find "\n" x)))

(defn show [x &opt full]
  (cond
    (and full (multi-line-text? x)) (text-block (string x))
    full (string/format "%m" x)
    (util/first-line (string/format "%q" x))))

(defn- format-result [ev]
  (def out @"")
  (each r (or (ev :receipts) []) (buffer/push out r "\n"))
  (def printed (ev :output))
  (when (pos? (length printed))
    (buffer/push out (util/truncate (string printed) 16000))
    (unless (string/has-suffix? "\n" (string printed)) (buffer/push out "\n")))
  (def vals (ev :values))
  # Upstream's shape: one form that succeeds gives its bare value; otherwise
  # each evaluated form gives a "=> value" line.
  (if (and (= 1 (ev :form-count)) (= 1 (length vals)) (not (ev :error)))
    (buffer/push out (show (vals 0) true) "\n")
    (eachp [i v] vals
      (buffer/push out "=> " (show v (= i (dec (length vals)))) "\n")))
  (when-let [err (ev :error)] (buffer/push out err "\n"))
  (util/truncate (string/trimr (string out)) (limits :result-chars)))

# ------------------------------------------------------- watched snippets
# A snippet that only read stays open (upstream engine/turn.lisp's watched
# snippets): its last form is run again after each later snippet of its
# session that reached outside the image, and the model sees it again only
# when its value changed, as [watched FORM: OLD -> NEW].  Nothing marks a
# snippet to watch: its last form is watched when it finished inside
# watch-seconds and inside its eval call, printed whole inside watch-size,
# names something that can change (a binding beyond Janet's own), and calls
# only known memory reads (watch-read-operators) -- so no verb, no file,
# no process, no assignment, no definition.  A run again that stamps a verb
# or takes five times watch-seconds is closed.  Live only, watch-limit a
# session.

(def watch-limits
  "How many snippets a session watches, the characters a value shows whole
  in, the characters it may print in, and how long it may take (seconds)."
  @{:limit 8 :width 120 :size 2000 :seconds 0.2})

(def watch-read-operators
  "The operators a watched form may call: known memory reads and simple
  control forms.  Unknown functions, macros and indirect calls stay one-shot."
  @{'quote true 'let true 'if true 'do true 'and true 'or true 'when true 'unless true
    'cond true 'case true 'not true
    '+ true '- true '* true '/ true 'inc true 'dec true '= true 'not= true '< true '> true
    '<= true '>= true 'min true 'max true 'mod true '% true 'rem true 'div true
    'math/abs true 'math/floor true 'math/ceil true 'math/round true 'math/trunc true
    'zero? true 'pos? true 'neg? true 'even? true 'odd? true 'nil? true 'deep= true 'compare true
    'number? true 'string? true 'table? true 'array? true 'tuple? true 'keyword? true 'symbol? true
    'length true 'get true 'in true 'get-in true 'first true 'last true 'slice true 'array/slice true
    'tuple/slice true 'string/slice true 'keys true 'values true 'pairs true 'has-key? true
    'has-value? true 'index-of true 'empty? true 'tuple true 'array true 'struct true 'string true})

(def- watches @{})   # session id -> watches, newest first
(var- watch-tick 0)

(defn- form-names-moving?
  "Whether FORM may be watched: every call is one of watch-read-operators,
  and it names a binding that can change -- one beyond Janet's root."
  [form]
  (var budget 4096)
  (var moving false)
  (def root (getproto (evolve/env)))
  (defn walk [x]
    (cond
      (neg? (-- budget)) false
      # _ moves under every snippet: its watch would print under every result.
      (= x '_) false
      (symbol? x) (do (unless (and root (get root x)) (set moving true)) true)
      (and (tuple? x) (= :brackets (tuple/type x))) (all walk x)
      (tuple? x)
      (let [head (get x 0)]
        (cond
          (= head 'quote) true
          (not (and (symbol? head) (watch-read-operators head))) false
          (= head 'let) (and (indexed? (get x 1))
                             (all walk (seq [[i b] :pairs (get x 1) :when (odd? i)] b))
                             (all walk (slice x 2)))
          (all walk (slice x 1))))
      (or (array? x) (dictionary? x)) false
      true))
  (and (walk form) moving))

(defn- value-text
  "VALUE printed as a watched snippet keeps it, and whether it printed whole
  inside the size and readably: a value worth watching."
  [value]
  (def [ok text] (try [true (string/format "%j" value)] ([_] [false nil])))
  (if ok [text (<= (length text) (watch-limits :size))] [nil false]))

(defn- printed [x] ((value-text x) 0))

(defn- changes
  "What changed from OLD to NEW, one entry per place: two lists of one
  length place by place, named by index path [i j]; two lists of different
  lengths say what came (+) and what went (-); anything else old -> new."
  [old new &opt path whole]
  (def at (when path (string "[" (string/join (map string (reverse path)) " ") "] ")))
  (cond
    (deep= old new) @[]
    (or whole (not (and (indexed? old) (indexed? new) (not (bytes? old)))))
    @[(string (or at "") (printed old) " -> " (printed new))]
    (= (length old) (length new))
    (mapcat (fn [i] (let [a (old i) b (new i)]
                      (if (deep= a b) []
                        (changes a b [i ;(or path [])]
                                 (not (and (indexed? a) (indexed? b)
                                           (> (length (or (printed a) "")) (watch-limits :width))))))))
            (range (length old)))
    (let [came (filter (fn [x] (not (find |(deep= x $) old))) new)
          went (filter (fn [x] (not (find |(deep= x $) new))) old)]
      @[(string (or at "") (if (empty? came) "" (string "+" (printed came)))
                (if (and (not (empty? came)) (not (empty? went))) " " "")
                (if (empty? went) "" (string "-" (printed went))))])))

(defn- change-text [w text object]
  (def width (watch-limits :width))
  (if (<= (length text) width)
    (string (util/one-line (w :value) :cap width) " -> " (util/one-line text))
    (let [places (string/join (changes (w :object) object) "; ")]
      (if (and (pos? (length places)) (< (length places) (min (length text) (* 4 width))))
        (util/one-line places)
        (string "now " (util/one-line text))))))

(defn- watch-label [w] (util/one-line (w :text) :cap 60))

(defn- stamp-watched [c entry]
  (when c
    (unless (c :calls) (put c :calls @[]))
    (array/push (c :calls) (merge {"verb" "watched"} entry))))

(defn- rerun-watch
  "W's value as it prints now and the value, or [nil why] when the run
  reached outside the image or took too long, which closes it."
  [w]
  (if (not (form-names-moving? (w :form)))
    [nil "its form is not a known memory read"]
    (let [c @{:receipts @[] :calls @[] :attachments @[] :watching true}
          out @""
          t0 (util/monotonic)
          fib (fiber/new (fn [] (evolve/eval-form (w :form))) :e)]
      (fiber/setenv fib (table/setproto @{:nc/ctx c :out out :err out} (evolve/env)))
      (def v (resume fib))
      (def value (if (= :error (fiber/status fib)) (string "ERROR: " v) v))
      (cond
        (or (not (empty? (c :calls))) (not (empty? (c :receipts)))) [nil "it reached outside the image"]
        (> (- (util/monotonic) t0) (* 5 (watch-limits :seconds))) [nil "it ran too long"]
        (let [[text] (value-text value)]
          (if text [text nil value] [nil "its value no longer prints"]))))))

(defn- run-watches
  "Run SID's watched snippets again, oldest first, all but the one written
  EXCEPT: the line of each that changed, or that is closed."
  [sid c &opt except]
  (def lines @[])
  (each w (reverse (filter |(not= except ($ :text)) (get watches sid @[])))
    (def [text why value] (rerun-watch w))
    (cond
      why (do (put watches sid (filter |(not= w $) (get watches sid @[])))
            (stamp-watched c {"form" (w :text) "closed" why})
            (array/push lines (string "[no longer watching " (watch-label w) ": " why "]")))
      (not= text (w :value))
      (do (stamp-watched c {"form" (w :text) "value" (util/one-line text :cap (watch-limits :width))})
        (array/push lines (string "[watched " (watch-label w) ": " (change-text w text value) "]"))
        (put w :value text)
        (put w :object value)
        (put w :changed (++ watch-tick)))))
  lines)

(defn- watch-snippet [sid c line form text value]
  (def w @{:text line :form form :value text :object value :changed (++ watch-tick)})
  (var ws (filter |(not= line ($ :text)) (get watches sid @[])))
  (def out @[])
  (when (>= (length ws) (watch-limits :limit))
    (def stale (reduce (fn [a b] (if (< (b :changed) (a :changed)) b a)) (ws 0) ws))
    (set ws (filter |(not= stale $) ws))
    (stamp-watched c {"form" (stale :text) "closed" "the cap"})
    (array/push out (string "[no longer watching " (watch-label stale) ": " (watch-limits :limit) " others changed since]")))
  (put watches sid @[w ;ws])
  (stamp-watched c {"form" line "value" (util/one-line text :cap (watch-limits :width))})
  (array/push out "[watching: shown again when its value changes]")
  out)

(defn- watched-lines
  "What EV's session's watched snippets say under its result: its last form
  watched from now on when eligible; the others run again when it reached
  outside the image, or its last form is not watched."
  [ev]
  (def c (ev :ctx))
  (def sid (c :session-id))
  (def last-form (ev :last-form))
  (when (and sid (not (c :watching)))
    (def eligible (and last-form (not (ev :error)) (not (ev :background))
                       (not (last-form :touched))
                       (< (last-form :seconds) (watch-limits :seconds))
                       (form-names-moving? (last-form :form))))
    (def [text whole] (if eligible (value-text (last (ev :values))) [nil false]))
    (def line (when whole (util/one-line (last-form :text))))
    (array/concat
      (if (or (ev :acted) (not whole)) (run-watches sid c line) @[])
      (if whole (watch-snippet sid c line (last-form :form) text (last (ev :values))) @[]))))

# ---------------------------------------------------------------- running

(defn- form-standing
  "Upstream's note on the other forms of a failed eval: which stand, which did not run."
  [ev i n]
  (def parts @[])
  (def vals (ev :values))
  (when (pos? i)
    (array/push parts
      (if (= i 1)
        (string "form 1 evaluated and stands: " (show (vals 0)))
        (string "forms 1-" i " evaluated and stand"))))
  (when (< (inc i) n)
    (array/push parts
      (if (= (+ i 2) n)
        (string "form " n " not evaluated")
        (string "forms " (+ i 2) "-" n " not evaluated"))))
  (if (empty? parts) "" (string " (" (string/join parts "; ") ")")))

(defn- run-forms
  "The body of an eval fiber: each form in turn, stopping at the first error."
  [ev forms]
  (def n (length forms))
  (put ev :form-count n)
  (var i 0)
  (def c (ev :ctx))
  (while (< i n)
    (def f (forms i))
    (def stamps (+ (length (c :calls)) (length (c :receipts))))
    (def t0 (util/monotonic))
    (def [ok v fib]
      (try [true (evolve/eval-form (evolve/rewrite (quote-patch (f :form)) (f :text) c)) nil]
        ([e fib] [false e fib])))
    # What the form did, for the watched snippets: whether it stamped a verb
    # or kept a definition (reached outside the image), and how long it took.
    (def touched (not= stamps (+ (length (c :calls)) (length (c :receipts)))))
    (when touched (put ev :acted true))
    (put ev :last-form {:form (f :form) :text (f :text) :touched touched :seconds (- (util/monotonic) t0)})
    (if ok
      (do (array/push (ev :values) v)
          (put (evolve/env) '_ @{:value v}))
      (do
        (put ev :error (if (= v registry/cancel-signal)
                         (string "INTERRUPTED in form " (inc i) " of " n)
                         (string "ERROR in form " (inc i) " of " n (form-standing ev i n) ": " v)))
        (when (and fib (not= v registry/cancel-signal))
          (def frames (try (debug/stack fib) ([_] [])))
          (def where (take 4 (seq [fr :in frames
                                   :when (and (fr :name) (not= "thunk" (fr :name))
                                              (not (string/find "nodecode/" (or (fr :source) "")))
                                              (not (string/find "boot.janet" (or (fr :source) ""))))]
                               (string "  in " (fr :name) (if (fr :source-line) (string " line " (fr :source-line)) "")))))
          (unless (empty? where) (put ev :error (string (ev :error) "\n" (string/join where "\n")))))
        (set i n)))
    (++ i))
  (put ev :receipts (c :receipts)))

(defn- finish [ev status]
  (put ev :status status)
  (put ev :finished (util/now-ms))
  (when (ev :error) (put ev :acted true))
  (def watched (try (watched-lines ev) ([e] nil)))
  (put ev :result (if (and watched (not (empty? watched)))
                    (string (format-result ev) "\n" (string/join watched "\n"))
                    (format-result ev)))
  (ev/give (ev :done) status)
  (when-let [f (get-in ev [:ctx :on-exit])]
    (when (ev :background) (try (f ev) ([e] (eprint "eval exit hook: " e))))))

(defn start
  "Start evaluating TEXT. Returns the eval record."
  [text &named strings session-id cwd on-held-failure on-exit no-keep isolation]
  (def id (++ (state :next-id)))
  (def c @{:session-id session-id :strings (or strings {}) :cwd (or cwd (os/cwd))
           :on-held-failure on-held-failure :on-exit on-exit :no-keep no-keep :eval-id id
           :receipts @[] :attachments @[] :calls @[]})
  (def output @"")
  (def ev @{:id id :session session-id :status :running :started (util/now-ms)
            :ctx c :output output :values @[] :done (ev/chan 1) :read-pos 0
            :text text})
  (put-in state [:evals id] ev)
  (def forms (try (evolve/read-cell text) ([e] (put ev :error (string e)) nil)))
  (if (nil? forms)
    (finish ev :failed)
    (let [fenv (table/setproto @{:nc/ctx c :out output :err output} (evolve/env))
          fib (fiber/new (fn []
                           (run-forms ev forms)
                           (finish ev (cond (= (ev :status) :interrupted) :interrupted
                                            (ev :error) :failed
                                            :exited)))
                         :t)]
      (fiber/setenv fib fenv)
      (put ev :fiber fib)
      (registry/watch-fiber fib)
      (ev/go fib nil)))
  ev)

(defn- take-within
  "Wait on CH at most SECONDS: its value, or :timeout."
  [ch seconds]
  (def timer (ev/go (fn [] (try (do (ev/sleep seconds) (ev/give ch :timeout)) ([_] nil)))))
  (def v (ev/take ch))
  (ev/cancel timer :done)
  v)

(defn wait
  "Wait for EV to exit, at most SECONDS. Returns its status (or :running)."
  [ev seconds]
  (if (not= :running (ev :status)) (ev :status)
    (let [ch (ev/chan 2)]
      (ev/go (fn [] (def s (ev/take (ev :done))) (ev/give (ev :done) s) (ev/give ch s)))
      (def r (take-within ch seconds))
      (if (= r :timeout) :running r))))

(defn interrupt
  "Stop the running eval ID (the soft abort).  BY says who stopped it --
  :model (eval-interrupt, the default), :operator (a surface's gesture),
  :turn (its turn was cancelled, REASON why) -- and is kept, with where its
  output stood, for the exit fact's stop document.  True when it was running."
  [id &named force by reason]
  (def ev (get-in state [:evals id]))
  (when (and ev (= :running (ev :status)) (ev :fiber))
    (put ev :stopped @{:by (or by :model) :reason reason :at (util/now-ms) :end (length (ev :output))})
    (put ev :status :interrupted)
    (ev/cancel (ev :fiber) registry/cancel-signal)
    true))

(defn free-loop
  "Stop the eval a signal caught running, if one was: it holds the event
  loop without yielding, so nothing asked of this process, its own stop
  included, is read.  An eval that waits, and any other code, runs on."
  []
  (when-let [ev (find |(and (= :running ($ :status)) ($ :fiber) (= :interrupted (fiber/status ($ :fiber))))
                      (values (state :evals)))]
    (interrupt (ev :id) :by :operator)))

(defn run
  "The eval tool: {\"form\" \"yield_time_ms\" \"strings\"} -> [text is-error ev]."
  [args &named session-id cwd on-held-failure on-exit no-keep tool-call-id on-start]
  (def form (get args "form"))
  (if (or (not (string? form)) (util/blank? form))
    ["eval needs `form`: one or more Janet forms as a string" true nil]
    (let [yield-ms (min (limits :max-yield-ms) (max 0 (or (get args "yield_time_ms") (limits :default-yield-ms))))
          ev (start form :strings (get args "strings") :session-id session-id :cwd cwd
                    :on-held-failure on-held-failure :on-exit on-exit :no-keep no-keep)
          # The call it runs for, named before its first frame goes out.
          _ (when tool-call-id (put ev :tool-call-id tool-call-id))
          # Known to its caller before the wait: a turn cancelled while it
          # waits interrupts it, not only the call that waited on it.
          _ (when on-start (on-start ev))
          status (wait ev (/ yield-ms 1000))]
      (if (= status :running)
        (do (put ev :background true)
            [(json/encode {"status" "running" "eval_id" (ev :id)}) false ev])
        (do
          (registry/unwatch-fiber (ev :fiber))
          # A form whose value is a command that exited non-zero failed, as
          # its [exit N] says (upstream's exec-end): the transcript marks it.
          (def code (get-in ev [:ctx :last-sh-exit]))
          (def sh-failed (and (number? code) (not= 0 code) (string? (ev :result))
                              (string/has-suffix? (string "[exit " code "]") (string/trimr (ev :result)))))
          [(ev :result) (or (truthy? (ev :error)) sh-failed) ev])))))

# ---------------------------------------------------------- background API

(defn- eval-of [id] (get-in state [:evals id]))

(defn list-evals []
  (receipt "list-evals" nil)
  (seq [ev :in (sort-by |($ :id) (values (state :evals)))]
    {:id (ev :id) :status (ev :status) :session (ev :session) :backgrounded (truthy? (ev :background))
     :tool-call-id (ev :tool-call-id)
     :seconds (/ (- (or (ev :finished) (util/now-ms)) (ev :started)) 1000)
     :form (util/first-line (ev :text))}))

(defn eval-status
  "Output since the last look; the value and status once exited."
  [id]
  (receipt "eval-status" id)
  (def ev (eval-of id))
  (if (nil? ev) {:status :unknown :id id}
    (let [out (ev :output)
          fresh (string (buffer/slice out (ev :read-pos)))]
      (put ev :read-pos (length out))
      # Looked at by the model: what a wake would tell it may be known.
      (put ev :looked true)
      (if (= :running (ev :status))
        {:id id :status :running :output fresh}
        {:id id :status (ev :status) :output fresh :result (ev :result)}))))

(defn eval-await
  "Wait for new output or the exit of eval ID (or every id of a list)."
  [id &named until-exit any timeout-ms]
  (receipt "eval-await" (if (indexed? id) (string/join (map string id) " ") id))
  (def secs (/ (or timeout-ms 240000) 1000))
  (if (indexed? id)
    (if any
      (let [ch (ev/chan (length id))]
        (each i id
          (when-let [ev (eval-of i)]
            (ev/go (fn [] (wait ev secs) (ev/give ch i)))))
        (take-within ch secs)
        (map eval-status id))
      (do (each i id (when-let [ev (eval-of i)] (wait ev secs)))
          (map eval-status id)))
    (let [ev (eval-of id)]
      (if (nil? ev) {:status :unknown :id id}
        (do
          (if until-exit (wait ev secs)
            (let [start-len (length (ev :output)) deadline (+ (util/monotonic) secs)]
              (while (and (= :running (ev :status))
                          (= start-len (length (ev :output)))
                          (< (util/monotonic) deadline))
                (wait ev 0.1))))
          (eval-status id))))))

(defn eval-wait-until
  "Run CMD through sh until it exits 0."
  [cmd &named interval-ms timeout-ms directory]
  (def interval (/ (max 100 (min 60000 (or interval-ms 2000))) 1000))
  (def timeout (/ (min 86400000 (or timeout-ms 240000)) 1000))
  (def t0 (util/monotonic))
  (var attempts 0)
  (var result nil)
  (var last-out "")
  (var last-code nil)
  (while (nil? result)
    (++ attempts)
    (def out (sh cmd :directory directory))
    (def m (peg/match ~(* (thru "[exit ") (<- :d+) "]" -1) out))
    (set last-code (if m (scan-number (m 0)) 0))
    (set last-out out)
    (cond (zero? last-code) (set result :matched)
          (> (- (util/monotonic) t0) timeout) (set result :timeout)
          (ev/sleep interval)))
  {:status result :attempts attempts :elapsed-ms (math/floor (* 1000 (- (util/monotonic) t0)))
   :exit-code last-code :output last-out})

# ------------------------------------------------------------- tool spec

(def tool-spec
  {"name" "eval"
   # upstream's eval description (exec.lisp), said of Janet
   "description" (string "Evaluate Janet forms in the running organism and return their printed values: one => line per form, only the last value prints in full. "
                         "(sh \"ls -la\") runs a shell command and returns its output. "
                         "(edit path ($ \"old\") ($ \"new\")) with strings {\"old\": \"<the text now in the file>\", \"new\": \"<its replacement>\"} replaces the one occurrence of old in the file; "
                         "(write-file path ($ \"text\")) with strings {\"text\": \"<the whole file>\"} writes a whole file, parents created. "
                         "$ takes an entry's name, never the text itself. (look path) shows you an image file. "
                         "(todos [{:text \"...\" :status :in-progress} ...]) shows the operator your plan for a task of several steps: send the whole list again as each item moves. "
                         "Text dense with backslashes, double quotes or newlines goes in the strings object, whichever verb takes it, "
                         "or into the form as a long string: ``text`` holds every byte up to the matching run of backticks, nothing escaped; "
                         "a shell command carrying a heredoc goes there whole: strings {\"script\": \"...\"} with (sh ($ \"script\")). "
                         "Definitions you make at top level (defn, def, var, defmacro, define-hook, define-memory, define-skill) "
                         "are live at once and kept in your layer across restarts. "
                         "A snippet's opening # line is its note, kept past eviction: write what you would resume from. "
                         "When you use eval for work, begin the form with one concise leading # progress comment naming what you are about to do; "
                         "this comment becomes the live activity label in channel cards and the TUI. "
                         "(help :eval) has the rest.")
   "input_schema" {"type" "object"
                   "properties" {"form" {"type" "string" "description" "One or more Janet forms, evaluated in order."}
                                 "yield_time_ms" {"type" "integer" "description" "Milliseconds to wait before the form continues in the background (never killed; the harness reads its exit to you when it lands). Default 30000, max 600000; also bounds an (eval-await N) park."}
                                 "strings" {"type" "object" "additionalProperties" {"type" "string"}
                                            "description" "Named literal texts sent beside the form, as {\"old\": \"...\"}: the form reads each by its key, ($ \"old\"), exactly as sent, with only JSON escaping. A key is a short name you choose, never the text."}}
                   "required" ["form"]}})

# ---------------------------------------------------------------- exposure

(evolve/expose '$ $ "One entry of the call's strings.")
(evolve/expose 'sh sh (get (dyn 'sh) :doc))
(evolve/expose 'read-file read-file "The file's text.")
(evolve/expose 'write-file write-file "Write the whole file.")
(evolve/expose 'edit edit "Replace the one occurrence of old with new.")
(evolve/expose 'look look "Attach an image to the turn.")
(evolve/expose 'receipt receipt "Stamp what a verb did on the call's result, for the transcript's words.")
(evolve/expose 'list-evals list-evals "This image's evals.")
(evolve/expose 'eval-status eval-status "Output since the last look; the result once exited.")
(evolve/expose 'eval-await eval-await "Wait for new output or the exit.")
(evolve/expose 'eval-await-all (fn [ids] (eval-await ids)) "Wait for every listed eval to exit.")
(evolve/expose 'eval-await-any (fn [ids] (eval-await ids :any true)) "Wait for the first among them.")
(evolve/expose 'eval-interrupt (fn [id &named force] (interrupt id :force force)) "Abort an eval.")
(evolve/expose 'eval-wait-until eval-wait-until "Run cmd until it exits 0.")
(evolve/expose 'held-definitions registry/held-definitions "Definitions waiting for a first run.")
(evolve/expose 'revert (fn [name] (registry/revert! name)) "Put back the previous definition.")
(evolve/expose 'definition-text evolve/definition-text "The live definition's text.")
(evolve/expose 'definition-location evolve/definition-location "Where a definition lives.")
(evolve/expose 'patch patch (get (dyn 'patch) :doc))
(evolve/expose 'soul-md (fn [] (paths/home "SOUL.md"))
               "The path of the home's SOUL.md, the persona a channel reads before every message unless its soul_file names another: (edit (soul-md) old new).")
(evolve/expose 'hook (fn [name key f] (registry/add-hook! name key f)) "Live-only advice around a function.")
