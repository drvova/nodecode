# test-footprint.janet -- what every launch and every turn costs: the built
# image stays small (the TUI, the slots and the shipped cells' files
# packed, the eager rest within its size and table count, the kit holding
# public bindings alone, the snapshot dictionary carrying no module
# environment nothing else holds), a process that never opens the TUI lets
# go of its pack, the models.dev catalog is read for the rows asked and
# never held whole, the request bodies of sessions side by side are kept
# without rebuilding them and a round's prefix diagnosis without walking
# the history again, and turns leave no memory behind.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/catalog)
(import /nodecode/store)
(import /nodecode/organism)
(import /nodecode/turn)
(import /nodecode/config)
(import /nodecode/observe)
(import /nodecode/lazy)
(import /test/mock)

(def home (scratch-home "footprint"))

# ------------------------------------------------------------ the image

# The image is what jpm marshals: `main` and all it reaches.  Built here as
# jpm builds it (:build-dir set while main.janet loads), in a process of its
# own.
(def image-script ```
(put root-env :build-dir "build")
(def env (require "/nodecode/main"))
(def lazy (require "/nodecode/lazy"))
(def freeze (require "/nodecode/freeze"))
(def cells (require "/nodecode/cells"))
(defn v [e s] ((e s) :value))
(def mainf (v env 'main))
(def names (invert (env-lookup root-env)))
(eachp [p e] module/cache
  (when (table? e)
    (eachp [k b] e
      (when (and (table? b) (cfunction? (b :value)) (nil? (names (b :value))))
        (put names (b :value) (symbol "native/" k))))))
(def image (marshal mainf names))
(def tui (v env 'tui))
(def reach ((v freeze 'reachable) [mainf] names))
(def tui-values (seq [p :in (tui :modules) [k b] :pairs (module/cache p)
                      :when (and (table? b) (not (string/find "/" (string k)))
                                 ((v freeze 'mutable?) (b :value)))]
                  (b :value)))
(def forward ((v freeze 'state) :forward))
(def dicts-built ((v freeze 'state) :dicts))
(def packed (tui :bytes))
(def run ((v lazy 'resolve) tui 'run))
(def web ((v cells 'shipped) "web"))
# What rides the image as packs, and what the eager rest of it holds.
(def slot (require "/nodecode/slot"))
(def slots (v slot 'slots))
# A slotted module's own values: not what it merely names of an eager one's
# (api.janet's `(def- response gateway/response)`).
(def slot-paths (seq [s :in slots p :in (or (s :modules) [])] p))
(def eager-values (tabseq [[p e] :pairs module/cache :when (and (table? e) (not (index-of p slot-paths)))
                           [_ b] :pairs e :when (table? b) :when (b :value)]
                    (b :value) true))
(def slot-values (seq [p :in slot-paths [k b] :pairs (or (module/cache p) {})
                       :when (and (table? b) (not (string/find "/" (string k))) ((v freeze 'mutable?) (b :value))
                                  (not (eager-values (b :value))))]
                   (b :value)))
(def cell-packs (values (v cells 'shipped-packs)))
(def pack-bytes (+ (length packed) (sum (map |(length (or ($ :bytes) "")) slots))
                   (sum (map |(if (tuple? $) (length ($ 1)) 0) cell-packs))))
(def kit (v cells 'kit-modules))
(print (string/format "%j"
  {:image (length image) :packed (length packed) :modules (tui :modules)
   :eager (- (length image) pack-bytes) :tables (count table? (keys reach))
   :slots (length slots) :slots-deflated (count |(and ($ :size) ($ :bytes) (< (length ($ :bytes)) ($ :size))) slots)
   :slot-modules (sum (map |(length (or ($ :modules) [])) slots))
   :slots-in-image (count |(reach $) slot-values) :slot-values (length slot-values)
   :api-slotted (truthy? (find |(string/has-suffix? "nodecode/api.janet" $) slot-paths))
   :cells-packed (all tuple? cell-packs)
   :cells-ratio (/ (sum (map |(length ($ 1)) cell-packs)) (sum (map |($ 0) cell-packs)))
   :kit-private (count |(get $ :private) (seq [e :in (values kit) b :in (values e) :when (table? b)] b))
   :kit-modules (length kit)
   :tui-in-image (count |(reach $) tui-values) :tui-values (length tui-values)
   :run (function? run)
   :web-held (sort (keys web)) :web-files (length ((v cells 'shipped-files) "web"))
   :dicts-built (truthy? dicts-built) :kit-env-named (truthy? (forward 'nc:util)) :tui-slash-env-named (truthy? (forward 'nc:tui/slash))}))
```)

(deftest "the built image packs the TUI and the shipped cells, and stays small"
  # Run from a file, not -e: a -e script defines into root-env itself, so
  # the image dictionary would name `mainf` and marshal it as a reference.
  (def script (util/path-join home "image.janet"))
  (spit script image-script)
  (def r (util/run ["janet" script]))
  (def line (last (filter |(string/has-prefix? "{" $) (util/lines (r :out)))))
  (check line (string "the image build ran: " (r :err)))
  (when line
    (def x (parse line))
    # 25116ae shipped a 5.2 MB image: every module, every cell's files.
    # e2d9217 shipped 4.7 MB, 2.3 MB of it eager: the import walk, the
    # image codecs and the ACP agent unpacked in every launch, and the kit
    # holding whole module environments -- 4,900 tables each collection
    # marks, where 1,730 are the organism's own.
    # A measure that marshalled a reference, not the program, reads small.
    (check (> (x :image) 1000000) (string "the image was measured: " (x :image) " bytes"))
    (check (> (x :eager) 500000) (string "the eager part was measured: " (x :eager) " bytes"))
    # 728b0f5 shipped 4,717,000 bytes, 2,153,000 eager, 2,295 tables: the
    # gateway's HTTP routes (api.janet, control.janet, backup.janet) were
    # eager.  They ride a slot now, unpacked the first time the gateway is
    # asked: 4,598,000, 1,915,000 eager, 2,293 tables.  The limits are that
    # with about 1 % (image), 2 % (eager) and 40 tables of room: a module
    # that lands eager trips them, a definition or two does not.
    # The TUI's pack (lazy, not deflated) grew 938,000 -> 989,000 bytes with
    # /tree's picker and a cell command's answer dialog and effects
    # (tui/tree, tui/cell-control, tui/open-effect): 4,659,000 in all, the
    # eager part unmoved, so the image's limit moved with it.  The prime
    # round -- the todo verb and tray, /btw's pane and route, the changes
    # ledger and call durations -- took it from 4,699,900 to 4,723,700;
    # 4,200 of that is eager (the todo verb and catalog entries, still well
    # inside its own limit), the rest the TUI pack and the api slot.  The
    # second prime round -- the live window title, ctrl+g's editor hand-
    # over, prompt highlighting, folded thoughts and one-line errors --
    # took it to 4,745,100, 3,600 of that eager (the terminal's hand-over
    # and the keymap): the eager part at 1,926,200 is still inside its own.
    # The third and fourth rounds (folds for failures, the draft stash and
    # ctrl+c's ladder, live call times, the live /changes picker, the
    # tray's fold and hover, the session's folder) took it to 4,760,700,
    # the eager part to 1,926,600: the limit moved with the pack again.
    # The force-quit watchdog (term/watchdog, the tty's reader thread) took
    # it to 4,775,600, 900 of that eager.
    # Windows made native (Win32 in place of PowerShell, taskkill, rundll32,
    # robocopy and tar; the watchdog on the console) took it to 4,798,800,
    # the eager part to 1,933,500, 2,348 tables: no module landed eager --
    # archive.janet and copy-tree ride a slot -- but sys.janet binds about
    # twenty more natives (processes, the clipboard, the opener, the
    # console, WIC), one or two tables each.  The image's and the tables'
    # limits moved with them, their room kept.
    # The rest of Windows made native (the console's control events, warm
    # launch, links), private files, per-user folders and paths, the eval
    # worker's job object and the jail's ACLs and restricted token, and the
    # gateway's Task Scheduler task, the termios calls in place of stty and
    # the file lock's verbs bound a few dozen more natives in sys.janet and
    # util; none of it a module landed eager.  Together they took the image
    # to 4,842,100 bytes (its eager part 1,971,219) on Windows, 4,833,973
    # (1,964,760) on Linux: the limits moved to 4,870,000 and 2,000,000.
    # The providers that sign in with an account -- seventeen shipped cells
    # (kilo, cursor, devin, the codex pair, ...), the packed part -- and what
    # they share in the kit, eager because a cell reaches it by prefix: the
    # sign-in kit (signin.janet, its several accounts per provider) and one
    # protobuf codec (protobuf.janet, pb/), with the provider seam's hooks.
    # Together they took the image to 5,203,221 bytes, its eager part to
    # 2,069,304, 2,713 tables, on Linux: the limits moved to 5,260,000,
    # 2,111,000 and 2,760, their room kept.
    # The TUI's polish rounds -- the organism kept and reaped on a restart,
    # /answer and the question link, the wake notice, the quit guard over
    # a draft, /export's no-clobber, /model's direct form, whole paste
    # markers, the sheet caret and lift, and their wording -- took it to
    # 5,263,506 bytes on Linux (5,261,174 on Windows before the last of
    # them), the eager part to 2,079,404, 2,725 tables, all inside their
    # own limits but the image's: it moved to 5,320,000, its room kept.
    # The rounds after -- narrow fallbacks for the footer, the status line,
    # the slash menu and the landing screen, badges kept whole, /usage's
    # folder tails, the @ catalog walked afresh, the stopped turn's word,
    # /export's bare names -- took it to 5,322,035 bytes on Linux, the
    # eager part to 2,087,215, 2,730 tables, inside their own limits: the
    # image's moved to 5,380,000, its room kept.
    # The ship-readiness rounds -- drafts kept across a quit, the scroll
    # line kept through a switch and a resize, /models' seat, the fork's
    # name, the channel kit turned off with its channel, /tree's cut-off
    # calls -- took it to 5,383,931 bytes, the eager part to 2,101,751,
    # 2,734 tables, inside their own limits: the image's moved to
    # 5,440,000, its room kept.
    # The r14 rounds -- /evict through a turn, the cache's share of the
    # prompt reads, flags kept whole by the caret, a call's strings quoted
    # in the tree, the refusals' verbs -- took the eager part to 2,111,729
    # bytes on Windows, no module landed eager: its limit moved to
    # 2,150,000, its room kept.
    # The r15 round of TUI fixes (refusals that keep the line, a name kept
    # for the first prompt, the channel check's refusal, whole-column
    # session rows, /context's columns) took the image to 5,450,445 bytes
    # on Windows (5,442,287 on Linux), the eager part to 2,112,269: no
    # module landed eager, the TUI's pack grew.  Its limit moved to
    # 5,500,000, its room kept.
    # The r18 and r19 rounds (help words, any-case verbs, wrapped prose
    # rows, the channel guide's cut marker, the one-row dialog stub, turn
    # numbers that agree) took the image to 5,502,592 on Windows, the eager
    # part to 2,116,230: no module landed eager, the TUI's pack grew.  Its
    # limit moved to 5,560,000, its room kept.
    # The r21-r24 rounds (shipped cells refreshed at boot, /tree's dates and
    # fork point, a refused line kept as typed everywhere, did-you-mean,
    # argument hints, compact 6-row panels, wrapped dialog rows) took the
    # image to 5,562,886 bytes on Windows, the eager part to 2,130,151: no
    # module landed eager, the TUI's pack grew.  Its limit moved to
    # 5,620,000, its room kept.
    # One implementation each (xml-escaped and iso-epoch in util, the
    # doctor's report-text in tui/format, answer-command in questions)
    # took the eager image to 2,769 tables: helpers moved into the eager
    # modules their copies' callers share, no module landed eager.  The
    # tables' limit moved to 2,810, its 40 tables of room kept.
    # The r25-r27 rounds (landing links under a docked panel, picker
    # search by command, the import preview's wrap, records-layout tables,
    # one choice refusal for every command) took the image to 5,624,721
    # bytes on Windows, the eager part to 2,139,839: no module landed eager,
    # the TUI's pack grew.  Its limit moved to 5,680,000, its room kept.
    # The r28-r33 rounds (paged summaries, /privacy row stepping, the fork
    # divider, the scrolled slash menu, Tab's trailing space) took the image
    # to 5,686,707 bytes on Windows, the eager part to 2,148,645 and 2,805
    # tables: no module landed eager, the TUI's pack and its eager callers
    # grew.  The limits moved to 5,740,000, 2,190,000 and 2,850, their room
    # kept.
    # The r34-r38 rounds (the shared clip and sign-in primitives, the exit
    # guard for sessions left mid-turn, /privacy paging, the header's title
    # stepping) took the image to 5,741,591 bytes on Windows, the eager part
    # to 2,157,217 and 2,815 tables: no module landed eager.  The image's
    # limit moved to 5,800,000, its room kept.
    # The r39-r46 rounds (tab stops, emoji clusters, the scrollbar drag,
    # the record-form table links, the shared choice prefixes) took the
    # image to 5,807,177 bytes on Windows, the eager part to 2,168,310 and
    # 2,824 tables: no module landed eager.  The image's limit moved to
    # 5,880,000, its room kept.
    # The r47-r58 rounds (typed commands in a list's search, /status' health
    # facts, smart quotes, the pty-split escapes, code slabs under list
    # items) took the image to 5,885,953 bytes on Windows, the eager part
    # to 2,179,879 and 2,831 tables: no module landed eager.  The image's
    # limit moved to 5,960,000, its room kept.
    # The r59-r69 rounds (the setup and /profile fixes, git run off the
    # TUI's loop and never asking on its terminal, a shell's word splitter,
    # the auxiliary model's own efforts, an /export left out of a call's
    # work) took the image to 5,954,498 bytes on Linux, the eager part to
    # 2,192,324 and 2,840 tables: no module landed eager, eager ones grew.
    # The limits moved to 6,030,000, 2,230,000 and 2,880, their room kept.
    # The rules that tell a folder's stars, a Python name and a call from
    # Markdown, and a code block's colours by language, took the image from
    # 6,020,968 bytes to 6,030,367, none of it eager: 6,090,000 now.
    # What waits for a slow, stopped or lost gateway (moves, held lines, late
    # answers) and what stands in for a config that no longer reads took it
    # to 6,090,153 on Windows, the eager part to 2,232,232 and 1,996 tables:
    # no module landed eager.  6,150,000 and 2,260,000 now.
    # Questions read whole, a width change laid out in slices and a fork that
    # outlives a restart took it to 6,144,177 on Linux, the eager part to
    # 2,240,530: no module landed eager.  6,210,000 now.
    # A log that outlives a full disk, keys kept in one place, copies that are
    # the source's own and a gateway that holds no prompt behind slow work took
    # it to 6,212,667, the eager part to 2,255,544: no module landed eager.
    # 6,280,000 and 2,280,000 now.
    # A session that opens on the rows about its place, config members checked
    # before their readers and walks that never follow a link round took it to
    # 6,274,589 (some 7,000 more on Windows): no module landed eager.
    # 6,340,000 now.
    # Backups packed off the loop, a start that says what it is at, a grammar
    # that indexes a long log, and events folded each on its own took it to
    # 6,316,375 and 2,285,365: no module landed eager.  2,300,000 now.
    (check (< (x :image) 6340000) (string "the image is " (x :image) " bytes, eager " (x :eager) ", " (x :tables) " tables"))
    (check (< (x :eager) 2300000) (string "the image's eager part -- all but its packs -- is " (x :eager) " bytes"))
    (check (< (x :tables) 2880) (string "the eager image holds " (x :tables) " tables"))
    (check (x :api-slotted) "the gateway's HTTP routes ride a slot")
    (check (>= (x :slots) 4) "the modules only a call reaches ride slots")
    (check (= (x :slots) (x :slots-deflated)) "every slot is packed, deflated")
    (check (pos? (x :slot-values)))
    (check (zero? (x :slots-in-image)) "main reaches none of a slot's values unpacked")
    (check (x :cells-packed) "every shipped cell's files are packed")
    (check (< (x :cells-ratio) 0.5) (string "and deflated: " (x :cells-ratio) " of their size"))
    (check (zero? (x :kit-private)) "the kit holds its modules' public bindings, no module's private or imported ones")
    (check (> (x :packed) 100000) "the TUI rides the image packed")
    (check (index-of "nodecode/tui/app.janet" (map |(string/slice $ (or (string/find "nodecode/" $) 0)) (x :modules)))
           "the pack holds the TUI's modules")
    (check (pos? (x :tui-values)))
    (check (zero? (x :tui-in-image)) "main reaches none of the TUI's values unpacked")
    (check (not (x :dicts-built)) "building leaves the unmarshal dictionaries unbuilt: they are not in the image")
    (check (x :run) "the pack unpacks to the TUI's run")
    (check (deep= @["cell.jdn"] (x :web-held)) "a shipped cell's files are held packed, its manifest as text")
    (check (= (length (util/walk-files "cells/web")) (x :web-files)) "and unpack whole")
    (check (x :kit-env-named) "the dictionary names a module environment the kit hands out")
    (check (not (x :tui-slash-env-named)) "and no other")))

(deftest "a process that never opens the TUI lets go of its pack"
  # The organism carried the TUI's pack -- 800 KB -- its whole life.
  (def pack @{:path "./tui/app" :bytes "packed" :size nil})
  (lazy/release! pack)
  (check (nil? (pack :bytes)) "the bytes are garbage now")
  (check (string/find "released" (string (try (lazy/resolve pack 'run) ([e] e)))) "and asking for it says why")
  (check (string/find "(lazy/release! tui)" (slurp "nodecode/main.janet")) "main lets go of it")
  (check (string/find "(gccollect)" (slurp "nodecode/main.janet")) "and the organism collects once it is up"))

# ------------------------------------------------------------ the catalog

(def catalog-path (util/path-join home "api.json"))
(os/setenv "NODECODE_MODELS_CATALOG" catalog-path)

(def tricky ```
{"zeta": {"id": "zeta", "models": {"m-1": {"family": "zeta-fam", "cost": {"input": 3, "output": 4.5e0}},
                                   "shared": {"family": "zeta-shared", "cost": {"input": 1, "output": 1}}}},
 "acme": {"name": "Acme \"quoted\" \\ {not a brace}", "env": ["ACME_KEY"],
          "models": {"m-1": {"name": "one", "family": "acme-fast", "limit": {"context": 1000},
                             "description": "escapes é \n [brackets] {braces} \"models\": {}",
                             "cost": {"input": 1, "output": 2, "cache_read": 0.1,
                                      "tiers": [{"tier": {"type": "context", "size": 200000}, "input": 2, "output": 4}]}},
                     "m-2": {"family": null, "cost": {"input": 0, "output": 0}},
                     "m-3": "not an object",
                     "esc/id": {"family": "escaped-key"},
                     "dup": {"family": "first"}, "dup": {"family": "last"},
                     "shared": {"family": "acme-shared", "cost": {"input": -1, "output": 2}}}},
 "broken": {"models": [1, 2, 3]},
 "flat": "a provider that is not an object",
 "agg": {"models": {"shared": {"family": "agg-shared", "cost": {"input": 1, "output": 1}}}}}
```)

(defn reference-rows
  "What the catalog decoded whole answers for ID: the reading this port did
  before it read rows by PEG."
  [text id]
  (def root (json/decode text))
  (def out @[])
  (each pid (sort (keys root))
    (def models (get-in root [pid "models"]))
    (when (dictionary? models)
      (def e (get models id))
      (when (dictionary? e) (array/push out [pid e]))))
  out)

(defn reference [text id provider]
  (def rs (let [r (reference-rows text id)]
            (if (and (empty? r) (string/find "/" id))
              (reference-rows text (string/slice id (inc (string/find "/" id))))
              r)))
  (def e (or (get (find |(= provider ($ 0)) rs) 1) (get (first rs) 1)))
  {:family (when e (let [f (e "family")] (when (and (string? f) (not (empty? f))) f)))
   :price (when e (catalog/entry-price e))})

(deftest "the catalog answers as the whole document decoded would"
  (spit catalog-path tricky)
  (def ids ["m-1" "m-2" "m-3" "esc/id" "dup" "shared" "kr/m-1" "kr/shared" "nope" "kr/nope" ""])
  (each id ids
    (each provider [nil "acme" "zeta" "agg"]
      (def want (reference tricky id provider))
      (check (= (want :family) (catalog/family id provider)) (string "family of " id " at " provider))
      (check (deep= (want :price) (catalog/entry-price (catalog/entry id provider)))
             (string "price of " id " at " provider))))
  (check (= "acme-fast" (catalog/family "m-1")) "provider-id order: acme first")
  (check (= "last" (catalog/family "dup")) "a duplicated key is its last object")
  (check (deep= [200000 2 4 nil nil] (get-in (catalog/price "m-1" "acme") [4 0])) "tiers ride the row"))

(deftest "past a few model ids, one read answers them all"
  (def text (json/encode {"p" {"models" (tabseq [i :range [0 40]] (string "m" i) {"family" (string "f" i)})}}))
  (spit catalog-path text)
  (os/touch catalog-path (+ (os/time) 10))
  (each i (range 40) (check (= (string "f" i) (catalog/family (string "m" i)))))
  (check (nil? (catalog/family "m40"))))

(deftest "a malformed catalog answers nothing"
  (spit catalog-path `{"p": {"models": {"m": {"family": "x"}}}`)
  (os/touch catalog-path (+ (os/time) 20))
  (check (nil? (catalog/family "m")))
  (spit catalog-path `{"p": {"models": {"m": {"family": tru}}}}`)
  (os/touch catalog-path (+ (os/time) 30))
  (check (nil? (catalog/family "m"))))

# ------------------------------------------------------------ turns

(defn rss-kib []
  (def text (util/slurp-or "/proc/self/status" ""))
  (when-let [l (find |(string/has-prefix? "VmRSS:" $) (util/lines text))]
    (scan-number (first (filter |(not (empty? $)) (string/split " " (string/trim (string/slice l 6))))))))

# A catalog of some megabytes, as models.dev's is: decoded whole it held
# tens of megabytes for good.
(defn big-catalog []
  (def models (tabseq [i :range [0 3000]]
                (string "model-" i)
                {"id" (string "model-" i) "name" (string "Model " i) "family" (string "fam-" (% i 50))
                 "description" (string/repeat "a model among many, described at length. " 4)
                 "modalities" {"input" ["text" "image"] "output" ["text"]}
                 "limit" {"context" 200000 "output" 64000} "release_date" "2026-01-01"
                 "cost" {"input" 1 "output" 2 "cache_read" 0.1 "cache_write" 1.25}}))
  (json/encode (tabseq [p :range [0 4]] (string "prov-" p) {"id" (string "prov-" p) "models" models})))

# The request bodies log keeps every round's body as a delta against its
# session's last.  e2d9217 rebuilt that last body along its chain, a file
# read per link, on every round of sessions running side by side, and
# walked each body byte by byte, in the interpreter, for the path its
# prefix diverged in: per round, O(the history) twice over.

# What THUNK allocates is counted by malloc itself (glibc's mallinfo2: the
# bytes in use in the arena plus those in mmapped chunks), the collector
# held off so nothing it allocates is freed before the count.  The
# process's RSS was no such count: space malloc already held is reused
# without growing it, and a chunk past glibc's moving mmap threshold grows
# it at once, so the same keeps measured 0.3 bodies in one heap and 3.4 in
# another.  The count is the same in any heap: 5.8 bodies a keep here,
# 47.4 on e2d9217's bodies code.
(def- mallinfo-struct
  "mallinfo2's ten size_t members; kept bound, as a signature does not keep
  its return type from the collector."
  (ffi/struct ;(seq [_ :range [0 10]] :size)))

(def- mallinfo
  (try
    (let [f (ffi/lookup (ffi/native nil) "mallinfo2")
          sig (ffi/signature :default mallinfo-struct)]
      (when f (fn [] (let [r (ffi/call f sig)] (+ (int/to-number (r 7)) (int/to-number (r 4)))))))
    ([_] nil)))

(defn- allocated-kib
  "What THUNK allocates, in KiB: malloc's bytes in use after it beyond those
  before, counted before the collector may run again."
  [thunk]
  (gccollect)
  (def saved (gcinterval))
  (gcsetinterval 2000000000)
  (def before (mallinfo))
  (def after (defer (gcsetinterval saved) (thunk) (mallinfo)))
  (/ (- after before) 1024))

(unless mallinfo
  (eprint "  test-footprint: malloc has no mallinfo2 here (not glibc): the bodies keep allocation check does not run"))

(deftest "sessions side by side keep their bodies without rebuilding them"
  (when mallinfo
    (observe/attach-bodies (util/path-join home "side.jsonl"))
    # Sixteen sessions, eight rounds each, a round's body its session's last
    # and one message more.
    (def rounds (seq [round :range [0 8]]
                  (seq [s :range [0 16]]
                    (string (string/repeat "{\"system\": \"you are a model\"}" 1000)
                            ;(seq [r :range [0 (inc round)]] (string ",{\"round\": " r ", \"s\": " s "}"))))))
    (def size (/ (sum (map |(sum (map length $)) rounds)) 128))
    (def kib (allocated-kib
               (fn []
                 (eachp [round bodies] rounds
                   (eachp [s body] bodies
                     (observe/keep-request-body (string "side-" s) "t" round body (* 64 1024 1024)))))))
    # Rebuilt along their chains, every keep allocates dozens of bodies'
    # worth (47 on e2d9217's code); kept against the held body, a few: the
    # delta's encoding, the digest, the row written.
    (def per (/ (* 1024 kib) 128 size))
    (check (< per 12) (string "a keep allocated " per " bodies' worth"))
    (check (= ((rounds 7) 5) (observe/last-request-body "side-5")))))

(deftest "a round's prefix diagnosis does not walk the history again"
  # Twenty rounds of a megabyte-long conversation, each adding a message.
  (var body (string "{\"system\": \"s\", \"messages\": [" (string/repeat "{\"role\": \"user\", \"text\": \"a b c\"}, " 25000) "1]}"))
  (def t0 (os/clock :cputime))
  (each i (range 20)
    (def next-body (string (string/slice body 0 (- (length body) 2)) ", " i "]}"))
    (def [shared path] (observe/request-prefix-diagnosis body next-body "long-session"))
    (unless (= path (string "messages[" (+ 25001 i) "]")) (check false (string "round " i " diverged in " path)))
    (set body next-body))
  (def took (- (os/clock :cputime) t0))
  # Here 0.07 s on a Linux box, 0.29 s on a hosted Intel Mac; walking the
  # history again (decoding it whole each round) takes 3.6 s on that box.
  (check (< took 1.0) (string "twenty rounds took " took " s")))

(deftest "turns leave no memory behind, the catalog's included"
  (when (rss-kib)
    (spit catalog-path (big-catalog))
    (os/touch catalog-path (+ (os/time) 40))
    (def m (mock/start))
    (mock-config home (m :url) "anthropic"
                 {"general" {"default_model" {"provider" "mock" "model" "model-7" "effort" "off"}}
                  "providers" {"mock" {"sdk" "anthropic" "base_url" (m :url) "api_key" "k"}}
                  "workspace" {"captures" false} "cache_warming" {"mode" "off"}})
    (config/invalidate)
    (put organism/state :store (store/open (util/path-join home "history.jsonl")))
    (def text (string/join (seq [i :range [0 40]] (string "word" i)) " "))
    (defn turns [n]
      (repeat n
        (array/push (m :script) {:text text})
        (def sid (turn/new-session :cwd home))
        (def r (turn/submit sid (turn/content-of "say something")))
        (turn/await-turn sid (r :turn_id) 20)))
    (gccollect)
    (def before (rss-kib))
    (turns 5)
    (gccollect)
    (def warm (rss-kib))
    (check (= "fam-7" (catalog/family "model-7")) "the turns read the catalog")
    (check (< (- warm before) 16384) (string "the first turns kept " (- warm before) " KiB"))
    (turns 60)
    (gccollect)
    (def after (rss-kib))
    (check (< (- after warm) 8192) (string "sixty turns kept " (- after warm) " KiB"))
    ((m :close))))

(finish)
