# launch.janet -- the warm-image launch cache, and fresh processes of this
# organism: `trial', `warm' and `warm-dump'.
#
# SPDX-License-Identifier: MIT
#
# A launch that owns the organism loads the folder: every cell compiled, the
# layer replayed definition by definition.  None of that depends on anything
# but bytes on disk -- the binary and the folder -- so the result is
# cacheable as a frozen organism (freeze.janet): after one launch loads the
# folder directly, a detached builder loads it again in a fresh process and
# freezes that process under a key derived from every file the load reads;
# the next launch keys the same files, finds the published image, and thaws
# it in place of the load.  A launch that cannot use the cache -- no image
# yet, the folder moved, a marker -- loads directly, exactly as it always
# has.  `rm -rf ~/.cache/nodecode/warm` is always safe.
#
# Upstream execs a published SBCL image in the launch's place; Janet has no
# heap to exec, and thawing in place is the same act: the process that keys
# the folder becomes the organism the image holds.  The refusals carry over:
#   - the KEY covers the cell directory, the binary (its stat), this build
#     (freeze/build-stamp), every visible file under every cell folder but a
#     knowledge cell's, links that resolve to nothing, and the config's
#     "cells" section, which decides what loads here;
#   - a published image is VERIFIED before publish: the builder thaws it in a
#     `trial' process and asks it for its own key;
#   - a published image that dies in its thaw cannot loop: the launch leaves
#     a boot receipt it deletes once thawed, and a receipt whose pid is gone
#     poisons the key with a `failed' marker;
#   - a `failed' marker stops both use and rebuild until the key changes;
#   - a folder holding a value that cannot be frozen is never frozen.
#
#   ~/.cache/nodecode/warm/<folder>/<build>/<key>/organism.jimage   one image
#                                         .../<key>/failed          why not
#                                         .../<key>/.warming        a builder at work
#                                         .../<key>/booting.<pid>   a launch thawing it
#                                         .../<key>/warm.log        the builder's story
#   ~/.cache/nodecode/warm/<folder>/folder                          the cell directory it answers

(import ./util)
(import ./sys)
(import ./json)
(import ./paths)
(import ./store)
(import ./config)
(import ./registry)
(import ./evolve)
(import ./cells)
(import ./organism)
(import ./tasks)
(import ./boot)
(import ./client)
(import ./freeze)
# The fork verb: loaded here, beside the trial runner its checks use.
(import ./fork)

(def state @{:keeper nil :stamp nil :key nil})

(def score-marker "The prefix of the one stdout line a trial's parent reads." "nodecode-trial-score ")

(def warm-spawn-delay "Seconds between a direct load and the builder it asks for." 1)
(def launch-image-period "Seconds between the keeper's looks after a look that found the folder moved." 5)
(def launch-image-idle-period "The longest the keeper waits between looks at a folder that has not moved." 60)
(def warm-abandoned-age "Seconds a part of the cache no folder owns sits still before a prune deletes it." (* 24 3600))

(defn- quit [code]
  (flush) (eflush)
  (os/exit code true))

# --------------------------------------------------------------- the cache

(defn organism-binary?
  "Whether this process is the built executable, not Janet running the
  source: only the executable has a self to spawn for the cache."
  []
  (def argv (client/self))
  (and (= 1 (length argv)) (not (string/has-prefix? "janet" (util/basename (first argv))))))

(defn warm-cache-directory
  "Where launch images live, or nil: the cache is kept by the built
  executable only, under a cache directory that exists for this account.
  Windows keeps it too: the image is thawed in place (no exec is needed),
  its builder is a detached CreateProcess and its receipts are checked by
  OpenProcess -- where upstream, which execs an SBCL core, keeps none."
  []
  (when (and (organism-binary?)
             (some |(not (util/blank? (os/getenv $)))
                   (if util/windows? ["XDG_CACHE_HOME" "LOCALAPPDATA" "HOME"] ["XDG_CACHE_HOME" "HOME"])))
    (util/path-join (paths/cache-dir) "warm")))

(defn warm-folder-directory
  "This cell directory's part of the cache, apart from every other home's."
  []
  (util/path-join (warm-cache-directory) (string/slice (util/sha256-hex (paths/cells-dir)) 0 16)))

(defn- owner-path [&opt part] (util/path-join (or part (warm-folder-directory)) "folder"))
(defn warm-stamp-directory [] (util/path-join (warm-folder-directory) (freeze/build-stamp)))
(defn warm-key-directory [key] (util/path-join (warm-stamp-directory) key))
(defn warm-image-path [key] (util/path-join (warm-key-directory key) "organism.jimage"))
(defn warm-failed-path [key] (util/path-join (warm-key-directory key) "failed"))
(defn- sentinel-path [key] (util/path-join (warm-key-directory key) ".warming"))
(defn- receipt-path [key &opt pid] (util/path-join (warm-key-directory key) (string "booting." (or pid (os/getpid)))))

(defn- pid-live? [pid] (util/pid-live? pid))

(defn- dead-receipts [key]
  (seq [f :in (util/list-dir (warm-key-directory key))
        :when (string/has-prefix? "booting." f)
        :let [pid (scan-number (string/slice f 8))]
        :when (and pid (not (pid-live? pid)))]
    (util/path-join (warm-key-directory key) f)))

(defn- mark-failed [key reason]
  (try (do (util/mkdirp (warm-key-directory key))
         (spit (warm-failed-path key) (string "warm launch cache: " reason "\n")))
    ([_] nil))
  nil)

# ----------------------------------------------------------------- the key

(defn- stat-line
  "One file's line of the key.  On Windows, where os/stat has no inode and
  whole seconds alone, PATH's modification time is read to the nanosecond
  (sys/modified) in their place: a file rewritten within the second at
  the same size moves the key there too."
  [what st &opt path]
  (if (and util/windows? path)
    (string what " " (st :size) " " (or (sys/modified path) (st :modified)) " " (st :changed))
    (string what " " (st :inode) " " (st :size) " " (st :modified) " " (st :changed))))

(defn- visible-files
  "Every visible file under ROOT -- links followed, cycles cut, dot entries
  (.git, a scribe's .tmp) passed over -- as [relative-path stat path].  A
  folder is known by its identity (util/file-identity: on Windows the
  volume and file index, os/stat's inode being 0 there)."
  [root]
  (def out @[])
  (def seen @{})
  (defn walk [dir rel]
    (def id (util/file-identity dir))
    (when (and id (not (seen id)))
      (put seen id true)
      (each name (sort (or (try (os/dir dir) ([_] nil)) @[]))
        (unless (string/has-prefix? "." name)
          (def p (util/path-join dir name))
          (def r (if (empty? rel) name (string rel "/" name)))
          (when-let [s (os/stat p)]
            (if (= :directory (s :mode)) (walk p r) (array/push out [r s p])))))))
  (walk root "")
  out)

(defn folder-key
  "The launch key: a digest over everything a folder load reads -- the cell
  directory's path, the binary's identity, this build, every visible file
  under every cell folder but a knowledge cell's, the links that resolve to
  nothing, and the config's \"cells\" section. One stat a file, no content read."
  []
  (def lines @[])
  (def root (paths/cells-dir))
  (array/push lines (string "cells " root))
  (def origin (first (client/self)))
  (array/push lines (if-let [st (os/stat origin)] (stat-line (string "origin " origin) st) "origin unknown"))
  (array/push lines (string "source " (freeze/build-stamp)))
  (array/push lines (string "config " (json/encode (or (config/get-in ["cells"]) {}))))
  (each name (util/list-dir root)
    (unless (string/has-prefix? "." name)
      (def d (util/path-join root name))
      (cond
        (and (util/link? d) (nil? (os/stat d))) (array/push lines (string "broken " name))
        (util/dir? d)
        (do (array/push lines (string "folder " name " " (or (try (os/realpath d) ([_] nil)) "?")))
          (def manifest (try (cells/read-manifest d) ([_] nil)))
          (unless (= :knowledge (get manifest :kind))
            (each [r st p] (visible-files d) (array/push lines (stat-line (string name "/" r) st p))))))))
  (string/slice (util/sha256-hex (string/join lines "\n")) 0 32))

(defn folder-stamp
  "What the key reads, witnessed without its manifest: sums over the stat of
  every visible file under the cell directory and of the directory itself. A
  folder whose stamp has not moved has not moved its key."
  []
  (var count 0) (var sizes 0) (var times 0) (var inodes 0)
  (each [_ st p] [["" (os/stat (paths/cells-dir))] ;(visible-files (paths/cells-dir))]
    (when st
      (++ count) (+= sizes (st :size)) (+= inodes (st :inode))
      # Windows' stat says whole seconds: the key's nanoseconds (stat-line).
      (+= times (+ (or (and util/windows? p (sys/modified p)) (st :modified)) (st :changed)))))
  [count sizes times inodes (string (config/get-in ["cells"]))])

# ------------------------------------------------------------ fresh processes

(defn ask-child
  "Run FORM through the `trial' verb of the process COMMAND starts and answer
  [number-or-nil detail]. ENV is laid over this process's environment. A
  child still running at DEADLINE seconds is killed, its whole tree."
  [command form deadline &named env]
  (def proc (util/enroll (os/spawn command :pe (merge (os/environ) (or env {}) {:in :pipe :out :pipe :err :pipe}))))
  (ev/write (proc :in) (string form "\n"))
  (ev/close (proc :in))
  (def out @"")
  (def [status code]
    (try
      (ev/with-deadline deadline
        (ev/gather (ev/read (proc :out) :all out) (ev/read (proc :err) :all @""))
        [:exited (os/proc-wait proc)])
      ([_] (util/kill-tree proc) [:timeout nil])))
  (try (os/proc-close proc) ([_] nil))
  (util/release proc)
  # The last marked line that reads as a number; a killed child's is not taken.
  (def score
    (unless (= status :timeout)
      (some (fn [line]
              (when (string/has-prefix? score-marker line)
                (scan-number (util/trim (string/slice line (length score-marker))))))
            (reverse (util/lines out)))))
  [score (cond score "scored"
               (= status :timeout) "killed at deadline: no score"
               (string "exited " code " without a score"))])

(defn throwaway-environment
  "The environment of a process whose whole world is HOME: NODECODE_HOME,
  HOME and the XDG roots all under it, so it reads and writes none of this
  home's files."
  [home]
  (def root (string/trimr (util/resolve-path home) "/\\"))
  (merge {"NODECODE_HOME" root "HOME" root
          "XDG_CACHE_HOME" (string root "/cache") "XDG_CONFIG_HOME" (string root "/config")
          "XDG_DATA_HOME" (string root "/data")}
         # Windows' per-user folders, which its programs read in place of
         # HOME and the XDG roots.
         (if util/windows?
           {"USERPROFILE" root "LOCALAPPDATA" (string root "\\AppData\\Local")
            "APPDATA" (string root "\\AppData\\Roaming")}
           {})))

(defn trial
  "Evaluate FORM, a form's text, in a fresh process of this organism (the
  `trial' verb): the folder loaded as every process loads it, the number the
  form answers read back. HOME, when given, is a throwaway home the process
  runs under whole. Returns [number-or-nil detail]."
  [form &named home seconds]
  (ask-child [;(client/self) "trial"] form (or seconds 60)
             :env (when home (throwaway-environment home))))

(put fork/state :trial trial)

(defn- spawn-detached
  "Start COMMAND apart from this process -- its own, outliving it, reaped by
  the system -- with its output appended to LOG.  On Windows one
  CreateProcess with DETACHED_PROCESS (upstream's spawn-detached): no
  console, stdin NUL, both outputs the log."
  [command log]
  (util/mkdirp (util/dirname log))
  (if util/windows?
    (sys/spawn-detached (map string command) log)
    (os/execute ["/bin/sh" "-c" "\"$@\" </dev/null >>\"$0\" 2>&1 &" log ;command] :p)))

# --------------------------------------------------------------- a launch

(defn- thaw-image
  "Thaw the warm image at P into this organism. Returns the boot report."
  [p]
  (def payload (freeze/read-image p))
  (freeze/thaw! payload)
  (def extra (or (payload :extra) {}))
  (put organism/state :warm @{:key (extra :folder-key)})
  (def report @{:cells (cells/report) :layer (or (extra :layer) {:loaded @[] :skipped @[]})
                :warm (extra :folder-key)})
  (put organism/state :boot report)
  report)

(defn- fresh-sentinel? [key]
  (when-let [m (os/stat (sentinel-path key) :modified)] (< (- (os/time) m) 300)))

(defn spawn-warm-builder
  "One detached `warm' builder for KEY, unless an image, a fresh sentinel or
  a failed marker already answers. Returns true when one was started."
  [key]
  (when (and key (warm-cache-directory)
             (not (util/file? (warm-image-path key)))
             (not (util/file? (warm-failed-path key)))
             (not (fresh-sentinel? key)))
    (spawn-detached [;(client/self) "warm"] (util/path-join (warm-key-directory key) "warm.log"))
    true))

(defn boot-warm
  "The launch's warm path, before any folder loads: when a published image
  answers the folder's key, thaw it, and return the boot report. Otherwise
  nil, and under SPAWN (a serving organism, never a child) one builder is
  asked for once the direct load that follows is done."
  [&named spawn]
  (when (warm-cache-directory)
    # A build that has cached nothing here yet has no image to find: it
    # walks no key in front of its load.
    (def key (when (util/dir? (warm-stamp-directory)) (try (folder-key) ([_] nil))))
    (def image (when key (warm-image-path key)))
    (var report nil)
    (when (and image (util/file? image) (not (util/file? (warm-failed-path key)))
               (freeze/image-complete? image)
               # A receipt whose pid is gone: an image that died in its thaw.
               (let [dead (dead-receipts key)]
                 (unless (empty? dead)
                   (mark-failed key "published image died before boot")
                   (each p dead (try (os/rm p) ([_] nil))))
                 (empty? dead)))
      (spit (receipt-path key) (string (os/time) "\n"))
      (def [ok v] (try [true (thaw-image image)] ([e] [false e])))
      (try (os/rm (receipt-path key)) ([_] nil))
      (if ok
        (set report v)
        (do (eprint "warm: the image for key " key " would not thaw (" v "); loading directly")
          (mark-failed key (string "the image would not thaw: " v))
          (freeze/reset-all!))))
    (when (and (nil? report) spawn)
      (tasks/spawn "warm-spawn"
                   (fn []
                     (ev/sleep warm-spawn-delay)
                     (spawn-warm-builder (or key (try (folder-key) ([_] nil)))))))
    report))

(put boot/hooks :warm (fn [] (boot-warm :spawn true)))

# ------------------------------------------------------------- the keeper

(defn tend-launch-image
  "One look at the folder: when it moved, its key taken again; when no
  published image answers the key, one is asked for. Returns the key a
  build was asked for, else nil."
  []
  (when (and (warm-cache-directory) (not (boot/pristine?)) (nil? (organism/state :image)))
    (def stamp (try (folder-stamp) ([_] nil)))
    (def key (if (and stamp (deep= stamp (state :stamp)) (state :key))
               (state :key)
               (let [k (try (folder-key) ([_] nil))]
                 (put state :stamp stamp) (put state :key k) k)))
    (when (spawn-warm-builder key) key)))

(defn start-launch-image-keeper
  "Keep this home's launch image in step with the folder for as long as this
  organism serves: a look every few seconds, slower while nothing moves."
  []
  (unless (state :keeper)
    (put state :keeper
         (tasks/spawn "launch-image-keeper"
                      (fn []
                        (var period launch-image-period)
                        (forever
                          (ev/sleep period)
                          (def seen (state :stamp))
                          (try (tend-launch-image) ([e] (tasks/log "launch-image keeper: " e)))
                          (set period (if (deep= seen (state :stamp))
                                        (min launch-image-idle-period (* 2 period))
                                        launch-image-period))))))))

# ------------------------------------------------------------- the builder

(defn- newest-write-under [dir]
  (var newest (or (os/stat dir :modified) 0))
  (each [_ st] (visible-files dir) (set newest (max newest (st :modified))))
  newest)

(defn prune-warm-cache
  "Keep this folder's newest two published images across every build, and
  delete the rest of its key directories; then delete every other part of
  the cache nobody comes back for: the folder its owner file names is gone,
  and nothing in it has moved for a day."
  []
  (def part (warm-folder-directory))
  (def images @[])
  (each stamp (util/list-dir part)
    (def sd (util/path-join part stamp))
    (when (util/dir? sd)
      (each key (util/list-dir sd)
        (def p (util/path-join sd key "organism.jimage"))
        (when (util/file? p) (array/push images [(os/stat p :modified) (util/path-join sd key)])))))
  (each [_ dir] (slice (sort-by |(- (first $)) images) (min 2 (length images)))
    (try (util/rm-rf dir) ([_] nil)))
  (def root (warm-cache-directory))
  (each name (util/list-dir root)
    (def other (util/path-join root name))
    (when (and (util/dir? other) (not= other part))
      (def owner (util/trim (or (util/slurp-or (owner-path other)) "")))
      (when (and (not (and (not (empty? owner)) (util/exists? owner)))
                 (< (newest-write-under other) (- (os/time) warm-abandoned-age)))
        (try (util/rm-rf other) ([_] nil))))))

(defn- run-bounded
  "Run COMMAND to its end or DEADLINE seconds: [status err-text]."
  [command deadline]
  (def proc (util/enroll (os/spawn command :p {:in :pipe :out :pipe :err :pipe})))
  (ev/close (proc :in))
  (def err @"")
  (def status
    (try
      (ev/with-deadline deadline
        (ev/gather (ev/read (proc :out) :all @"") (ev/read (proc :err) :all err))
        (os/proc-wait proc))
      ([_] (util/kill-tree proc) :timeout)))
  (try (os/proc-close proc) ([_] nil))
  (util/release proc)
  [status (string err)])

(defn build-warm-image
  "Dump, verify and publish KEY's image; on any refusal write the marker and
  say so on stdout -- the builder's log is the story."
  [key]
  (def dir (warm-key-directory key))
  (util/mkdirp dir)
  (def tmp (util/path-join dir (string "organism.jimage.tmp-" (os/getpid))))
  (each f (util/list-dir dir)
    (def p (util/path-join dir f))
    (when (and (string/has-prefix? "organism.jimage.tmp-" f)
               (> (- (os/time) (or (os/stat p :modified) 0)) 3600))
      (try (os/rm p) ([_] nil))))
  (defn fail [reason]
    (print "warm: " reason)
    (mark-failed key reason)
    (when (util/exists? tmp) (os/rm tmp))
    nil)
  (def [status err] (run-bounded [;(client/self) "warm-dump" tmp] 120))
  (cond
    (= status :timeout) (fail "the dump child ran over its deadline")
    (not= 0 status)
    (do (each l (slice (util/lines (util/trim err)) (max 0 (- (length (util/lines (util/trim err))) 12)))
          (print l))
      (fail (string "the dump child exited " status)))
    (not (freeze/image-complete? tmp)) (fail "the dump child left no whole image")
    # The strongest gate: thaw the image itself and ask it for its own key.
    (let [[score detail] (ask-child [;(client/self) "trial"]
                                    (string/format "(if (= (warm-key) %j) 1 0)" key) 30
                                    :env {"NODECODE_TRIAL_IMAGE" tmp})]
      (if (not= 1 score)
        (fail (string "verify: " detail))
        (do
          (util/rename-over tmp (warm-image-path key))
          (util/write-atomic (owner-path) (string (paths/cells-dir) "\n"))
          (prune-warm-cache)
          (print "warm: published " key)
          true)))))

(defn warm-main
  "The `warm' verb: the detached builder. Builds and publishes the current
  key's image unless one exists, a fresh sentinel says another builder is at
  it, or a marker says not to. Exits 0 whatever happened: the log is the story."
  []
  (def key (when (warm-cache-directory) (try (folder-key) ([_] nil))))
  (cond
    (nil? key) (print "warm: no folder or no cache; nothing to build")
    (util/file? (warm-image-path key)) nil
    (util/file? (warm-failed-path key))
    (print "warm: no image for " key " -- " (util/first-line (util/slurp-or (warm-failed-path key) "no reason recorded")))
    (fresh-sentinel? key) (print "warm: another builder holds " key)
    (let [claim (try (do (util/mkdirp (warm-key-directory key))
                       (when (util/exists? (sentinel-path key)) (os/rm (sentinel-path key)))
                       (os/open (sentinel-path key) :wce))
                  ([_] nil))]
      (if (nil? claim)
        (print "warm: another builder holds " key)
        (do (ev/close claim)
          (defer (try (os/rm (sentinel-path key)) ([_] nil))
            (build-warm-image key))))))
  (quit 0))

# ----------------------------------------------- the children's own boot

(defn- boot-child
  "Bring up an organism with no store of the home's and no cell started --
  the folder only -- for a child that answers or freezes it. The store is a
  throwaway one under DIR."
  [dir]
  (put organism/state :store (store/open (util/path-join dir "history.jsonl")))
  (put evolve/state :pristine true)
  (put cells/state :no-start true)
  (evolve/env)
  (freeze/seal-shipped!)
  (registry/engage-floor!))

(defn- child-dir []
  (util/path-join (util/temp-dir) (string "nodecode-child-" (os/getpid) "-" (util/token 4))))

(defn warm-dump-main
  "The `warm-dump' verb: load the folder directly -- never through the cache
  -- and freeze this process as PATH, a warm image that knows its key."
  [path]
  (def dir (child-dir))
  (def [ok v]
    (try
      (do
        (boot-child dir)
        (def report (with-dyns [:out stderr] (boot/load-evolved)))
        (def failed (length (filter |(index-of ($ :status) [:failed :refused]) (values (cells/state :cells)))))
        (when (pos? failed)
          (eprint "warm-dump: " failed " failed record" (if (= 1 failed) "" "s") " frozen with the folder; the image replays the report"))
        (def [bytes unsaved] (freeze/freeze-state @{:folder-key (folder-key) :layer (report :layer)}))
        (unless (empty? unsaved)
          (error (string (length unsaved) " value" (if (= 1 (length unsaved)) "" "s")
                         " of the folder cannot be frozen, so no image stands for it: "
                         (string/join (map |(string ($ "kind") " " ($ "name") " (" ($ "reason") ")") unsaved) "; "))))
        (freeze/write-image path bytes)
        [true nil])
      ([e] [false e])))
  (try (store/close (organism/store)) ([_] nil))
  (util/rm-rf dir)
  (unless ok (eprint "warm-dump: " v) (quit 1))
  (quit 0))

(defn trial-main
  "The `trial' verb: the folder loaded like every process of this organism
  (through its warm image when one answers; NODECODE_TRIAL_IMAGE names an
  image to thaw instead, a builder's verify), one form read from stdin and
  evaluated with its output silenced, the number it answers printed as the
  marked last line, exit 0. A form that does not read, raises, or answers
  something that is not a number exits 70 with no score line."
  []
  (def text (string (or (file/read stdin :all) "")))
  (def dir (child-dir))
  (def [ok score]
    (try
      (with-dyns [:out @"" :err @""]
        (boot-child dir)
        (if-let [image (os/getenv "NODECODE_TRIAL_IMAGE")]
          (thaw-image image)
          (or (unless (boot/pristine?) (boot-warm :spawn false)) (boot/load-evolved)))
        (def p (parser/new))
        (parser/consume p text)
        (parser/eof p)
        (when (= :error (parser/status p)) (error (parser/error p)))
        (unless (parser/has-more p) (error "no form on stdin"))
        (def form (parser/produce p))
        (def ctx @{:no-keep true :session-id "trial"})
        (def v (with-dyns [:nc/ctx ctx]
                 (evolve/eval-form (evolve/rewrite form (string/format "%j" form) ctx))))
        (unless (number? v) (error (string "the form answered a " (type v) ", which is not a number")))
        [true v])
      ([e] [false e])))
  (try (store/close (organism/store)) ([_] nil))
  (util/rm-rf dir)
  (unless ok (quit 70))
  (print score-marker (string/format "%j" score))
  (quit 0))

(evolve/expose 'trial trial "Evaluate a form's text in a fresh process of this folder; [number detail].")
(evolve/expose 'warm-key (fn [] (get-in organism/state [:warm :key])) "The folder key of the warm image this process thawed, or nil.")
