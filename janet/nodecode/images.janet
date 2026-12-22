# images.janet -- snapshots: the running organism frozen whole, values and
# all, kept on this machine and booted again later in its place.
#
# SPDX-License-Identifier: MIT
#
# The folder is the self a person shares: cells under git, the layer, the
# generations that seal them.  A snapshot is a kind beside it: the running
# organism's own state as it stands -- values, closures, a counter a replay
# of the layer would start again from zero, a hook added live, every
# definition's history, the cells' state -- frozen (freeze.janet) and booted
# again later.  It adds to the folder and replaces nothing: a launch that
# asks for no restore loads the folder as it always has.
#
#   ~/.nodecode/snapshots/NAME/organism.jimage   the frozen organism
#   ~/.nodecode/snapshots/NAME/manifest.json     build, generation, size, what was not kept
#   ~/.nodecode/snapshots/restore                the one-shot pointer for the next launch
#
# A snapshot holds whatever the organism held, its secrets among them: the
# directories are 0700, the files 0600, and nothing here sends one anywhere.
# It boots only on the build that took it: the names it refers to are that
# build's.  A value that could not be frozen is named in the answer and the
# manifest, never dropped in silence.
#
# A restore is one-shot: `nodecode snapshots restore NAME' leaves the pointer,
# and the next launch that owns the organism takes it (gone first, so a
# snapshot that cannot boot boots nothing twice) and boots the snapshot
# before any folder loads.  An organism already running exits for it once
# no turn is in flight.
#
# Upstream goes on from a snapshot by exec'ing the saved heap in its own
# place, and switches by exec'ing another.  Here the organism freezes itself
# in place and goes on -- the state that runs is the state that was frozen --
# and a switch replaces the evolved state live, in the same process, the
# store held throughout.

(import ./util)
(import ./json)
(import ./paths)
(import ./registry)
(import ./evolve)
(import ./cells)
(import ./generations)
(import ./organism)
(import ./tasks)
(import ./turn)
(import ./boot)
(import ./gateway)
(import ./freeze)
(import ./launch)

(def format-version "The manifest format; a reader passes over another." 1)

(def state
  "The one save, switch or restore waiting for the turn in flight to end:
  :wait @{:task its task, :switch [NAME] the switch it is -- NAME nil for
  fresh from files -- or nil for another}, or nil."
  @{:wait nil})

(defn- running-image "The snapshot this organism runs from, or nil: fresh from files." [] (get-in organism/state [:image :name]))
(defn- waiting-switch "[NAME] of the switch waiting for the turn in flight to end, or nil." [] (get-in state [:wait :switch]))
(defn- place-text "What NAME runs, in words: its snapshot, or nil: the folder." [name] (if name (string "snapshot " name) "fresh from files"))

# -------------------------------------------------------- where they live

(defn images-directory
  "~/.nodecode/snapshots/: one directory a snapshot, and the restore pointer."
  []
  (paths/home "snapshots"))

(defn- alnum? [c] (or (and (>= c 48) (<= c 57)) (and (>= c 97) (<= c 122)) (and (>= c 65) (<= c 90))))

(defn image-name-refusal
  "Why NAME cannot name a snapshot, or nil: 1 to 64 ASCII letters, digits,
  `.', `_' and `-', starting with a letter or digit, and never the pointer's."
  [name]
  (cond
    (not (and (bytes? name) (pos? (length name)))) "a snapshot needs a NAME"
    (> (length name) 64) (string/format "%j is longer than 64 characters" (string name))
    (not (alnum? (get name 0))) (string/format "%j: a NAME starts with a letter or a digit" (string name))
    (not (all |(or (alnum? $) (index-of $ [46 95 45])) name))
    (string/format "%j: a NAME is letters, digits, `.', `_' and `-'" (string name))
    (= "restore" (string/ascii-lower name)) "`restore' names the pointer, not a snapshot"))

(defn new-image-name-refusal
  "Why a snapshot cannot be given NAME now, or nil: image-name-refusal's
  reasons, and the words /snapshots reads as something else (`switch fresh'
  runs the folder, `switch help' asks for the usage).  One that has such a
  name already keeps it, to be listed, renamed or deleted."
  [name]
  (or (image-name-refusal name)
      (when (index-of (string/ascii-lower name) ["fresh" "help"])
        (string "`" (string/ascii-lower name) "' is a word the snapshots keep for themselves"))))

(defn image-directory [name] (util/path-join (images-directory) name))
(defn image-path "The frozen organism NAME boots from." [name] (util/path-join (image-directory name) "organism.jimage"))
(defn manifest-path [name] (util/path-join (image-directory name) "manifest.json"))
(defn restore-pointer-path "The one-shot pointer `restore' leaves for the next launch." [] (util/path-join (images-directory) "restore"))

(defn- private-dir [d]
  (util/mkdirp d)
  (util/owner-only! d 8r700)
  d)

(defn- write-private [p text]
  (util/write-atomic p text)
  (util/owner-only! p 8r600)
  p)

# ------------------------------------------------------------ what is saved

(defn saved-image-manifest
  "NAME's manifest, or nil when it has none this reader can read."
  [name]
  (def m (try (json/decode (slurp (manifest-path name))) ([_] nil)))
  (when (and (dictionary? m) (= format-version (m "format"))) m))

(defn saved-image-names
  "Every directory under the snapshots directory a NAME could name that holds
  a snapshot (its image or its manifest), sorted.  The workspace captures
  keep their git stores there too (snapshot.janet), named by a hash: those
  are no snapshot."
  []
  (sort (filter |(and (nil? (image-name-refusal $)) (util/dir? (image-directory $))
                      (or (util/exists? (image-path $)) (util/exists? (manifest-path $))))
                (util/list-dir (images-directory)))))

(defn saved-image-taken-ms
  "When snapshot NAME was taken, in ms: its manifest's saved second, else
  its image file's modified time (a snapshot without a manifest), else
  its folder's, else 0."
  [name]
  (def m (saved-image-manifest name))
  (def s (and m (m "saved")))
  (if (number? s) (* 1000 s)
    (if-let [t (or (os/stat (image-path name) :modified) (os/stat (image-directory name) :modified))] (* 1000 t) 0)))

(defn restore-pointer
  "The NAME the restore pointer holds, or nil."
  []
  (def text (util/slurp-or (restore-pointer-path)))
  (when text
    (def name (util/trim text))
    (unless (empty? name) name)))

(defn- saved-image-fault
  "What keeps snapshot NAME from booting on this build, as [KIND WHY] --
  KIND :other-build, or :incomplete where part of it is missing -- or nil
  when it boots."
  [name]
  (def manifest (saved-image-manifest name))
  (cond
    (not (util/file? (image-path name)))
    [:incomplete (string "no snapshot named " name " is kept here: /snapshots lists them")]
    (not (freeze/image-complete? (image-path name)))
    [:incomplete (string "snapshot " name " is incomplete: taking it never finished")]
    (nil? manifest)
    [:incomplete (string "snapshot " name " has no manifest, so nothing says which build took it")]
    (not= (freeze/build-label manifest) (freeze/build-label))
    # The build first, by its version alone: a narrow list shows two rows of
    # this, and the stamp only tells apart two builds of one version.
    [:other-build (let [took (string (manifest "build"))]
                    (string "only " (if (= took organism/version) "another build of " "") took " boots snapshot " name))]))

(defn saved-image-refusal
  "Why snapshot NAME cannot boot on this build, or nil when it can."
  [name]
  (or (image-name-refusal name) (get (saved-image-fault name) 1)))

(defn saved-image-details
  "Every snapshot's {:saved MS :bytes N :fault KIND}, by name; :bytes only
  where its manifest says, :fault (saved-image-fault's KIND) only where it
  cannot boot on this build."
  []
  (tabseq [name :in (saved-image-names)]
    name (let [b (get (saved-image-manifest name) "bytes")]
           {:saved (saved-image-taken-ms name) :bytes (when (number? b) b) :fault (get (saved-image-fault name) 0)})))

(defn saved-images-text
  "The snapshots in words, one line each: name, when, size, build, the
  generation it stood at, which one the next launch boots, and what it could
  not keep. RUNNING names the snapshot this organism runs from. A switch
  waiting for the turn in flight to end marks what it goes to."
  [&opt running]
  (def names (saved-image-names))
  (def pending (restore-pointer))
  (def switch (waiting-switch))
  (def going "  <- switching to it once no turn is running")
  (def out @"")
  (if (empty? names)
    (buffer/push out "no snapshot in this home yet: /snapshot takes one (nodecode snapshot, from a shell)\n")
    (each name names
      (def m (saved-image-manifest name))
      (def [fault refusal] (or (saved-image-fault name) [nil nil]))
      (if m
        (buffer/push out name "  " (m "saved_at") "  " (util/size-text (m "bytes")) "  " (freeze/build-label m)
                     (if (m "generation") (string "  generation " (m "generation")) "")
                     (if (= name pending) "  <- the next launch boots it" "")
                     (if (= name running) "  <- running now" "")
                     (if (and switch (= name (switch 0))) going "")
                     (if (pos? (length (or (m "unsaved") []))) (string "  (" (length (m "unsaved")) " not kept)") "")
                     (if (and refusal (not= :other-build fault)) (string "  (" refusal ")") "")
                     "\n")
        (buffer/push out name "  (" refusal ")\n"))))
  (when (and switch (nil? (switch 0))) (buffer/push out (place-text nil) going "\n"))
  (when (and pending (not (index-of pending names)))
    (buffer/push out "the restore pointer names " pending ", which is not kept here: the next launch runs fresh from files\n"))
  (buffer/push out (util/home-abbreviated (string (images-directory) "/")) " holds this organism's secrets: it stays on this machine\n")
  (string out))

(defn dated-image-name
  "A name for a snapshot taken now: its local date and minute, with -2, -3...
  when this home already keeps one by that name."
  []
  (def d (os/date nil true))
  (def base (string/format "%04d-%02d-%02d-%02d%02d" (d :year) (inc (d :month)) (inc (d :month-day)) (d :hours) (d :minutes)))
  (var n 1)
  (var name base)
  (while (util/exists? (image-directory name))
    (++ n)
    (set name (string base "-" n)))
  name)

(defn delete-saved-image
  "Remove snapshot NAME, and the restore pointer when it names it. Returns words."
  [name]
  (when-let [r (image-name-refusal name)] (error r))
  (unless (util/dir? (image-directory name)) (error (string "no snapshot named " name " is kept here")))
  (when (= (restore-pointer) name) (os/rm (restore-pointer-path)))
  (util/rm-rf (image-directory name))
  (string "snapshot " name " deleted"))

(defn rename-saved-image
  "Keep snapshot NAME under NEW instead: its directory moved, its manifest and
  a restore pointer naming it following. Returns words."
  [name new]
  (when-let [r (or (image-name-refusal name) (unless (= name new) (new-image-name-refusal new)))] (error r))
  (unless (util/dir? (image-directory name)) (error (string "no snapshot named " name " is kept here")))
  (if (= name new)
    (string "snapshot " name " keeps its name")
    (do
      (when (util/exists? (image-directory new)) (error (string "a snapshot named " new " is already kept here")))
      (os/rename (image-directory name) (image-directory new))
      (when-let [m (saved-image-manifest new)]
        (put m "name" new)
        (write-private (manifest-path new) (json/encode m 2)))
      (when (= (restore-pointer) name) (write-private (restore-pointer-path) (string new "\n")))
      # The organism running from it remembers it by its new name.
      (when (= name (get-in organism/state [:image :name])) (put-in organism/state [:image :name] new))
      (string "snapshot " name " renamed " new))))

(defn request-image-restore
  "Leave the one-shot pointer to snapshot NAME for the next launch that owns
  the organism, once NAME can boot on this build. Returns words."
  [name]
  (when-let [r (saved-image-refusal name)] (error r))
  (private-dir (images-directory))
  (write-private (restore-pointer-path) (string name "\n"))
  (string "snapshot " name " is the next launch's"))

# ------------------------------------------------------------- a save

(defn- turn-in-flight? [] (truthy? (some |(turn/running-turn $) (keys turn/runtime))))

(defn take-image
  "Freeze this organism now as snapshot NAME: its cells stopped, its state
  written, its cells started again. Returns words; raises where it cannot."
  [name]
  (when-let [r (image-name-refusal name)] (error r))
  (def started (util/monotonic))
  (private-dir (images-directory))
  (private-dir (image-directory name))
  (def [bytes unsaved] (freeze/freeze))
  (def size (freeze/write-image (image-path name) bytes))
  (unless (freeze/image-complete? (image-path name))
    (error (string "the image saved as " name " is incomplete")))
  (def saved (util/now-ms))
  (def gen (last (generations/all)))
  (def manifest @{"format" format-version "name" name "saved_at" (util/iso-time saved)
                  "saved" (math/floor (/ saved 1000))
                  "build" organism/version "stamp" (freeze/build-stamp) "janet" janet/version
                  "platform" (string (os/which) "-" (os/arch))
                  "generation" (when gen (gen "n"))
                  "folder_key" (try (launch/folder-key) ([_] nil))
                  "bytes" size "unsaved" unsaved})
  (write-private (manifest-path name) (json/encode manifest 2))
  (put organism/state :image @{:name name :saved saved})
  # The way back in the shell's words, as this module's other answers give
  # it (/snapshots lists them).
  (string "Snapshot " name " taken in " (string/format "%.2f" (- (util/monotonic) started)) "s ("
          (util/size-text (manifest "bytes")) "): /snapshots switch " name " goes back to it"
          (if (empty? unsaved) ""
            (string "\nnot kept, it cannot be frozen (" (length unsaved) "):"
                    (string/join (map |(string "\n  " ($ "kind") " " ($ "name") ": " ($ "reason")) unsaved))))))

(defn image-save-refusal
  "Why this organism cannot freeze itself as snapshot NAME, or nil."
  [name]
  (or (new-image-name-refusal name)
      (unless (organism/state :store) "only a booted organism takes a snapshot; this process runs none")))

(defn- waiting-refusal
  "Why another save or switch cannot wait beside the one that does."
  []
  (if-let [[name] (waiting-switch)]
    (string "a switch to " (place-text name) " already waits for the turn in flight to end")
    "a save or a switch already waits for the turn in flight to end"))

(defn- when-idle
  "Run F once no turn is in flight, in a task of its own; its words, or
  UNDONE and why it failed, go to the log and to whoever asked.  SWITCH
  is [NAME] when F is a switch to NAME, which switch-image can call off."
  [task-name undone f &opt switch]
  (put state :wait
       @{:switch switch
         :task (tasks/spawn task-name
                            (fn []
                              (ev/sleep 0.3)
                              (while (turn-in-flight?) (ev/sleep 0.5))
                              (put state :wait nil)
                              (def [ok said] (try [true (f)] ([e] [false (string undone ": " e)])))
                              (tasks/log said)
                              (organism/notice (util/capitalized said) :answer true :level (if ok :info :error))))}))

(defn save-image
  "Freeze this organism -- every value, closure and definition it holds now --
  as snapshot NAME (a dated name when none) under ~/.nodecode/snapshots/, once
  no turn is in flight, and go on from it. Returns words."
  [&opt name]
  (def name (or name (dated-image-name)))
  (when-let [r (image-save-refusal name)] (error r))
  (if (turn-in-flight?)
    (do
      # One wait at a time: a name it would not take is never promised.
      (when (state :wait) (error (waiting-refusal)))
      (when-idle "image-save-idle" (string "snapshot " name " was not taken") (fn [] (take-image name)))
      (string "snapshot " name " will be taken once no turn is running"))
    (take-image name)))

# ------------------------------------------------------------- a switch

(defn- become!
  "Replace this organism's evolved state with snapshot NAME's -- nil: the
  folder's, as a plain launch loads it -- live, in this process."
  [name]
  (def payload (when name (freeze/read-image (image-path name))))
  (def floor (registry/floor-engaged?))
  (registry/lower-floor!)
  (defer (when floor (registry/engage-floor!))
    (freeze/reset-all!)
    (if name
      (let [[ok missing] (try [true (freeze/thaw! payload)] ([e] [false e]))]
        (if ok
          (let [m (saved-image-manifest name)]
            (put organism/state :image @{:name name :saved (when m (* 1000 (m "saved")))})
            (put organism/state :boot @{:cells (cells/report) :layer {:loaded @[] :skipped @[]}
                                        :snapshot name :unsaved (when m (m "unsaved")) :missing missing})
            (string "running from snapshot " name " now"))
          (do
            (freeze/reset-all!)
            (put organism/state :image nil)
            (boot/load-evolved)
            (string "snapshot " name " could not be booted (" missing "): running fresh from files now"))))
      (do (put organism/state :image nil)
        (boot/load-evolved)
        "running fresh from files now"))))

(defn- call-off!
  "Drop the switch waiting for the turn in flight to end; => where it was going, in words."
  []
  (def {:task task :switch [to]} (state :wait))
  (put state :wait nil)
  (tasks/cancel task)
  (place-text to))

(defn- stays?
  "Whether a switch to NAME asks to stay where the organism is while a
  switch away from it waits: that one is called off."
  [name]
  (when-let [[to] (waiting-switch)] (and (not= name to) (= name (running-image)))))

(defn switch-refusal
  "Why this organism cannot run snapshot NAME -- nil: the folder -- in its
  own place, or nil when it can."
  [name]
  (unless (stays? name)
    (or (and name (saved-image-refusal name))
        (unless (organism/state :store) "only a booted organism switches; this process runs none")
        (and (nil? name) (nil? (organism/state :image)) "already running fresh from files")
        # A switch waiting to somewhere else gives way to this one; a save
        # or a restore, or the same switch, does not.
        (when (state :wait)
          (unless (when-let [[to] (waiting-switch)] (not= name to)) (waiting-refusal))))))

(defn switch-image
  "Run snapshot NAME -- nil: the folder -- in this organism's place once no
  turn is in flight: the same process, its store held throughout. A restore
  pointer left for the next launch gives way to it, and so does a switch
  to somewhere else that still waits. Asked for what already runs while a
  switch away from it waits, it calls that switch off. The snapshot already
  running can be asked for: it comes back as it was taken, what changed
  since dropped. Returns words."
  [name]
  (when-let [r (switch-refusal name)] (error r))
  (if (stays? name)
    (string "staying on " (place-text name) ": the switch to " (call-off!) " is called off")
    (let [instead (when (state :wait) (call-off!))]
      (when (util/file? (restore-pointer-path)) (os/rm (restore-pointer-path)))
      (if (turn-in-flight?)
        (do (when-idle "image-switch-idle" (string "not switched to " (place-text name)) (fn [] (become! name)) [name])
          (string (if (and name (= name (running-image)))
                    (string "going back to " (place-text name) " as it was taken")
                    (string "switching to " (place-text name)))
                  " once no turn is running"
                  (if instead (string ", instead of " instead) "")))
        (become! name)))))

# ------------------------------------------------------------- a restore

(defn restore-image
  "Snapshot NAME for this home: the restore pointer is left and the next
  launch that owns the organism boots it. While this organism serves
  (RESTART, the default there), it exits once no turn is in flight for it."
  [name &named restart]
  (def restart (if (nil? restart) (truthy? (gateway/state :stop)) restart))
  (def text (request-image-restore name))
  (if restart
    (do (when-idle "image-restore-idle" (string "not restarted for snapshot " name) (fn [] ((gateway/state :stop)) (string "exiting for snapshot " name)))
      (string text "; this organism exits once no turn is in flight, and the next launch boots it"))
    (string text ": the next launch boots it")))

(defn follow-restore-pointer
  "The owning launch's restore, before any folder loads: when the pointer
  names a snapshot, take the pointer (one-shot, gone first, so a snapshot
  that cannot boot boots nothing twice) and boot it. Returns the boot report,
  or nil: no restore asked, or one that could not be honoured (said once)."
  []
  (when (util/file? (restore-pointer-path))
    (def name (restore-pointer))
    (os/rm (restore-pointer-path))
    (def refusal (if name (saved-image-refusal name) "the restore pointer names no snapshot"))
    (if refusal
      (do (eprint "snapshot: not restored: " refusal) nil)
      (let [[ok v] (try [true (freeze/read-image (image-path name))] ([e] [false e]))]
        (if (not ok)
          (do (eprint "snapshot: not restored: " v) nil)
          (let [[ok missing] (try [true (freeze/thaw! v)] ([e] [false e]))]
            (if ok
              (let [m (saved-image-manifest name)]
                (eprint "snapshot: booting " name)
                (def now (try (launch/folder-key) ([_] nil)))
                (when (and now (m "folder_key") (not= now (m "folder_key")))
                  (eprint "snapshot: the cell folder moved since snapshot " name " was taken; this snapshot "
                          "runs as it was taken, and a plain launch loads the folder as it is now"))
                (put organism/state :image @{:name name :saved (* 1000 (m "saved"))})
                (def report @{:cells (cells/report) :layer {:loaded @[] :skipped @[]}
                              :snapshot name :unsaved (m "unsaved") :missing missing})
                (put organism/state :boot report)
                report)
              (do (eprint "snapshot: not restored: " missing)
                (freeze/reset-all!)
                nil))))))))

(put boot/hooks :restore follow-restore-pointer)

# --------------------------------------------------- commands and the gateway

(defn snapshots-command
  "/snapshots without a picker: the list, or a verb acting as the shell's
  rows do: switch NAME|fresh (or fresh alone), restore NAME, rename NAME
  NEW, delete NAME."
  [words]
  (def words (filter |(not (empty? $)) (map string words)))
  (def [verb a b] words)
  (cond
    (empty? words) (saved-images-text (running-image))
    (and (= verb "list") (= 1 (length words))) (saved-images-text (running-image))
    (and (= verb "switch") (= 2 (length words))) (switch-image (if (= a "fresh") nil a))
    (and (= verb "fresh") (= 1 (length words))) (switch-image nil)
    (and (= verb "restore") (= 2 (length words))) (restore-image a)
    (and (= verb "rename") (= 3 (length words))) (rename-saved-image a b)
    (and (= verb "delete") (= 2 (length words))) (delete-saved-image a)
    (error "/snapshots takes switch NAME or fresh, restore NAME, delete NAME or rename NAME NEW; alone, it lists them")))

(defn admin-op
  "The gateway's snapshot operations, named as upstream's routes are."
  [op args]
  (case op
    "images" (saved-images-text (running-image))
    "image-save" (save-image (get args 0))
    "image-restore" (restore-image (get args 0))
    "image-switch" (let [n (get args 0)] (switch-image (if (or (nil? n) (= n "fresh")) nil n)))
    "image-delete" (delete-saved-image (get args 0))
    "image-rename" (rename-saved-image (get args 0) (get args 1))
    "snapshots" (snapshots-command args)
    (error (string "no snapshot op " op))))

(def admin-ops ["images" "image-save" "image-restore" "image-switch" "image-delete" "image-rename" "snapshots"])

(evolve/expose 'save-image save-image "Freeze this organism as snapshot NAME (a dated name when none).")
(evolve/expose 'switch-image switch-image "Run snapshot NAME in this organism's place; nil: the folder.")
(evolve/expose 'restore-image restore-image "Have the next launch boot snapshot NAME.")
(evolve/expose 'snapshots (fn [] (saved-images-text (running-image))) "The snapshots this home keeps.")

