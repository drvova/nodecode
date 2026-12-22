# checkpoint.janet -- turn-tree checkpoints: head, navigation, captures, list.
#
# SPDX-License-Identifier: MIT
#
# Upstream `session/checkpoint.lisp` (with the capture boundary and the head
# writer from `session/snapshot.lisp`, `session/lifecycle.lisp` and the
# gateway's navigation).  Turns form an append-only tree: each turn.started
# stamps the head that admitted it as `parent-turn-id`, and each session has
# one durable, movable head.  A rewind appends session.head_moved; redo is
# the same fact aimed at the abandoned head (`previous-turn-id` in every move
# makes it addressable).  The visible transcript is exactly the head's
# ancestor chain.  Nothing is hidden, deleted or renumbered: abandoned
# branches stay navigable forever.
#
# The workspace rides along: at each turn boundary (a turn's prompt, each
# tool result) the session's folder is captured into the shadow store
# (snapshot.janet) and a session.workspace_captured fact names the tree,
# with `checkpoint-id`, `boundary-kind` and `turn-id`.  A rewind restores
# the tree from before the boundary it undoes, path by path, refusing any
# path someone else wrote since the session's last capture.
#
# A fork composes, never copies: a child session created with an anchor
# references the parent chain through that anchor, frozen at the parent's
# fork-time log position.  A parent rewind after the fork cannot change it.
#
# Upstream also folds a session's KV store back on a rewind; the Janet port
# keeps no per-session KV, so there is nothing to fold.

(import ./util)
(import ./sys)
(import ./json)
(import ./store)
(import ./organism)
(import ./slot)
(import ./registry)
# The shadow-repository snapshot engine rides a slot (slot.janet): only a
# turn that captures its workspace unpacks it.
(def- snapshot-slot
  (slot/declare "./snapshot" ['anchor-tree 'capture-anchored 'capture-tree 'enabled? 'ensure-store
                              'note-anchoring-capture 'restore 'stage 'staged-changed-paths
                              'staged-tree-diffs-batched 'trees-with-app-writes 'windows-changed-paths 'workspace-diff-document]))
(slot/stubs snapshot-slot "snapshot"
            [anchor-tree capture-anchored capture-tree enabled? ensure-store
             note-anchoring-capture restore stage staged-changed-paths
             staged-tree-diffs-batched trees-with-app-writes windows-changed-paths workspace-diff-document])
(def- snapshot/empty-tree
  "The empty tree, hardwired inside git itself (snapshot.janet's)."
  "4b825dc642cb6eb9a060e54bf8d69288fbee4904")

(def kind-head-moved "session.head_moved")
(def kind-captured "session.workspace_captured")
(def head-move-reason-retract
  "The session.head_moved reason a retraction writes: a cancelled turn that
  produced nothing, taken off the visible chain at the operator's request."
  "retract")
(def replay-suppressed
  "Evidence kinds: durable, never a transcript row, so never replayed or streamed."
  {kind-head-moved true kind-captured true "turn.suspended" true "turn.resume_claimed" true
   "session_input_queue_snapshot_updated" true})

# ------------------------------------------------------------- reading

(defn- own-events [st sid] (store/session-events st sid))

(defn- newest
  "The newest of SID's own events PRED accepts, or nil."
  [st sid pred]
  (def s (store/session st sid))
  (var out nil)
  (when s
    (def seqs (s :seqs))
    (var i (dec (length seqs)))
    (while (and (nil? out) (>= i 0))
      (def e (store/event st (seqs i)))
      (when (pred e) (set out e))
      (-- i)))
  out)

(defn- of-type [t] (fn [e] (= t (e "type"))))

(defn- durable-id [prefix]
  (def alphabet "0123456789abcdefghijklmnopqrstuvwxyz")
  (defn b36 [n]
    (var n (math/floor n))
    (def out @"")
    (while (pos? n) (buffer/push-byte out (get alphabet (% n 36))) (set n (math/floor (/ n 36))))
    (string (string/reverse (if (empty? out) "0" out))))
  (string prefix "-" (b36 (os/time)) "-" (string/ascii-lower (util/random-id "" 10))))

# ------------------------------------------------ lineage, parents, head

(defn fork-edge
  "SID's fork link as [parent anchor-turn-id anchor-log-position]."
  [st sid]
  (def s (store/session st sid))
  (if s [(s "parent") (s "anchor-turn-id") (s "fork_cursor")] [nil nil nil]))

(defn lineage
  "Fork ancestry as [[ancestor anchor-turn-id anchor-log-position] ...],
  root first, SID itself excluded. A parent link without an anchor is
  provenance only and contributes nothing."
  [st sid]
  (def out @[])
  (var id sid)
  (var depth 0)
  (while (< depth 64)
    (def [parent anchor position] (fork-edge st id))
    (if (and parent anchor)
      (do (array/insert out 0 [parent anchor (or position 0)]) (set id parent) (++ depth))
      (set depth 64)))
  out)

(defn standing-chain
  "SID's anchored fork chain, root first, SID last."
  [st sid]
  [;(map first (lineage st sid)) sid])

(defn composed-events
  "The events SID composes: each anchored ancestor's up to the log position
  its fork froze it at, then its own, in log order per segment."
  [st sid]
  (def out @[])
  (each [ancestor _ position] (lineage st sid)
    (each e (own-events st ancestor) (when (<= (e "seq") position) (array/push out e))))
  (array/concat out (own-events st sid)))

(defn turn-parents
  "TURN-ID -> parent turn id (nil = root) for every turn.started of SID.
  Rows written before the turn tree (no schema_version 2) chain linearly."
  [st sid]
  (def parents @{})
  (var previous nil)
  (each e (own-events st sid)
    (when (= "turn.started" (e "type"))
      (def id (e "turn_id"))
      (put parents id (or (get-in e ["payload" "parent-turn-id"])
                          (when (< (or (e "schema_version") 1) 2) previous)))
      (set previous id)))
  parents)

(defn composed-parents
  "TURN-ID -> parent across the fork lineage plus SID itself."
  [st sid]
  (def combined @{})
  (each id (standing-chain st sid) (merge-into combined (turn-parents st id)))
  combined)

(defn chain-set-from
  "The ancestor chain of HEAD in PARENTS as a set (cycle-guarded)."
  [parents head]
  (def chain @{})
  (var id head)
  (while (and id (not (chain id)))
    (put chain id true)
    (set id (parents id)))
  chain)

(defn head-turn-id
  "SID's current head turn id, or nil at the root: the newest turn.started or
  session.head_moved wins; a fork with neither starts at its anchor."
  [st sid]
  (def e (newest st sid |(index-of ($ "type") ["turn.started" kind-head-moved])))
  (cond
    (nil? e) (get (fork-edge st sid) 1)
    (= "turn.started" (e "type")) (e "turn_id")
    (get-in e ["payload" "target-turn-id"])))

(defn head-stamp
  "The log position of SID's newest session.head_moved, or 0."
  [st sid]
  (if-let [e (newest st sid (of-type kind-head-moved))] (e "seq") 0))

(defn visible-turn-set
  "[chain-set head-turn-id] for SID's current head: the set holds exactly the
  visible turn ids, across the fork lineage."
  [st sid]
  (def head (head-turn-id st sid))
  [(chain-set-from (composed-parents st sid) head) head])

(defn turn-visible?
  "Turn-bearing facts are visible on the head chain only; turn-less facts
  always are."
  [turn-id visible-set]
  (or (nil? turn-id) (truthy? (visible-set turn-id))))

(defn known-turn?
  "Whether TURN-ID has a turn.started in SID's composed tree."
  [st sid turn-id]
  (some (fn [id] (find |(and (= turn-id ($ "turn_id")) (= "turn.started" ($ "type"))) (own-events st id)))
        (standing-chain st sid)))

(defn turn-end-log-position
  "The newest log position of TURN-ID's events, or 0."
  [st sid turn-id]
  (var out 0)
  (each id (standing-chain st sid)
    (each e (own-events st id) (when (= turn-id (e "turn_id")) (set out (max out (e "seq"))))))
  out)

(defn turn-input
  "The committed prompt of TURN-ID."
  [st sid turn-id]
  (some (fn [id] (when-let [e (find |(and (= turn-id ($ "turn_id")) (= "turn.started" ($ "type"))) (own-events st id))]
                   (get-in e ["payload" "input"])))
        (standing-chain st sid)))

(defn- steer-input?
  "Whether EV is a text typed into a turn while it ran: a steer, not the
  prompt that opened it nor an exit's wake."
  [ev]
  (and (= "turn.input_committed" (ev "type")) (= "steer" (get-in ev ["payload" "kind"]))))

(defn turn-steers
  "The texts typed into TURN-ID while it ran (steers), in order: with its
  prompt, all that was asked in it."
  [st sid turn-id]
  (or (some (fn [id]
              (def own (seq [e :in (own-events st id)
                             :when (and (= turn-id (e "turn_id")) (steer-input? e))]
                         (get-in e ["payload" "message"])))
              (unless (empty? own) own))
            (standing-chain st sid))
      @[]))

(defn turn-woken?
  "Whether TURN-ID began on a wake (a background exit), not on a prompt."
  [st sid turn-id]
  (truthy? (some (fn [id] (find |(and (= turn-id ($ "turn_id")) (= "turn.input_committed" ($ "type"))
                                      (= "wake" (get-in $ ["payload" "kind"])))
                                (own-events st id)))
                 (standing-chain st sid))))

# ------------------------------------------------------- the head writer

(defn move-head
  "Append session.head_moved re-pointing SID's head at TARGET (nil = the
  root, before the first turn). The caller has refused an active turn.
  Returns {:previous-turn-id :target-turn-id :log-position}."
  [st sid target &named reason boundary-kind restored-checkpoint-id]
  (def previous (head-turn-id st sid))
  (def payload @{"reason" (or reason "rewind") "boundary-kind" (or boundary-kind "turn")
                 "source-watermark" (store/session-cursor st sid)})
  (when target (put payload "target-turn-id" target))
  (when restored-checkpoint-id (put payload "restored-checkpoint-id" restored-checkpoint-id))
  (when previous (put payload "previous-turn-id" previous))
  (def e (store/append st sid kind-head-moved payload))
  {:previous-turn-id previous :target-turn-id target :log-position (e "seq")})

(defn last-head-move-origin
  "previous-turn-id of the newest session.head_moved, or nil: where the
  operator most recently navigated away from. A retraction offers none."
  [st sid]
  (when-let [e (newest st sid (of-type kind-head-moved))]
    (unless (= head-move-reason-retract (get-in e ["payload" "reason"]))
      (get-in e ["payload" "previous-turn-id"]))))

(defn- redo-chain-origin
  "The origin of the newest head move no later redo answered: walking the
  moves back, each redo passes over one rewind before it, so redo after
  redo climbs back through as many rewinds.  A retraction ends the walk."
  [st sid]
  (def s (store/session st sid))
  (var owed 0)
  (var out nil)
  (var done false)
  (when s
    (def seqs (s :seqs))
    (var i (dec (length seqs)))
    (while (and (not done) (>= i 0))
      (def e (store/event st (seqs i)))
      (when (= kind-head-moved (e "type"))
        (def reason (get-in e ["payload" "reason"]))
        (cond
          (= head-move-reason-retract reason) (set done true)
          (= "redo" reason) (++ owed)
          (pos? owed) (-- owed)
          (do (set out (get-in e ["payload" "previous-turn-id"])) (set done true))))
      (-- i)))
  out)

(defn redo-origin
  "Where a redo returns to: the origin of the newest rewind no redo has
  answered yet, once it is off the visible chain, else nil."
  [st sid]
  (def origin (redo-chain-origin st sid))
  (def head (head-turn-id st sid))
  # Forward only: the origin's own chain runs through where the head is.
  (when (and origin (not ((first (visible-turn-set st sid)) origin))
             (known-turn? st sid origin)
             (or (nil? head) ((chain-set-from (composed-parents st sid) origin) head)))
    origin))

(defn- redo-refusal
  "Why SID has nothing to redo: its newest head move left turns on a branch
  the head is not behind, or left none.  (A redo's own origin stays on the
  chain.)"
  [st sid]
  (def origin (last-head-move-origin st sid))
  (if (and origin (known-turn? st sid origin) (not ((first (visible-turn-set st sid)) origin)))
    "nothing to redo: the turns you left are on another branch · /tree lists every turn"
    "nothing to redo: no rewind to return to"))

(defn rewound-to-start?
  "Whether SID's head was moved back before its first turn, its turns off
  the chain and a redo away."
  [st sid]
  (and (nil? (head-turn-id st sid)) (truthy? (redo-origin st sid))))

(defn broadcast-head-moved
  "Tell every peer the transcript changed: the resubscribe replay now serves
  only the visible chain."
  [sid new-head previous-head boundary reason]
  (organism/publish @{"type" "session_checkpoint_undo_applied" "session_id" sid
                      "target_turn_id" (or new-head "") "previous_turn_id" (or previous-head "")
                      "reason" reason "boundary" boundary} sid)
  (organism/publish @{"type" "session_resync_required" "session_id" sid} sid))

# ------------------------------------------------------- capture facts

(defn record-capture
  "Durably record one workspace capture. The envelope's turn_id stays empty
  (the payload carries the turn). Returns [log-position checkpoint-id]."
  [st sid &named turn-id command-id boundary-kind tool-call-id tree-sha pre-tree-sha
   unavailable-reason anchor-position checkpoint-id]
  (def id (or checkpoint-id (durable-id "checkpoint")))
  (def payload @{"checkpoint-id" id "boundary-kind" boundary-kind})
  (each [k v] [["turn-id" turn-id] ["tool-call-id" tool-call-id] ["tree-sha" tree-sha]
               ["pre-tree-sha" pre-tree-sha]
               ["unavailable-reason" (when unavailable-reason (string/ascii-lower (string unavailable-reason)))]
               ["anchor-position" anchor-position]]
    (unless (nil? v) (put payload k v)))
  (def e (store/append st sid kind-captured payload :command-id command-id))
  [(e "seq") id])

(defn workspace-captures
  "Capture facts across the fork lineage plus SID, oldest first; TURN-IDS,
  when given, keeps only those turns'. Ancestor segments are cut at their
  anchor position, so a parent's later captures never leak in."
  [st sid &opt turn-ids]
  (def wanted (when turn-ids (tabseq [t :in turn-ids] t true)))
  (seq [e :in (composed-events st sid)
        :when (= kind-captured (e "type"))
        :let [p (e "payload")]
        :when (or (nil? wanted) (wanted (p "turn-id")))]
    @{:checkpoint-id (p "checkpoint-id") :boundary-kind (p "boundary-kind") :turn-id (p "turn-id")
      :tool-call-id (p "tool-call-id") :tree-sha (p "tree-sha") :pre-tree-sha (p "pre-tree-sha")
      :anchor-position (p "anchor-position") :log-position (e "seq")}))

(defn turn-boundary-captured?
  "Whether SID already carries a capture for TURN-ID at BOUNDARY-KIND."
  [st sid turn-id boundary-kind]
  (truthy? (find |(and (= kind-captured ($ "type")) (= turn-id (get-in $ ["payload" "turn-id"]))
                       (= boundary-kind (get-in $ ["payload" "boundary-kind"])))
                 (own-events st sid))))

(def- too-large-recorded @{})   # sid -> [store-table cwd]

(defn- background-result?
  "Whether the tool result at log POSITION left its call running in the background."
  [st position]
  (when (number? position)
    (when-let [e (store/event st position)]
      (dictionary? (get-in e ["payload" "metadata" "background_shell"])))))

(defn- unchanged-tool-capture? [st boundary-kind pre tree position]
  (and (= boundary-kind "tool_result") (string? pre) (string? tree) (= pre tree)
       (not (background-result? st position))))

(defn capture-boundary
  "Capture SID's workspace at a turn boundary and record the fact. TREE-SHA,
  when given, is the tree the boundary already read (a tool step's post-tree):
  it is anchored, not walked again. Never raises: every failure degrades to a
  fact with no tree, or to nil. A fact that would only repeat one before it
  -- a tool call that changed nothing, a too-large workspace the session
  already recorded over its folder -- is not written, and :checkpoint-id is
  nil. Returns {:checkpoint-id :tree-sha :unavailable}, or nil when captures
  are off or the session has no folder."
  [st sid turn-id &named command-id boundary-kind tool-call-id pre-tree-sha tree-sha anchor-position store]
  (when (snapshot/enabled?)
    (try
      (let [workspace (get (store/session st sid) "cwd")]
        (when workspace
          (def note (string "checkpoint " boundary-kind " " turn-id))
          (def [shadow unavailable] (if store [store nil] (snapshot/ensure-store workspace sid)))
          (defn record [shadow tree unavailable]
            (if (or (unchanged-tool-capture? st boundary-kind pre-tree-sha tree anchor-position)
                    (and (= unavailable :workspace-too-large)
                         (= [st workspace] (too-large-recorded sid))))
              @{:checkpoint-id nil :tree-sha tree :unavailable unavailable}
              (let [[_ id] (record-capture st sid :turn-id turn-id :command-id command-id
                                           :boundary-kind boundary-kind :tool-call-id tool-call-id
                                           :tree-sha tree :pre-tree-sha pre-tree-sha
                                           :unavailable-reason unavailable :anchor-position anchor-position)]
                (cond (= unavailable :workspace-too-large) (put too-large-recorded sid [st workspace])
                      tree (put too-large-recorded sid nil))
                # The repack lane's cadence: off the turn's fiber, so a repack
                # never holds the turn.
                (when (and shadow tree)
                  (ev/go (fn [] (try (snapshot/note-anchoring-capture shadow) ([_] nil)))))
                @{:checkpoint-id id :tree-sha tree :unavailable unavailable})))
          (cond
            (nil? shadow) (record nil nil unavailable)
            tree-sha (try (do (snapshot/anchor-tree shadow tree-sha note) (record shadow tree-sha nil))
                       ([e] (when (= e registry/cancel-signal) (error e))
                         (record shadow nil :capture-failed)))
            (let [[tree refusal] (snapshot/capture-anchored shadow note)]
              (record shadow tree refusal)))))
      ([e] (when (= e registry/cancel-signal) (error e))
        (eprint "workspace capture skipped: " e) nil))))

(def- app-writes
  "What the app handed out to be written as a file, newest last: [log
  position, git blob sha].  Live-only: a call's window closes with this
  process too."
  @[])

(defn note-app-write
  "TEXT leaves the app to be saved as a file (/export), wherever its reader
  saves it.  A call running meanwhile did not write it, so a window open now
  leaves a file that holds exactly TEXT out of what its call changed."
  [st text]
  (array/push app-writes [(store/cursor st) (util/hex (sys/sha1 (string "blob " (length text) "\0" text)))])
  (when (> (length app-writes) 64) (array/remove app-writes 0)))

(defn- less-app-writes
  "TREES, what a window opened on at log POSITION, with the app's own writes
  since in them as POST holds them (snapshot/trees-with-app-writes); TREES
  as they are when there were none, or git cannot say."
  [shadow trees post position]
  (def blobs (seq [[at sha] :in app-writes :when (>= at position)] sha))
  (if (or (empty? blobs) (= (last trees) post)) trees
    (try (snapshot/trees-with-app-writes shadow trees post blobs)
      ([e] (when (= e registry/cancel-signal) (error e)) trees))))

(defn open-bracket
  "Open a mutation window over SID's workspace: a walk of its own, anchored.
  Returns [store tree log-position], or nil when captures are off or the capture degrades."
  [st sid note]
  (when (snapshot/enabled?)
    (try
      (when-let [cwd (get (store/session st sid) "cwd")]
        (def [shadow _] (snapshot/ensure-store cwd sid))
        (when shadow
          (def [tree _] (snapshot/capture-anchored shadow (string "baseline " (or note ""))))
          (when tree [shadow tree (store/cursor st)])))
      ([_] nil))))

(defn close-detached-window
  "Close a detached tool call's workspace window (upstream's
  close-detached-workspace-window): a call that went on in the background
  past its yield keeps writing after its tool_result bracket closed, so its
  exit is the window's true end.  Recaptures SID's workspace and derives the
  diff from the call's ORIGINAL baseline (the pre tree its yield capture
  stamped), one document over everything the call wrote, the app's own
  writes since the yield left out.  Returns
  [document tree-sha yield-tree-sha], all nil when captures are off, the
  call has no capture fact, nothing changed since the yield capture, or the
  derivation degrades.  Never raises; writes no fact -- the caller owns
  them."
  [st sid tool-call-id]
  (or (try
        (when (snapshot/enabled?)
          (def capture (last (filter |(= tool-call-id ($ :tool-call-id)) (workspace-captures st sid))))
          (def yield-tree (and capture (capture :tree-sha)))
          (def cwd (get (store/session st sid) "cwd"))
          (when (and yield-tree cwd)
            (def [shadow _] (snapshot/ensure-store cwd sid))
            (when shadow
              (def tree (snapshot/capture-tree shadow))
              (def [pre since] (less-app-writes shadow [(or (capture :pre-tree-sha) yield-tree) yield-tree]
                                                tree (capture :log-position)))
              (unless (= tree since)
                (snapshot/anchor-tree shadow tree (string "completion " tool-call-id))
                [(snapshot/workspace-diff-document shadow pre tree) tree since]))))
        ([_] nil))
      [nil nil nil]))

(defn close-bracket
  "Close the bracket open-bracket gave: one walk. Returns [post-tree
  document pre-tree]: PRE-TREE the tree the calls started from, the app's
  own writes since in it, DOCUMENT the diff from it when the calls changed
  anything; [nil nil PRE] when the walk fails."
  [shadow pre position]
  (try
    (let [post (snapshot/capture-tree shadow)
          [pre] (less-app-writes shadow [pre] post position)]
      [post (when (not= post pre) (snapshot/workspace-diff-document shadow pre post)) pre])
    ([_] [nil nil pre])))

# ----------------------------------------------------- restore targets

(defn- chain-capture-tree [capture chain-set]
  (def t (capture :turn-id))
  (and (or (nil? t) (chain-set t)) (capture :tree-sha)))

(defn restore-tree-for-checkpoint
  "The tree to restore for TARGET: a user_message capture's own tree (the
  workspace as the prompt found it, edits made by hand since the turn before
  included); else the newest capture strictly before it on its own chain
  with a tree -- a tool_result capture postdates the write it must reverse
  -- or the checkpoint's own tree when it is the chain's first."
  [captures target parents]
  (when-let [index (find-index |(= target ($ :checkpoint-id)) captures)]
    (def own (captures index))
    (when (and (= "user_message" (own :boundary-kind)) (own :tree-sha))
      (break (own :tree-sha)))
    (def chain-set (chain-set-from parents ((captures index) :turn-id)))
    (var out nil)
    (var i (dec index))
    (while (and (nil? out) (>= i 0))
      (set out (chain-capture-tree (captures i) chain-set))
      (-- i))
    (or out ((captures index) :tree-sha))))

(defn session-head-tree
  "The tree the session last recorded at HEAD -- the conflict baseline for a
  restore, never current disk: the newest capture of the nearest turn up
  HEAD's chain that has one, else the newest capture on no turn."
  [captures parents head]
  (def newest-of @{})
  (var loose nil)
  (each c captures
    (when-let [tree (c :tree-sha)]
      (if (c :turn-id) (put newest-of (c :turn-id) tree) (set loose tree))))
  (var out nil)
  (def seen @{})
  (var id head)
  (while (and (nil? out) id (not (seen id)))
    (put seen id true)
    (set out (newest-of id))
    (set id (parents id)))
  (or out loose))

(defn conflict-baseline-tree
  "The session's last recorded write at HEAD, else the empty tree: a session
  that recorded nothing claims nothing."
  [captures parents head]
  (or (session-head-tree captures parents head) snapshot/empty-tree))

(defn moved-turns
  "The turns whose calls a head move from FROM to TO undoes or redoes: the
  turns on one chain and not the other, plus EXTRA (the turn whose own
  boundary is the target).  => a set."
  [parents from to & extra]
  (def a (chain-set-from parents from))
  (def b (chain-set-from parents to))
  (def out @{})
  (eachk t a (unless (b t) (put out t true)))
  (eachk t b (unless (a t) (put out t true)))
  (each t extra (when t (put out t true)))
  out)

(defn call-windows
  "The [pre post] trees of every call of TURNS that changed the workspace:
  the bracket around the call (its tool_result capture), or a detached
  call's window past its yield.  Only a path one of them changed is a
  session write a restore may touch; what changed between them -- an
  editor's save, an /export between turns -- is the user's."
  [captures turns]
  (seq [c :in captures
        :when (= "tool_result" (c :boundary-kind))
        :when (turns (c :turn-id))
        :when (and (c :pre-tree-sha) (c :tree-sha) (not= (c :pre-tree-sha) (c :tree-sha)))]
    [(c :pre-tree-sha) (c :tree-sha)]))

(defn checkpoint-changed-files
  "The paths restoring CHECKPOINT-ID would actually touch: the worktree
  against the checkpoint's undo-target tree, minus the paths a restore would
  refuse as foreign writes. Returns [paths known]: KNOWN is false only for an
  unknown checkpoint; every degradation answers an empty list."
  [st sid checkpoint-id]
  (def captures (workspace-captures st sid))
  (def capture (find |(= checkpoint-id ($ :checkpoint-id)) captures))
  (if (nil? capture)
    [@[] false]
    (let [parents (composed-parents st sid)
          tree (restore-tree-for-checkpoint captures checkpoint-id parents)]
      [(or (when (and tree (snapshot/enabled?))
             (try
               (let [cwd (get (store/session st sid) "cwd")
                     [shadow _] (if cwd (snapshot/ensure-store cwd sid) [nil nil])]
                 (when shadow
                   (def baseline (conflict-baseline-tree captures parents (head-turn-id st sid)))
                   # One process stages and diffs both trees; the fallback
                   # stages itself and answers per tree.
                   (def batch (snapshot/staged-tree-diffs-batched shadow [baseline tree]))
                   (unless batch (snapshot/stage shadow))
                   (defn tree-paths [t]
                     (def v (if batch (get batch t :unavailable) (snapshot/staged-changed-paths shadow t)))
                     (when (= v :unavailable) (error "diff unavailable"))
                     v)
                   (def baseline-paths (tree-paths baseline))
                   (def conflicts (tabseq [r :in baseline-paths] (r :path) true))
                   (def paths (if (= tree baseline) baseline-paths (tree-paths tree)))
                   # Only what a call of the undone stretch wrote is the
                   # restore's to touch (snapshot/restore's WINDOWS).
                   (def head (head-turn-id st sid))
                   (def claimed (snapshot/windows-changed-paths
                                  shadow (call-windows captures (moved-turns parents head (parents (capture :turn-id))
                                                                             (capture :turn-id)))))
                   (seq [r :in paths :unless (conflicts (r :path)) :when (claimed (r :path))] (r :path))))
               ([_] nil)))
           @[])
       true])))

# ------------------------------------------------------------- listing

(defn- turn-origin [payload]
  (cond (not (util/blank? (payload "wake"))) "wake"
        (= "wake" (payload "kind")) "wake"))

(defn- turn-origins
  "TURN-ID -> what started it, across SID's fork lineage, for every turn no
  one asked: \"wake\" or \"reflection\". A turn absent was a prompt."
  [st sid]
  (def origins @{})
  (each id (standing-chain st sid)
    (each e (own-events st id)
      (cond (= "turn.started" (e "type"))
            (when-let [o (turn-origin (e "payload"))] (put origins (e "turn_id") o))
            (and (index-of (e "type") store/terminal-kinds) (= "reflection" (get-in e ["payload" "recorder"])))
            (put origins (e "turn_id") "reflection"))))
  origins)

(defn- prompted-count
  "How many asked turns the chain up to T holds: T's number as /tree shows it."
  [origins parents t]
  (length (filter |(nil? (origins $)) (keys (chain-set-from parents t)))))

(defn turn-number
  "TURN-ID's number in SID's tree, as /tree names it (`turn 2'): the asked
  turns up to it, it included. Nil for a turn no one asked."
  [st sid turn-id]
  (def origins (turn-origins st sid))
  (unless (origins turn-id) (prompted-count origins (composed-parents st sid) turn-id)))

(defn tool-command-string
  "The executable text a tool call's ARGUMENTS JSON carries: the first of
  command, cmd, code, form that is a string, each ($ \"name\") resolved from
  the call's strings, flattened to one line and quoted. Nil when none."
  [arguments]
  (when (and (string? arguments) (not (empty? arguments)))
    (def root (try (json/decode arguments) ([_] nil)))
    (when (dictionary? root)
      (when-let [text (some |(let [v (root $)] (when (string? v) v)) ["command" "cmd" "code" "form"])]
        (def strings (root "strings"))
        (def ref (peg/compile ~(* "($" (any (set " \t\n")) "\"" (<- (any (if-not "\"" 1))) "\")" ($))))
        (def out @"")
        (var i 0)
        (while (< i (length text))
          (def m (peg/match ref text i))
          (def v (and m (dictionary? strings) (strings (m 0))))
          (if (string? v)
            (let [joined (string/join (filter |(not (empty? $)) (map string/trim (util/lines v))) " ")]
              # Quoted as the call wrote it: a bare value reads as a symbol.
              (buffer/push out "\"" (string/replace-all "\"" "\\\"" (string/replace-all "\\" "\\\\" joined)) "\"")
              (set i (m 1)))
            (do (buffer/push-byte out (get text i)) (++ i))))
        (string out)))))

(defn session-checkpoints
  "Every implicit checkpoint of SID's composed tree, oldest first: each
  turn.started a user_message checkpoint, each turn.tool_result a
  tool_result checkpoint. Off-chain branches are included (the redo
  surface), marked :on-head-chain. A prompt row of a turn no one asked
  names its :origin and has no :turn-number. LIMIT keeps the newest rows."
  [st sid &named limit]
  (def [chain-set head] (visible-turn-set st sid))
  (def parents (composed-parents st sid))
  (def origins (turn-origins st sid))
  (def endings @{})
  (def answers @{})
  (def calls @{})
  # The calls a result came back for: one started and never answered was
  # cut off (the turn stopped while it ran), and is listed as such.
  (def resulted @{})
  (defn ending-of [t] (or (endings t) (do (put endings t @{:steers @[]}) (endings t))))
  (each id (standing-chain st sid)
    (each e (own-events st id)
      (def t (e "turn_id"))
      (def p (e "payload"))
      (case (e "type")
        "turn.tool_call_started" (put calls (p "call-id") {:command (tool-command-string (p "arguments"))
                                                           :started-at (e "occurred_at")})
        "turn.tool_result" (put resulted (p "call-id") true)
        "turn.input_committed" (when (steer-input? e) (array/push ((ending-of t) :steers) (or (p "message") "")))
        "turn.assistant_message_completed"
        (let [text (util/text-of-blocks (p "blocks"))]
          (put answers t text))
        nil)
      (when (index-of (e "type") store/terminal-kinds)
        (def x (ending-of t))
        (put x :ended-at (e "occurred_at"))
        (put x :ending (string/slice (e "type") (inc (string/find "." (e "type"))))))))
  (defn rows-for [id chain]
    (seq [e :in (own-events st id)
          :when (index-of (e "type") ["turn.started" "turn.tool_result" "turn.tool_call_started"])
          :when (or (nil? chain) (chain (e "turn_id")))
          :when (or (not= "turn.tool_call_started" (e "type"))
                    (and (not (resulted (get-in e ["payload" "call-id"])))
                         (get-in endings [(e "turn_id") :ended-at])))]
      (def p (e "payload"))
      (case (e "type")
        "turn.started"
        @{:kind "user_message" :turn-id (e "turn_id") :prompt (or (p "input") "")
          :started-at (e "occurred_at") :log-position (e "seq")}
        "turn.tool_call_started"
        @{:kind "tool_result" :turn-id (e "turn_id") :tool-call-id (or (p "call-id") "")
          :tool-name (or (p "tool-name") "") :tool-command (tool-command-string (p "arguments"))
          :started-at (e "occurred_at") :ended-at (get-in endings [(e "turn_id") :ended-at])
          :ending "cancelled" :log-position (e "seq")}
        (let [call-id (or (p "call-id") "")
              call (calls call-id)]
          @{:kind "tool_result" :turn-id (e "turn_id") :tool-call-id call-id
            :tool-name (or (p "tool-name") "") :tool-command (when call (call :command))
            :started-at (when call (call :started-at)) :ended-at (e "occurred_at")
            :log-position (e "seq")}))))
  (def all-rows @[])
  # The turns a fork copied from its parent are marked: /tree shows where it
  # left.  They are those up to its own anchor, whichever ancestor holds
  # them: a turn its parent had copied and rewound past is none of its.
  (def carried (chain-set-from parents (get (fork-edge st sid) 1)))
  (each [id] (lineage st sid)
    (array/concat all-rows (map |(put $ :inherited true) (rows-for id carried))))
  (array/concat all-rows (rows-for sid nil))
  (sort-by |($ :log-position) all-rows)
  (def rows (if limit (array/slice all-rows (max 0 (- (length all-rows) limit))) all-rows))
  (def captures (workspace-captures st sid (when limit (distinct (map |($ :turn-id) rows)))))
  (defn capture-for [turn-id tool-call-id boundary]
    (find |(and (= boundary ($ :boundary-kind)) (= turn-id ($ :turn-id))
                (or (nil? tool-call-id) (= tool-call-id ($ :tool-call-id))))
          (reverse captures)))
  (seq [row :in rows]
    (def t (row :turn-id))
    (def c (capture-for t (row :tool-call-id) (row :kind)))
    (def out (merge row @{:tree-sha (when c (c :tree-sha)) :checkpoint-id (when c (c :checkpoint-id))
                          :on-head-chain (truthy? (chain-set t))}))
    (when (= "user_message" (row :kind))
      (def origin (origins t))
      (put out :parent-turn-id (parents t))
      (put out :origin origin)
      (put out :turn-number (when (nil? origin) (prompted-count origins parents t)))
      (put out :is-head (= t head))
      (when-let [x (endings t)]
        (put out :ended-at (x :ended-at))
        (put out :ending (x :ending))
        (put out :steers (x :steers)))
      (when (= "reflection" origin)
        (when-let [a (answers t)] (put out :answer a))))
    out))

(defn tree-order
  "ENTRIES (session-checkpoints rows) in tree order, each with the shape the
  picker draws: :depth, :lanes (one boolean per lane the row sits inside,
  true while that lane's parent has more lines forking below) and :fork
  (true on the prompt row where a later line forks off its parent). The
  first line of turns is the trunk; among a turn's children the oldest
  continues the line and comes last, every later child is a line of its own
  one lane deeper, right under the parent's row."
  [entries]
  (def ordered (sort-by |($ :log-position) (array ;entries)))
  (def prompts @{})
  (def children @{})
  (def tools @{})
  (def out @[])
  (each e ordered
    (if (= "user_message" (e :kind))
      (let [parent (e :parent-turn-id)
            key (if (and parent (prompts parent)) parent :root)]
        (put prompts (e :turn-id) e)
        (array/push (or (children key) (do (put children key @[]) (children key))) (e :turn-id)))
      (array/push (or (tools (e :turn-id)) (do (put tools (e :turn-id) @[]) (tools (e :turn-id)))) e)))
  (defn emit-row [e depth lanes fork]
    (array/push out (merge e @{:depth depth :lanes lanes :fork fork})))
  (var emit nil)
  (defn emit-lines [ids depth lanes]
    (def later (if (empty? ids) [] (slice ids 1)))
    (eachp [i id] later
      (emit id (inc depth) [;lanes (< (inc i) (length later))] true))
    (unless (empty? ids) (emit (first ids) depth lanes false)))
  (set emit (fn [id depth lanes fork]
              (emit-row (prompts id) depth lanes fork)
              (each tool (or (tools id) []) (emit-row tool depth lanes false))
              (emit-lines (or (children id) []) depth lanes)))
  (each e ordered
    (when (and (not= "user_message" (e :kind)) (not (prompts (e :turn-id))))
      (emit-row e 0 [] false)))
  (emit-lines (or (children :root) []) 0 [])
  out)

(defn- excerpt
  "TEXT's first line, at most 400 bytes and never cut inside a character
  (a client fits it to its own columns), \"\" for anything not a string."
  [text]
  (if (string? text)
    (util/clip-utf8 (string/slice text 0 (or (string/find "\n" text) (length text))) 400)
    ""))

(defn entry-json
  "One listing row as the wire's checkpoint object."
  [e]
  (def user (= "user_message" (e :kind)))
  (def out @{"kind" (e :kind) "turn_id" (e :turn-id) "log_position" (e :log-position)
             "on_head_chain" (truthy? (e :on-head-chain))
             "depth" (or (e :depth) 0) "lanes" (map truthy? (or (e :lanes) []))
             "fork" (truthy? (e :fork)) "tree_sha" (or (e :tree-sha) :null)})
  (when (e :inherited) (put out "inherited" true))
  (each [k w] [[:file-change-count "file_change_count"] [:checkpoint-id "checkpoint_id"]
               [:started-at "started_at"] [:ended-at "ended_at"] [:ending "ending"] [:origin "origin"]]
    (unless (nil? (e k)) (put out w (e k))))
  (when user
    # The steers' texts and the prompt's lines past its first: what tells
    # two turns with one first line apart, and what a search finds.
    (put out "steers" (map excerpt (or (e :steers) [])))
    (put out "parent_turn_id" (or (e :parent-turn-id) :null))
    (put out "prompt" (excerpt (e :prompt)))
    (when-let [asked (e :prompt) at (string/find "\n" asked)]
      (def rest (util/one-line (string/slice asked (inc at)) :cap 400))
      (unless (empty? rest) (put out "prompt_rest" rest)))
    (when (e :answer) (put out "answer" (excerpt (e :answer))))
    (when (e :turn-number) (put out "turn_number" (e :turn-number)))
    (put out "is_head" (truthy? (e :is-head))))
  (unless user
    (put out "tool_call_id" (e :tool-call-id))
    (put out "tool_name" (e :tool-name))
    (when (e :tool-command) (put out "tool_command" (excerpt (e :tool-command)))))
  out)

(defn listing-json
  "GET /api/gateway/sessions/<id>/checkpoints: the tree picker projection.
  A turn a fork of SID was taken at lists the forks, oldest first, each
  {session_id title}: TITLE the name NAME-OF gives it, the one the sessions
  list and its header go by (a fork rewound past its own prompts goes by
  `Fork of' its parent's).  A fork never named or prompted (left before its
  first prompt, though a /context or /btw stored it) is listed nowhere, as
  the sessions list lists it not."
  [st sid name-of &opt limit]
  (def forks @{})
  (each s (reverse (store/sessions st))
    (when-let [at (and (= sid (s "parent")) (s "anchor-turn-id"))
               _ (or (s "title") (store/first-prompt-line (own-events st (s :id))))]
      (array/push (or (forks at) (do (put forks at @[]) (forks at))) @{"session_id" (s :id) "title" (name-of (s :id))})))
  (defn row [e]
    (def out (entry-json e))
    (when-let [f (and (= "user_message" (e :kind)) (forks (e :turn-id)))] (put out "forks" f))
    out)
  @{"session_id" sid
    "head_turn_id" (or (head-turn-id st sid) "")
    "checkpoints" (map row (tree-order (session-checkpoints st sid :limit limit)))})

# ---------------------------------------------------------- navigation

(defn- root-restored-tree
  "The tree the newest move to the root (before the first turn) put on disk:
  the checkpoint it restored (its restored-checkpoint-id), else the start of
  the turn it moved off, its user_message capture.  Nil when the head
  reached the root otherwise, or never moved."
  [st sid captures parents]
  (when-let [e (newest st sid (of-type kind-head-moved))]
    (def p (e "payload"))
    (def from (p "previous-turn-id"))
    # A rewind to before the first turn from a later one restored the FIRST
    # turn's start, not the start of the turn it moved off.
    (when-let [cp (p "restored-checkpoint-id")]
      (when (and (nil? (p "target-turn-id")) (find |(= cp ($ :checkpoint-id)) captures))
        (break (restore-tree-for-checkpoint captures cp parents))))
    (when (and from (nil? (p "target-turn-id")) (= "user_message" (p "boundary-kind")))
      (when-let [c (find |(and (= from ($ :turn-id)) (= "user_message" ($ :boundary-kind))) captures)]
        (restore-tree-for-checkpoint captures (c :checkpoint-id) parents)))))

(defn plan-navigation
  "Resolve a navigate_checkpoint request (the command's own fields) against
  SID's tree. Returns {:reject [code message]} or the plan to execute."
  [st sid req]
  (var target (req "target_turn_id"))
  (var boundary (or (req "boundary") "turn"))
  (def direction (req "direction"))
  (label out
    (defn reject [code msg] (return out {:reject [code msg]}))
    (unless (index-of boundary ["turn" "user_message"])
      (reject "invalid_request" "boundary must be \"turn\" or \"user_message\""))
    (unless (index-of direction [nil "undo" "redo"])
      (reject "invalid_request" "direction must be \"undo\" or \"redo\""))
    (case direction
      "undo" (do (set target (or (head-turn-id st sid) (reject "noop" "nothing to undo: the session is at its start")))
               (set boundary "user_message"))
      "redo" (do (set target (or (redo-origin st sid) (reject "noop" (redo-refusal st sid))))
               (set boundary "turn")))
    (when (and target (not (known-turn? st sid target)))
      (reject "unknown_turn" "target turn is not in the session's tree"))
    (def parents (composed-parents st sid))
    (def new-head (cond (nil? target) nil (= boundary "user_message") (parents target) target))
    (def current (head-turn-id st sid))
    (when (= new-head current) (reject "noop" "target is already the session head"))
    {:target target :boundary boundary :new-head new-head
     :checkpoint-id (req "checkpoint_id")
     :restore-files (not (false? (req "restore_files")))
     # A woken turn's input is the runtime's word, not a prompt to give back.
     :undone-wake (and target (= boundary "user_message") (turn-woken? st sid target))
     :undone-prompt (when (and target (= boundary "user_message") (not (turn-woken? st sid target)))
                      (turn-input st sid target))
     :undone-steers (when (and target (= boundary "user_message") (not (turn-woken? st sid target)))
                      (turn-steers st sid target))
     :redo (truthy? (and new-head (or (nil? current) ((chain-set-from parents new-head) current))))}))

(defn- settle-auto-title
  "SID's name once its head moved to NEW-HEAD (PARENTS, the composed tree):
  a name a model wrote from a turn the chain no longer holds goes -- the
  list falls back to the head's first prompt, or `Fork of' -- and comes
  back with that turn on a /redo. A name the operator gave stays."
  [st sid parents new-head]
  (def chain (chain-set-from parents new-head))
  (def s (or (store/session st sid) {}))
  (defn name [title extra]
    (store/append st sid store/title-kind (merge @{"title" title} extra))
    (organism/publish @{"type" "session_titled" "session_id" sid "title" title} nil))
  (def from (s :title-turn))
  (def dropped (s :title-dropped))
  (cond (and from (not (chain from))) (name "" @{"dropped" from "was" (s "title")})
        (and dropped (nil? (s "title")) (chain (dropped 0))) (name (dropped 1) @{"turn_id" (dropped 0)})))

(defn execute-navigation
  "The latch-held body of one navigation: the durable head move, the
  workspace restore (whose failure degrades and reports, never rolls the
  move back), the redo preimage recorded on the abandoned head, the resync
  broadcast. Returns the command result's response."
  [st sid plan]
  (def {:target target :boundary boundary :new-head new-head :checkpoint-id checkpoint-id
        :restore-files restore-files :undone-prompt undone-prompt :undone-steers undone-steers
        :undone-wake undone-wake :redo redo} plan)
  (def reason (if redo "redo" "rewind"))
  (def workspace (get (store/session st sid) "cwd"))
  (def captures (workspace-captures st sid))
  (def parents (composed-parents st sid))
  (def previous (head-turn-id st sid))
  # At the root the head names no turn: what is on disk is what the rewind
  # there restored, not the newest capture outside any turn.
  (def head-tree (or (when (nil? previous) (root-restored-tree st sid captures parents))
                     (session-head-tree captures parents previous)))
  # The checkpoint whose undo-target tree the restore puts on disk, when one
  # names it: a move to the root keeps it, the next move's baseline.
  (def restored-checkpoint
    (cond checkpoint-id checkpoint-id
          (and target (= boundary "user_message"))
          (get (find |(and (= target ($ :turn-id)) (= "user_message" ($ :boundary-kind))) captures)
               :checkpoint-id)))
  (def target-tree
    (cond
      checkpoint-id (restore-tree-for-checkpoint captures checkpoint-id parents)
      (nil? target) (some |($ :tree-sha) captures)
      (= boundary "user_message")
      (when restored-checkpoint (restore-tree-for-checkpoint captures restored-checkpoint parents))
      (some |(and (= target ($ :turn-id)) ($ :tree-sha)) (reverse captures))))
  # The calls whose writes this move takes back or puts back: only their
  # paths are the restore's (a file written between turns is the user's).
  (def windows (call-windows captures
                             (moved-turns parents previous new-head target
                                          (when checkpoint-id
                                            (get (find |(= checkpoint-id ($ :checkpoint-id)) captures) :turn-id)))))
  (move-head st sid new-head :reason reason :boundary-kind boundary
             :restored-checkpoint-id (when (and (nil? new-head) target-tree restore-files) restored-checkpoint))
  (def outcome (if (and workspace target-tree restore-files)
                 (snapshot/restore target-tree head-tree workspace sid windows)
                 @{:status :skipped}))
  (when-let [preimage (outcome :preimage-tree-sha)]
    (when previous
      (try (record-capture st sid :turn-id previous :boundary-kind "preimage" :tree-sha preimage
                           :anchor-position (turn-end-log-position st sid previous))
        ([_] nil))))
  (settle-auto-title st sid parents new-head)
  (broadcast-head-moved sid new-head previous boundary reason)
  (def response @{"turn_id" (or new-head "") "queue_depth" 0
                  "workspace" (string (or (outcome :status) :skipped))
                  "conflicts" (length (or (outcome :conflicts) []))})
  # What the restore did to files, so the word of a rewind can say it: a
  # file written since is deleted, which nobody should learn by looking.
  (def changed (or (outcome :changes) []))
  (def removed (count |(= :added ($ :status)) changed))
  (put response "removed" removed)
  (put response "restored" (- (length changed) removed))
  (when-let [d (outcome :degradation-reason)]
    (put response "degradation_reason" (string/ascii-lower (string (if (indexed? d) (first d) d)))))
  (when undone-prompt (put response "undone_prompt" undone-prompt))
  # What was typed into the turn while it ran goes back with its prompt.
  (unless (empty? (or undone-steers [])) (put response "undone_steers" undone-steers))
  (when undone-wake (put response "undone_wake" true))
  # Whether /redo can go back to where the head was, and on a redo how many
  # turns it put back on the head line: a /tree Continue leaves several.
  # A rewind says how many turns it left, the ones /redo brings back.
  (when (redo-origin st sid) (put response "redo_available" true))
  (put response (if redo "redone_turns" "undone_turns")
       (length (keys (moved-turns parents previous new-head))))
  {:response response :outcome outcome})
