# workspace-journal.janet -- whether a workspace moved, from the kernel's word.
#
# SPDX-License-Identifier: MIT
#
# Port of src/session/workspace-journal.lisp.  A workspace capture asks its
# workspace's journal whether anything in it moved since the capture
# before; an unmoved workspace keeps that capture's tree and no git starts
# (snapshot.janet's capture-tree).  On Windows a git start costs some 9 ms
# and its walk 4 more, and a tool step brackets its call with two captures.
#
# The journal is the directory change feed Windows keeps for a handle:
# ReadDirectoryChangesW over the whole tree, its completion queued on a
# port of its own and polled -- never waited on -- at each capture
# (native/ncsys.c's journal-open and journal-harvest).  The kernel queues a
# completion inside the file operation that reports it, so a write whose
# call (or whose process) has returned is in the queue before the capture
# after it looks.  What the feed cannot vouch for -- an overflowed buffer, a
# failed read -- counts as a change, and a journal that cannot re-arm is
# given up: its workspace captures by walking again.
#
# Changes under the workspace's own .git, and under the home's snapshot
# storage when that sits inside it, are not the workspace's content.
# Everything else counts, ignored files included: a change the walk would
# leave out costs one walk, never a wrong tree.
#
# Elsewhere there is no journal (`epoch` answers nil) and every capture
# walks, as upstream: a walk there is a millisecond or two.

(import ./util)
(import ./sys)

(def- journals
  "Workspace root -> its journal, @{:feed :ignored :epoch}, or :none when
  Windows gave none.  Live-only: the feed's handles are this process's."
  @{})

(defn- ignored?
  "Whether NAME, a path relative to JOURNAL's root, lies under a folder whose
  changes are not the workspace's content (case aside, as Windows reads it)."
  [journal name]
  (def lower (string/ascii-lower name))
  (some (fn [prefix]
          (def p (string/ascii-lower prefix))
          (and (string/has-prefix? p lower)
               (or (= (length lower) (length p)) (= (chr "\\") (lower (length p))))))
        (journal :ignored)))

(defn- harvest
  "Drain JOURNAL's completed reads, counting its epoch up when one named a
  change that counts or could not say.  The epoch, or nil once the journal
  has failed for good."
  [journal]
  (when-let [reads (sys/journal-harvest (journal :feed))]
    (when (some |(or (= $ :unknown) (not (all |(ignored? journal $) $))) reads)
      (put journal :epoch (inc (journal :epoch))))
    (journal :epoch)))

(defn- open-journal [root ignored]
  (when-let [feed (sys/journal-open root)]
    @{:feed feed :epoch 0
      :ignored [".git" ;(or (if (function? ignored) (ignored) ignored) [])]}))

(defn epoch
  "The change epoch of the workspace at ROOT: equal epochs at two moments say
  nothing in it moved between them, IGNORED -- paths relative to ROOT, a
  backslash between folders, or a function answering them, called once when
  the journal opens -- aside.  Nil where no journal can say, and always off
  Windows."
  [root &named ignored]
  (when util/windows?
    (unless (journals root)
      (put journals root (or (open-journal root ignored) :none)))
    (def journal (journals root))
    (when (table? journal)
      (or (harvest journal)
          (do (try (sys/journal-close (journal :feed)) ([_] nil))
              (put journals root :none)
              nil)))))

(defn drop-all
  "Close and forget every journal."
  []
  (eachp [_ j] journals (when (table? j) (try (sys/journal-close (j :feed)) ([_] nil))))
  (table/clear journals))
