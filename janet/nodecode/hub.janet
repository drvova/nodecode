# hub.janet -- the cells hub: folders beyond the release, each at a commit a
# person read, listed by two indexes and installed by name.
#
# SPDX-License-Identifier: MIT
#
# Upstream `organism/cells.lisp` (the hub: READ-HUB-INDEX, HUB-CELLS, the
# .hub marker) and `gateway/control.lisp` (/api/gateway/cells/hub).
# Nodecode's own index ($NODECODE_HUB_INDEX, default
# https://nodecode.ai/dl/cells/index.json) and the community's
# ($NODECODE_COMMUNITY_INDEX, default https://nodecode.ai/cells/community.json)
# are one JSON format: {"format": 1, "cells": [{name, git, commit, path?,
# description, platforms?, depends_on?, archive?, sha256?}]}.  An index that
# breaks the format is refused whole; an entry for another platform or one
# the release ships is left out; a name Nodecode's lists is never the
# community's.  Each index read is kept under <home>/hub/, and a read that
# fails falls back to that copy, saying why.
#
# Installing an entry clones its repository at the pinned commit (never a
# branch), takes the folder at its path, refuses a tree that carries a
# symbolic link, and installs that folder as any local folder installs
# (`cells/install`), the .hub marker (URL, commit, path) beside it.  Where
# this port differs: the hub's folders are written for the Common Lisp
# organism (an .asd system); one without a cell.jdn is listed but refused at
# install, by name, since this organism loads Janet cells only.

(import ./util)
(import ./json)
(import ./paths)
(import ./http)
(import ./cells)
(import ./gateway)
(import ./registry)

(defn index-url
  "Where Nodecode's own index is read from; nil leaves it out."
  []
  (def v (os/getenv "NODECODE_HUB_INDEX"))
  (cond (nil? v) "https://nodecode.ai/dl/cells/index.json" (util/blank? v) nil v))

(defn community-url
  "Where the community's index is read from; nil leaves it out."
  []
  (def v (os/getenv "NODECODE_COMMUNITY_INDEX"))
  (cond (nil? v) "https://nodecode.ai/cells/community.json" (util/blank? v) nil v))

(def platform
  "This image's word in an index entry's platforms."
  (case (os/which) :windows "windows" :macos "macos" "linux"))

(def- name-peg (peg/compile ~(* (range "az" "09") (any (+ (range "az" "09") (set "._-"))) -1)))
(def- hex40-peg (peg/compile ~(* (repeat 40 (range "09" "af")) -1)))
(def- hex64-peg (peg/compile ~(* (repeat 64 (range "09" "af")) -1)))
(def- path-peg
  (peg/compile ~(* (+ (range "AZ" "az" "09") "_") (any (+ (range "AZ" "az" "09") (set "._-")))
                   (any (* "/" (+ (range "AZ" "az" "09") "_") (any (+ (range "AZ" "az" "09") (set "._-")))))
                   -1)))

(defn- text-of [item k] (let [v (get item k)] (when (string? v) v)))

(registry/defl read-index
  "The entries of the hub index TEXT this platform runs, as offers
  {:name :git :commit :path :archive :sha256 :description :depends-on
  :index}, sorted by name; INDEX says which index lists them. Refuses an
  index that is not format 1 and an entry that breaks it, by name."
  [text index]
  (def index-doc (try (json/decode text) ([_] (error "the hub index is not JSON"))))
  (unless (and (dictionary? index-doc) (= 1 (index-doc "format"))) (error "the hub index is not format 1"))
  (def out @[])
  (each item (or (index-doc "cells") [])
    (def item (if (dictionary? item) item {}))
    (def name (text-of item "name"))
    (def git (text-of item "git"))
    (def commit (text-of item "commit"))
    (def path (text-of item "path"))
    (def archive (text-of item "archive"))
    (def sha256 (text-of item "sha256"))
    (def platforms (get item "platforms"))
    (unless (and name (peg/match name-peg name))
      (error (string "hub entry " (string/format "%j" name) ": a name is a-z, 0-9, . _ and -, first a letter or digit")))
    (unless (and git (string/has-prefix? "https://" git))
      (error (string "hub entry " name ": git is an https:// URL, not " (string/format "%j" git))))
    (unless (and commit (peg/match hex40-peg commit))
      (error (string "hub entry " name ": commit is a full 40-hex id, not " (string/format "%j" commit))))
    (unless (or (nil? path) (peg/match path-peg path))
      (error (string "hub entry " name ": path is a folder inside the repository, a/b, not " (string/format "%j" path))))
    (unless (or (and (nil? archive) (nil? sha256))
                (and archive (string/has-prefix? "https://" archive) sha256 (peg/match hex64-peg sha256)))
      (error (string "hub entry " name ": archive is an https:// URL beside its 64-hex sha256")))
    (when (and (or (not (indexed? platforms)) (index-of platform platforms))
               (not (cells/shipped name)))
      (array/push out @{:name name :git git :commit commit :path path :archive archive :sha256 sha256
                        :index index :description (or (text-of item "description") "")
                        :depends-on (filter string? (or (get item "depends_on") []))})))
  (sort-by |($ :name) out))

(defn- kept-path [source]
  (paths/home "hub" (string (string/slice (util/sha256-hex source) 0 16) ".json")))

(defn- read-one
  "The index at SOURCE as offers; when it cannot be read, its kept copy and
  why (pushed onto STALE); with no copy, nothing and why (onto FAILED)."
  [source index stale failed max-age]
  (def kept (kept-path source))
  (defn cached [] (try (read-index (slurp kept) index) ([_] nil)))
  (or (when (and max-age (util/file? kept) (< (- (os/time) (os/stat kept :modified)) max-age))
        (cached))
      (try
        (do
          (def r (try (http/request {:url source :timeout 10})
                   ([e] (error (string "the hub index at " source " could not be read: " e)))))
          (unless (= 200 (r :status)) (error (string "the hub index at " source " answered " (r :status))))
          (when (> (length (r :body)) (* 1024 1024)) (error (string "the hub index at " source " is over a megabyte")))
          (def offers (read-index (r :body) index))
          (util/mkdirp (paths/home "hub"))
          (util/write-atomic kept (r :body))
          offers)
        ([e] (if-let [copy (and (util/file? kept) (cached))]
               (do (array/push stale (string e)) copy)
               (do (array/push failed (string e)) @[]))))))

(defn hub-cells
  "The hub's entries this platform runs: [offers stale failed] -- Nodecode's
  own, then the community's less any name Nodecode's lists; why an index was
  read from its kept copy; why one with no copy could not be read while the
  other was. Raises when every index asked for fails. MAX-AGE: a kept copy
  younger than that many seconds stands, unread."
  [&named max-age url community]
  (def url (if (nil? url) (index-url) url))
  (def community (if (nil? community) (community-url) community))
  (def stale @[])
  (def failed @[])
  (var asked 0)
  (def own (if url (do (++ asked) (read-one url "hub" stale failed max-age)) @[]))
  (def theirs (if (and community (not= community false))
                (do (++ asked) (filter (fn [o] (not (find |(= ($ :name) (o :name)) own)))
                                       (read-one community "community" stale failed max-age)))
                @[]))
  (when (and (pos? asked) (= asked (length failed))) (error (first failed)))
  [(array/concat @[] own theirs)
   (unless (empty? stale) (string/join stale "; "))
   (unless (empty? failed) (string/join failed "; "))])

(defn find-offer [name offers] (find |(= name ($ :name)) offers))

(defn marker
  "The hub pin of the installed folder NAME: [git commit path], or nil."
  [name]
  (def text (util/slurp-or (util/path-join (paths/cells-dir) name ".hub")))
  (when text
    (def ls (filter |(not (empty? $)) (map util/trim (string/split "\n" text))))
    (when (>= (length ls) 2) [(ls 0) (ls 1) (get ls 2)])))

# ------------------------------------------------------------------ install

(defn- links-under
  "The symbolic links under DIR, .git passed over."
  [dir]
  (def out @[])
  (defn walk [p]
    (each e (util/list-dir p)
      (def q (util/path-join p e))
      (unless (= e ".git")
        (case (os/lstat q :mode)
          :link (array/push out q)
          :directory (walk q)))))
  (walk dir)
  out)

(defn fetch
  "OFFER's folder checked out at its pinned commit under a staging folder:
  => the folder, its .hub marker written. Refuses a tree carrying a link
  and a folder with no cell.jdn."
  [offer]
  (def staging (util/path-join (paths/cells-dir) (string ".hub-" (util/token 4))))
  (util/mkdirp (paths/cells-dir))
  (def r (util/run ["git" "clone" "-q" "--no-checkout" (offer :git) staging]))
  (unless (zero? (r :code))
    (util/rm-rf staging)
    (error (string "cloning " (offer :name) " from " (offer :git) " failed: " (util/trim (r :err)))))
  (def c (util/run ["git" "-C" staging "checkout" "-q" (offer :commit)]))
  (unless (zero? (c :code))
    (util/rm-rf staging)
    (error (string (offer :name) " is pinned at " (offer :commit) ", which " (offer :git) " does not have")))
  (unless (empty? (links-under staging))
    (util/rm-rf staging)
    (error (string (offer :name) "'s repository carries a symbolic link; nothing was installed")))
  (def folder (if (offer :path) (util/path-join staging (offer :path)) staging))
  (unless (util/dir? folder)
    (util/rm-rf staging)
    (error (string (offer :name) "'s folder " (offer :path) " is not in its repository at " (offer :commit))))
  (unless (util/file? (util/path-join folder "cell.jdn"))
    (util/rm-rf staging)
    (error (string (offer :name) " is a hub folder for the Common Lisp organism (no cell.jdn): this organism loads Janet cells only; nothing was installed")))
  (spit (util/path-join folder ".hub") (string (offer :git) "\n" (offer :commit) "\n" (or (offer :path) "") "\n"))
  [folder staging])

(defn source
  "What `cells/install` asks of a name it neither ships nor finds: the hub
  entry's folder fetched, as [folder staging], or nil when the hub lists no
  such name. An index read in the last minute stands."
  [name]
  (def [offers] (hub-cells :max-age 60))
  (when-let [offer (find-offer name offers)] (fetch offer)))

(defn install
  "Install the hub's entry NAME, refused when COMMIT is given and the hub
  pins another: => the cell's record."
  [name &named commit]
  (def [offers] (hub-cells))
  (def offer (or (find-offer name offers) (error (string "no cell \"" name "\" is shipped or on the hub"))))
  (when (and commit (not= commit (offer :commit)))
    (error (string name " is pinned at " (offer :commit) " on the hub now, not " commit)))
  (cells/install name))

(put cells/state :hub-source source)

# -------------------------------------------------------------------- route

(defn row
  "OFFER as the page and /cells list a hub entry."
  [offer]
  (def present (util/dir? (util/path-join (paths/cells-dir) (offer :name))))
  (def out @{"name" (offer :name) "label" (offer :name) "description" (offer :description)
             "source" "hub" "on" present "loaded" (= :loaded (get-in cells/state [:cells (offer :name) :status]))
             "started" false "git" (offer :git) "commit" (offer :commit) "index" (offer :index)})
  (when (offer :path) (put out "path" (offer :path)))
  out)

(gateway/route "/api/gateway/cells/hub"
               (fn [req]
                 (def url (index-url))
                 (def out @{"cells" @[]})
                 (when url (put out "url" url))
                 (try
                   (let [[offers stale] (hub-cells)]
                     (put out "cells" (map row offers))
                     (when stale (put out "stale" stale)))
                   ([e] (put out "error" (string e))))
                 out))
