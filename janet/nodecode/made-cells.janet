# made-cells.janet -- the cells the organism makes when it is asked for one:
# a folder of its own code beside the layer, written by talking.
#
# SPDX-License-Identifier: MIT
#
# Upstream: organism/made-cells.lisp, cell-fold.lisp, cell-move.lisp and
# cell-drift.lisp.  What the organism keeps is the layer's unless it says
# otherwise.  A made cell is a folder of its own beside the layer,
# <identity>-NAME, loaded from source at every boot, so what one
# conversation built can be read, kept in a repository of its own and
# shared on its own.  Its files are its record: new-cell writes cell.jdn
# (the manifest, :entry its code files in load order) and NAME.janet (the
# code), commits the folder, loads it and makes it the session's current
# cell.  The model writes the code with write-file and edit: a write
# reloads the cell and commits the folder.  An eval in that session is a
# try, live and never written (kept-elsewhere), and a name a made cell's
# file holds is never copied into the layer from any session, so a later
# fix lands beside the code it fixes.  The current cell is the session's
# until leave-cell; a restart forgets it, and enter-cell takes it up again.
#
# move-to-cell carries layer files into a made cell after the fact, one
# file each; fold-cell folds those into NAME.janet; cell-drift reads what
# the image runs for a cell against what its files keep.
#
# Janet has no packages: a made cell's code runs in the cell's own
# environment, as every cell's does, and its manifest marks it :made.

(import ./util)
(import ./paths)
(import ./git)
(import ./registry)
(import ./evolve)
(import ./layer)
(import ./cells)
(import ./exec)

(def state "Session id -> the folder name of the made cell its code goes to; cell -> names tried there."
  @{:sessions @{} :tries @{}})

(defn- eval-session [] (get (dyn :nc/ctx) :session-id))

(defn- prefix [] (string (paths/identity-name) "-"))

(defn made-cell-name
  "NAME, a made cell's name, checked: lowercase letters and digits in words
  joined by hyphens, and not `memory'. => NAME."
  [name]
  (unless (and (string? name) (peg/match '(* :w+ (any (* "-" :w+)) -1) name)
               (= name (string/ascii-lower name)) (not (string/find "_" name)))
    (error (string "a cell's name is lowercase letters, digits and hyphens, like \"tokyo-time\": not "
                   (string/format "%j" name))))
  (when (= name "memory")
    (error "memory names the organism's own knowledge cell; pick another name"))
  name)

(defn- manifest-of [dir] (try (cells/read-manifest dir) ([_] nil)))

(defn made-folder?
  "Whether DIR is a folder of code the organism made: its manifest says :made."
  [dir]
  (truthy? (get (manifest-of dir) :made)))

(defn cell-directory
  "The made cell NAME's folder under the cells folder: <identity>-NAME/, or
  NAME/ itself when NAME is a made folder's whole name and no
  <identity>-NAME/ stands. Nothing is created here."
  [name]
  (def prefixed (util/path-join (paths/cells-dir) (string (prefix) name)))
  (def whole (when (and (string? name) (string/has-prefix? (prefix) name))
               (util/path-join (paths/cells-dir) name)))
  (if (and whole (not (util/dir? prefixed)) (util/dir? whole)) whole prefixed))

(defn- folder-name [dir] (util/basename (string/trimr dir "/")))

(defn current-cell-directory
  "The folder of the made cell SESSION-ID keeps its code in, while it stands;
  nil when its code is the layer's."
  [&opt session-id]
  (def sid (or session-id (eval-session)))
  (when-let [folder (get-in state [:sessions sid])]
    (def dir (util/path-join (paths/cells-dir) folder))
    (when (made-folder? dir) dir)))

(defn current-cell
  "(current-cell) -- the name of the made cell this session keeps its code
  in, or nil when its definitions go to the layer."
  [&opt session-id]
  (when-let [d (current-cell-directory session-id)] (folder-name d)))

(defn enter-cell
  "(enter-cell \"name\") -- make the made cell NAME this session's current
  cell -- after a restart, or from another conversation -- so what it
  defines from now on is a try and its code is written into the cell's
  files. => its folder."
  [name &opt session-id]
  (def dir (cell-directory (made-cell-name name)))
  (unless (made-folder? dir)
    (error (string "no cell " name " was made here: (new-cell " (string/format "%j" name) ") makes it")))
  (put-in state [:sessions (or session-id (eval-session))] (folder-name dir))
  dir)

(defn leave-cell
  "(leave-cell) -- stop keeping this session's code in its current cell:
  what it defines goes to the layer again. => the cell's name, or nil."
  [&opt session-id]
  (def sid (or session-id (eval-session)))
  (def was (current-cell sid))
  (put-in state [:sessions sid] nil)
  was)

(defn- entries [dir]
  (def m (manifest-of dir))
  (def e (get m :entry "cell.janet"))
  (if (indexed? e) (array ;e) @[e]))

(defn- main-file [dir]
  (def name (folder-name dir))
  (or (first (entries dir))
      (string (if (string/has-prefix? (prefix) name) (string/slice name (length (prefix))) name) ".janet")))

(defn- write-manifest! [dir m]
  (def keys-order [:name :version :kind :made :description :nodecode :entry])
  (def lines (seq [k :in keys-order :when (not (nil? (get m k)))]
               (string (string/format "%j" k) " " (string/format "%j" (get m k)))))
  (each [k v] (sort (pairs m))
    (unless (index-of k keys-order) (array/push lines (string (string/format "%j" k) " " (string/format "%j" v)))))
  (spit (util/path-join dir "cell.jdn") (string "{" (string/join lines "\n ") "}\n")))

(defn- commit! [dir message]
  (when (git/available?)
    (def before (git/head dir))
    (def after (git/commit-all dir message))
    (when (and after (not= before after))
      (def short (string/slice after 0 (min 7 (length after))))
      (print "[" (folder-name dir) ": committed " short " " message "]")
      short)))

(defn- defined-names
  "The names TEXT's top-level forms define, in order."
  [text]
  (def forms (try (parse-all text) ([_] @[])))
  (seq [f :in forms
        :when (and (tuple? f) (index-of (get f 0) ['defn 'defn- 'def 'def- 'var 'var- 'varfn 'defmacro 'defmacro- 'registry/defl])
                   (symbol? (get f 1)))]
    (f 1)))

(defn- definitions-only?
  "Whether TEXT holds nothing but top-level definitions."
  [text]
  (def forms (try (parse-all text) ([_] nil)))
  (and forms (not (empty? forms))
       (all |(and (tuple? $) (index-of (get $ 0) ['defn 'defn- 'def 'def- 'var 'var- 'varfn 'defmacro 'defmacro-])) forms)))

(defn made-cell-holding
  "The file of a made cell -- never the layer -- that defines NAME, or nil."
  [name]
  (def name (symbol name))
  (var out nil)
  (each folder (util/list-dir (paths/cells-dir))
    (def dir (util/path-join (paths/cells-dir) folder))
    (when (and (nil? out) (made-folder? dir))
      (each e (entries dir)
        (def p (util/path-join dir e))
        (when (and (nil? out) (index-of name (defined-names (or (util/slurp-or p) ""))))
          (set out p)))))
  out)

# ------------------------------------------------------- what is kept where

(registry/add-hook! 'kept-elsewhere :made-cells
  (fn [next ctx name]
    (def sid (ctx :session-id))
    (def dir (current-cell-directory sid))
    (def held (unless dir (made-cell-holding name)))
    (cond
      dir (do (update-in state [:tries (folder-name dir)] |(distinct [;(or $ []) name]))
            (string "[" (folder-name dir) ": " name " is live in this image and not kept: a cell's code is its files, so write it into "
                    (util/path-join dir (main-file dir)) " with write-file or edit, which makes it live and commits it]"))
      held (string "[" (folder-name (util/dirname held)) ": " name " is live in this image and not kept: " held
                   " holds it, so edit it there with write-file or edit, which makes it live and commits it]")
      (next ctx name))))

(registry/add-hook! 'written-file :made-cells
  (fn [next p]
    (def dir (util/dirname (util/resolve-path p)))
    (def under (util/dirname dir))
    (def cells-root (util/resolve-path (paths/cells-dir)))
    (def folder (folder-name dir))
    (def linked (when (not= under cells-root)
                  (find |(= (util/resolve-path (util/path-join cells-root $)) dir) (util/list-dir cells-root))))
    (def home (cond (= under cells-root) (util/path-join cells-root folder)
                    linked (util/path-join cells-root linked)))
    (if (and home (made-folder? home) (string/has-suffix? ".janet" p))
      (let [name ((manifest-of home) :name)
            file (util/basename p)]
        # A file written by hand that the manifest does not list loads at the next start too.
        (unless (index-of file (entries home))
          (write-manifest! home (merge (manifest-of home) {:entry [;(entries home) file]})))
        (def [ok err] (try (do (cells/reload-cell name) [true nil]) ([e] [false e])))
        (def sha (commit! home (string file " - session " (or (eval-session) "-"))))
        (string (if ok (string "live here: " name " reloaded") (string "not live: " err))
                (if sha (string "; committed " sha) "")))
      (next p))))

# ------------------------------------------------------------------ new-cell

(defn new-cell
  "(new-cell \"name\" :description \"what it is for\" :source \"~/src/name\") --
  make the cell NAME: write its folder, <identity>-NAME/ under the cells
  folder -- cell.jdn, its manifest, NAME.janet, its code, and a README --
  commit it as a repository of its own, load it, and make it this session's
  current cell, whose code is what is written into its files: an eval there
  defines live and keeps nothing. SOURCE, a directory that is absent or
  empty, is where the folder lives instead, and the cells folder links to
  it. Refused when the folder is there already: (enter-cell NAME) works on
  in a made one. => the folder."
  [name &named description source session-id]
  (made-cell-name name)
  (unless (or (nil? description) (string? description))
    (error (string "a cell's description is a string, not " (string/format "%j" description))))
  (when (get evolve/state :pristine) (error "pristine: nothing is kept; relaunch without --pristine"))
  (def sid (or session-id (eval-session)))
  (def dir (cell-directory name))
  (def system (folder-name dir))
  (def description (or description ""))
  (when-let [taken (find util/exists? [dir (util/path-join (paths/cells-dir) name)
                                       (util/path-join (paths/cells-dir) (string "nodecode-" name))])]
    (error (string taken " is there already"
                   (if (and (= taken dir) (made-folder? taken))
                     (string ", a cell this organism made: (enter-cell " (string/format "%j" name) ") works on in it")
                     "; pick another name"))))
  (def home (if source (util/resolve-path (util/expand-home source)) dir))
  (when (and source (util/dir? home) (not (empty? (util/list-dir home))))
    (error (string home " holds files already: a cell's source starts in an empty folder")))
  (util/mkdirp home)
  (write-manifest! home @{:name system :version "0.1.0" :kind :peripheral :made true
                          :description description :entry [(string name ".janet")]})
  (spit (util/path-join home (string name ".janet"))
        (string "# " name ".janet -- " (if (empty? description) name description) "\n#\n"
                "# The cell's code, loaded from source at every boot in the order cell.jdn's\n"
                "# :entry lists. Written as a file (write-file, edit, or any editor): a write\n"
                "# makes what changed live and commits it. An eval defines live and keeps\n"
                "# nothing. A (define-cell " system " ...) here declares its commands, tools\n"
                "# and settings.\n"))
  (spit (util/path-join home "README.md")
        (string "# " name "\n" (if (empty? description) "" (string "\n" description "\n"))
                "\nA nodecode cell: " name ".janet is its code, loaded from source at every boot in the order cell.jdn lists.\n"))
  (when source
    (util/mkdirp (paths/cells-dir))
    (try (util/link-folder home dir) ([_] (error "this platform links no folder: make the cell without :source"))))
  (when (git/available?)
    (git/ensure-repo home)
    (commit! home (string "new cell " name " - session " (or sid "-"))))
  (cells/load-cell {:dir dir :name system :manifest (cells/read-manifest dir)})
  (put-in state [:sessions sid] system)
  (print "[" name ": made " dir "; what this session defines is a try there now, its code is "
         (util/path-join dir (string name ".janet")) ", (leave-cell) for the layer]")
  dir)

# --------------------------------------------------------------- move-to-cell

(defn move-to-cell
  "(move-to-cell \"name\" 'my-function 'my-var ...) -- move every layer file
  defining one of NAMES (a definition, or a hook on it) into the made cell
  CELL, which new-cell makes when there is none, and commit the move in the
  layer and in the cell. => the definitions moved. Nothing live changes;
  the next boot loads them from the cell."
  [cell & names]
  (when (empty? names)
    (error (string "name what to move: (move-to-cell " (string/format "%j" cell) " 'my-function 'my-variable ...)")))
  (def sid (eval-session))
  (def dir (cell-directory (made-cell-name cell)))
  (unless (made-folder? dir)
    (when (util/exists? dir)
      (error (string dir " is a folder this organism did not make: pick another name")))
    (new-cell cell :session-id sid)
    # move-to-cell keeps the session where it was: the moved names are kept code
    (put-in state [:sessions sid] nil))
  (def wanted (map string names))
  (def files (layer/files))
  (def moving @[])
  (def found @{})
  (each f files
    (def n (get-in f [:header :nodecode-layer]))
    (when (index-of n wanted)
      (put found n true)
      (array/push moving f)))
  (each f moving
    (when (util/exists? (util/path-join dir (f :file)))
      (error (string (folder-name dir) " holds " (f :file) " already: nothing was moved"))))
  (def labels (distinct (map |(get-in $ [:header :nodecode-layer]) moving)))
  (unless (empty? moving)
    (def m (manifest-of dir))
    (each f moving (os/rename (f :path) (util/path-join dir (f :file))))
    (write-manifest! dir (merge m {:entry [;(entries dir) ;(map |($ :file) moving)]}))
    (commit! (layer/dir) (string "moved " (string/join labels ", ") " to " (folder-name dir) " - session " (or sid "-")))
    (commit! dir (string (string/join labels ", ") ", moved from the layer - session " (or sid "-"))))
  (def missing (filter |(not (found $)) wanted))
  (unless (empty? missing)
    (print "[layer: no layer file defines " (string/join missing ", ") "]"))
  (unless (empty? labels)
    (print "[layer: moved " (string/join labels ", ") " to " (folder-name dir)
           "; nothing live changed, the next boot loads them from there]"))
  labels)

# ------------------------------------------------------------------ fold-cell

(defn- made-cell-folder [cell]
  (def dir (find |(made-folder? $) [(util/path-join (paths/cells-dir) cell) (try (cell-directory cell) ([_] nil))]))
  (cond
    (= cell (paths/identity-name))
    (error (string cell " is the layer: a made cell folds, the layer keeps one file per definition"))
    (nil? dir) (error (string "no cell " cell " was made here"))
    dir))

(defn- layer-body [text]
  (def ls (string/split "\n" text))
  (def start (or (find-index |(not (string/has-prefix? "# " $)) ls) (length ls)))
  (string/trim (string/join (slice ls start) "\n")))

(defn fold-cell
  "(fold-cell \"name\" :drop ['dead-fn] :main \"todo\") -- fold the made cell
  NAME into one code file, MAIN.janet (default: the folder's name less the
  organism's prefix), holding every definition its files keep, in the
  manifest's load order, each its own text. DROP names definitions to leave
  out. A listed file that is gone leaves too; a file that holds more than
  definitions stays as it is, listed after MAIN. One commit carries the
  fold and names what it left out. => @{:file :kept :dropped :kept-files}."
  [cell &named drop main commit]
  (def dir (made-cell-folder cell))
  (def commit (if (nil? commit) true commit))
  (def drop (map string (or drop [])))
  (def name (folder-name dir))
  (def main (or main (let [n name] (if (string/has-prefix? (prefix) n) (string/slice n (length (prefix))) n))))
  (when (= main "cell") (error "the main file cannot be cell.janet, which a cell's loader reads as a whole cell"))
  (def target (util/path-join dir (string main ".janet")))
  (def texts @[])
  (def kept @[])
  (def dropped @[])
  (def kept-files @[])
  (def folded @[])
  (def main-text (util/slurp-or target))
  (each e (entries dir)
    (def p (util/path-join dir e))
    (def raw (util/slurp-or p))
    (cond
      (nil? raw) (array/push dropped (string e " (its file is gone)"))
      (= p target)
      (let [body (string raw)]
        (array/push folded p)
        (def forms (try (parse-all body) ([_] nil)))
        (if (and forms (definitions-only? body) (not (empty? drop)))
          (each f forms
            (if (index-of (string (f 1)) drop) (array/push dropped (string (f 1)))
              (do (array/push texts (string/format "%j" f)) (array/push kept (string (f 1))))))
          (do (array/push texts (string/trim body)) (array/concat kept (map string (defined-names body))))))
      (let [body (layer-body (string raw))]
        (if (not (definitions-only? body))
          (array/push kept-files e)
          (do
            (array/push folded p)
            (each n (map string (defined-names body))
              (if (index-of n drop) (array/push dropped n) (array/push kept n)))
            (unless (all |(index-of (string $) drop) (defined-names body))
              (array/push texts body)))))))
  (def m (manifest-of dir))
  (def header (string "# " main ".janet -- " (or (get m :description) name) "\n#\n"
                      "# The cell's code, in the order it loads. Folded by fold-cell.\n"))
  (spit target (string (if (and main-text (string/has-prefix? "# " main-text)) "" header) "\n"
                       (string/join texts "\n\n") "\n"))
  (each p folded (unless (= p target) (os/rm p)))
  (write-manifest! dir (merge m {:entry [(string main ".janet") ;(filter |(not= $ (string main ".janet")) kept-files)]}))
  (when commit
    (commit! dir (string "fold: " (length kept) " definition" (if (= 1 (length kept)) "" "s") " into " main ".janet"
                         (if (empty? dropped) "" (string "; left out: " (string/join dropped ", ")))
                         " - session " (or (eval-session) "-"))))
  @{:file target :kept kept :dropped dropped :kept-files kept-files})

# ------------------------------------------------------------------ cell-drift

(defn- kept-index
  "Every name a .janet file under the layer or a cell folder defines, and
  every name the binary ships."
  []
  (def index @{})
  (each folder (util/list-dir (paths/cells-dir))
    (def d (util/path-join (paths/cells-dir) folder))
    (when (util/dir? d)
      (each f (util/walk-files d)
        (when (and (string/has-suffix? ".janet" f) (not (string/find ".git/" f)))
          (each n (defined-names (string (or (util/slurp-or (util/path-join d f)) ""))) (put index n true))))))
  (eachp [n e] (registry/state :defs) (when (e :shipped) (put index n true)))
  index)

(defn cell-drift
  "(cell-drift \"name\") -- whether the made cell NAME's files hold what this
  image runs for it. Once a cell's files are its record, a definition only
  evaluated works now and is gone at the next boot. => @{:live-only [...]
  :elsewhere [...] :not-live [...] :clean bool}: :live-only, what was tried
  in the cell's sessions and no kept file defines; :elsewhere, every other
  definition this image holds from an eval that no kept file defines --
  where one meant for the cell may have landed, listed to read and never
  counted against the cell; :not-live, the names the cell's files define
  and its running code lacks, a file ahead of the image. Reads only."
  [name]
  (def dir (if (string/find "/" name) name (cell-directory (made-cell-name name))))
  (def folder (folder-name dir))
  (def index (kept-index))
  (def tried (or (get-in state [:tries folder]) []))
  (def unfiled (seq [[n e] :pairs (registry/state :defs)
                     :when (and (not (e :shipped)) (not (index n))
                                (= :eval (get (last (or (e :versions) [{}])) :origin)))]
                 n))
  (def live-only (sort (map string (filter |(index-of $ tried) unfiled))))
  (def elsewhere (sort (map string (filter |(not (index-of $ tried)) unfiled))))
  (def rec (get-in cells/state [:cells ((or (manifest-of dir) {}) :name)]))
  (def env (when rec (rec :env)))
  (def not-live (seq [e :in (entries dir)
                      n :in (defined-names (string (or (util/slurp-or (util/path-join dir e)) "")))
                      :when (not (and env (or (get env n) (registry/entry n))))]
                  (string n)))
  @{:live-only live-only :elsewhere elsewhere :not-live not-live
    :clean (and (empty? live-only) (empty? not-live))})

(evolve/expose 'new-cell new-cell (get (dyn 'new-cell) :doc))
(evolve/expose 'enter-cell enter-cell (get (dyn 'enter-cell) :doc))
(evolve/expose 'leave-cell leave-cell (get (dyn 'leave-cell) :doc))
(evolve/expose 'current-cell current-cell (get (dyn 'current-cell) :doc))
(evolve/expose 'fold-cell fold-cell (get (dyn 'fold-cell) :doc))
(evolve/expose 'move-to-cell move-to-cell (get (dyn 'move-to-cell) :doc))
(evolve/expose 'cell-drift cell-drift (get (dyn 'cell-drift) :doc))
