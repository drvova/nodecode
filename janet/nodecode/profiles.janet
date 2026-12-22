# profiles.janet -- the named homes: the roster, a new home, the one a bare
# launch boots, a home taken away, a home as an archive and back, and a
# home's SOUL.md.
#
# SPDX-License-Identifier: MIT
#
# Upstream `organism/profile.lisp` (the roster, create, delete, use,
# export-home, import) and the profile routes of `gateway/control.lisp`.
# `paths.janet` says which home runs; this module answers every other
# question about one.
#
# Every entry a home holds is one row of `home-entries`, and the row is the
# only place a question about it is answered: whether a clone carries it,
# shares it (a link into the source home: secrets and credentials have one
# owner), and whether an archive ships it. An entry no row claims stays
# behind.
#
# Where this port differs: a `settings' clone carries every installed cell
# folder but the layer (Janet cells keep no installer's marker telling a
# shipped install from the operator's own), linking the knowledge cells;
# no wrapper command is written into ~/.local/bin; a whole archive's store
# is history.jsonl as it reads now (the log is append-only, so a copy taken
# while the organism writes ends on a whole line or on a tail the store's
# repair drops).

(import ./util)
(import ./json)
(import ./paths)
(import ./config)
(import ./store)
(import ./verbs)
(import ./git)

(def home-entries
  "Every entry a home holds: [ENTRY CARRIED SHARED SHIPPED WHOSE WHAT]. A
  clone carries CARRIED rows (SHARED ones linked), an archive ships SHIPPED
  rows, a whole archive every CARRIED row too, and the store."
  [["config.jsonc" true false true :settings "the operator's settings"]
   ["SOUL.md" true false true :settings "who this organism is"]
   ["AGENTS.md" true false true :settings "the operator's rules for every session"]
   ["SYSTEM.md" true false true :settings "the system prompt laid over the harness"]
   ["themes.json" true false true :settings "the operator's themes"]
   ["cells" true false true :settings "the cell folders"]
   ["profile.jsonc" false false true :manifest "what this profile is"]
   ["history.jsonl*" false false false :state "the store and its sidecars"]
   ["standby.json" false false false :state "the sessions opened and not yet spoken in"]
   ["composer-history" false false false :state "what was typed"]
   ["usage.jsonl" false false false :state "the use ledger the index ranks by"]
   ["theme-selection" false false false :state "the theme in use"]
   ["keybinds.json" false false false :state "the chords as bound"]
   ["operator-token" false false false :state "this home's gateway token"]
   ["generations" false false false :state "the sealed generations"]
   ["generations.jsonl" false false false :state "the generations' record"]
   ["release-pin" false false false :state "the release `nodecode update VERSION' holds this home at"]
   ["release.json" false false false :state "where this home was installed from"]
   ["import" false false false :state "the import's held record"]
   ["mcp" false false false :state "the MCP servers' sign-ins"]
   ["secrets" true true false :settings "the pasted secrets"]
   ["auth.json" true true false :settings "the provider credentials"]
   ["link" false false false :state "this machine's name at its relay, and the browsers let in"]
   ["backups" false false false :state "the backups, each this home whole, keys and all"]
   ["snapshots" false false false :state "the snapshots, each this organism frozen"]
   ["nodecode.log" false false false :state "the organism's log"]
   ["profiles" false false false :default "the named homes, under the default one"]
   ["active-profile" false false false :default "the sticky file, under the default one"]])

(defn fail
  "Refuse a profile request: raise TEXT."
  [& parts]
  (error (string ;parts)))

# ------------------------------------------------------------- the manifest

(defn- json-object-file
  "The JSONC file at PATH as a table, or nil."
  [path]
  (def text (util/slurp-or path))
  (def v (when text (try (json/decode-jsonc text) ([_] nil))))
  (when (dictionary? v) v))

(defn read-manifest
  "HOME's profile.jsonc as a table, or nil."
  [home]
  (json-object-file (util/path-join home "profile.jsonc")))

(defn write-manifest
  "HOME's profile.jsonc with PAIRS (key value ...) laid over what it holds;
  a nil value takes its member off. => the object written."
  [home & pairs]
  (def object (table ;(kvs (or (read-manifest home) {}))))
  (each [k v] (partition 2 pairs) (put object k v))
  (spit (util/path-join home "profile.jsonc") (string (json/encode object 2) "\n"))
  object)

(defn manifest-list
  "KEY's list out of HOME's manifest, or an empty array."
  [home key]
  (def v (get (read-manifest home) key))
  (if (indexed? v) (filter string? v) @[]))

# --------------------------------------------------------------- the roster

(defn- same-home? [a b]
  (= (string/trimr (string a) "/") (string/trimr (string b) "/")))

(defn store-path-of "HOME's store." [home] (util/path-join home "history.jsonl"))

(defn profile-facts
  "One profile as the roster reports it: {:name :home :description :source
  :created-at :current :sticky :pid :port}, :pid and :port those of a live
  owner of its store."
  [name home]
  (def manifest (or (read-manifest home) {}))
  (def sticky (paths/sticky-profile))
  (def store-file (store-path-of home))
  (def live (and (store/owned-elsewhere? store-file) (store/read-owner store-file)))
  @{:name name :home home
    :description (get manifest "description")
    :source (get manifest "source")
    :created-at (get manifest "created_at")
    :current (same-home? home (paths/home))
    :sticky (if (= name "default") (nil? sticky) (= name sticky))
    :pid (when live (get live "pid"))
    :port (when live (get live "port"))})

(defn profiles
  "Every profile: the default home first, then each named one whose folder
  is there."
  []
  (array/concat
    @[(profile-facts "default" (paths/default-home))]
    (seq [name :in (util/list-dir (paths/profiles-dir))
          :when (and (paths/profile-name? name) (util/dir? (paths/profile-home name)))]
      (profile-facts name (paths/profile-home name)))))

(defn profile-names
  "Every profile's name, this one's too: the homes a word after /profile
  may name."
  []
  (distinct [;(map |($ :name) (profiles)) (paths/profile-name)]))

(defn name-rule
  "The rule NAME breaks as a profile name, or nil: one that is only in
  capitals where a name has none (`Work') is told the name it would be."
  [name]
  (unless (paths/profile-name? name)
    (def low (string/ascii-lower name))
    (if (paths/profile-name? low)
      (string "names are lower case, as in " (string/format "%j" low))
      "names take a-z, 0-9, _ and -, 64 at most, starting with a letter or digit")))

(defn check-name
  "NAME, or a refusal quoting it when it is no profile name (name-rule)."
  [name]
  (def name (string (or name "")))
  (when-let [rule (name-rule name)]
    (fail (string/format "%j" name) " is not a profile name: " rule))
  name)

(defn check-new-name
  "NAME, or the refusal a new home of that name gets: no profile name
  (check-name), a reserved one, one whose home is already there, or the
  name the home running here goes by from outside the roster, as two homes
  of one name could not be told apart.  OTHERWISE, the caller's way to
  another name (`--name NAME picks another'), closes the refusal."
  [name &named otherwise]
  (check-name name)
  (defn way [reason] (if otherwise (string "; " otherwise) reason))
  (when (index-of name paths/reserved-profile-names)
    (fail "the name " name " is reserved" (way ": the default home, its folder, or a verb")))
  (def home (paths/profile-home name))
  (when (util/exists? home) (fail "a profile named " name " already exists" (way (string " at " home))))
  (when (= name (paths/profile-name))
    (fail "the home running here is named " name " too" (way ": pick another name")))
  name)

(defn find-profile
  "NAME's record, or nil when there is no such profile."
  [name]
  (check-name name)
  (cond (= name "default") (profile-facts "default" (paths/default-home))
        (util/dir? (paths/profile-home name)) (profile-facts name (paths/profile-home name))))

(defn resolve-profile
  "NAME's record -- the home this process runs from outside the roster
  (NODECODE_HOME elsewhere) among them, which the roster lists by its name
  -- or nil, for a name that is no profile's too."
  [name]
  (when (paths/profile-name? name)
    (or (find-profile name)
        (when (= name (paths/profile-name)) (profile-facts name (paths/home))))))

(defn home-named
  "The profile NAME names: a profile's name is lower case only, so NAME in
  another case (`HOME', `Work') names the home its lower case does, when
  there is one; else NAME as typed."
  [name]
  (def low (string/ascii-lower (string name)))
  (if (and (not= low name) (resolve-profile low)) low name))

(defn require-profile
  "NAME's record (resolve-profile's), or a refusal naming the nearest
  profile there is."
  [name]
  (check-name name)
  (or (resolve-profile name)
      (let [guess (util/did-you-mean name (map |($ :name) (profiles)))]
        (fail "no profile " name (if guess (string "; did you mean " guess "?") "")))))

# ------------------------------------------------------------------- create

(defn- copy-tree
  "Copy the file or folder FROM to TO, modes, links and all, as `cp -a'
  does (util/copy-tree: in this process, on every platform)."
  [from to]
  (try (util/copy-tree from to)
    ([e] (fail "copying " from " failed: " e))))

(defn- link? [p] (util/link? p))

(defn- share-link
  "Link COPY to the entry at PATH, a folder or a file, where the platform
  makes the link without a privilege (util/link-folder, util/link-file);
  whether it did."
  [path copy]
  (def target (util/real-path path))
  (if (util/dir? path)
    (try (do (util/link-folder target copy) true) ([_] false))
    (truthy? (try (util/link-file target copy) ([_] nil)))))

(defn- knowledge-folder?
  "Whether the cell folder DIR is a knowledge cell."
  [dir]
  (def text (util/slurp-or (util/path-join dir "cell.jdn")))
  (def m (when text (try (parse text) ([_] nil))))
  (and (dictionary? m) (= :knowledge (get m :kind))))

(defn- drop-cloned-channels
  "Take `channels' out of the config.jsonc a clone copied into HOME: a bot
  token belongs to one home. => \"channels\" when there was one."
  [home]
  (def path (util/path-join home "config.jsonc"))
  (def tree (json-object-file path))
  (when (and tree (get tree "channels"))
    (config/set-in! ["channels"] :remove :file path)
    "channels"))

(defn create-profile
  "A new profile NAME: CLONE :settings (the default) carries this home's
  settings and cells (the knowledge cells and the shared rows linked, the
  layer left behind), :all forks it (everything carried copied), :blank is
  an empty home. FROM names the source profile (default: this home). Never
  the store. => the new home."
  [name &named clone from description]
  (def clone (or clone :settings))
  (check-new-name name)
  (unless (index-of clone [:blank :settings :all])
    (fail "clone is settings, all or blank, not " clone))
  (def home (paths/profile-home name))
  (def source-record (when from (require-profile from)))
  (def source (cond source-record (source-record :home) (not= clone :blank) (paths/home)))
  # Built in a dot-named folder and published by one rename: nothing that
  # walks profiles/ sees a half-made home.
  (def staging (util/path-join (paths/profiles-dir) (string ".creating-" name "-" (util/token 3))))
  (def carried @[])
  (def shared @[])
  (util/mkdirp (util/path-join staging "cells"))
  (def layer-name (paths/identity-name))
  (try
    (do
      (when source
        (each [entry carries shares] home-entries
          (def path (util/path-join source entry))
          (when (and carries (not= entry "cells") (util/exists? path))
            (def copy (util/path-join staging entry))
            # Linked where the platform links without a privilege: a folder
            # always (a junction on Windows), a file on Windows only where
            # Developer Mode grants a symbolic link; otherwise the entry is
            # copied, and said carried (upstream's make-symlink answers nil
            # on Windows).
            (if (and (= clone :settings) shares (share-link path copy))
              (array/push shared entry)
              (do (copy-tree path copy) (array/push carried entry)))))
        (def cells (util/path-join source "cells"))
        (each cell (util/list-dir cells)
          (def dir (util/path-join cells cell))
          (def to (util/path-join staging "cells" cell))
          (when (and (util/dir? dir) (not (string/has-prefix? "." cell)))
            (cond
              (link? dir) (do (util/link-folder (util/read-link dir) to) (array/push carried (string "cells/" cell)))
              (= clone :all) (do (copy-tree dir to) (array/push carried (string "cells/" cell)))
              (knowledge-folder? dir)
              (do (util/link-folder (util/real-path dir) to) (array/push shared (string "cells/" cell)))
              (not= cell layer-name) (do (copy-tree dir to) (array/push carried (string "cells/" cell)))))))
      (def dropped (drop-cloned-channels staging))
      (write-manifest staging
                      "name" name
                      "description" (or description "")
                      "created_at" (util/iso-time)
                      "source" (cond source-record (source-record :name) source (paths/profile-name))
                      "clone" (if (= clone :blank) "none" (string clone))
                      "carried" carried
                      "shared" shared
                      "dropped" (if dropped @[dropped] @[]))
      (os/rename staging home))
    ([e] (util/rm-rf staging) (error e)))
  home)

(defn- cli-runs "How the command line says NAME is run." [name] (string "`nodecode -p " name "' runs it"))

(defn created-text
  "What a create of NAME at HOME, cloned as CLONE from FROM, says; RUNS
  words how NAME is run (the command line's, `nodecode -p NAME', unless a
  surface says otherwise)."
  [name home clone from &opt runs]
  (def shares (manifest-list home "shared"))
  (def dropped (manifest-list home "dropped"))
  (string "created " name " at " (util/home-abbreviated home)
          (if (= clone :blank) ""
            (string ", " (if (= clone :all) "a fork of " "the settings of ") (or from (paths/profile-name))
                    (if (empty? shares) "" (string ", sharing " (string/join shares ", ")))))
          (if (empty? dropped) "" (string "; no " (string/join dropped ", ") " (a bot token belongs to one home)"))
          "; " ((or runs cli-runs) name)))

# -------------------------------------------------------------- delete, use

(defn deletable
  "NAME's record when it may be deleted, else a refusal saying why not."
  [name]
  (def record (require-profile name))
  (when (= name "default")
    (fail "the default profile is " (util/home-abbreviated (paths/default-home)) " itself: it is never deleted"))
  # Said so the sentence opens on no name: a name is lower case only.
  (when (record :current) (fail "the profile " name " runs here; delete it from another"))
  (when (record :pid)
    (fail "the profile " name " is served by pid " (record :pid) (if (record :port) (string " on port " (record :port)) "")
          "; stop that organism first"))
  record)

(defn delete-profile
  "Remove profile NAME's whole home, and the sticky file when it named it."
  [name]
  (def record (deletable name))
  (def sticky (= name (paths/sticky-profile)))
  (util/rm-rf (record :home))
  (when (and sticky (util/file? (paths/active-profile-path))) (os/rm (paths/active-profile-path)))
  true)

(defn bootable?
  "Whether a launch that names no profile can boot the home of RECORD: not
  the one NODECODE_HOME runs from outside the roster, as that launch looks
  only in the roster."
  [record]
  (or (= (record :name) "default") (same-home? (record :home) (paths/profile-home (record :name)))))

(defn boot-choice
  "What RECORD's home offers about booting by default: :unuse when it is a
  profile other than default that a launch naming none boots, :use when
  such a launch could boot it but does not, nil when neither changes
  anything (default booting already, as the fallback; a home outside the
  roster)."
  [record]
  (cond
    (record :sticky) (when (not= "default" (record :name)) :unuse)
    (bootable? record) :use))

(defn use-profile
  "Make NAME the profile a launch that names none boots into. => NAME."
  [name]
  (def record (require-profile name))
  (unless (bootable? record)
    (fail "the profile " name " runs from " (util/home-abbreviated (record :home)) ", outside "
          (util/home-abbreviated (paths/profiles-dir)) ": a launch that names no profile cannot boot it"))
  (if (= name "default")
    (when (util/file? (paths/active-profile-path)) (os/rm (paths/active-profile-path)))
    (do (util/mkdirp (paths/default-home))
      (util/write-atomic (paths/active-profile-path) (string name "\n"))))
  name)

# ----------------------------------------------------------------- the soul

(defn soul-path
  "NAME's SOUL.md, the file the channel kit reads; refused for no profile NAME."
  [name]
  (util/path-join ((require-profile name) :home) "SOUL.md"))

(defn save-soul
  "NAME's SOUL.md made CONTENT, or taken out when CONTENT is blank. => what
  came of it."
  [name content]
  (def path (soul-path name))
  (cond
    (not (util/blank? content))
    (do (util/write-atomic path content)
      (string name "'s SOUL.md is saved; a channel's next message reads it"))
    (util/file? path)
    (do (os/rm path) (string name "'s SOUL.md is taken out; its channels speak without one"))
    (string name " has no SOUL.md")))

# --------------------------------------------------------- export, import

(defn- snapshot-store
  "Copy the store at FROM to TO up to its last whole line."
  [from to]
  (with [i (file/open from :rb)]
    (with [o (file/open to :wb)]
      (def chunk @"")
      (def held @"")
      (while (do (buffer/clear chunk) (file/read i (* 1024 1024) chunk) (pos? (length chunk)))
        (buffer/push held chunk)
        (when-let [cut (last (string/find-all "\n" held))]
          (file/write o (buffer/slice held 0 (inc cut)))
          (def rest (buffer/slice held (inc cut)))
          (buffer/clear held) (buffer/push held rest))))))

(defn export-home
  "HOME as a gzipped tar at PATH: the rows an archive ships, or with WHOLE
  every row a clone carries (the secrets and credentials among them) and the
  store at STORE. STEP is called with what it is doing. One folder in the
  tar, so `import-archive' brings it back as a home of its own; a linked row
  rides by its content. => [PATH entries]."
  [home path &named whole store step]
  (def step (or step (fn [_])))
  (def home (string/trimr home "/"))
  (def folder (util/basename home))
  (def parent (util/dirname home))
  (def path (util/resolve-path path))
  (def entries (seq [[entry carried _ shipped] :in home-entries
                     :when (and (or shipped (and whole carried))
                                (not (string/has-suffix? "*" entry))
                                (util/exists? (util/path-join home entry)))]
                 entry))
  (def linked (filter |(link? (util/path-join home $)) entries))
  (def plain (filter |(not (index-of $ linked)) entries))
  (def knowledge (if (index-of "cells" entries)
                   (seq [c :in (util/list-dir (util/path-join home "cells"))
                         :let [d (util/path-join home "cells" c)]
                         :when (and (link? d) (knowledge-folder? d))]
                     (string "cells/" c))
                   @[]))
  (def staging (util/path-join (util/dirname path) (string "." (util/basename path) ".making")))
  (defn written [f]
    # The file system's own words (`Not a directory') after where it was,
    # the hidden folder it was packed in left out: not where it was asked.
    (try (f) ([e] (let [e (string e) at (string/find (string ": " staging) e)]
                    (fail "could not write the archive to " (util/home-abbreviated path) ": " (if at (string/slice e 0 at) e))))))
  (util/rm-rf staging)
  (written |(util/mkdirp (util/path-join staging folder)))
  (util/owner-only! staging 8r700)
  (defer (util/rm-rf staging)
    (def store (or store (store-path-of home)))
    (def stored (when (and whole (util/file? store))
                  (step "copying the store")
                  (snapshot-store store (util/path-join staging folder "history.jsonl"))
                  true))
    # Packed in this process (archive.janet), as `tar -c` packs them: the
    # plain rows with links kept as links (the knowledge cells left out),
    # then the linked rows and the knowledge cells by their content (tar -h).
    (step "packing")
    (def collect (util/archive 'collect))
    (defn under [name] (string folder "/" name))
    (def tar-entries
      (array/concat
        @[]
        (if stored (collect staging (under "history.jsonl")) [])
        ;(seq [e :in plain] (collect parent (under e) :exclude (map under knowledge)))
        ;(seq [e :in (array/concat @[] linked knowledge)] (collect parent (under e) :follow true))))
    (when (empty? tar-entries) (fail home " holds nothing an archive carries"))
    (step "compressing")
    (def made (util/path-join staging "home.tar.gz"))
    (try ((util/archive 'write-tar-gz) tar-entries made) ([e] (fail "packing failed: " e)))
    (when whole (util/owner-only! made 8r600))
    (written |(do (util/mkdirp (util/dirname path)) (util/rename-over made path))))
  [path (if (and whole (util/file? (or store (store-path-of home)))) (array/concat @["history.jsonl"] entries) entries)])

(defn- resolved
  "PATH, one a person typed, made absolute against BASE, the folder they
  work in (default the working directory)."
  [path base]
  (when (and base (not (util/absolute? (util/expand-home path))) (not (util/dir? base)))
    (fail "the folder " (util/home-abbreviated base) " is gone: give a full path, or start nodecode in another one"))
  (util/resolve-path path base))

(defn export-path
  "Where an export of NAME to PATH goes: PATH from BASE (`resolved') with
  its `..' folded; in it, as nodecode-profile-NAME-DATE.tar.gz (`-2', `-3'
  ... past archives there), when it is a folder or ends in `/'; a file
  named with no .tar.gz or .tgz gets .tar.gz.  A file named outright that
  is already there is refused unless PATH ends in `!', as /export's is."
  [name path &opt base]
  (def force (string/has-suffix? "!" path))
  (def typed (if force (string/slice path 0 -2) path))
  (def given (resolved typed base))
  (def folded (util/folded-path given))
  (def folded (if (empty? folded) "/" folded))
  (cond
    (or (util/path-separator? (last typed)) (util/dir? folded))
    (let [d (os/date (os/time) true)
          stem (util/path-join folded (string/format "nodecode-profile-%s-%04d-%02d-%02d"
                                                     name (d :year) (inc (d :month)) (inc (d :month-day))))]
      (var n 1)
      (defn at [n] (string stem (if (= n 1) "" (string "-" n)) ".tar.gz"))
      (while (util/exists? (at n)) (++ n))
      (at n))
    (let [path (if (some |(string/has-suffix? $ (string/ascii-lower folded)) [".tar.gz" ".tgz"])
                 folded (string folded ".tar.gz"))
          dir (util/dirname path)]
      (cond
        (and (util/exists? dir) (not (util/dir? dir))) (fail (util/home-abbreviated dir) " is a file, not a folder")
        (util/dir? path) (fail (util/home-abbreviated path) " is a folder: name a file in it, or the folder itself without the name")
        (and (util/exists? path) (not force)) (fail "a file named " (util/basename path) " is already there; end the path with ! to replace it")
        path))))

(defn export
  "NAME's home as a gzipped tar where `export-path' puts PATH (`export-home`).
  => the path written."
  [name path &named whole base]
  (def home ((require-profile name) :home))
  (first (export-home home (export-path name path base) :whole whole)))

(defn import-archive
  "A profile from the archive at PATH, as NAME (default: its manifest's name,
  else its folder's). Refuses a reserved or taken name. => the name."
  [path &named name base]
  (def path (resolved path base))
  (unless (util/file? path) (fail "no archive at " path))
  (def staging (util/path-join (paths/cache-dir) (string "profile-import-" (util/token 4))))
  (util/mkdirp staging)
  (defer (util/rm-rf staging)
    # Unpacked in this process (archive.janet): no tar is run.
    (def entries (try ((util/archive 'read-archive) (slurp path)) ([e] (fail e))))
    (try ((util/archive 'extract) entries staging) ([e] (fail e)))
    (def folders (filter |(util/dir? (util/path-join staging $)) (util/list-dir staging)))
    (unless (= 1 (length folders))
      (fail "the archive holds " (length folders) " top-level folders, not one"))
    (def folder (util/path-join staging (first folders)))
    (def name (or name (get (read-manifest folder) "name") (string/triml (first folders) ".")))
    (check-new-name name :otherwise "--name NAME picks another")
    (def home (paths/profile-home name))
    (try ((util/archive 'extract) entries home :strip 1 :only (first folders)) ([e] (fail e)))
    (write-manifest home "name" name "imported_at" (util/iso-time) "imported_from" path)
    name))

# ------------------------------------------- distributions: a git remote

(defn repository-links
  "The symbolic links under DIRECTORY, .git/ passed over, as find prints
  them (upstream's cells.lisp repository-links)."
  [directory]
  (def out @[])
  (defn walk [d]
    (each c (sort (util/list-dir d))
      (def p (util/path-join d c))
      (cond (= c ".git") nil
            (link? p) (array/push out p)
            (= :directory (os/lstat p :mode)) (walk p))))
  (walk (string/trimr directory "/"))
  out)

(defn- clone-source
  "What git clones for the distribution named ADDRESS: a known git host's
  repository by its https URL, however it was pasted (git/repository-address,
  as /import reads it); an SSH address, another server's URL and a folder's
  path as they are.  Refused when it is none of them, or names a branch or
  a folder of a repository, for a home is a whole one."
  [address]
  (def read (git/repository-address address))
  (cond
    (and read (read :known) (not= "ssh" (read :scheme)))
    (if (or (read :ref) (read :path))
      (fail "“" address "” names one branch or folder of a repository: install takes a whole one, " (read :url))
      (read :url))
    read address
    (util/exists? (util/expand-home address)) (util/expand-home address)
    # An ssh config's own name for a host (`work:dist.git').
    (string/find ":" address) address
    (fail "no repository at “" address "”: install takes https://HOST/OWNER/REPO, OWNER/REPO or a folder")))

(defn install-distribution
  "A profile from the git repository at ADDRESS (clone-source) -- a
  distribution: a home laid out like any other, with a profile.jsonc naming
  it -- cloned shallow, as NAME (default: the manifest's name, else the repository's). A repository
  carrying a symbolic link is refused. The remote and the install time are
  stamped in distribution.json, never in the manifest; what the organism
  keeps for itself is excluded from git.  ASKS and STARTED are git/remote's.
  => the name."
  [address &named name asks started]
  (def url (clone-source address))
  (def staging (util/path-join (paths/cache-dir) (string "profile-install-" (util/token 4))))
  (util/mkdirp staging)
  (defer (util/rm-rf staging)
    (def repository (util/path-join staging "repository"))
    (def r (git/remote nil ["clone" "--quiet" "--depth" "1" url repository] :asks asks :started started))
    (unless (zero? (r :code))
      (if-let [why (git/unread-reason url (r :err))]
        (fail "could not read " url ": " why)
        (fail "git clone of " url " failed: " (util/trim (r :err)))))
    (def links (repository-links repository))
    (unless (empty? links)
      (fail url " carries symbolic link" (if (= 1 (length links)) "" "s") " ("
            (string/join links ", ") "); a distribution may not"))
    (def name (or name (get (read-manifest repository) "name")
                  (let [tail (last (string/split "/" (string/trimr url "/")))]
                    (if (string/has-suffix? ".git" tail) (string/slice tail 0 -5) tail))))
    (check-new-name name :otherwise "--name NAME picks another")
    (def home (paths/profile-home name))
    (copy-tree repository home)
    (write-manifest home "name" name)
    # Out of the repository: the private entries, then the cell folders the
    # organism installs and writes, which a pull must never contend for.
    (when (util/dir? (util/path-join home ".git"))
      (util/mkdirp (util/path-join home ".git" "info"))
      (spit (util/path-join home ".git" "info" "exclude")
            (string "# nodecode: what a profile keeps for itself\n"
                    ;(seq [[entry _ _ shipped whose] :in home-entries
                           :unless (or shipped (= whose :default))]
                       (string "/" entry "\n"))
                    "/cells\n")))
    (spit (util/path-join home "distribution.json")
          (string (json/encode @{"source" url "installed_at" (util/iso-time)}) "\n"))
    name))

(defn update-distribution
  "Pull NAME's distribution: git pull --ff-only --autostash in its home, so
  its owned paths move and the operator's edits ride over the top.  ASKS
  and STARTED are git/remote's. => git's last line, or `up to date'."
  [name &named asks started]
  (def home ((require-profile name) :home))
  (def stamp (json-object-file (util/path-join home "distribution.json")))
  (unless (and stamp (util/dir? (util/path-join home ".git")))
    (fail "the profile " name " was not installed from a distribution; nothing to pull"))
  (def r (git/remote home ["pull" "--ff-only" "--autostash" "--quiet"] :asks asks :started started))
  (unless (zero? (r :code))
    (def url (string (get stamp "source")))
    (if-let [why (git/unread-reason url (r :err))]
      (fail "could not read " url ": " why)
      (fail "git pull in " name " failed: " (util/trim (r :err)))))
  (or (last (filter |(not (empty? $)) (util/lines (r :out)))) "up to date"))

# -------------------------------------------------------------------- JSON

(defn row-json
  "RECORD as the page lists it."
  [record]
  (def home (record :home))
  (def manifest (or (read-manifest home) {}))
  (def store-file (store-path-of home))
  (def kept (try (do (deletable (record :name)) nil) ([e] (string e))))
  (def out @{"name" (record :name) "home" home
             "description" (or (record :description) "")
             "current" (record :current) "sticky" (record :sticky)
             "soul" (util/file? (util/path-join home "SOUL.md"))})
  (each [k v] [["source" (record :source)] ["created_at" (record :created-at)]
               ["clone" (get manifest "clone")] ["pid" (record :pid)] ["port" (record :port)]
               ["store_bytes" (os/stat store-file :size)] ["kept" kept]]
    (when v (put out k v)))
  (def shares (manifest-list home "shared"))
  (unless (empty? shares) (put out "shares" shares))
  out)

(defn profiles-json
  "Every profile as `row-json` says it; this home; the profiles folder; TEXT."
  [&opt text]
  (def out @{"this" (paths/profile-name) "home" (paths/home) "folder" (paths/profiles-dir)
             "profiles" (map row-json (profiles))})
  (when text (put out "text" text))
  out)

(defn list-text
  "The roster as `nodecode profile list` prints it."
  []
  (string/join
    (seq [r :in (profiles)]
      (string (if (r :current) "* " "  ") (r :name) "  " (r :home)
              (if (r :pid) (string "  pid " (r :pid) (if (r :port) (string " port " (r :port)) "")) "")
              (if (r :sticky) "  boots by default" "")
              (if (util/blank? (r :description)) "" (string "  " (r :description)))))
    "\n"))

# ------------------------------------------------------------- the verbs

(var switch-performer
  "What performs a switch: a function of NAME and the plan's argv, or nil
  when nothing in this process can (a gateway serving every shell)."
  nil)

(defn switch-plan
  "The argv that moves a shell to profile NAME: SELF, `-p NAME', no other
  profile flag. Refused for no such profile and for the one running, the
  home of a NODECODE_HOME outside the roster among them."
  [name self]
  (when (if-let [r (find-profile name)] (r :current) (= name (paths/profile-name)))
    (fail "this shell is already running " name))
  (require-profile name)
  (def kept @[])
  (var i 0)
  (def words (tuple/slice self 1))
  (while (< i (length words))
    (def w (words i))
    (if (index-of w ["-p" "--profile"]) (+= i 2) (do (array/push kept w) (++ i))))
  [(first self) "-p" name ;kept])

(defn needs-yes?
  "Whether E is the refusal a delete nobody said yes to raises."
  [e]
  (and (dictionary? e) (truthy? (get e :needs-yes))))

(def profile-verbs
  "The profile verbs, in help's order: what profile-command reads, what its
  help prints, what a mistyped verb is matched against (upstream's
  *profile-verbs*)."
  [(verbs/make-verb "list" "every profile, the one a bare launch boots, a live one's gateway" :aliases ["ls" "show"]
                    :detail "Every home: * marks the one this process runs, then its folder, the pid and port of an organism serving it, `boots by default' for the one a launch that names none takes, and its description.")
   (verbs/make-verb "use" "boot NAME when a launch names no profile" :arguments "NAME"
                    :detail "Writes ~/.nodecode/active-profile; `use default' removes it. The process that runs it stays where it is: a profile is chosen when an organism starts.")
   (verbs/make-verb "switch" "run NAME here, now: this shell comes back in that home" :arguments "NAME"
                    :detail "The shell gives the terminal back, closes its store and relaunches itself under `-p NAME' in the same window. Where `use' moves the next bare launch, `switch' moves this one. Refused for the profile already running.")
   (verbs/make-verb "create" "a new home sharing your memories, skills and credentials: --blank for an empty one, --clone-all for a fork that copies them"
                    :label "create NAME" :aliases ["new" "add"]
                    :arguments "NAME [--blank | --clone-all] [--from NAME] [--description TEXT]"
                    :detail "Carries config.jsonc, auth.json, secrets/, SOUL.md, AGENTS.md, themes and the installed cells, the knowledge cell of your memories and skills linked: the same abilities and the same memory over a fresh store and a fresh layer, because a second profile almost always wants the first one's abilities. --blank makes an empty home instead and the setup walk runs at its first launch. --clone-all carries your own cell folders too, and the layer with its git history: a fork of the organism. --from NAME clones that profile instead of this one. Never the store.")
   (verbs/make-verb "delete" "remove NAME's whole home: store, layer and secrets" :arguments "NAME [--yes]"
                    :aliases ["rm" "remove"]
                    :detail "Asks first; --yes answers before it is asked. Refused for the default profile, for the profile this process runs, and while an organism serves it.")
   (verbs/make-verb "export" "NAME's home as a tar.gz, without its store, secrets and credentials"
                    :arguments "NAME PATH [--whole]"
                    :detail "PATH may be a folder, and a dated nodecode-profile-NAME-DATE.tar.gz goes in it, or a file, and .tar.gz is added when it ends in neither .tar.gz nor .tgz; a file already there is replaced only when PATH ends in !. The archive carries the settings, SOUL.md, AGENTS.md, themes and the cell folders, a knowledge cell among them: what the home may hand on. --whole is the home to come back to: its secrets, its credentials and a copy of its store taken while it runs, beside the rest, readable by you alone. `import' brings either back as a profile.")
   (verbs/make-verb "import" "a profile from an archive export wrote"
                    :label "import PATH" :arguments "PATH [--name NAME]"
                    :detail "Named by the archive's profile.jsonc unless --name says otherwise; a name already taken is refused.")
   (verbs/make-verb "install" "a profile from a git repository: a distribution"
                    :label "install URL" :arguments "URL [--name NAME]"
                    :detail "A home laid out like any other, with a profile.jsonc naming it, cloned shallow. URL is https://HOST/OWNER/REPO, OWNER/REPO on GitHub, an SSH address or a folder. A repository carrying a symbolic link is refused. What the organism keeps for itself, its memory and its store, stays out of the repository.")
   (verbs/make-verb "update" "pull NAME's distribution" :arguments "NAME"
                    :detail "git pull --ff-only --autostash in its home: the distribution's files move, your edits ride over the top, the cells and the store are never touched.")
   (verbs/make-verb "help" "this text, or one verb's" :arguments "[VERB]")])

(defn profile-verb-names
  "The verbs a profile command takes, in help's order: those help names."
  []
  (seq [v :in profile-verbs :when (not (v :internal))] (v :name)))

(defn profile-usage
  "The profile verbs' help: COMMAND's usage line and the verbs' list TEXT."
  [command text]
  (string "usage: " command " [VERB] [ARGUMENTS]\n\nA profile is a home of its own — its config, secrets, store, layer and gateway — and a new one reads your memories, skills and credentials where they are rather than copying them; `--clone-all' forks those too. `nodecode -p NAME' runs one; with no verb, "
          command " lists them.\n\nverbs\n" text))

(defn usage-refusal
  "The text of E when it is a profile request its verbs cannot read (exit 2
  on a command line), else nil."
  [e]
  (when (dictionary? e) (get e :usage)))

(defn profile-command
  "One `profile' verb over WORDS (a list, or one string split on spaces),
  answered as upstream's profile-command answers it: the text it prints, or
  a refusal.  `help [VERB]', or --help or -h anywhere, answers help instead.
  COMMAND names the surface in what help and a refusal say (default
  `nodecode profile').  Words the verbs cannot read raise {:usage TEXT}
  (usage-refusal), with :verb and :extra (the words too many) or :missing
  (what the verb lacks) when those are why; a delete without --yes raises {:needs-yes DETAIL
  :question Q :name NAME} (needs-yes?).  A slash COMMAND (a shell's or a
  room's) is answered in sentences, each opening with a capital; RUNS, a
  function of a profile's name, words how it is run there (default the
  command line's `nodecode -p NAME').  Only the command line lets the git of
  an install or update ask on its terminal; STARTED gets that git's process.
  BASE is the folder a relative path is read from (default the working one)."
  [words &named command runs started base]
  (def command (or command "nodecode profile"))
  (def runs (or runs cli-runs))
  (def slash (string/has-prefix? "/" command))
  (defn answer [& parts]
    (def s (string ;parts))
    (if slash (util/capitalized s) s))
  (def read (verbs/read-verbs words profile-verbs :usage profile-usage :noun "profile verb"
                              :default "list" :command command))
  (case (read 0)
    :help (break (read 1))
    :refused (error @{:usage (read 1)}))
  (def [_ verb words] read)
  (defn usage-fail [& detail] (error @{:usage (verbs/usage-fail command verb (string ;detail))}))
  (defn flag [f] (when-let [i (index-of f words)] (array/remove words i) true))
  (defn option [f]
    (when-let [i (index-of f words)]
      (def v (get words (inc i)))
      (unless v (usage-fail f " needs a value."))
      (array/remove words i 2)
      v))
  # An option the verb does not have is named as one, not read as a NAME.
  (defn no-stray-option []
    (when-let [o (find |(string/has-prefix? "--" $) words)]
      (def near (verbs/nearest-words o (peg/match ~(any (+ (<- (* "--" (some (+ :w "-")))) 1))
                                                  (get (verbs/find-verb verb profile-verbs) :arguments ""))))
      (usage-fail verb " has no option " (string/format "%j" o)
                  (if near (string " (did you mean " (verbs/or-list near) "?)") "") ".")))
  # A word too many or one wanting also carries the words themselves (:verb
  # with :extra, or :missing), so a surface words it as its own refusals.
  (defn nothing-more []
    (no-stray-option)
    (unless (empty? words)
      (error @{:usage (verbs/usage-fail command verb (string verb " does not take " (string/join (map |(string/format "%j" $) words) " ") "."))
               :verb verb :extra (tuple ;words)})))
  (defn positional [what]
    (no-stray-option)
    (if (empty? words)
      (error @{:usage (verbs/usage-fail command verb (string verb " needs a " what "."))
               :verb verb :missing what})
      (let [w (first words)] (array/remove words 0) w)))
  (defn last-positional [what] (def w (positional what)) (nothing-more) w)
  # A home there named in capitals is that home, as a verb is in any case.
  (defn last-home [] (home-named (last-positional "NAME")))
  (case verb
    "list" (do (nothing-more) (list-text))
    "use" (let [name (last-home)]
            (use-profile name)
            (string name " boots by default from the next launch on; this process stays on " (paths/profile-name)))
    "switch" (let [name (last-home)]
               (def argv (switch-plan name ["nodecode"]))
               (unless switch-performer
                 (fail "nothing in this image performs a switch; `nodecode -p " name "' runs " name " in a new shell"))
               (switch-performer name argv))
    "create" (let [all (flag "--clone-all") blank (flag "--blank")
                   from (option "--from") description (option "--description")
                   name (last-positional "NAME")
                   clone (cond all :all blank :blank :settings)]
               (when (and all blank) (fail "create: --blank and --clone-all ask for opposite homes."))
               (answer (created-text name (create-profile name :clone clone :from from :description description) clone from runs)))
    "delete" (let [yes (flag "--yes") name (last-home)]
               (deletable name)
               (unless yes
                 (error @{:needs-yes (string "delete removes " name "'s whole home: its store, layer and secrets. \""
                                             command " delete " name " --yes\" means it.")
                          :question (string "Delete " name "'s whole home, with its store, layer and secrets? [y/N]")
                          :name name}))
               (delete-profile name)
               (answer "deleted " name))
    "export" (let [whole (flag "--whole") name (home-named (positional "NAME")) path (last-positional "PATH")]
               # Said as typed, from the working folder when the path was
               # one: the archive's name, picked here, is read in full.
               (answer "exported " name " to " (util/path-as-typed (export name path :whole whole :base base) path base)
                       (if whole ", its store and keys with it: keep it where you keep passwords" "")))
    "import" (let [name (option "--name") path (last-positional "PATH")
                   imported (import-archive path :name name :base base)]
               (answer "imported " imported " from " path "; " (runs imported)))
    "install" (let [name (option "--name") url (last-positional "URL")
                    installed (install-distribution url :name name :asks (not slash) :started started)]
                (answer "installed " installed " from " url "; " (runs installed) ", "
                        (if slash
                          (string command " update " installed " pulls it")
                          (string "`profile update " installed "' pulls it"))))
    "update" (let [name (last-home)]
               (string name ": " (update-distribution name :asks (not slash) :started started)))
    "help" (error "help is answered above")))
