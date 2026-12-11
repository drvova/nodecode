# sources.janet -- the repositories an import holds skills and MCP servers
# from: listed, and each taken back.
#
# SPDX-License-Identifier: MIT
#
# Upstream `import/source.lisp` (SOURCE-FOLDERS, SOURCES, REMOVE-SOURCE)
# and `import/api.lisp` (`/import --sources`, `--remove LABEL`).  A fetched
# source is the folder sources/HOST/OWNER/REPO@COMMIT with a .source marker
# (its URL and commit); its skills are the linked-skills cell's links that
# reach into it, its servers the MCP servers it declares that are configured
# here as it declares them.  Taking one back unlinks those links, takes those
# servers out of mcp.servers and deletes its folder.

(import ../util)
(import ../json)
(import ../config)
(import ../paths)
(import ./text)
(import ./source)
(import ./home)
(import ./plan)

(defn- subdirs [p] (filter |(and (util/dir? (util/path-join p $)) (not (string/has-prefix? "." $))) (util/list-dir p)))

(defn source-folders
  "Every fetched source: [LABEL FOLDER URL COMMIT] each."
  [settings]
  (def root (source/sources-directory settings))
  (def out @[])
  (each host (subdirs root)
    (each owner (subdirs (util/path-join root host))
      (each repo (subdirs (util/path-join root host owner))
        (def folder (util/path-join root host owner repo))
        (when-let [marker (util/slurp-or (util/path-join folder source/source-marker))]
          (def [url commit] (string/split "\n" marker))
          (array/push out [(string host "/" owner "/" repo) folder url commit])))))
  out)

(defn- inside? [path folder]
  (def real (try (os/realpath folder) ([_] nil)))
  (and real path (or (= path real) (string/has-prefix? (string real "/") path))))

(defn- links-into
  "The links in the linked-skills cell reaching FOLDER or a folder in it."
  [folder]
  (def cell (util/path-join (paths/cells-dir) plan/linked-skills-cell))
  (seq [n :in (util/list-dir cell)
        :let [link (util/path-join cell n)]
        :when (= :link (os/lstat link :mode))
        :when (inside? (try (os/realpath link) ([_] nil)) folder)]
    link))

(defn source-skills
  "The names of the skills the source in FOLDER brought, sorted: each
  SKILL.md under a link reaching it."
  [folder]
  (def names @[])
  (each link (links-into folder)
    (each f (util/walk-files link)
      (when (= "SKILL.md" (util/basename f))
        (array/push names (util/basename (util/dirname (util/path-join link f)))))))
  (sort (distinct names)))

(defn source-servers
  "The MCP servers FOLDER declares that are configured here as it declares
  them: a server of the same name configured otherwise is not the source's."
  [folder settings]
  (def h (home/open-home folder settings))
  (home/read-homes [h] :read-text false)
  (seq [f :in (h :facts)
        :when (= :mcp (f :kind))
        :let [name (f :id)
              declared (get-in f [:value :object])
              configured (config/get-in ["mcp" "servers" name])]
        :when (and (dictionary? configured)
                   (= (configured "command") (declared "command"))
                   (= (configured "url") (declared "url"))
                   (deep= (tuple ;(or (configured "args") [])) (tuple ;(or (declared "args") []))))]
    name))

(defn sources
  "Every repository this organism holds skills or MCP servers from, one line
  each: its label, the skills it brought and the servers it declares that
  are configured here."
  [settings]
  (def rows (source-folders settings))
  (if (empty? rows)
    "no repository source here: /import brings one's skills and MCP servers"
    (string/join
      (seq [[source-label folder] :in rows
            :let [skills (source-skills folder) servers (source-servers folder settings)]]
        (string source-label ": " (text/plural (length skills) "skill")
                (if (empty? skills) "" (string " (" (string/join skills ", ") ")"))
                ", " (text/plural (length servers) "server")
                (if (empty? servers) "" (string " (" (string/join servers ", ") ")"))))
      "\n")))

(defn remove-source
  "Take back what the repository source LABEL brought -- the links reaching
  its folder, each MCP server it declares that is configured as it declares
  it -- and delete its folder. => what came of it."
  [source-label settings]
  (def rows (source-folders settings))
  (def row (or (find |(= source-label ($ 0)) rows)
               (text/fail "no source " source-label " here"
                          (if (empty? rows) ""
                            (string "; there " (if (= 1 (length rows)) "is " "are ") (string/join (map first rows) ", "))))))
  (def folder (row 1))
  (def skills (source-skills folder))
  (def servers (source-servers folder settings))
  (each link (links-into folder) (os/rm link))
  (unless (empty? servers)
    # Taken out of the file as it is written: a merge would keep them.
    (def tree (json/decode-jsonc (or (util/slurp-or (paths/config-path)) "{}")))
    (each n servers (put (get-in tree ["mcp" "servers"]) n nil))
    (util/write-atomic (paths/config-path) (string (json/encode tree 2) "\n"))
    (config/invalidate))
  (util/rm-rf folder)
  (string source-label " removed: " (text/plural (length skills) "skill")
          (if (empty? skills) "" (string " (" (string/join skills ", ") ")"))
          ", " (text/plural (length servers) "server")
          (if (empty? servers) "" (string " (" (string/join servers ", ") ")"))
          ", and its folder"))
