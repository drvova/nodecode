# profiles.janet -- the homes one binary keeps: the roster and the verbs
# that act on it (list, use, create, delete), shared by `nodecode profile`
# and the TUI's /profile.
#
# SPDX-License-Identifier: MIT
#
# Each verb answers its line of text or raises the refusal, so the command
# line prints it and exits, and a shell shows it in its status.  A home
# is a profile's whole folder (paths/profile-home); `default` is
# ~/.nodecode itself.

(import ./util)
(import ./paths)
(import ./store)

(defn names
  "Every home's name: default first, then the profiles in their folder."
  []
  ["default" ;(sort (filter |(and (paths/profile-name? $) (util/dir? (paths/profile-home $)))
                            (util/list-dir (paths/profiles-dir))))])

(defn record
  "What the roster says of the home NAME: @{:name :home :current :sticky
  :pid :port} -- whether this process runs it, whether a launch naming none
  boots it, and the organism serving it, if one does."
  [name]
  (def home (paths/profile-home name))
  (def store-path (util/path-join home "history.jsonl"))
  (def owner (when (try (store/owned-elsewhere? store-path) ([_] false)) (store/read-owner store-path)))
  @{:name name :home home
    :current (= (string/trimr (paths/home) "/") (string/trimr home "/"))
    :sticky (= name (or (paths/sticky-profile) "default"))
    :pid (get owner "pid") :port (get owner "port")})

(defn records "Every home's record, in roster order." [] (map record (names)))

(defn- refuse [& parts] (error (string ;parts)))

(defn create
  "Make the profile NAME: a home of its own, this home's AGENTS.md carried
  over.  Answers the line saying where."
  [name]
  (unless (paths/profile-name? name)
    (refuse "\"" (or name "") "\" is not a profile name: a-z, 0-9, _ and -, 64 at most, starting with a letter or digit"))
  (when (index-of name paths/reserved-profile-names) (refuse name " is a reserved name"))
  (def h (paths/profile-home name))
  (when (util/exists? h) (refuse "profile " name " exists"))
  (util/mkdirp h)
  (def rules (util/path-join (paths/default-home) "AGENTS.md"))
  (when (util/file? rules) (spit (util/path-join h "AGENTS.md") (slurp rules)))
  (string "created profile " name " at " h))

(defn use-home
  "Have a launch that names no profile boot NAME (default: ~/.nodecode)."
  [name]
  (unless (or (= name "default") (and (paths/profile-name? (or name "")) (util/dir? (paths/profile-home name))))
    (refuse "no profile \"" (or name "") "\". \"nodecode profile create " (or name "") "\" makes one."))
  (if (= name "default")
    (when (util/file? (paths/active-profile-path)) (os/rm (paths/active-profile-path)))
    (util/write-atomic (paths/active-profile-path) (string name "\n")))
  (string "launches now run profile " name))

(defn delete
  "Remove the profile NAME's whole home -- store, layer and secrets.  The
  default home, and the one this process runs, are refused."
  [name]
  (unless (and name (paths/profile-name? name) (not= name "default") (util/dir? (paths/profile-home name)))
    (refuse "no profile \"" (or name "") "\""))
  (when ((record name) :current) (refuse name " is the home this runs in"))
  (when (= name (paths/sticky-profile)) (use-home "default"))
  (util/rm-rf (paths/profile-home name))
  (string "deleted " name))

(defn list-text
  "The roster as lines: each home's name, `*' on the one this runs."
  []
  (string/join (seq [r :in (records)] (string (r :name) (if (r :current) " *" ""))) "\n"))
