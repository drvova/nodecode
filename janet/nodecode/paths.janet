# paths.janet -- which home runs, and where everything sits inside it.
#
# SPDX-License-Identifier: MIT
#
# First match wins: -p NAME, $NODECODE_HOME, the profile named in
# ~/.nodecode/active-profile, ~/.nodecode/.

(import ./util)

(def reserved-profile-names
  "The names no new profile takes: the default home and its folder, the
  words a launch reads, and every word /profile reads as a verb
  (profiles/profile-verbs), which would never reach a home of that name."
  ["default" "profiles" "nodecode" "test" "tmp" "root" "sudo" "serve" "trial"
   "setup" "import" "profile" "gateway" "resume" "warm" "warm-dump" "web"
   "list" "ls" "show" "use" "switch" "create" "new" "add" "delete" "rm" "remove"
   "export" "install" "update" "help"])

(def- profile-peg (peg/compile ~(* (range "az" "09") (between 0 63 (+ (range "az" "09") (set "_-"))) -1)))

(defn profile-name? [name]
  (and (string? name) (not (nil? (peg/match profile-peg name)))))

(defn account-home
  "The operator's home (util/home-dir): HOME, on Windows USERPROFILE or the
  profile folder."
  []
  (util/home-dir))

(defn default-home [] (util/path-join (account-home) ".nodecode"))
(defn profiles-dir [] (util/path-join (default-home) "profiles"))
(defn active-profile-path [] (util/path-join (default-home) "active-profile"))

(defn profile-home [name]
  (if (= name "default") (default-home) (util/path-join (profiles-dir) name)))

(defn sticky-profile []
  (def text (util/slurp-or (active-profile-path)))
  (def name (and text (util/trim text)))
  (when (and name (profile-name? name) (not= name "default") (util/dir? (profile-home name)))
    name))

(var *home* nil)
(var *profile-flag* nil)

(defn locate-home []
  (cond
    *profile-flag* (profile-home *profile-flag*)
    (not (util/blank? (os/getenv "NODECODE_HOME"))) (util/resolve-path (os/getenv "NODECODE_HOME"))
    (sticky-profile) (profile-home (sticky-profile))
    (default-home)))

(defn set-home!
  "Fix the home for this process and export it to children."
  [&opt h]
  (set *home* (or h (locate-home)))
  (os/setenv "NODECODE_HOME" *home*)
  *home*)

(defn home
  "The home, or PARTS joined under it."
  [& parts]
  (unless *home* (set-home!))
  (if (empty? parts) *home* (util/path-join *home* ;parts)))

(defn profile-name [&opt h]
  (def h (or h (home)))
  (cond (= h (default-home)) "default"
        (util/basename h)))

(defn store-path [] (home "history.jsonl"))
(defn config-path [] (home "config.jsonc"))
(defn auth-path [] (home "auth.json"))
(defn cells-dir [] (home "cells"))
(defn generations-dir [] (home "generations"))
(defn token-path
  "The operator token's file (upstream's <home>/operator-token)."
  [] (home "operator-token"))
(defn log-path [] (home "nodecode.log"))

(defn cache-dir
  "$XDG_CACHE_HOME/nodecode, else on Windows the local app-data folder's
  (LOCALAPPDATA, else FOLDERID_LocalAppData), else ~/.cache/nodecode
  (lib/paths.lisp cache-path)."
  []
  (util/path-join (util/cache-root) "nodecode"))

(defn identity-name
  "The layer's folder name: git user.name, else $USER, else `you`, lowercased
  with every other character a hyphen."
  []
  (def git-name
    (try
      (let [r (util/run ["git" "config" "user.name"])]
        (when (zero? (r :code)) (util/trim (r :out))))
      ([_] nil)))
  (def raw (or (if (util/blank? git-name) nil git-name)
               (os/getenv "NODECODE_IDENTITY")
               (os/getenv "USER") (os/getenv "USERNAME") "you"))
  (def out @"")
  (each c (string/ascii-lower raw)
    (buffer/push-byte out (if (or (and (>= c 97) (<= c 122)) (and (>= c 48) (<= c 57))) c 45)))
  (def s (string/trim (string out) "-"))
  (if (empty? s) "you" s))
