# test-archive.janet -- archives read and written in this process
# (archive.janet): what this writes comes back whole, archives GNU tar
# (gnu and pax formats), Info-ZIP's zip and Python's zipfile made read as
# they were made, and a name outside the folder or an archive cut short
# refuses the whole archive, nothing written.
#
# SPDX-License-Identifier: MIT
#
# The fixtures under test/fixtures/archive were made from one tree:
#   top/a.txt          "hello\n", mode 755
#   top/sub/b.txt      200 lines (deflated with dynamic codes)
#   top/link -> a.txt  (a symbolic link; Python's zip has none)
#   top/long-folder-name-...(6 times)/c.txt   "deep\n", past ustar's 100
# by tar --sort=name --owner=0 --group=0 -czf (and --format=pax), zip -qry
# -X, and Python's zipfile (a.txt stored, the rest deflated).

(use /test/harness)
(import /nodecode/util)
(import /nodecode/archive)
(use /test/stored-zip)

(def root (scratch-home "archive"))
(def fixtures (util/path-join (os/cwd) "test/fixtures/archive"))
(def long-dir (string/repeat "long-folder-name-" 6))
(def b-text (string/join (seq [i :range [1 201]] (string "line " i " of the archive fixture, the same words again and again\n"))))

(defn- by-name [entries] (tabseq [e :in entries] (string/trimr (e :name) "/") e))

(defn- check-tree
  "The fixture tree, unpacked under DIR; LINK whether it carries the link."
  [dir what link]
  (check (= "hello\n" (string (slurp (util/path-join dir "top/a.txt")))) (string what ": a.txt"))
  (check (= b-text (string (slurp (util/path-join dir "top/sub/b.txt")))) (string what ": sub/b.txt"))
  (check (= "deep\n" (string (slurp (util/path-join dir "top" long-dir "c.txt")))) (string what ": the long name"))
  (check-mode (util/path-join dir "top/a.txt") 8r755 (string what ": a.txt's mode"))
  (when link
    (unless (not-on-windows (string what ": the link") "symbolic links are made on POSIX only")
      (check (= :link (os/lstat (util/path-join dir "top/link") :mode)) (string what ": the link is a link"))
      (check (= "a.txt" (os/readlink (util/path-join dir "top/link"))) (string what ": the link's target")))))

(deftest "archives tar and zip made read as they were made"
  (each [f link] [["gnu.tar.gz" true] ["pax.tar.gz" true] ["infozip.zip" true] ["python.zip" false]]
    (def bytes (slurp (util/path-join fixtures f)))
    (def es (by-name (archive/read-archive bytes)))
    (check (= :dir ((es "top") :type)) (string f ": top is a folder"))
    (check (= 8r755 ((es "top/a.txt") :mode)) (string f ": a.txt's mode"))
    (when link
      (check (= :symlink ((es "top/link") :type)) (string f ": the link"))
      (check (= "a.txt" ((es "top/link") :link)) (string f ": the link's target")))
    (def dest (util/path-join root (string "read-" f)))
    (archive/unpack (util/path-join fixtures f) dest)
    (check-tree dest f link)))

(deftest "what this writes comes back whole, and tar reads it"
  (def src (util/path-join root "src"))
  (archive/unpack (util/path-join fixtures "gnu.tar.gz") src)
  # One name past ustar's 100 (a pax header), its path short of Windows' 260.
  (def deeper (string "top/" (string/repeat "z" 110) ".txt"))
  (util/mkdirp (util/dirname (util/path-join src deeper)))
  (spit (util/path-join src deeper) "past both ustar fields\n")
  (def out (util/path-join root "mine.tar.gz"))
  (check (empty? (archive/pack out [[(util/path-join src "top") "top"]])) "nothing left out")
  (def back (util/path-join root "back"))
  (def written (archive/unpack out back))
  (check (index-of "top/sub/b.txt" written) "the names written are answered")
  (check-tree back "round trip" true)
  (check (= "past both ustar fields\n" (string (slurp (util/path-join back deeper)))) "a name past ustar rides pax")
  (check (= "hello\n" (string (archive/gunzip (archive/gzip "hello\n")))) "gzip and back")
  (check (= "" (string (archive/gunzip (archive/gzip "")))) "an empty gzip and back")
  # Following links: the link comes as the file it names.
  (unless (not-on-windows "a link followed" "symbolic links are made on POSIX only")
    (def out (util/path-join root "followed.tar.gz"))
    (archive/pack out [[(util/path-join src "top") "top" {:follow true}]])
    (def followed (by-name (archive/read-archive (slurp out))))
    (check (= :file ((followed "top/link") :type)) "followed, a link is its file"))
  (check (deep= (archive/read-tar (archive/write-tar [@{:name "e" :type :file :data "" :mode 8r600}]))
                @[@{:name "e" :type :file :data "" :mode 8r600 :mtime 0 :link ""}])
         "an empty file")
  (unless (or util/windows? (not (util/which "tar")))
    (def t (util/path-join root "by-tar"))
    (util/mkdirp t)
    (def r (util/run ["tar" "-xzf" out "-C" t]))
    (check (zero? (r :code)) (string "tar reads what this writes: " (r :err)))
    (check-tree t "tar's unpacking" true)
    (check (= "past both ustar fields\n" (string (slurp (util/path-join t deeper)))) "tar reads the pax name")))

(defn- refused? [bytes dest]
  (def e (try (do (archive/extract (archive/read-archive bytes) dest) nil) ([e] e)))
  (and e (not (util/exists? (util/path-join dest "ok.txt")))))

(deftest "a name outside the folder refuses the archive, nothing written"
  (each name ["../escaped.txt" "top/../../escaped.txt" "/tmp/escaped.txt" "C:/escaped.txt" "c:escaped.txt" "\\escaped.txt"]
    (def dest (util/path-join root "trav" (string (util/token 4))))
    (def pairs [["ok.txt" "fine"] [name "out"]])
    (check (refused? (stored-zip pairs) dest) (string "a zip naming " name))
    (check (refused? (archive/gzip (archive/write-tar (seq [[n d] :in pairs] @{:name n :type :file :data d}))) dest)
           (string "a tar naming " name)))
  (def dest (util/path-join root "trav-zip-backslash"))
  (check (refused? (stored-zip [["ok.txt" "fine"] ["top\\..\\..\\escaped.txt" "out"]]) dest)
         "a zip's backslashes are its separators")
  (check (not (util/exists? (util/path-join root "escaped.txt"))) "nothing escaped")
  # A link in the archive is never written through.
  (unless (not-on-windows "writing through a link" "symbolic links are made on POSIX only")
    (def dest (util/path-join root "through"))
    (def tar (archive/write-tar [@{:name "top/out" :type :symlink :link root}
                                 @{:name "top/out/escaped-through.txt" :type :file :data "x"}]))
    (check (try (do (archive/extract (archive/read-tar tar) dest) false) ([_] true)) "a folder that is a link refuses")
    (check (not (util/exists? (util/path-join root "escaped-through.txt"))) "nothing went through the link")))

(deftest "an archive cut short or damaged is refused"
  (each f ["gnu.tar.gz" "pax.tar.gz" "infozip.zip" "python.zip"]
    (def bytes (slurp (util/path-join fixtures f)))
    (each cut [(- (length bytes) 1) (- (length bytes) 9) (div (length bytes) 2) 30]
      (check (try (do (archive/read-archive (string/slice bytes 0 cut)) false) ([_] true))
             (string f " cut to " cut " bytes is refused"))))
  (def gz (buffer (slurp (util/path-join fixtures "gnu.tar.gz"))))
  (put gz (- (length gz) 6) (bxor 1 (get gz (- (length gz) 6))))
  (check (string/find "CRC" (try (archive/read-archive gz) ([e] e))) "a damaged CRC is refused")
  (def tar (archive/write-tar [@{:name "a" :type :file :data "abc"}]))
  (check (string/find "cut short" (try (archive/read-tar (buffer/slice tar 0 1024)) ([e] e))) "a tar without its end")
  (def bad (buffer tar))
  (put bad 0 (chr "b"))
  (check (string/find "checksum" (try (archive/read-tar bad) ([e] e))) "a header whose checksum fails")
  (check (string/find "not a" (try (archive/read-archive "plain words") ([e] e))) "not an archive"))

(deftest "what is packed: a file's first bytes alone, a folder alone, names left out, big files in pieces, and nothing half made"
  (def src (util/path-join root "packed"))
  (util/mkdirp (util/path-join src "in" "skip"))
  (util/mkdirp (util/path-join src "bare"))
  (each f ["in/skip/x" "in/keep" "bare/x" "in/.nodecode-a.tar.gz.making"] (spit (util/path-join src f) f))
  (def big (string/repeat "0123456789abcde\n" 200000)) # over three pieces
  (spit (util/path-join src "in" "big") big)
  (spit (util/path-join src "log") "one\ntwo\nthr")
  (def out (util/path-join root "packed.tar.gz"))
  (def said @[])
  (def left (util/off-loop archive/pack
              [out [[(util/path-join src "bare") "top" {:bare true}]
                    [(util/path-join src "log") "top/log" {:size 8}]
                    [(util/path-join src "in") "top/in" {:exclude ["top/in/skip"]}]
                    [(util/path-join src "gone") "top/gone"]]]
              |(array/push said $)))
  (check (empty? left) (string/format "%j" left))
  (check (some |(string/has-prefix? "packing, " $) said) "how far it is, said on the way")
  (def es (archive/read-archive (slurp out)))
  (check (deep= @["top/" "top/log" "top/in/" "top/in/big" "top/in/keep"] (map |($ :name) es)) (string/format "%j" (map |($ :name) es)))
  (check (= "one\ntwo\n" (string (((by-name es) "top/log") :data))))
  (check (= big (string (((by-name es) "top/in/big") :data))) "whole over its pieces"))

(deftest "what a stopped process left half made is removed, and only that"
  (def dir (util/path-join root "sweep"))
  (util/mkdirp dir)
  (def live (string ".nodecode-a.tar.gz.ab12." (if util/windows? 4 1) ".making"))
  (each f [".nodecode-a.tar.gz.ab12.999999999.making" live ".nodecode-a.tar.gz" "mine.making"] (spit (util/path-join dir f) "x"))
  # As the build before this one named it: a folder, no process in the name.
  (util/mkdirp (util/path-join dir ".nodecode-nodecode-default.tar.gz.making" ".nodecode"))
  (archive/making (util/path-join dir "b.tar.gz")
    (fn [made]
      (spit made "y")
      (archive/sweep dir)
      (check (util/exists? made) "one under way here stays")))
  (check (deep= (sort @[live ".nodecode-a.tar.gz" "mine.making"]) (sort (util/list-dir dir))) (string/format "%j" (util/list-dir dir))))

(finish)
