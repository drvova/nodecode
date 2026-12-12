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
  (def deeper (string "top/" (string/repeat "x" 120) "/" (string/repeat "y" 60) "/" (string/repeat "z" 120) ".txt"))
  (util/mkdirp (util/dirname (util/path-join src deeper)))
  (spit (util/path-join src deeper) "past both ustar fields\n")
  (def out (util/path-join root "mine.tar.gz"))
  (archive/write-tar-gz (archive/collect src "top") out)
  (def back (util/path-join root "back"))
  (def written (archive/unpack out back))
  (check (index-of "top/sub/b.txt" written) "the names written are answered")
  (check-tree back "round trip" true)
  (check (= "past both ustar fields\n" (string (slurp (util/path-join back deeper)))) "a name past ustar rides pax")
  (check (= "hello\n" (string (archive/gunzip (archive/gzip "hello\n")))) "gzip and back")
  (check (= "" (string (archive/gunzip (archive/gzip "")))) "an empty gzip and back")
  # Following links: the link comes as the file it names.
  (def followed (by-name (archive/collect src "top" :follow true)))
  (check (= :file ((followed "top/link") :type)) "followed, a link is its file")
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

# A zip of stored entries NAMES -> CONTENT, written here: a hostile name
# is one no zip tool writes for us.
(defn- stored-zip [pairs]
  (def out @"")
  (def cd @"")
  (defn u16 [b v] (buffer/push-byte b (band v 255) (band (brshift v 8) 255)))
  (defn u32 [b v] (buffer/push-byte b (% v 256) (% (div v 256) 256) (% (div v 65536) 256) (% (div v 16777216) 256)))
  (def crc32 (get-in (require "/nodecode/image/zlib") ['crc32 :value]))
  (each [name data] pairs
    (def off (length out))
    (def crc (crc32 data))
    (buffer/push out "PK\x03\x04") (u16 out 20) (u16 out 0) (u16 out 0) (u32 out 0)
    (u32 out crc) (u32 out (length data)) (u32 out (length data)) (u16 out (length name)) (u16 out 0)
    (buffer/push out name data)
    (buffer/push cd "PK\x01\x02") (u16 cd 20) (u16 cd 20) (u16 cd 0) (u16 cd 0) (u32 cd 0)
    (u32 cd crc) (u32 cd (length data)) (u32 cd (length data)) (u16 cd (length name))
    (u16 cd 0) (u16 cd 0) (u16 cd 0) (u16 cd 0) (u32 cd 0) (u32 cd off)
    (buffer/push cd name))
  (def cd-off (length out))
  (buffer/push out cd "PK\x05\x06") (u16 out 0) (u16 out 0) (u16 out (length pairs)) (u16 out (length pairs))
  (u32 out (length cd)) (u32 out cd-off) (u16 out 0)
  out)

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

(finish)
