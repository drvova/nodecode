# archive.janet -- release and profile archives, read and written in this
# process: gzip over DEFLATE, tar (ustar, with the pax and GNU long-name
# extensions read), and zip (stored and deflated entries).
#
# SPDX-License-Identifier: MIT
#
# Nothing here shells out to tar, gzip or unzip: Windows unpacks its .zip
# release and a profile's .tar.gz with what this process holds, and POSIX
# does the same.  DEFLATE is image/zlib.janet's.  An archive reads as entries
# -- tables of :name, :type (:file :dir :symlink :hardlink), :mode, :data,
# :link -- and every entry's name is checked before anything is written: an
# absolute name, a drive, or a `..` refuses the whole archive.  Unpacking
# never writes through a link: a folder on the way that is a link refuses
# the archive, and a link where a file goes is replaced, not followed.
# Symbolic links are made on POSIX only (Windows passes them by), and mode
# bits are honoured on POSIX only.
#
# Writing is what `tar -c | gzip -n` writes, as ustar (a name too long for
# it rides a pax header), so an archive this writes reads with tar and an
# archive tar wrote reads here.

(import ./sys)
(import ./util)
(import ./image/zlib)

(defn- fail [& parts] (error (string "the archive " ;parts)))

(defn- u16 [b i] (+ (get b i) (* 256 (get b (+ i 1)))))
(defn- u32 [b i] (+ (u16 b i) (* 65536 (u16 b (+ i 2)))))
(defn- push-u32 [out v]
  (buffer/push-byte out (% v 256) (% (div v 256) 256) (% (div v 65536) 256) (% (div v 16777216) 256)))

# ------------------------------------------------------------------ gzip

(defn gzip
  "BYTES as one gzip member: no name and no time in the header, as `gzip -n'
  writes it."
  [bytes]
  (def out @"\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\xff")
  (buffer/push out (zlib/deflate-raw bytes))
  (push-u32 out (zlib/crc32 bytes))
  (push-u32 out (% (length bytes) 0x100000000))
  out)

(defn gunzip
  "The bytes the gzip stream BYTES holds (every member, in order); raises on
  a stream cut short or whose CRC or length does not match."
  [bytes]
  (def n (length bytes))
  (def out @"")
  (var pos 0)
  (while (< pos n)
    (when (and (pos? pos) (all zero? (slice bytes pos))) (break))
    (when (< (- n pos) 18) (fail "is cut short: a gzip member ends early"))
    (unless (and (= 0x1f (get bytes pos)) (= 0x8b (get bytes (+ pos 1))))
      (fail (if (zero? pos) "is not gzip" "has bytes after its gzip stream")))
    (unless (= 8 (get bytes (+ pos 2))) (fail "is gzip of a method other than deflate"))
    (def flg (get bytes (+ pos 3)))
    (var p (+ pos 10))
    (defn skip-z [] (while (and (< p n) (not= 0 (get bytes p))) (++ p)) (++ p))
    (when (pos? (band flg 4)) (when (> (+ p 2) n) (fail "is cut short")) (+= p (+ 2 (u16 bytes p))))
    (when (pos? (band flg 8)) (skip-z))
    (when (pos? (band flg 16)) (skip-z))
    (when (pos? (band flg 2)) (+= p 2))
    (when (>= p n) (fail "is cut short: a gzip header ends early"))
    (def start (length out))
    (def [member past] (try (zlib/inflate-raw bytes p)
                         ([e] (fail "does not inflate: " e))))
    (when (> (+ past 8) n) (fail "is cut short: its gzip trailer is missing"))
    (unless (= (u32 bytes past) (zlib/crc32 member)) (fail "fails its CRC: it is damaged"))
    (unless (= (u32 bytes (+ past 4)) (% (length member) 0x100000000)) (fail "is not the length its trailer says"))
    (buffer/push out member)
    (set pos (+ past 8)))
  out)

# ------------------------------------------------------------------ names

(defn safe-name
  "NAME's path components, the archive's own name for an entry checked:
  nil for a name that is the root alone; raises for an absolute name, a
  drive, or a `..` component."
  [name]
  (when (or (string/has-prefix? "/" name) (string/has-prefix? "\\" name)
            (peg/match ~(* (range "az" "AZ") ":") name))
    (fail "names an absolute path: " name))
  (when (string/find "\0" name) (fail "names a path with a NUL in it"))
  (def parts (filter |(and (not= $ "") (not= $ "."))
                     (if util/windows? (string/split "/" (string/replace-all "\\" "/" name)) (string/split "/" name))))
  (each p parts
    (when (= p "..") (fail "names a path outside its folder: " name))
    (when (and util/windows? (string/find ":" p)) (fail "names a path Windows cannot hold: " name)))
  (unless (empty? parts) parts))

# ------------------------------------------------------------------ tar

(defn- field [h start len]
  (def s (string/slice h start (+ start len)))
  (if-let [z (string/find "\0" s)] (string/slice s 0 z) s))

(defn- octal [h start len]
  (if (pos? (band 0x80 (get h start)))
    # Base 256, GNU's and star's way past 8 GB.
    (do (var v (band 0x7f (get h start)))
      (for i (+ start 1) (+ start len) (set v (+ (* v 256) (get h i))))
      v)
    (do (def s (string/trim (field h start len) " \0"))
      (if (= s "") 0
        (or (scan-number (string "8r" s)) (fail "holds a header that is not tar's"))))))

(defn- pax-records [data]
  (def out @{})
  (var p 0)
  (def n (length data))
  (while (< p n)
    (def sp (or (string/find " " data p) (fail "holds a pax header it cannot read")))
    (def len (or (scan-number (string/slice data p sp)) (fail "holds a pax header it cannot read")))
    (when (or (< len 1) (> (+ p len) n)) (fail "holds a pax header it cannot read"))
    (def rec (string/slice data (+ sp 1) (+ p len -1)))
    (def eq (or (string/find "=" rec) (fail "holds a pax header it cannot read")))
    (put out (string/slice rec 0 eq) (string/slice rec (+ eq 1)))
    (+= p len))
  out)

(defn read-tar
  "The entries of the tar BYTES. Raises on a tar cut short or a header whose
  checksum fails."
  [bytes]
  (def n (length bytes))
  (def out @[])
  (var pos 0)
  (var ended false)
  (var long-name nil)
  (var long-link nil)
  (var pax @{})
  (while (not ended)
    (when (> (+ pos 512) n) (fail "is cut short: it ends without tar's end"))
    (def h (string/slice bytes pos (+ pos 512)))
    (if (all zero? h)
      (set ended true)
      (do
        (var sum 0)
        (for i 0 512 (+= sum (if (and (>= i 148) (< i 156)) 32 (get h i))))
        (unless (= sum (octal h 148 8)) (fail "holds a header whose checksum fails: it is damaged or not tar"))
        (def type (string/from-bytes (get h 156)))
        (def size (or (scan-number (or (pax "size") "")) (octal h 124 12)))
        (def start (+ pos 512))
        (def stop (+ start size))
        (when (> stop n) (fail "is cut short: an entry's data ends early"))
        (def data (string/slice bytes start stop))
        (set pos (+ start (* 512 (div (+ size 511) 512))))
        (case type
          "x" (merge-into pax (pax-records data))
          "g" nil
          "L" (set long-name (field data 0 size))
          "K" (set long-link (field data 0 size))
          (do
            (def ustar (= "ustar\0" (string/slice h 257 263)))
            (def prefix (if ustar (field h 345 155) ""))
            (def base (field h 0 100))
            (def name (or (pax "path") long-name
                          (if (= prefix "") base (string prefix "/" base))))
            (def link (or (pax "linkpath") long-link (field h 157 100)))
            (def kind (cond
                        (= type "5") :dir
                        (= type "2") :symlink
                        (= type "1") :hardlink
                        (index-of type ["0" "\0" "7"]) (if (string/has-suffix? "/" name) :dir :file)
                        (= type "S") (fail "holds a sparse file, which this does not read")
                        nil))
            (when kind
              (array/push out @{:name name :type kind :mode (band (octal h 100 8) 8r7777)
                                :mtime (octal h 136 12)
                                :data (if (= kind :file) data "") :link link}))
            (set long-name nil) (set long-link nil) (set pax @{}))))))
  out)

(defn- put-field [h start len s]
  (when (> (length s) len) (error (string "a tar field too long: " s)))
  (buffer/blit h s start))

(defn- put-octal [h start len v]
  (put-field h start len (string/format (string "%0" (- len 1) "o") v)))

(defn- pax-record [k v]
  # The length counts itself: find the one that fits.
  (def body (string " " k "=" v "\n"))
  (var len (+ (length body) 1))
  (while (not= len (+ (length (string len)) (length body))) (++ len))
  (string len body))

(defn- ustar-split
  "NAME as ustar's [prefix name] fields, or nil when they cannot hold it."
  [name]
  (if (<= (length name) 100) ["" name]
    (do (var cut nil)
      (loop [i :down-to [(min 155 (- (length name) 2)) 1] :when (= 47 (get name i))]
        (when (<= (- (length name) i 1) 100) (set cut i) (break)))
      (when cut [(string/slice name 0 cut) (string/slice name (+ cut 1))]))))

(defn- tar-header [name type size mode mtime link]
  (def h (buffer/new-filled 512 0))
  (def [prefix base] (or (ustar-split name) ["" (string/slice name 0 100)]))
  (put-field h 0 100 base)
  (put-octal h 100 8 mode)
  (put-octal h 108 8 0)
  (put-octal h 116 8 0)
  (put-octal h 124 12 size)
  (put-octal h 136 12 mtime)
  (put-field h 148 8 "        ")
  (put-field h 156 1 type)
  (put-field h 157 100 (if (> (length link) 100) (string/slice link 0 100) link))
  (put-field h 257 8 "ustar\x0000")
  (put-field h 345 155 prefix)
  (var sum 0)
  (each b h (+= sum b))
  (put-field h 148 8 (string/format "%06o\0 " sum))
  h)

(defn- pad [out]
  (def r (% (length out) 512))
  (when (pos? r) (buffer/push out (buffer/new-filled (- 512 r) 0))))

(defn write-tar
  "ENTRIES (tables as `read-tar` answers them) as a ustar tar, its end
  included. A name or link ustar cannot hold rides a pax header."
  [entries]
  (def out @"")
  (each e entries
    (def kind (e :type))
    (def name (if (= kind :dir) (string (string/trimr (e :name) "/") "/") (e :name)))
    (def link (or (e :link) ""))
    (def data (if (= kind :file) (e :data) ""))
    (def mtime (math/floor (or (e :mtime) 0)))
    (def mode (or (e :mode) (if (= kind :dir) 8r755 8r644)))
    (unless (and (ustar-split name) (<= (length link) 100))
      (def recs (string (pax-record "path" name) (if (> (length link) 100) (pax-record "linkpath" link) "")))
      (def leaf (last (string/split "/" (string/trimr name "/"))))
      (buffer/push out (tar-header (string "PaxHeader/" (string/slice leaf 0 (min 80 (length leaf))))
                                   "x" (length recs) 8r644 mtime ""))
      (buffer/push out recs)
      (pad out))
    (buffer/push out (tar-header name (case kind :dir "5" :symlink "2" :hardlink "1" "0") (length data) mode mtime link))
    (buffer/push out data)
    (pad out))
  (buffer/push out (buffer/new-filled 1024 0))
  out)

# ------------------------------------------------------------------ zip

(defn read-zip
  "The entries of the zip BYTES, by its central directory: stored and
  deflated entries, each checked against its CRC. Raises on an encrypted,
  ZIP64 or damaged archive, or one cut short."
  [bytes]
  (def n (length bytes))
  (var eocd nil)
  (var i (- n 22))
  (def floor (max 0 (- n 22 65535)))
  (while (and (>= i floor) (nil? eocd))
    (when (and (= 0x50 (get bytes i)) (= 0x4b (get bytes (+ i 1))) (= 5 (get bytes (+ i 2))) (= 6 (get bytes (+ i 3))))
      (set eocd i))
    (-- i))
  (unless eocd (fail "is cut short or not a zip: it has no end of central directory"))
  (def count (u16 bytes (+ eocd 10)))
  (def cd-size (u32 bytes (+ eocd 12)))
  (def cd-off (u32 bytes (+ eocd 16)))
  (when (or (= count 0xFFFF) (= cd-off 0xFFFFFFFF)) (fail "is ZIP64, which this does not read"))
  (when (> (+ cd-off cd-size) eocd) (fail "is cut short: its central directory lies past its end"))
  (def out @[])
  (var p cd-off)
  (repeat count
    (when (or (> (+ p 46) n) (not= (u32 bytes p) 0x02014b50)) (fail "holds a damaged central directory"))
    (def host (get bytes (+ p 5)))
    (def flags (u16 bytes (+ p 8)))
    (def method (u16 bytes (+ p 10)))
    (def crc (u32 bytes (+ p 16)))
    (def csize (u32 bytes (+ p 20)))
    (def usize (u32 bytes (+ p 24)))
    (def nlen (u16 bytes (+ p 28)))
    (def xlen (u16 bytes (+ p 30)))
    (def clen (u16 bytes (+ p 32)))
    (def ext (u32 bytes (+ p 38)))
    (def off (u32 bytes (+ p 42)))
    (def name (string/replace-all "\\" "/" (string/slice bytes (+ p 46) (+ p 46 nlen))))
    (set p (+ p 46 nlen xlen clen))
    (when (pos? (band flags 1)) (fail "holds an encrypted entry: " name))
    (when (or (> (+ off 30) n) (not= (u32 bytes off) 0x04034b50)) (fail "holds a damaged entry: " name))
    (def start (+ off 30 (u16 bytes (+ off 26)) (u16 bytes (+ off 28))))
    (when (> (+ start csize) n) (fail "is cut short: " name "'s data ends early"))
    (def raw (string/slice bytes start (+ start csize)))
    (def data (case method
                0 raw
                8 (first (try (zlib/inflate-raw raw 0 usize) ([e] (fail name " does not inflate: " e))))
                (fail "holds " name " compressed by method " method ", which this does not read")))
    (unless (and (= (length data) usize) (= crc (zlib/crc32 data))) (fail "fails " name "'s CRC: it is damaged"))
    (def unix (when (= host 3) (brushift ext 16)))
    (def kind (cond
                (string/has-suffix? "/" name) :dir
                (and unix (= 8r120000 (band unix 8r170000))) :symlink
                (and (nil? unix) (pos? (band ext 16))) :dir
                :file))
    (def mode (if (and unix (pos? (band unix 8r777))) (band unix 8r7777) (if (= kind :dir) 8r755 8r644)))
    (array/push out @{:name name :type kind :mode mode
                      :data (if (= kind :file) data "") :link (if (= kind :symlink) (string data) "")}))
  out)

# ------------------------------------------------------------------ either

(defn read-archive
  "The entries of the archive BYTES -- a gzipped tar, a plain tar, or a zip,
  told by what it starts with."
  [bytes]
  (cond
    (and (>= (length bytes) 2) (= 0x1f (get bytes 0)) (= 0x8b (get bytes 1))) (read-tar (gunzip bytes))
    (and (>= (length bytes) 4) (= "PK" (string/slice bytes 0 2))) (read-zip bytes)
    (and (>= (length bytes) 512) (= "ustar" (string/slice bytes 257 262))) (read-tar bytes)
    (fail "is not a .tar.gz, .tar or .zip")))

(defn- link-mode? [p] (= :link (os/lstat p :mode)))

(defn extract
  "Write ENTRIES under the folder DEST (made if missing), the first STRIP
  components of each name dropped (an entry with no more is passed by);
  with ONLY, just the entries under the top folder of that name. Every name
  is checked first; nothing is written when one is refused. => the names
  written, as stripped."
  [entries dest &named strip only]
  (def strip (or strip 0))
  (def plan (seq [e :in entries
                  :let [parts (safe-name (e :name))]
                  :when (and parts (> (length parts) strip) (or (nil? only) (= only (first parts))))]
              [e (slice parts strip)]))
  (util/mkdirp dest)
  (def dirs @[])
  (def written @[])
  (defn place [parts]
    # The folders on the way made, none of them a link.
    (var p dest)
    (each c (slice parts 0 -2)
      (set p (util/path-join p c))
      (case (os/lstat p :mode)
        nil (os/mkdir p)
        :directory nil
        (fail "would write through " (string/join parts "/") "'s folder, which is not one")))
    (def target (util/path-join p (last parts)))
    (def now (os/lstat target :mode))
    (when (and now (not= now :directory)) (os/rm target))
    target)
  (each [e parts] plan
    (def rel (string/join parts "/"))
    (case (e :type)
      :dir (let [t (place parts)]
             (unless (= :directory (os/lstat t :mode)) (os/mkdir t))
             (array/push dirs [t (e :mode)]))
      :file (let [t (place parts)]
              (when (= :directory (os/lstat t :mode)) (fail "holds a file where a folder is: " rel))
              (spit t (e :data))
              (unless util/windows? (os/chmod t (band (e :mode) 8r777))))
      :symlink (unless util/windows?
                 (let [t (place parts)]
                   (when (= :directory (os/lstat t :mode)) (fail "holds a link where a folder is: " rel))
                   (os/symlink (e :link) t)))
      :hardlink (let [from (safe-name (e :link))]
                  (when (and from (> (length from) strip))
                    (def src (util/path-join dest ;(slice from strip)))
                    (when (= :file (os/lstat src :mode))
                      (def bytes (slurp src))
                      (def t (place parts))
                      (spit t bytes)
                      (unless util/windows? (os/chmod t (band (e :mode) 8r777)))))))
    (array/push written rel))
  # A folder's own mode last, deepest first: one that may not be written to
  # holds what it holds by then.
  (unless util/windows?
    (each [t mode] (reverse dirs) (os/chmod t (band mode 8r777))))
  written)

(defn unpack
  "Unpack the archive file PATH (`read-archive`) under DEST. => the names
  written."
  [path dest &named strip only]
  (extract (read-archive (slurp path)) dest :strip strip :only only))

# ------------------------------------------------------------------ packing

(defn collect
  "Entries for the file or folder at BASE/NAME, named NAME in the archive,
  folders walked in name order: with FOLLOW (always on Windows) a link is
  stored as what it points at, else as a link. A name in EXCLUDE (and all
  under it) is left out; sockets, pipes and devices are passed by."
  [base name &named follow exclude]
  (def follow (or follow util/windows?))
  (def exclude (or exclude []))
  (def out @[])
  (defn walk [name depth]
    (when (> depth 64) (fail "would follow links too deep at " name))
    (unless (index-of name exclude)
      (def p (util/path-join base name))
      (def st (if follow (os/stat p) (os/lstat p)))
      (when st
        (def mode (band (or (st :int-permissions) 8r644) 8r7777))
        (def mtime (or (st :modified) 0))
        (case (st :mode)
          :file (array/push out @{:name name :type :file :mode mode :mtime mtime :data (slurp p)})
          :link (array/push out @{:name name :type :symlink :mode 8r777 :mtime mtime :link (os/readlink p)})
          :directory (do (array/push out @{:name name :type :dir :mode mode :mtime mtime})
                       (each c (sort (os/dir p)) (walk (string name "/" c) (+ depth 1))))
          nil))))
  (walk name 0)
  out)

(defn write-tar-gz
  "ENTRIES as a gzipped tar at PATH."
  [entries path]
  (spit path (gzip (write-tar entries))))

# ------------------------------------------------------------ folder trees

(defn- copy-bytes [from to]
  (with [in (file/open from :rb)]
    (with [out (file/open to :wb)]
      (def chunk @"")
      (while (file/read in 65536 (buffer/clear chunk))
        (file/write out chunk)))))

(defn copy-tree
  "Copy the file, folder or link FROM to TO, which must not exist yet, as
  `cp -a' does, in this process: a folder's entries in turn, a symbolic link
  as a link naming what it named, a file's bytes, and on POSIX each file's
  and folder's permission bits and modification time kept.  On Windows,
  where Janet's lstat follows links, a junction or symbolic link to a
  folder is made again as a junction to the folder it reaches; a file is
  its bytes, as CopyFile writes them.  Sockets, pipes and devices are passed
  over.  TO's parent is made.  => TO."
  [from to]
  (util/mkdirp (util/dirname to))
  (defn keep-stamp [st dst]
    (unless util/windows?
      (os/chmod dst (st :int-permissions))
      (try (os/touch dst (st :accessed) (st :modified)) ([_] nil))))
  (defn copy [src dst]
    (def st (os/lstat src))
    (case (get st :mode)
      :link (os/symlink (os/readlink src) dst)
      :directory
      (if-let [target (and util/windows? (sys/link-target src) (sys/final-path src))]
        (sys/junction-create dst target)
        (do (os/mkdir dst)
          (each e (sort (os/dir src)) (copy (util/path-join src e) (util/path-join dst e)))
          (keep-stamp st dst)))
      :file (do (copy-bytes src dst) (keep-stamp st dst))
      nil (errorf "copying %s: nothing is there" src)
      nil))
  (copy from to)
  to)

