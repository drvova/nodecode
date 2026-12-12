# facts.janet -- the durable facts a transcript draws a picture from: an
# answer's `![alt](path)' and a prompt's pasted images.
#
# SPDX-License-Identifier: MIT
#
# Port of src/engine/exec.lisp's image-fact, image-cache-copy, prompt-images,
# markdown-image-targets and answer-images.  LOOK shows the model a file;
# an answer shows the operator one by naming it, ![alt](path), where the
# words about it stand.  The engine reads it once, as the message
# completes, and the message's fact carries an image fact for each: one
# translation, the same on the live stream and in replay.  A prompt's
# pictures are kept the same way on its input fact.  The bytes are kept in
# the cache, named by them, so the picture an answer drew stays that
# picture when the file changes.  Nothing is sent to the model, and only a
# file is read: a target with a scheme other than file: is a link, as is a
# file that is missing, no image or over the ceiling.  Retention: persisted
# history, paths and never bytes.
#
# Narrowed, said here: a fact carries no "png_path" transcode.  Every shell
# here decodes PNG, JPEG, GIF and WebP itself (image/fit), so the kept copy
# is drawn from directly.

(import ../util)
(import ../paths)
(import ./media)
(import ./fit)

(def answer-image-limit "How many pictures one answer's fact carries: what a shell holds at once." 16)

(defn image-cache-file
  "The cache's file of extension TYPE for an image named by its BYTES."
  [bytes type]
  (util/path-join (paths/cache-dir) "previews" (string (string/slice (util/sha256-hex bytes) 0 57) "." type)))

(defn image-cache-copy
  "BYTES, an image of MEDIA-TYPE, as a file of the cache named by them,
  written once: its path, or nil when it could not be written."
  [bytes media-type]
  (def copy (image-cache-file bytes (string/slice media-type (length "image/"))))
  (try
    (do (unless (util/file? copy)
          (util/mkdirp (util/dirname copy))
          (spit copy bytes))
      copy)
    ([_] nil)))

(defn image-fact
  "The durable fact a transcript draws BYTES, the image file at RESOLVED,
  from: what it is, how big, and the files that hold it, never its bytes.
  TARGET is the file as an answer wrote it: the fact is an answer's, and
  the bytes are kept.  RESOLVED nil is a prompt's picture, kept with no path."
  [resolved bytes &named target]
  (def media-type (media/media-type bytes))
  (def dims (media/dimensions bytes))
  (def kept (or target (nil? resolved)))
  (def copy (and kept (image-cache-copy bytes media-type)))
  (def fact @{"payload_kind" "file"
              "source" (cond target "answer" resolved "look" "prompt")
              "media_type" media-type
              "bytes" (length bytes)})
  (when target (put fact "target" target))
  (when kept (put fact "id" (string/slice (util/sha256-hex bytes) 0 57)))
  (when resolved (put fact "path" resolved))
  (when dims (put fact "width" (dims 0)) (put fact "height" (dims 1)))
  (when copy (put fact "copy_path" copy))
  fact)

(defn prompt-images
  "The image facts of CONTENT's image blocks ({\"type\" \"image\"
  \"media_type\" \"data\"}), in order, each one's bytes kept; nil when none
  opens an image.  Never signals."
  [content]
  (def facts (seq [block :in (or content [])
                   :when (and (dictionary? block) (= "image" (block "type")))
                   :let [bytes (try (util/base64-decode (block "data")) ([_] nil))
                         fact (and bytes (media/media-type bytes) (try (image-fact nil bytes) ([_] nil)))]
                   :when fact]
               fact))
  (unless (empty? facts) facts))

(def- image-peg
  (peg/compile ~(any (+ (* "![" (any (if-not "]" 1)) "](" (+ (* "<" (<- (some (if-not (set "<>") 1))) ">")
                                                                (<- (* (if-not (+ (set "<)") :s) 1) (any (if-not (+ ")" :s) 1)))))
                           ")")
                        1))))

(defn markdown-image-targets
  "The targets of the Markdown images in TEXT, ![alt](target) or
  ![alt](<target>), each once and in order, without their angle brackets;
  an image written inside a fence or a code span is code."
  [text]
  (def targets @[])
  (var fence nil)
  (each line (string/split "\n" (or text ""))
    (def head (string/triml line " "))
    (cond fence (when (string/has-prefix? fence head) (set fence nil))
          (or (string/has-prefix? "```" head) (string/has-prefix? "~~~" head)) (set fence (string/slice head 0 3))
          (let [bare (peg/replace-all ~(* "`" (any (if-not "`" 1)) "`") "" line)]
            (each t (or (peg/match image-peg bare) [])
              (unless (index-of t targets) (array/push targets t))))))
  targets)

(defn target-path
  "The file an answer's image TARGET names: a file: URL's path, a name with
  no scheme itself; nil for anything else, which is somewhere this never reaches.
  On Windows the URL's path leads its drive with a slash, file:///C:/x, and
  file://C:/x is how one is often written: both are C:/x."
  [target]
  (cond (peg/match ~(* (+ "file:" "FILE:" "File:")) target)
        (let [m (peg/match ~(* (+ "file:" "FILE:" "File:") (? (* "//" (? "localhost") (> 0 "/"))) (<- (any 1))) target)
              path (and m (m 0))]
          (if (and path (= :windows (os/which)))
            (if-let [d (peg/match ~(* (between 1 2 "/") (<- (* (range "AZ" "az") ":" (set "/\\") (any 1))) -1) path)]
              (d 0)
              path)
            path))
        (peg/match ~(* (range "AZ" "az") (some (+ (range "AZ" "az" "09") (set "+.-"))) ":") target) nil
        target))

(defn answer-images
  "The image facts of the files TEXT, a completed answer, names as Markdown
  images, each read as LOOK reads a file (CWD resolves a relative name); nil
  when it names none that is an image.  Never signals."
  [text cwd]
  (when (and (bytes? text) (string/find "](" text))
    (def facts @[])
    (each target (markdown-image-targets text)
      (when (< (length facts) answer-image-limit)
        (when-let [path (target-path target)
                   resolved (try (util/resolve-path path (or cwd (os/cwd))) ([_] nil))
                   size (and (util/file? resolved) (os/stat resolved :size))]
          (when (<= size (fit/limits :read-max-bytes))
            (def bytes (try (slurp resolved) ([_] nil)))
            (when (and bytes (media/media-type bytes))
              (when-let [fact (try (image-fact resolved bytes :target target) ([_] nil))]
                (array/push facts fact)))))))
    (unless (empty? facts) facts)))

(defn pasted-image-file
  "TEXT, a paste, when it is nothing but the path of an image file on this
  machine (quoted, or its blanks backslashed as a drag types them):
  [MEDIA-TYPE BASE64], else nil.  The type is the file's own bytes, and a
  file past CEILING (5 MiB) stays a path."
  [text &opt ceiling]
  (var path (string/trim (or text "") " \t\r\n"))
  (when (and (>= (length path) 2) (index-of (path 0) [34 39]) (= (path 0) (last path)))
    (set path (string/slice path 1 -2)))
  (when (and (< 0 (length path) 4096) (not (string/find "\n" path))
             (some |(string/has-suffix? $ (string/ascii-lower path)) [".png" ".jpg" ".jpeg" ".gif" ".webp"]))
    (var found nil)
    (each candidate (distinct [path (peg/replace-all ~(* "\\" (<- 1)) (fn [_ c] c) path)])
      (unless found
        (def b (try (when (and (util/file? candidate) (<= (os/stat candidate :size) (or ceiling (* 5 1024 1024))))
                      (slurp candidate))
                 ([_] nil)))
        (when-let [kind (and b (media/media-type b))]
          (set found [kind (util/base64-encode b)]))))
    found))
