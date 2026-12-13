# launch-args.janet -- what a launch's line asks of the shell's session:
# its first prompt and the target it runs on.
#
# SPDX-License-Identifier: MIT
#
# Upstream's cli/entry.lisp (LAUNCH-PROMPT-FILE, LAUNCH-FILES, PIPED-LAUNCH,
# LAUNCH-TOO-LONG) and the target spec reader of gateway/gateway.lisp
# (TARGET-FROM-SPEC, LANE-OWN-MODEL, UNNAMED-MODEL-DETAIL).  `--prompt-file
# FILE', each `@FILE' and the text piped into stdin are read here, before
# anything starts, so a prompt that cannot be had refuses the launch with
# nothing started: every refusal is (error {:launch-usage TEXT}), which
# main.janet prints as a bad command line (exit 2).  `--model
# [PROVIDER/]MODEL[:EFFORT]' is split here, on the shell's side, against
# this home's config: the organism's session mint takes the members apart.

(import ./util)
(import ./paths)
(import ./sys)
(import ./config)
(import ./provider)
(import ./image/media)
(import ./client)

(def max-input-characters "The most characters a turn takes (upstream's *max-input-characters*)." 100000)
(def image-max-bytes "The bytes one image may take." (* 5 1024 1024))

(defn read-limit
  "The most bytes a launch reads of one file or of stdin: a turn's whole text
  at four bytes a character, or one image, whichever is more."
  []
  (max (* 4 (inc max-input-characters)) image-max-bytes))

(defn usage
  "Refuse the launch: MSG is what the bad command line says."
  [& msg]
  (error @{:launch-usage (string ;msg)}))

(defn usage-refusal
  "The text of a launch refusal E raised by `usage', or nil for any other error."
  [e]
  (when (dictionary? e) (get e :launch-usage)))

(defn characters
  "The characters (code points) of the UTF-8 text S."
  [s]
  (count |(not= 0x80 (band $ 0xC0)) s))

(defn grouped
  "N with its thousands grouped by commas, as Lisp's ~:d writes it."
  [n]
  (def s (string n))
  (def out @"")
  (eachp [i c] s
    (when (and (pos? i) (zero? (% (- (length s) i) 3))) (buffer/push out ","))
    (buffer/push-byte out c))
  (string out))

(def- utf8-peg
  (peg/compile ~(* (any (+ (range "\x01\x7f") (* (range "\xc2\xdf") (range "\x80\xbf"))
                           (* (range "\xe0\xef") (2 (range "\x80\xbf")))
                           (* (range "\xf0\xf4") (3 (range "\x80\xbf")))))
                   -1)))

(defn text-of
  "BYTES as text -- UTF-8, a leading byte order mark dropped -- or nil when
  they are not: undecodable, or holding a NUL, as no text file does."
  [b]
  (when (peg/match utf8-peg b)
    (def s (string b))
    (if (string/has-prefix? "\xEF\xBB\xBF" s) (string/slice s 3) s)))

(defn- trim-newlines [s] (string/trimr s "\r\n"))

(defn prompt-text
  "The first prompt PARTS make, nil ones left out, one blank line between
  two, or nil when none is left."
  [& parts]
  (def parts (filter identity parts))
  (unless (empty? parts) (string/join parts "\n\n")))

(defn too-long
  "Refuse WHOLE, a first prompt, when it is more than a turn takes, naming
  PARTS, each [LABEL CHARACTERS]."
  [whole parts]
  (when (and whole (> (characters whole) max-input-characters))
    (usage "the first prompt comes to " (grouped (characters whole)) " characters ("
           (string/join (map (fn [[what size]] (string what " " (grouped size))) parts) ", ")
           "); a turn takes at most " (grouped max-input-characters))))

(defn prompt-file
  "FILE's text as a first prompt (`--prompt-file FILE'), its trailing
  newlines dropped as $(cat FILE) drops them."
  [file]
  (def path (util/resolve-path file))
  (def [ok b] (try [true (slurp path)] ([e] [false e])))
  (unless ok
    (usage "--prompt-file " file " cannot be read: "
           (if (util/dir? path) "it is a folder" (if (util/exists? path) (string b) "there is no such file"))))
  (def text (trim-newlines (or (text-of b) (string b))))
  (when (util/blank? text) (usage "--prompt-file " file " holds no prompt"))
  text)

(defn file-path
  "The absolute path @FILE names: a relative FILE the caller's folder's, ~/
  the home's."
  [file]
  (when (empty? file)
    (usage "@ needs a FILE right after it: nodecode @notes.md -- \"what to do with it\""))
  (def home (when (or (= file "~") (string/has-prefix? "~/" file)
                      (and util/windows? (string/has-prefix? "~\\" file)))
              (paths/account-home)))
  (util/resolve-path (if home (string home (string/slice file (min 2 (length file)))) file)))

(defn- read-to-limit
  "Every byte the open file F has left, or :too-large past the read limit."
  [f]
  (def b (or (file/read f (inc (read-limit))) @""))
  (if (> (length b) (read-limit)) :too-large b))

(defn- descriptor
  "The descriptor NAME names -- /dev/fd/N or /proc/self/fd/N, what a shell's
  <(command) passes -- or nil."
  [name]
  (when-let [[n] (peg/match ~(* "/" (+ "dev" "proc/self") "/fd/" (<- (between 1 9 :d)) -1) name)]
    (scan-number n)))

(defn- file-octets
  "The bytes @FILE, whose absolute name is NAME, holds -- or :too-large."
  [file name]
  (def fd (descriptor name))
  (def mode (os/stat name :mode))
  (cond
    (and fd (<= fd 2)) (usage "@" file " is the launch's own stdio; pipe text into nodecode instead")
    fd (if-let [f (try (file/open name :rb) ([_] nil))]
         (defer (file/close f) (read-to-limit f))
         (usage "@" file ": no pipe or file is open there"))
    (nil? mode) (usage "@" file ": there is no file " name)
    (= mode :directory) (usage "@" file " is a folder; name a file in it")
    (not= mode :file)
    (usage "@" file " is not a plain file; pipe a command's output into nodecode, or name it as <(command)")
    (let [[ok f] (try [true (file/open name :rb)] ([e] [false e]))]
      (unless (and ok f) (usage "@" file " cannot be read: " (if ok "permission denied" f)))
      (defer (file/close f) (read-to-limit f)))))

(defn launch-files
  "The @FILE words' share of a first prompt => [TEXT IMAGES]: TEXT their
  <file name=\"PATH\"> blocks in order, PATH absolute, IMAGES the image
  files among them as [MEDIA-TYPE BASE64], each named in its block by the
  composer's own [Image #N] marker.  WORDS, the prompt the line said, is
  measured with them."
  [files &opt words]
  (def blocks @[])
  (def images @[])
  (def parts @[])
  (each file files
    (def name (file-path file))
    (def octets (file-octets file name))
    (def media-type (when (bytes? octets) (media/media-type octets)))
    (cond
      (and media-type (> (length octets) image-max-bytes))
      (usage "@" file " is a " (string/format "%.1f" (/ (length octets) 1048576)) " MB image; one rides at most "
             (math/floor (/ image-max-bytes 1048576)) " MB")
      media-type
      (do (array/push images [media-type (util/base64-encode octets)])
        (array/push blocks (string "<file name=\"" name "\">[Image #" (length images) "]</file>")))
      (= octets :too-large)
      (usage "@" file " is too large: a turn takes " (grouped max-input-characters) " characters of text, an image "
             (math/floor (/ image-max-bytes 1048576)) " MB")
      (empty? octets) nil
      (let [text (trim-newlines (or (text-of octets)
                                    (usage "@" file " is neither UTF-8 text nor an image (png, jpeg, gif, webp)")))]
        (array/push parts [(string "@" file) (characters text)])
        (array/push blocks (string "<file name=\"" name "\">\n" text "\n</file>")))))
  (def text (unless (empty? blocks) (string/join blocks "\n")))
  (too-long (prompt-text text words) [;parts ;(if words [["the prompt" (characters words)]] [])])
  [text images])

(defn stdin-kind
  "What stdin is as far as a launch reads it: :pipe, :file, or nil -- a
  terminal, /dev/null, a socket a launcher holds open, nothing."
  []
  # Windows says which through the handle's type (GetFileType), as upstream
  # asks it there.
  (if util/windows?
    (try (sys/windows-stdin-kind) ([_] nil))
    (case (os/stat "/dev/stdin" :mode)
      :fifo :pipe
      :file :file)))

(defn- stdin-octets
  "Every byte stdin carries, read to its end -- :too-large past the read
  limit -- or nil when it is neither a pipe nor a file.  A pipe that has
  nothing after a second says so on stderr."
  []
  (def kind (stdin-kind))
  (cond
    # Windows: stdin itself, read to its end (binary, as ncsys sets it).
    (and kind util/windows?) (read-to-limit stdin)
    (= kind :file) (with [f (file/open "/dev/stdin" :rb)] (read-to-limit f))
    (= kind :pipe)
    (let [s (os/open "/dev/stdin" :r)
          buf @""
          said (ev/go (fn [] (ev/sleep 1)
                        (when (empty? buf)
                          (eprint "nodecode: reading the first prompt from stdin until the pipe closes (Ctrl-C stops)")
                          (eflush))))]
      (defer (do (ev/cancel said "read") (:close s))
        (while (and (<= (length buf) (read-limit)) (ev/read s 65536 buf)))
        (if (> (length buf) (read-limit)) :too-large buf)))))

(defn piped
  "REST, a launch's first prompt, with the text piped into stdin leading it
  -- `git diff | nodecode -- review this', `nodecode < notes.md' -- ahead of
  the @FILE blocks and the words.  REST itself when nothing was piped, or
  only blanks."
  [rest]
  (def octets (stdin-octets))
  (def text (cond
              (nil? octets) nil
              (= octets :too-large)
              (usage "stdin holds more than a turn takes (" (grouped max-input-characters) " characters)")
              (or (text-of octets) (usage "stdin is not UTF-8 text; @FILE attaches an image"))))
  (def text (when text (trim-newlines text)))
  (if (util/blank? text)
    rest
    (let [whole (prompt-text text rest)]
      (too-long whole [["stdin" (characters text)]
                       ;(if rest [["the line's files and prompt" (characters rest)]] [])])
      whole)))

# ------------------------------------------------------------- the target

(defn- model-ids [name]
  (def spec (get (provider/providers) name))
  (seq [m :in (or (get spec "models") [])] (if (dictionary? m) (get m "id") m)))

(defn- model-listed? [name model]
  (truthy? (and name (index-of model (model-ids name)))))

(defn ridden-provider?
  "Whether NAME is a provider this home rides: one its config names, or one
  this build knows with a credential at hand."
  [name]
  (truthy? (or (get (or (config/get-in ["providers"]) {}) name)
               (let [t (provider/target {"provider" name "model" "x"})]
                 (and (t "spec") (get-in t ["spec" "api_key"]))))))

(defn target-from-spec
  "The launch's TARGET -- a table with \"provider\", \"model\" and \"effort\",
  each optional -- with its model read as a spec `[PROVIDER/]MODEL[:EFFORT]'
  for each member not given on its own: `openai-codex/gpt-6.1-sol:high' is
  provider openai-codex, model gpt-6.1-sol, effort high.  A prefix splits
  off only when it names a provider this home rides and the default's lane
  lists no model of that whole id; a suffix only when it names a rung and
  what is left is no model the provider lists.  So an id that holds a slash
  or a colon of its own stays whole."
  [target]
  (def lane ((provider/target) "provider"))
  (var p (target "provider"))
  (var m (target "model"))
  (var e (target "effort"))
  (when (and (string? m) (nil? p))
    (when-let [slash (string/find "/" m)]
      (when (and (pos? slash) (< (inc slash) (length m))
                 (not (model-listed? lane m))
                 (ridden-provider? (string/slice m 0 slash)))
        (set p (string/slice m 0 slash))
        (set m (string/slice m (inc slash))))))
  (when (and (string? m) (nil? e))
    (when-let [colon (last (string/find-all ":" m))]
      (when (and (pos? colon) (index-of (string/slice m (inc colon)) provider/efforts)
                 (not (model-listed? (or p lane) m)))
        (set e (string/slice m (inc colon)))
        (set m (string/slice m 0 colon)))))
  (tabseq [[k v] :in [["provider" p] ["model" m] ["effort" e]] :when v] k v))

(defn unnamed-model-refusal
  "Why TARGET, naming a provider and no model, runs nowhere -- the model it
  would take is another provider's, or none is chosen -- or nil when the
  default rides that provider (its model is the one)."
  [target]
  (def p (target "provider"))
  (when (and p (nil? (target "model")))
    (def d (provider/target))
    (unless (and (= p (d "provider")) (d "model"))
      (def ids (sort (filter string? (model-ids p))))
      (def shown (take 12 ids))
      (string "provider " p " was named without a model"
              (if (and (d "model") (not= p (d "provider")))
                (string ", and the default model " (d "provider") "/" (d "model") " is another provider's")
                ", and no model is chosen yet")
              ": name one of " p "'s models as well"
              (if (empty? shown) "" (string ", such as " (string/join shown ", ")))
              (if (> (length ids) 12) (string " and " (- (length ids) 12) " more") "")))))

(defn open-session
  "The fresh session a shell opens on for TARGET, the launch's --provider,
  --model and --effort: minted on the organism on PORT in this folder,
  pinned to the target as read (target-from-spec).  One the organism
  refuses -- or a provider named with no model of its own -- opens the
  session unpinned, the refusal said back.  => [SESSION-ID REFUSAL]."
  [port target]
  (def t (target-from-spec target))
  (if-let [why (unnamed-model-refusal t)]
    [((client/mint-session port (os/cwd) nil) 0) why]
    (client/mint-session port (os/cwd) t)))
