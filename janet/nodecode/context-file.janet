# context-file.janet -- the context.txt file: (context) writes the
# session's working copy and the next model request takes the edit it holds
# (sync-workspace).  A slot (slot.janet) of context.janet's: only a session
# that opens or edits its file unpacks it.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./store)
(import ./paths)
(import ./organism)
(import ./checkpoint)
(import ./context)

# # Port of working-context.lisp's file: (context) writes the session's
# context.txt, a block per message of the retained history under a
# [[m:NONCE ID KIND NAME]] header, ID the log position it stands for, and
# beside it the record of what each block was (context.export.json).  The
# next model-request boundary (sync-workspace, called by the turn loop)
# compares the file with the record block by block and one context.edited
# fact says what that history now reads: messages kept as they are, kept
# with their text, calls or arguments changed, the model's own notes, and
# removed messages whose header was written back.  The receipt is written
# beside the file (context.receipt.txt; a refusal also keeps the refused
# file as context.rejected.txt) and reaches the model in the turn.

(defn- short-digest [text] (string/slice (util/sha256-hex text) 0 16))

(defn- body-digest
  "BODY's digest as blocks compare: blank space at its end does not count."
  [body]
  (short-digest (string/trimr body)))

(defn context-file
  "SID's working copy: store- and session-local, no project file claimed."
  [sid]
  (paths/home "context" (short-digest (get (organism/store) :path ""))
              (short-digest sid) "context.txt"))

(defn- sibling [path name] (util/path-join (util/dirname path) name))
(defn- record-file [sid] (sibling (context-file sid) "context.export.json"))

(defn- without-seq-line
  "TEXT without the [seq N] line a result ends with: its header names it."
  [text]
  (def m (peg/match ~(* (<- (to (* "\n[seq " :d+ "]" -1))) "\n[seq " :d+ "]" -1) text))
  (if m (m 0) text))

(defn- one-line [s] (string/join (filter |(not (empty? $)) (string/split "\n" (string s))) " "))

(defn- tool-text [f] (string/join (seq [b :in (f 1) :when (b "text")] (b "text")) ""))

(def- file-guide
  "the first line's guide to an edit"
  " · keep a block's [[m:%s …]] line to keep that message as it is; delete the block to drop it; edit its text to change it; text under a [[note]] line, or added after a block, is your note; write a removed block's header back to restore it")

(defn render-context
  "[TEXT RECORD]: SID's retained history as context.txt reads it, a block a
  message, and the record of what each block was. The running round's
  open calls stay out, and the running turn's own ask is protected: an edit
  keeps them where they stand."
  [st sid]
  (def [raw _] (context/fragments st sid))
  (def previous (context/edit-fact st sid))
  (def frags (if previous (context/apply-edit raw previous) raw))
  (def covered (array/slice frags 0 (context/open-round-start frags)))
  (def turn (context/running-turn st sid))
  (def nonce (string/slice (util/sha256-hex (string sid " " (util/monotonic) " " (math/random))) 0 6))
  (def items @[])
  (def protected @[])
  (def blocks @{})
  (def calls @{})
  (def out @"")
  (var notes 0)
  (var source 0)
  (var start nil)
  (defn emit [id kind name text & fields]
    (buffer/push out "[[m:" nonce " " id " " kind (if name (string " " name) "") "]]\n" text "\n")
    (put blocks id (table "kind" kind "digest" (body-digest text) "length" (length text)
                          "item" (dec (length items)) ;fields)))
  (each f covered
    (def [role bs id t] f)
    (when-let [n (context/id-position id)]
      (set source (max source n))
      (set start (if start (min start n) n)))
    (cond
      (= :note (get f 4))
      (let [text (string/slice (tool-text f) (inc (length context/note-label)))]
        (array/push items @{"note" text})
        (emit (string "n" (++ notes)) "note" nil text))
      (nil? id) nil
      (do
        (array/push items (context/item-of f))
        (case role
          "user" (if (= t turn) (array/push protected id) (emit id "user" nil (context/text-of-blocks bs)))
          "assistant"
          (let [ids (context/call-ids bs) text (context/text-of-blocks bs)]
            (each b bs
              (when (= "tool_call" (b "type"))
                (put calls (b "id") [id (b "name") (one-line (json/encode (or (b "input") {})))])))
            (if (empty? text)
              (put blocks id @{"kind" "assistant" "item" (dec (length items)) "calls" ids "text" false})
              (emit id "assistant" nil text "calls" ids "text" true)))
          "tool"
          (let [call ((first bs) "id")]
            (when-let [[carrier name args] (calls call)]
              (def result (without-seq-line (tool-text f)))
              (emit id "tool" name (string "→ " args "\n" result)
                    "carrier" carrier "call" call "args" args "result" (body-digest result))))))))
  (def text (string "[[context " nonce "]]" (string/format file-guide nonce) "\n" out))
  [text @{"nonce" nonce "start" (or start 0) "source" source
          "revision" (if previous (string (previous "seq")) "")
          "head" (checkpoint/head-stamp st sid)
          "file" (short-digest text) "chars" (length text)
          "items" items "protected" protected "blocks" blocks}])

(defn export-context-file
  "Write SID's context.txt and the record of what it says, unless the file
  holds an edit the next model request has not taken yet. Returns its path."
  [st sid]
  (def path (context-file sid))
  (def record (try (json/decode (slurp (record-file sid))) ([_] nil)))
  (unless (and record (util/file? path)
               (not= (short-digest (slurp path)) (record "file")))
    (def [text record] (render-context st sid))
    (util/mkdirp (util/dirname path))
    (util/write-atomic (record-file sid) (json/encode record))
    (util/write-atomic path text)
    (os/chmod path 8r600)
    (os/chmod (record-file sid) 8r600))
  path)

(defn context-blocks
  "TEXT, an edited context.txt, after its first line as blocks [ID KIND NAME
  BODY]: one per header line [[m:NONCE ID KIND NAME]] with the lines under it,
  and [nil \"note\" nil BODY] for a [[note]] line's and for text above the
  first header."
  [text nonce]
  (def marker (string "[[m:" nonce " "))
  (def blocks @[])
  (var head [nil "note" nil])
  (def lines @[])
  (defn close [] (array/push blocks [;head (string/join lines "\n")]) (array/clear lines))
  (each line (slice (string/split "\n" text) 1)
    (def line (string/trimr line "\r"))
    (cond
      (and (string/has-prefix? marker line) (string/has-suffix? "]]" line))
      (do (close)
        (def parts (string/split " " (string/slice line (length marker) -3)))
        (set head [(get parts 0) (get parts 1) (get parts 2)]))
      (= "[[note]]" (string/trim line)) (do (close) (set head [nil "note" nil]))
      (array/push lines line)))
  (close)
  (filter |(not (and (nil? ($ 0)) (util/blank? ($ 3)))) blocks))

(defn- merge-by-order
  "ELEMENTS, in their order, with ENTRIES -- [ORDER ELEMENT] pairs, ORDER
  ascending -- among them: each entry before the first element of a greater
  order and the notes that lead up to it, the rest at the end. ORDER-OF
  answers an element's order, nil for a note."
  [elements order-of entries]
  (def out @[])
  (def pending (array ;entries))
  (defn flush [bound]
    (while (and (not (empty? pending)) (or (nil? bound) (< ((first pending) 0) bound)))
      (array/push out ((first pending) 1))
      (array/remove pending 0)))
  (eachp [i e] elements
    (flush (or (order-of e) (some order-of (array/slice elements (inc i)))))
    (array/push out e))
  (flush nil)
  out)

(defn- edited-items
  "[ITEMS FIRST-CHANGE COUNTS]: BLOCKS, the edited file, against RECORD, the
  export it was edited from, as the items of a context.edited fact over RAW,
  the history's fragments; FIRST-CHANGE nil when nothing changed."
  [record blocks raw]
  (def exported (record "blocks"))
  (def current (record "items"))
  (def start (record "start"))
  (def source (record "source"))
  (def raw-by-id @{})
  (eachp [order f] raw
    (when-let [n (context/id-position (f 2))]
      (when (<= start n source) (put raw-by-id (f 2) [order f]))))
  (defn order [id] (get-in raw-by-id [id 0]))
  (defn raw-of [id] (get-in raw-by-id [id 1]))
  (defn current-item [entry] (table/clone (current (entry "item"))))
  (defn same? [digest body] (= digest (body-digest body)))
  (def out @[])          # [:note TEXT] [:item ITEM ORDER BODY CARRIER] [:carrier ID]
  (def carriers @{})     # id -> @[ITEM KEPT-CALLS TEXT-SEEN]
  (def seen @{})
  (def restores @[])
  (var kept 0) (var edited 0) (var notes 0)
  (defn note [text]
    (unless (util/blank? text)
      (++ notes)
      (array/push out [:note (string/trim text "\r\n")])))
  (defn carrier [id]
    (or (carriers id)
        (let [c @[(if-let [entry (exported id)] (current-item entry) @{"id" id}) @[] false]]
          (array/push out [:carrier id])
          (put carriers id c)
          c)))
  (defn without-edit-line [text id]
    (def line (string "\n" (string/format context/edited-result-line id)))
    (if (string/has-suffix? line text) (string/slice text 0 (- (length text) (length line))) text))
  (defn exported-block [id kind body]
    (def entry (exported id))
    (def len (entry "length"))
    (def added (and (> (length body) len)
                    (same? (entry "digest") (string/slice body 0 len))
                    (string/slice body len)))
    (def body (if added (string/slice body 0 len) body))
    (def same (same? (entry "digest") body))
    (if same (++ kept) (++ edited))
    (cond
      (and (not same) (index-of kind ["note" "user"])) (note body)
      (= kind "note") (array/push out [:note ((current-item entry) "note")])
      (= kind "user") (array/push out [:item (current-item entry) (order id) body nil])
      (= kind "assistant")
      (let [c (carrier id)]
        (put c 2 true)
        (unless same (put (c 0) "text" body)))
      (let [c (carrier (entry "carrier"))
            call (entry "call")
            arrow (string/has-prefix? "→ " body)
            nl (string/find "\n" body)
            args (if arrow (string/slice body (length "→ ") (or nl (length body))) (entry "args"))
            result (cond (not arrow) body nl (string/slice body (inc nl)) "")]
        (array/push (c 1) call)
        (unless (= args (entry "args"))
          (unless ((c 0) "args") (put (c 0) "args" @{}))
          (put ((c 0) "args") call args))
        (array/push out [:item (if (same? (entry "result") result)
                                 (current-item entry)
                                 @{"id" id "text" (without-edit-line result id)})
                         (order id) result (entry "carrier")])))
    (when added (note added)))
  (defn issuer [id]
    (def call ((first ((raw-of id) 1)) "id"))
    (some (fn [[other [_ f]]] (when (index-of call (context/call-ids (f 1))) other)) (pairs raw-by-id)))
  (defn finished [id item]
    (def f (raw-of id))
    (def text (context/text-of-blocks (f 1)))
    (when (= (item "text") text) (put item "text" nil))
    (when (deep= (tuple ;(or (item "calls") [])) (tuple ;(context/call-ids (f 1)))) (put item "calls" nil))
    (when (and (item "args") (empty? (item "args"))) (put item "args" nil))
    (unless (and (util/blank? (if (nil? (item "text")) text (item "text")))
                 (empty? (if (nil? (item "calls")) (context/call-ids (f 1)) (item "calls"))))
      item))
  (each [id kind _ body] blocks
    (def entry (and id (exported id)))
    (cond
      (and entry (not (seen id)) (= kind (entry "kind"))
           (or (not= kind "assistant") (entry "text")))
      (do (put seen id true) (exported-block id kind body))
      (and id (raw-of id) (not entry) (not (seen id)))
      # a removed message's header written back: it returns where it stood
      (do (put seen id true) (array/push restores id) (note body))
      (note body)))
  # carriers: the text a block removed, the calls whose blocks stayed
  (def placed @[])
  (def dropped @[])
  (def resolved @[])
  (each entry out
    (if (= :carrier (entry 0))
      (let [id (entry 1)
            state (carriers id)
            item (state 0)
            ex (exported id)
            shown (or (ex "calls") [])
            stayed (filter |(index-of $ (state 1)) shown)]
        (when (and (ex "text") (not (state 2))) (put item "text" ""))
        (unless (deep= (tuple ;stayed) (tuple ;shown)) (put item "calls" stayed))
        (if (and (raw-of id) (finished id item))
          (array/push resolved [:item item (order id) (item "text") nil])
          (array/push dropped id)))
      (array/push resolved entry)))
  (def present @{})
  (each e resolved (when (= :item (e 0)) (put present ((e 1) "id") true)))
  (defn place [id item]
    (unless (or (present id) (nil? (order id)))
      (put present id true)
      (array/push placed [(order id) [(order id) item]])))
  (each id restores
    (def f (raw-of id))
    (case (f 0)
      "tool"
      (when-let [iss (issuer id)]
        (def call ((first (f 1)) "id"))
        (def state (carriers iss))
        (if (and state (not (index-of iss dropped)))
          (when-let [cs ((state 0) "calls")]
            (put (state 0) "calls" (filter |(or (= $ call) (index-of $ cs)) (context/call-ids ((raw-of iss) 1)))))
          (when-let [item (finished iss @{"id" iss "text" "" "calls" @[call]})]
            (place iss item)))
        (place id @{"id" id}))
      "user" (place id @{"id" id})
      "assistant" (place id @{"id" id})))
  (each id (or (record "protected") [])
    (when (raw-of id) (place id @{"id" id})))
  # Kept messages stay in log order: one moved behind a later one is read
  # as a note in the place it was moved to.
  (def elements @[])
  (var last-order -1)
  (each [kind item ord body carrier] resolved
    (cond
      (= kind :note) (array/push elements [nil @{"note" item}])
      (or (nil? ord) (index-of carrier dropped) (<= ord last-order))
      (do (when (and body (not (util/blank? body)))
            (++ notes)
            (array/push elements [nil @{"note" body}]))
        (when (and ord (carriers (item "id"))) (array/push dropped (item "id"))))
      (do (set last-order ord) (array/push elements [ord item]))))
  (def items (map |($ 1) (merge-by-order elements |($ 0) (sort-by |($ 0) placed))))
  (defn canonical [x] (json/decode (json/encode x)))
  (def first-change
    (or (find-index identity (map |(not (deep= (canonical $0) (canonical $1))) items current))
        (when (not= (length items) (length current)) (min (length items) (length current)))))
  [items first-change
   @{"kept" kept "edited" edited "notes" notes "restored" (length restores)
     "removed" (count (fn [[id entry]] (and (not (seen id))
                                            (or (not= "assistant" (entry "kind")) (entry "text"))))
                      (pairs exported))}])

(defn token-count
  "Compact token count: plain below 1000, tenth-precision k to a million,
  tenth-precision M past it, a trailing .0 dropped (upstream's format-token-count)."
  [value]
  (defn tenths [unit suffix]
    (def t (math/floor (/ (+ (* value 10) (math/floor (/ unit 2))) unit)))
    (string (math/floor (/ t 10)) (if (pos? (% t 10)) (string "." (% t 10)) "") suffix))
  (cond (< value 1000) (string value)
        (< value 999950) (tenths 1000 "k")
        (tenths 1000000 "M")))

(defn- edit-receipt
  "What the model reads of an accepted edit."
  [counts first-change total before after]
  (string "context edit accepted: " (counts "kept") " kept · " (counts "edited") " edited · "
          (counts "removed") " removed · " (counts "notes") " note" (if (= 1 (counts "notes")) "" "s")
          (if (pos? (counts "restored")) (string " · " (counts "restored") " restored") "")
          "; editable text ~" (token-count (math/ceil (/ before 4))) " → ~" (token-count (math/ceil (/ after 4)))
          " tokens; "
          (if (zero? first-change)
            "it changes from the first message, so the history after the system prompt is sent uncached once"
            (string "the first " first-change " of " total " messages are unchanged, so the cached prefix holds through them"))))

(defn- accept-context-edit
  "TEXT, context.txt as the model left it, against RECORD, the export it came
  from, as one context.edited fact of turn TID. Returns the receipt."
  [st sid tid record text]
  (def revision (context/edit-fact st sid))
  (def nonce (record "nonce"))
  (unless (string/has-prefix? (string "[[context " nonce "]]") text)
    (error (string "context: the first line, [[context " nonce "]] …, names the export this file came from; keep it")))
  (unless (= (record "revision") (if revision (string (revision "seq")) ""))
    (error "context: another edit was taken after this file was written; (context) writes the current one"))
  (unless (= (record "head") (checkpoint/head-stamp st sid))
    (error "context: the session moved to another branch after this file was written"))
  (def [raw _] (context/fragments st sid))
  (def [items first-change counts] (edited-items record (context-blocks text nonce) raw))
  (if (nil? first-change)
    "context edit changed nothing; context.txt is written afresh"
    (do
      (store/append st sid "context.edited"
                    (merge @{"start" (record "start") "source" (record "source")
                             "previous" (if revision (revision "seq") 0)
                             "items" items "first-change" first-change
                             "chars-before" (record "chars") "chars-after" (length text)}
                           counts)
                    :turn-id tid)
      (edit-receipt counts first-change (length items) (record "chars") (length text)))))

(defn sync-workspace
  "At a model-request boundary of turn TID: take the edit SID's context.txt
  holds, or refuse it with the reason, and write the file afresh either way.
  Returns the receipt the model reads, or nil when the file holds no edit."
  [st sid tid]
  (def path (context-file sid))
  (when (and (util/file? path) (util/file? (record-file sid)))
    (def text (string (slurp path)))
    (var rejected nil)
    (def receipt
      (try
        (let [record (json/decode (slurp (record-file sid)))]
          (unless (= (short-digest text) (record "file"))
            (accept-context-edit st sid tid record text)))
        ([e] (set rejected text) (string "context edit rejected: " (if (string? e) (string/replace "context: " "" e) e)))))
    (when receipt
      (when rejected (util/write-atomic (sibling path "context.rejected.txt") rejected))
      (util/write-atomic (sibling path "context.receipt.txt") receipt)
      (unless (= text (string (slurp path)))
        (error "context: concurrent file write; working copy left intact"))
      (os/rm path)
      (export-context-file st sid)
      receipt)))

