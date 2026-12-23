# channel-kit/host.janet -- the channel host: one started adapter's rooms,
# lanes, gate, delivery pool, cards, answers and commands.
#
# SPDX-License-Identifier: MIT
#
# Ported from rooms/nodecode-channel-kit (host.lisp, delivery.lisp). An
# adapter normalizes every inbound message into a candidate and hands it to
# handle-candidate; the host admits it (admission.janet), answers it in a
# lane forked from its room, watches the lane's turn through the store's
# facts and the live deltas, keeps the room's status card, posts the answer
# as a reply, writes the exchange back into the room and gives the
# concurrency slot to the next ask on the line. Everything that talks to
# the platform runs on the host's delivery workers, one lane always on the
# same worker so its card, its answer and its reactions keep their order.

(def reaction-seen "👀")
(def reaction-done "✅")
(def reaction-failed "❌")
(def typing-refresh-ms-default 8000)
(def typing-cap-ms "How long a surface's turn may show nothing before its typing beat stops." 300000)
(def typing-call-cap-ms 3600000)
(def tick-seconds "The delivery pool's beat." 0.25)
(def reap-every-ms 30000)
(def silence-spellings ["SILENT" "[SILENT]" "NO_REPLY" "NO REPLY"])
(def ask-attachments-taken 4)
(def ask-image-timeout-seconds 20)
(def document-max-bytes (* 100 1024))
(def file-max-bytes (* 32 1024 1024))
(def image-max-bytes (* 5 1024 1024))
(def private-commands ["stop" "channels" "models" "think" "effort" "threads"])

(var attachment-directory
  "Where an attached file the prompt cannot hold is saved; tests set a scratch folder."
  nil)

(def lane-sections
  "Lane session id -> the harness text its contract, soul and where make:
  what the compose-system hook appends for that session."
  @{})

# ------------------------------------------------------------ platforms

(defn make-platform
  "What one platform contributes to the host. Planners return a plan, a
  list of plans, or nil:
    :plan-message (fn [target chunk &named reply-to ping mentions controls card files])
      -- CONTROLS (controls.janet) ride the last chunk, CARD the card data a
      platform may draw richer than its text, FILES the first chunk's
      attachments ({:name :content :type}).
    :plan-edit (fn [target message-id text &named controls card media])
      -- a CARD restates the whole message, MEDIA what it holds of the
      card's pictures already (:media-of), kept rather than sent again.
    :media-of (fn [body]) -- what a posted or edited card's message holds of
      its pictures, in the platform's own words; nil where it draws none.
    :plan-delete (fn [target message-id])
    :plan-typing (fn [target])
    :plan-reaction (fn [target message-id emoji previous])
    :message-id-of (fn [body]) -> the posted message's id
    :address-of (fn [target message-id]) -> a key a reply finds its lane by
    :strip-mention (fn [text]) :where-text (fn [candidate])
    :edit-spent? (fn [result]) -- an edit the platform refused for now.
    :plan-respond (fn [candidate text &named private]) -- the candidate's own
      return path (Slack's response_url), or nil where it has none: with
      TEXT nil, the hold that opens it; PRIVATE, seen by the asker alone.
    :plan-thread (fn [target name &named message-id]) -- a thread opened off
      the ask's own message (Discord); :thread-id-of (fn [body]) its id;
      :thread-of-refusal (fn [result message-id]) the thread a refusal says
      the message already carries.
    :plan-commands (fn [entries]) -- the command menu, ENTRIES
      [{:name :description} ...], published; nil while it cannot be yet.
    :mention (fn [user-id]) -- how a post spells a mention that pings.
    :plan-control-ack (fn [press &named text alert]) -- the answer to a
      press, seen by the presser alone; TEXT nil only stops the spinner.
    :plan-control-followup (fn [press &named text]) -- a word to the presser
      after the press was answered, where the platform answers first.
    :plan-close-thread (fn [thread-id]) -- puts a thread away; nil where
      this bot cannot. :closed-note, :close-refusal (fn [thread-id]) its words.
    :plan-file (fn [target file &named caption reply-to]) -- one file posted.
    :choices -- whether an answer's choices are drawn as buttons.
    :tables -- {:rows :columns :characters} of a GitHub-style table the
      platform's messages draw themselves; nil: every table is drawn here.
    :voice -- whether its file plans take :voice {:seconds :waveform}.
    :plan-thread-opening (fn [thread-id message-id]) and :thread-opening-of
      (fn [body]) -- read back what a thread held before a message."
  [&named id name noun owner-label session-prefix contract-section text-limit
   typing-refresh-ms plan-message plan-edit plan-delete plan-typing plan-reaction
   message-id-of address-of strip-mention where-text api-primer seams-primer edit-spent?
   plan-respond plan-thread thread-id-of thread-of-refusal plan-commands mention
   plan-control-ack plan-control-followup plan-close-thread closed-note close-refusal
   plan-file choices plan-thread-opening thread-opening-of plan-ask plan-delete-thread tables voice media-of]
  @{:id id :name (or name id) :noun (or noun "room") :owner-label (or owner-label "user id")
    :session-prefix (or session-prefix id) :contract-section (or contract-section "channel-room")
    :text-limit (or text-limit 2000) :typing-refresh-ms (or typing-refresh-ms typing-refresh-ms-default)
    :plan-message plan-message :plan-edit plan-edit :plan-delete plan-delete :plan-typing plan-typing
    :plan-reaction plan-reaction :message-id-of (or message-id-of (fn [_] nil))
    :address-of (or address-of (fn [target message-id] message-id))
    :strip-mention strip-mention :where-text (or where-text (fn [_] "unknown"))
    :api-primer (or api-primer "") :seams-primer (or seams-primer "")
    :edit-spent? (or edit-spent? (fn [_] false))
    :plan-respond plan-respond :plan-thread plan-thread
    :thread-id-of (or thread-id-of (fn [_] nil)) :thread-of-refusal thread-of-refusal
    :plan-commands plan-commands :mention mention
    :plan-control-ack plan-control-ack :plan-control-followup plan-control-followup
    :plan-close-thread plan-close-thread :closed-note closed-note :close-refusal close-refusal
    :plan-file plan-file :choices (truthy? choices) :plan-ask plan-ask :plan-delete-thread plan-delete-thread
    :plan-thread-opening plan-thread-opening :thread-opening-of thread-opening-of
    :tables tables :voice (truthy? voice) :media-of (or media-of (fn [_] nil))})

(defn- as-plans [x] (cond (nil? x) @[] (and (indexed? x) (not (dictionary? x))) x [x]))

(defn soul-path
  "The SOUL.md path for one channel SECTION: its soul_file, else <home>/SOUL.md."
  [section]
  (if-let [p (config-string section "soul_file")] (util/expand-home p) (paths/home "SOUL.md")))

(defn read-soul [path]
  (def text (and path (util/file? path) (string/trim (slurp path))))
  (when (and text (not (empty? text))) text))

(defn soul-status [path]
  (string path " (" (if (read-soul path) "present" "absent") ")"))

# ------------------------------------------------------------ the host

(defn host-post
  "Chunked post of TEXT to TARGET: [DELIVERED MESSAGE-IDS ERROR]."
  [host target text &named reply-to ping mentions what controls files]
  (def platform (host :platform))
  # Every post passes peer-addressed-text here, the one door: a board line or
  # a notice that writes @NAME of a bot asks it as an answer does, and the
  # bots it spells join the ids the platform lets through -- a mention the
  # platform's allowed mentions leave out never wakes the bot it names.
  (def text (peer-addressed-text host target text))
  (def reach (let [named (or mentions [])]
               @[;named ;(filter |(not (index-of $ named)) (addressed-bot-ids host target text))]))
  # A mention that must ping is spelled ahead of the words before they are
  # cut, so the first chunk carries it and the platform lets it through.
  (def spelled (if (and mentions (platform :mention)) (filter truthy? (map (platform :mention) mentions)) @[]))
  (def chunks (split-text-chunks (string/join [;spelled text] " ") (host :text-limit)))
  (def mentions (unless (empty? reach) reach))
  # Files ride the first chunk, controls the last.
  (def plans (array/concat @[] ;(map |(as-plans ((platform :plan-message) target $ :reply-to reply-to :ping ping :mentions mentions
                                                  :controls (and (= ($ :index) ($ :total)) controls)
                                                  :files (and (= 1 ($ :index)) files)))
                                     chunks)))
  (def [delivered results err] (execute-delivery plans (host :executor)))
  (unless (or delivered (nil? what)) (tasks/log (host :id) " " what " failed: " err))
  [delivered
   (seq [r :in results :when (r :ok) :let [id ((platform :message-id-of) (r :body))] :when id] (string id))
   err])

(defn post-voice-reply
  "Worker: TEXT, an answer that stands in words on TARGET, said as a voice
  message there too, a reply to REPLY-TO. A voice that cannot speak costs
  one line that says why, never the answer."
  [host target text reply-to]
  (try
    (call-with-scratch-directory
      (fn [dir]
        (def [path seconds waveform] (voice-message text dir))
        (def plan-file (get-in host [:platform :plan-file]))
        (unless plan-file (errorf "%s carries no files" (get-in host [:platform :name])))
        (def r (execute-plan (host :executor)
                             (plan-file target @{:name "voice-message.ogg" :content (slurp path) :type "audio/ogg"}
                                        :reply-to reply-to :voice @{:seconds seconds :waveform waveform})))
        (unless (r :ok) (errorf "%s refused it: %s" (get-in host [:platform :name]) (r :error)))))
    ([e] (host-post host target (string "voice: no voice message (" e "). The answer above is the answer.")
                    :what "voice message notice"))))

(defn- run-plan [host what plan]
  (when plan
    (def r (execute-plan (host :executor) plan))
    (unless (r :ok) (tasks/log (host :id) " " what " failed: " (r :error)))
    r))

(defn- enqueue
  "Run THUNK on the delivery worker KEY maps to (a lane's session id keeps
  one worker), or the first."
  [host key thunk]
  (def workers (host :workers))
  (if (empty? workers)
    (thunk)
    (let [i (if key (mod (hash key) (length workers)) 0)]
      (ev/give (workers i) thunk))))

(defn find-lane [host sid] ((host :lanes) sid))

(defn lane-reference
  "MESSAGE-ID as the message a post from LANE may reference, or nil: a lane
  the kit opened a thread for answers from there, and its ask lives in the
  parent channel, a message the thread does not hold."
  [lane message-id]
  (if (lane :origin) nil message-id))

(defn lane-thread-origin
  "The origin a lane still owes its asker's first answer for: the thread
  the kit opened for its ask, until an answer landed there."
  [lane]
  (def origin (lane :origin))
  (and origin (not (origin :landed)) origin))

(defn message-target
  "The target a call about MESSAGE-ID needs: the lane's own, except for the
  ask a lane opened its thread for -- that message lives in the parent
  channel."
  [lane message-id]
  (def origin (lane :origin))
  (if (and origin (= message-id (origin :message-id)))
    @{:channel-id (origin :channel-id)}
    (lane :target)))

(defn lane-for-address [host address]
  (when address (when-let [sid ((host :addresses) address)] (find-lane host sid))))

(defn bind-addresses [host lane target message-ids]
  (each id (or message-ids [])
    (put (host :addresses) ((get-in host [:platform :address-of]) target id) (lane :session-id))))

(defn remove-lane [host sid]
  (put (host :lanes) sid nil)
  (put lane-sections sid nil)
  (eachp [k v] (table/clone (host :addresses)) (when (= v sid) (put (host :addresses) k nil))))

(defn lane-settled?
  "Whether LANE has no turn running, finishing or waiting for a slot."
  [lane]
  (not (or (lane :active-turn-id)
           (index-of (get-in lane [:digest :phase]) [:queued :running]))))

(set retire-room-lanes
  (fn [host room]
    # Handing a room over retires its lanes and its threads': a lane works
    # in its agent's folder, and a direct message's next line would
    # otherwise go on with the agent it left. A settled lane goes now; one
    # whose turn still runs, waits for a slot, or has answered and is not
    # finished yet goes when that is over (retire-left-lane), and until
    # then no new line goes on with it.
    (each [sid lane] (pairs (host :lanes))
      (when (or (= room (lane :room))
                (= room (room-parent-session-id host (or (lane :target) @{}))))
        (if (lane-settled? lane) (remove-lane host sid) (put lane :left true))))))

(defn- retire-left-lane
  "Remove LANE once it settled, when its room was handed over meanwhile."
  [host lane]
  (when (and (lane :left) (lane-settled? lane)) (remove-lane host (lane :session-id))))

(defn operator? [host user-id]
  (truthy? (and (string? user-id) (index-of user-id (host :owners)))))

(defn candidate-operator? [host candidate] (operator? host (source-field candidate "user_id")))

(defn candidate-said
  "CANDIDATE's text as the model reads it: our own mention stripped, trimmed."
  [host candidate]
  (def strip (get-in host [:platform :strip-mention]))
  (def raw (let [t (get candidate "text")] (if (string? t) t "")))
  (string/trim (if strip (strip raw) raw)))

(defn host-speaker-line
  "[TEXT ANCHORS]: the candidate's room line, with the message it replies to
  under it when REPLY-CONTEXT."
  [host candidate &named cap attachments reply-context ask]
  (def line (speaker-line candidate :cap cap :attachments attachments :ask ask
                          :operator (candidate-operator? host candidate)
                          :strip (get-in host [:platform :strip-mention])))
  (def reply (and reply-context (candidate-reply candidate)))
  (def context (and reply (reply-context-line reply :operator (operator? host (get reply "user_id")))))
  (def text (if (and line context) (string line "\n" context) line))
  (def answered (and line context (candidate-attachments reply)))
  [text (filter truthy? [(when (and line attachments (not (empty? attachments))) [(length line) attachments])
                         (when (and answered (not (empty? answered))) [(length text) answered])])])

(defn ambient-entry [host candidate &opt cap]
  (def recordings (filter recording-attachment? (candidate-attachments candidate)))
  (def [line] (host-speaker-line host candidate :cap (or cap room-ambient-line-cap) :attachments recordings))
  (if (and line (not (empty? recordings))) [line recordings] line))

(defn observe-candidate
  "Room chatter not addressed to us: held as context for the next ask."
  [host candidate]
  (note-ambient (host :book) (room-session-id (get-in host [:platform :session-prefix]) candidate)
                (ambient-entry host candidate))
  :observe)

# ------------------------------------------------------------ reactions

(defn schedule-reaction
  "Put EMOJI on MESSAGE-ID for LANE, replacing the one the lane left there,
  when the section turned reactions on."
  [host lane message-id emoji]
  (def plan-reaction (get-in host [:platform :plan-reaction]))
  (when (and (host :reactions) plan-reaction message-id)
    (def previous ((lane :reactions) message-id))
    (unless (= previous emoji)
      (put (lane :reactions) message-id emoji)
      (def target (message-target lane message-id))
      (enqueue host (lane :session-id)
               (fn [] (each p (as-plans (plan-reaction target message-id emoji previous))
                        (run-plan host "reaction" p)))))))

(defn settle-terminal-reactions [host lane outcome]
  (when outcome
    (eachp [message-id emoji] (table/clone (lane :reactions))
      (when (= emoji reaction-seen) (schedule-reaction host lane message-id outcome)))))

# ------------------------------------------------------------ cards

(defn- post-card [host lane card controls]
  (def target (lane :target))
  (def digest (lane :digest))
  (def plan (first (as-plans ((get-in host [:platform :plan-message]) target
                                 @{:text (card-text card) :index 1 :total 1}
                                 :reply-to (lane-reference lane (or (digest :ask-id) (lane :trigger-message-id))) :ping false
                                 :controls controls :card card :media (digest :posted-media)))))
  (run-plan host "card post" plan))

(defn card-media
  "What the card message R answered holds of its pictures (:media-of)."
  [host r]
  (or (and r (r :ok) ((get-in host [:platform :media-of]) (r :body))) @[]))

(defn- edit-card
  "Edit the card STATUS-ID in place, the pictures its message holds kept."
  [host lane status-id card what &opt controls]
  (def digest (lane :digest))
  (run-plan host what ((get-in host [:platform :plan-edit]) (lane :target) status-id (card-text card)
                        :controls (or controls :clear) :card card
                        :media (and digest (digest :posted-media)))))

(def card-details "A settled card's address -> [OWNER-ID DETAILS]: what a later Details press shows." @{})
(def card-details-order "The addresses card-details holds, oldest first." @[])
(def card-details-kept "Settled cards whose details a press can still show." 500)

(defn keep-card-details
  "Worker: DIGEST's turn settled its card -- keep what a later Details
  press on it shows."
  [host lane digest]
  (when-let [status-id (digest :status-id)]
    (def address ((get-in host [:platform :address-of]) (lane :target) status-id))
    (unless (card-details address) (array/push card-details-order address))
    (put card-details address [(lane :owner-id) (digest-details digest (util/now-ms))])
    (while (> (length card-details-order) card-details-kept)
      (put card-details (first card-details-order) nil)
      (array/remove card-details-order 0))))

(defn- deliver-card "One card of LANE's DIGEST, as its plan asks for now." [host lane digest]
  (def now (util/now-ms))
  (def controls (line-controls lane digest))
  (def [kind card] (digest-status-plan digest now :min-update-ms (host :status-update-ms) :controls controls))
  (unless (= kind :skip)
    (digest-status-attempted digest now :controls controls)
    (case kind
      :post (let [r (post-card host lane card controls)
                  id (and r (r :ok) ((get-in host [:platform :message-id-of]) (r :body)))]
              # The card is the lane's: a reply to it, or a reaction on it, finds the lane.
              (when id (bind-addresses host lane (lane :target) [(string id)]))
              (cond (and r (r :ok)) (digest-status-delivered digest card id (card-media host r))
                    (and r (< 0 (r :status) 500) (not= 429 (r :status))) (digest-status-refused digest card)))
      :edit (let [r (edit-card host lane (digest :status-id) card "card edit" controls)]
              (cond (and r (r :ok)) (digest-status-delivered digest card nil (card-media host r))
                    (and r ((get-in host [:platform :edit-spent?]) r)) (digest-status-edit-spent digest now))))))

(defn flush-card
  "Worker, or a stopping host: deliver the card the digest's plan asks for
  now, if any, once the one on its way has landed: a card still being posted
  has no address to edit yet, and would be posted twice."
  [host lane]
  (def digest (lane :digest))
  (when digest
    (while (digest :delivering) (ev/sleep 0.02))
    (put digest :delivering true)
    (defer (put digest :delivering nil) (deliver-card host lane digest))))

(defn lane-empty-thread
  "The origin of a thread the kit opened for LANE's ask that nothing but
  chrome ever went into, or nil: a thread carrying a landed answer, or a
  line somebody typed (note-thread-spoken), is not empty; neither is one the
  lane took rather than opened (:taken), its opener's, nor a lane the kit
  never opened a thread for."
  [lane]
  (def origin (lane :origin))
  (and origin (not (origin :landed)) (not (origin :spoken)) (not (origin :taken)) (origin :thread-id) origin))

(defn retire-thread
  "Worker: remove the thread the kit opened for an ask whose turn answered
  in silence, and take the lane with it. A silent answer posts nothing, so
  the thread it opened to work in would stand empty in the room, named
  after a question nobody was told the fate of. The working line lives
  inside the thread, so a removed thread takes its chrome with it; a
  refused removal leaves both where they are. True when the thread is gone."
  [host lane]
  (def origin (lane-empty-thread lane))
  (def planner (get-in host [:platform :plan-delete-thread]))
  (def plan (and origin planner (planner (origin :thread-id))))
  (def r (and plan (run-plan host "thread delete" plan)))
  (when (and r (r :ok))
    # The room the lane lived in is gone: a later reply to the ask opens a
    # lane of its own rather than post into a deleted channel.
    (put (host :lanes) (lane :session-id) nil)
    true))

(defn retire-chrome
  "Delete the status card the answer replaced."
  [host lane digest]
  (when-let [status-id (digest :status-id)]
    (run-plan host "chrome delete" ((get-in host [:platform :plan-delete]) (lane :target) status-id))
    (put digest :status-id nil)))

(defn settle-card
  "The turn answered: its card, when it earned one, settles above the answer."
  [host lane digest]
  (def status-id (digest :status-id))
  (def card (digest-card digest (util/now-ms)))
  (when (and status-id card)
    (def r (edit-card host lane status-id card "card settle" (line-controls lane digest)))
    (when (and r (r :ok)) (digest-status-delivered digest card nil (card-media host r)))
    (keep-card-details host lane digest)))

(defn settle-unposted-answer
  "The room refused a turn's answer: the card settles failed and says so,
  or, for a turn that earned no card, one line says so."
  [host lane digest reply-to err]
  (def status-id (digest :status-id))
  (if status-id
    (let [card (merge (or (digest-card digest (util/now-ms)) @{})
                      @{:state :failed :headline "The answer could not be posted"
                        :note (room-line (util/first-line (or err "")) digest-note-cap)})]
      (edit-card host lane status-id card "answer refusal settle")
      (put digest :status-id nil))
    (host-post host (lane :target)
               (string "the answer could not be posted\n> " (room-line (util/first-line (or err "")) digest-note-cap))
               :reply-to reply-to :what (string "answer refusal notice for " (lane :session-id)))))

# ------------------------------------------------------------ answers

(defn silent-answer?
  "Whether TEXT is the channel's no-post sentinel."
  [text]
  (truthy? (and (string? text) (index-of (string/ascii-upper (string/trim text)) silence-spellings))))

(defn settle-folded-card
  "Worker: LANE's card, its answer folded under LEADER -- the peer's result
  that writes its task's answer (board-answer-text) -- settled to one line
  that says so where a silent answer's card is deleted: a fold is never
  silent."
  [host lane digest leader]
  (when-let [status-id (digest :status-id)]
    (edit-card host lane status-id @{:state :done :headline (folded-line leader)} "card fold")
    (put digest :status-id nil)))

(defn deliver-answer
  "Worker: post one turn's answer as a reply that pings its asker, bind every
  chunk as an address for the lane, then settle the card above it.
  [ANSWER POSTED]."
  [host lane digest]
  # In a team's thread the best verified result on the ask's task writes the
  # one answer: a bot a peer outscored there answers silently, FOLDED the
  # peer's result that did it (board-answer-text).
  (def [said folded]
    (board-answer-text host lane
                       (or (digest-final-text digest)
                           (let [t (turn/final-text (lane :session-id) (digest :turn-id))] (unless (util/blank? t) t)))
                       (or (digest :ask-id) (lane :trigger-message-id))))
  # An answer built on a line the thread holds -- a peer's -- goes up as a
  # reply to that line, and pings nobody: the peer reads it as the thread's
  # context.
  (def heard (lane :heard-line))
  (put lane :heard-line nil)
  # Its tables drawn as pictures that join the files its turn handed; the
  # choices it handed and, in a thread, Close thread ride it as buttons.
  (def text (if (silent-answer? said) said (answer-tables-into-files host lane digest said)))
  (def files (collect-answer-files host lane (digest :turn-id)))
  (def choices (take-answer-choices lane (digest :turn-id)))
  (def controls (answer-controls host lane choices))
  (def status-id (digest :status-id))
  # The answer that closes its thread's talk is the final answer: the
  # person's, under its heading, and a reply to no peer -- so it wakes no
  # one (talk-final?).
  (def final (talk-final? host lane text heard))
  (def reply-to (unless final (or heard (lane-reference lane (or (digest :ask-id) (lane :trigger-message-id))))))
  # The first answer in a thread the kit opened names its asker: there is no
  # reply to ping them by.
  (def origin (lane-thread-origin lane))
  (when (and text (nil? (digest :answer))) (put digest :answer text))
  (cond
    (and (silent-answer? text) folded)
    # The kit folded the answer under a peer's better result, not the bot:
    # its card stays as one line that says so, and no final answer is asked
    # for -- the leader's answer is the task's.
    (do (put digest :answer nil) (settle-folded-card host lane digest folded) [nil false])
    (silent-answer? text)
    # The thread goes first: an empty one the kit opened for this ask is
    # removed whole, and the working line inside it goes with it.
    (do (put digest :answer nil)
      (unless (retire-thread host lane) (retire-chrome host lane digest))
      # Silence on a peer's wake would leave its talk without an end: the
      # bot writes the final answer instead (ask-for-final-answer).
      (ask-for-final-answer host lane (or heard (digest :ask-id)))
      [nil false])
    # A completion that spoke and left no words the room can show is a
    # failure, and one line says so (the thread stays: the notice is its
    # content now); one that never spoke keeps the absence.
    (nil? text)
    (do
      (if (find |(and (= (digest :turn-id) ($ "turn_id")) (= "turn.assistant_message_completed" ($ "type")))
                (try (store/session-events (organism/store) (lane :session-id)) ([_] @[])))
        (do (host-post host (lane :target) "the turn ended without an answer — nothing was posted."
                       :reply-to reply-to :ping false :what (string "no-answer notice for " (digest :turn-id)))
          (retire-chrome host lane digest))
        (unless (retire-thread host lane) (retire-chrome host lane digest)))
      [nil false])
    # Past the room's answer_words the answer posts cut down by its own
    # model, the whole one riding along as a file; the record keeps it whole.
    (let [[posted full] (shorten-answer host lane text final)
          files (if-let [part (and full (try (file-part full) ([_] nil)))] [;files part] files)
          [waits question] (answer-mark lane (digest :turn-id))
          # A final answer closes the talk here before it posts: a peer's
          # reply to it is only the thread's context.
          _ (when final (close-talk host (get-in lane [:target :thread-id]) true))
          [delivered ids err] (try (host-post host (lane :target) (talk-answer-text host lane posted final)
                                              :reply-to reply-to :ping (and (nil? origin) (nil? heard))
                                              :mentions (and (or origin final) (lane :owner-id) [(lane :owner-id)])
                                              :files (unless (empty? files) files) :controls controls)
                                ([e] [false @[] (string e)]))]
      (when (and delivered full) (drop-full-answer full))
      # An answer its turn marked waiting, or that carries choices, is
      # written down as waiting beside the messages it posted as.
      (when (and delivered choices (not waits))
        (mark-choices-waiting lane (digest :turn-id)))
      (when (and delivered (or waits choices))
        (note-answer-waiting host (or (get-in lane [:target :thread-id]) (get-in lane [:target :channel-id]))
                             ids question))
      (bind-addresses host lane (lane :target) ids)
      # An answer that landed in a thread takes part in it.
      (when (and delivered (get-in lane [:target :thread-id]))
        (note-took-part (lane :room) true))
      (when (and delivered origin) (put origin :landed true))
      (note-delivery (host :id) delivered err (lane :session-id))
      (if delivered (settle-card host lane digest) (settle-unposted-answer host lane digest reply-to err))
      # The words are the answer; the voice message under them is a copy.
      (when (and delivered (voice-reply-due? (lane-voice-replies host (lane :room) (lane :target)) (lane :voice)))
        (post-voice-reply host (lane :target) text reply-to))
      [text delivered])))

# ------------------------------------------------------------ the asks a stop leaves waiting
# Ported from rooms/nodecode-channel-kit (host.lisp: save-queued-asks,
# take-back-queued, take-back-ask, ask-handoff, handoff-ask). An ask
# waiting on the line when the host stops -- or dies -- waits again when it
# is back, on the line (card) it had, and runs as slots free; one that
# waited past queued-horizon is dropped, its line saying so, so a restart
# never resurrects yesterday's backlog.

(def queued-key "The state key a host keeps its waiting asks under (save-queued-asks)." "queued-asks")

(def queued-horizon
  "Seconds an ask may have waited, a downtime included, and still run when
  its host is back."
  1800)

(def held-detail
  "What a queued line says while its host is down: the ask waits on."
  "the bot stopped before this ran; it runs when the bot is back")

(def stale-detail
  "What a queued line says when the next start finds it past queued-horizon."
  "the bot was down too long for this to run: ask again")

(defn- keyword-json
  "A table of keyword keys as JSON members: nil for none."
  [t]
  (when (dictionary? t)
    (tabseq [[k v] :pairs t :when (not (function? v))] (string k) v)))

(defn- json-keyword
  "JSON members back as a table of keyword keys."
  [t]
  (when (dictionary? t) (tabseq [[k v] :pairs t] (keyword k) v)))

(defn- plain-attachment
  "An attachment entry as the store can keep it: the adapter's table, the
  fetch it carries left behind (a url to fetch at admission stays)."
  [a]
  (tabseq [[k v] :pairs a :when (not (function? v))] k v))

(defn ask-handoff
  "What the next start needs of the waiting ASK, whose line is the message
  STATUS-ID, as a JSON object (handoff-ask reads it back)."
  [ask status-id]
  (def out @{"room" (ask :room) "lane" (ask :lane) "target" (keyword-json (ask :target))
             "contract" (or (ask :contract) "") "prompt" (or (ask :prompt) "") "said" (or (ask :said) "")
             "attachments" (seq [[at files] :in (or (ask :attachments) [])]
                             @{"at" at "files" (map plain-attachment files)})})
  (each [key field] [["owner" :owner-id] ["message" :message-id] ["where" :where] ["agent" :agent]
                     ["soul" :soul] ["queued" :queued-since]]
    (when (ask field) (put out key (ask field))))
  (when (ask :continue) (put out "continue" true))
  (when (ask :voice) (put out "voice" (string (ask :voice))))
  (when (ask :origin) (put out "origin" (keyword-json (ask :origin))))
  (when status-id (put out "status" status-id))
  out)

(defn handoff-ask
  "The waiting ask ENTRY, an ask-handoff, describes, the time it first
  waited back beside it (:queued-since)."
  [entry]
  (defn text [key] (let [v (entry key)] (when (and (string? v) (not (empty? v))) v)))
  @{:room (text "room") :lane (text "lane") :owner-id (text "owner") :message-id (text "message")
    :target (or (json-keyword (entry "target")) @{}) :contract (or (text "contract") "")
    :prompt (or (text "prompt") "") :continue (= true (entry "continue"))
    :attachments (seq [anchor :in (or (entry "attachments") [])] [(anchor "at") (or (anchor "files") @[])])
    :where (text "where") :agent (text "agent") :soul (text "soul") :said (or (text "said") "")
    :voice (when-let [v (text "voice")] (keyword v))
    :origin (json-keyword (entry "origin"))
    :queued-since (let [q (entry "queued")] (when (number? q) q))})

(defn save-queued-asks
  "Write HOST's waiting asks down, oldest first, each with the line it
  shows: what the next start runs (take-back-queued). Called at every
  change of the queue and at the stop, so a crash keeps them waiting as a
  stop does."
  [host]
  (try
    (let [entries (seq [ask :in (get-in host [:book :pending])
                        :let [lane (find-lane host (ask :lane))
                              entry (ask-handoff ask (and lane (lane :digest) ((lane :digest) :status-id)))]]
                    (do (when (and lane (lane :left)) (put entry "left" true)) entry))]
      (store/state-put (organism/store) (handoff-session host) queued-key
                       (unless (empty? entries) (json/encode entries))))
    ([e] (tasks/log (host :id) ": the waiting asks were not written down: " e))))

(defn promote-next
  "Release OWNER-ID's slot and admit whoever the line lets through."
  [host owner-id]
  (def [next pending] (release-slot (host :book) owner-id))
  (each [i ask] (pairs pending)
    (when-let [lane (find-lane host (ask :lane))]
      (when-let [d (lane :digest)] (when (= :queued (d :phase)) (digest-note-queued d i)))))
  (when next ((host :admit) next))
  # The queue moved: what a stop or a crash would leave waiting.
  (when (or next (not (empty? pending))) (save-queued-asks host)))

(defn finish-turn
  "Worker: one turn's terminal delivery, then its reactions, the room
  write-back and the concurrency slot."
  [host lane digest]
  (var outcome nil)
  (defer (do (put lane :last-active-ms (util/now-ms))
           (put lane :active-turn-id nil)
           (digest-forget-activity digest)
           (promote-next host (lane :owner-id))
           (retire-left-lane host lane))
    (case (digest :phase)
      :completed
      (let [said (digest :answer)
            [answer posted] (deliver-answer host lane digest)]
        (when answer
          (set outcome (if posted reaction-done reaction-failed))
          (write-back (lane :room) (lane :prompt) (or said answer) :budget (host :room-tokens))))
      (do
        (flush-card host lane)
        (keep-card-details host lane digest)
        (when (= :failed (digest :phase)) (set outcome reaction-failed))
        (when-let [card (digest-card digest (util/now-ms))]
          (write-back (lane :room) (lane :prompt) (card-text card) :budget (host :room-tokens))))))
  (settle-terminal-reactions host lane outcome))

# ------------------------------------------------------------ the turn's facts

(defn- lane-digest-for
  "LANE's digest for TURN-ID: the open one adopts the turn, a different
  turn replaces it, a turn the lane saw end answers nil."
  [lane turn-id]
  (def d (lane :digest))
  (cond
    (and d (= turn-id (d :turn-id))) d
    (index-of turn-id (lane :ended-turn-ids)) nil
    (and d (nil? (d :turn-id))) (do (put d :turn-id turn-id) d)
    (let [fresh (make-turn-digest :started-at-ms (util/now-ms) :session-id (lane :session-id) :turn-id turn-id)]
      (put fresh :ask-id (lane :trigger-message-id))
      (put lane :digest fresh)
      fresh)))

(defn- note-turn-ended [lane turn-id]
  (def kept @[turn-id ;(filter |(not= $ turn-id) (lane :ended-turn-ids))])
  (put lane :ended-turn-ids (array/slice kept 0 (min (length kept) ended-turns-kept))))

(defn fold-fact
  "One store fact of a lane's session folded into its digest; a terminal
  fact hands the lane to its worker to finish."
  [host lane e]
  (def tid (e "turn_id"))
  (def p (or (e "payload") @{}))
  (def now (util/now-ms))
  (def kind (e "type"))
  (when tid
    (def terminal (case kind "turn.completed" :completed "turn.failed" :failed "turn.cancelled" :cancelled))
    (def d (lane-digest-for lane tid))
    (when d
      (case kind
        "turn.started" (do (put lane :active-turn-id tid) (digest-note-visible d now))
        "turn.assistant_message_completed"
        (let [blocks (or (p "blocks") [])
              text (string/join (seq [b :in blocks :when (= "text" (b "type"))] (b "text")) "")
              reasoning (string/join (seq [b :in blocks :when (index-of (b "type") ["thinking" "reasoning"])] (or (b "text") "")) "")
              called (truthy? (find |(= "tool_call" ($ "type")) blocks))]
          (digest-note-written d text called)
          (unless called (digest-note-round d text reasoning))
          (when (and called (not (empty? reasoning))) (digest-note-round d nil reasoning))
          (digest-note-round-over d)
          (digest-note-visible d now))
        "turn.tool_call_started"
        (do (digest-note-tool-call d) (digest-note-call-start d (p "call-id") (p "tool-name") (p "arguments") now))
        "turn.tool_result"
        (digest-note-call-result d (p "call-id") now :output (p "result") :failed (p "failed") :metadata (p "metadata"))
        "turn.usage"
        (digest-note-usage d @{:input (p "input-tokens") :output (p "output-tokens") :provider (p "provider")
                               :model (p "model") :finish-reason (p "finish-reason")})
        "turn.provider_fallback"
        (put d :fallback-text (string "fell back to " (or (p "model") (p "provider")) (if (p "reason") (string " (" (p "reason") ")") "")))
        nil)
      (when terminal
        (digest-note-terminal d terminal
                              (case terminal
                                :failed (let [err (p "error")] (if (string? err) err (string/format "%j" err)))
                                :cancelled (or (lane :stop-detail) "stopped")
                                nil)
                              now)
        (put lane :stop-detail nil)
        (note-turn-ended lane tid)
        (enqueue host (lane :session-id) (fn [] (finish-turn host lane d))))))
  (when (and (index-of kind ["session.context.evicted" "context.evicted"]) (lane :digest) (not= "room_budget" (p "reason")))
    (digest-note-evicted (lane :digest) (length (or (p "turns") [])) (p "reason"))))

(defn fold-live
  "One live delta of a lane's running turn: thinking, words, a call streaming."
  [host lane frame]
  (def d (lane :digest))
  (def delta (frame "delta"))
  (when (and d (= (frame "turn_id") (d :turn-id)) (dictionary? delta))
    (def now (util/now-ms))
    (case (delta "type")
      "reasoning" (do (digest-note-thinking d (delta "text")) (digest-note-streamed d (length (or (delta "text") "")) now))
      "text" (do (when (host :stream) (digest-note-writing d (delta "text")))
               (digest-note-streamed d (length (or (delta "text") "")) now))
      # A retry streams its answer from the start.
      "stream_reset" (digest-note-reset d)
      nil)
    (digest-note-visible d now)))

# ------------------------------------------------------------ asks

(defn- media-type-of
  "The image type OCTETS carry, sniffed from their first bytes, or nil."
  [octets]
  (def b (string octets))
  (cond (string/has-prefix? "\x89PNG\r\n\x1a\n" b) "image/png"
        (string/has-prefix? "\xff\xd8\xff" b) "image/jpeg"
        (or (string/has-prefix? "GIF87a" b) (string/has-prefix? "GIF89a" b)) "image/gif"
        (and (string/has-prefix? "RIFF" b) (= "WEBP" (string/slice b 8 (min 12 (length b))))) "image/webp"))

(defn- attachment-name [a]
  (def n (a "filename"))
  (when (and (string? n) (not (util/blank? n))) (room-line n)))

(defn- url-octets [url]
  (def r (http-request {:method "GET" :url url :timeout ask-image-timeout-seconds}))
  (unless (<= 200 (r :status) 299) (error (string "the file's fetch answered status " (r :status))))
  (r :body))

(defn- save-attachment [a octets]
  (def dir (or attachment-directory (util/path-join (paths/cache-dir) "channel-files")))
  (util/mkdirp dir)
  (def safe (string/join (map |(if (or (<= 48 $ 57) (<= 65 $ 90) (<= 97 $ 122) (index-of $ [46 95 45])) (string/from-bytes $) "_")
                              (or (attachment-name a) "file"))))
  (def path (util/path-join dir (string (or (a "id") (util/token 5)) "-" (string/slice safe 0 (min 80 (length safe))))))
  (spit path octets)
  path)

(defn- document-prompt-text [a text]
  (var longest 0)
  (var run 0)
  (each c text (if (= c 96) (do (++ run) (set longest (max longest run))) (set run 0)))
  (def fence (string/repeat "`" (max 3 (inc longest))))
  (string "[File" (if-let [n (attachment-name a)] (string " \"" n "\"") "") "]\n" fence "\n" (string/trimr text "\n") "\n" fence))

(defn read-attachment
  "[KIND DATA NOTE]: :image [media-type base64], :text text, :file [path
  bytes], or nil and why none."
  [a]
  (try
    (do
      (def size (a "size"))
      (when (and (int? size) (> size file-max-bytes))
        (error (string "the platform reports " size " bytes, over the " file-max-bytes "-byte ceiling a file may take")))
      (def octets (cond (a "url") (url-octets (a "url"))
                        (function? (a "fetch")) ((a "fetch"))
                        (error "the attachment carries nothing to fetch")))
      (if (not (or (string? octets) (buffer? octets)))
        [nil nil "the platform did not answer with the file's bytes"]
        (let [bytes (length octets)
              media (media-type-of octets)
              text (and (document-attachment? a) (<= bytes document-max-bytes)
                        (not (string/find "\0" octets)) (string octets))]
          (cond
            (and media (<= bytes image-max-bytes)) [:image [media (util/base64-encode octets)] nil]
            text [:text (if (string/has-prefix? "\xef\xbb\xbf" text) (string/slice text 3) text) nil]
            (> bytes file-max-bytes) [nil nil (string bytes " bytes, over the " file-max-bytes "-byte ceiling a file may take")]
            [:file [(save-attachment a octets) bytes] nil]))))
    ([e] [nil nil (string e)])))

(defn ask-prompt-and-images
  "[PROMPT IMAGES]: the ask's prompt with each file read in at its anchor --
  an [Image #N] marker, a text file fenced under its name, a note for
  anything else -- and the image blocks the turn carries."
  [ask]
  (def prompt (ask :prompt))
  (def images @[])
  (def out @"")
  (var cursor 0)
  (var recordings 0)
  (defn heard
    # A recording whose declared length is refused is noted before it is
    # fetched; past the ask's share, it is not transcribed at all.
    [a name]
    (def refusal (transcription-refusal (a "seconds")))
    (cond
      refusal (string "[the recording " (if name (string "\"" name "\" ") "") "could not be transcribed: " refusal "]")
      (>= recordings ask-recordings-taken)
      (string "[the recording " (if name (string "\"" name "\" ") "") "was not transcribed: "
              ask-recordings-taken " already were for this ask]")
      (let [octets (try (cond (a "url") (url-octets (a "url"))
                              (function? (a "fetch")) ((a "fetch"))
                              (error "the attachment carries nothing to fetch"))
                     ([e] e))]
        (if (or (string? octets) (buffer? octets))
          (recording-text name (string octets) (++ recordings) (a "seconds"))
          (string "[the recording " (if name (string "\"" name "\" ") "") "could not be transcribed: " octets "]")))))
  (defn texts [attachments]
    (def taken (min (length attachments) ask-attachments-taken))
    (def lines
      (seq [a :in (array/slice attachments 0 taken) :let [name (attachment-name a)]]
        (if (recording-attachment? a)
          (heard a name)
          (let [[kind data note] (read-attachment a)]
            (case kind
              :image (do (array/push images @{"type" "image" "source" @{"media_type" (data 0) "data" (data 1)}})
                       (string "[Image #" (length images) "]"))
              :text (document-prompt-text a data)
              :file (string "[File" (if name (string " \"" name "\"") "") " (" (if (a "media_type") (string (a "media_type") ", ") "")
                            (data 1) " bytes) saved at " (data 0) ": not read in; open it with your tools]")
              (string "[the attachment " (if name (string "\"" name "\" ") "") "could not be read: " note "]"))))))
    (when (> (length attachments) taken)
      (array/push lines (string "[" (- (length attachments) taken) " more attachments arrived and were not read]")))
    lines)
  (each [pos attachments] (ask :attachments)
    (buffer/push out (string/slice prompt cursor pos))
    (set cursor pos)
    (each t (texts attachments) (buffer/push out " " t)))
  (buffer/push out (string/slice prompt cursor))
  [(string out) images])

(def thread-opening-messages "The most messages a thread's read-back takes." 40)

(defn thread-opening
  "[OPENING READ] for the ask CANDIDATE typed inside a thread whose ROOM has
  no record yet: what the thread held before the ask, read from the
  platform (:plan-thread-opening), oldest first, each [MESSAGE-ID ENTRY] as
  the room's chatter is buffered -- the post the thread opened from, then
  the lines said there. READ is false where nothing was read: a room with a
  record, a platform that cannot read a thread back, or a read that failed."
  [host candidate room]
  # A thread the bot took part in reaches its lane by the room's fork. One
  # it never did has no record, and its fork holds only the channel: a
  # person opened it off a post the bot made outside any lane -- which the
  # room never hears, a bot's own line -- said what they wanted there, and
  # only then named the bot. The read is the thread as it stands, so it
  # also holds what a restart lost of what the room heard there. The post
  # the thread opened from -- its id is the thread's -- is capped as the
  # message a reply answers is: it is what the thread is about.
  (def thread (source-field candidate "thread_id"))
  (def message-id (source-field candidate "message_id"))
  (def platform (host :platform))
  (def plan (and thread message-id (not (session-exists? room)) (platform :plan-thread-opening)
                 ((platform :plan-thread-opening) thread message-id)))
  (def read (platform :thread-opening-of))
  (if (not (and plan read))
    [nil false]
    (let [r (execute-plan (host :executor) plan)]
      (if (r :ok)
        [(seq [said :in (read (r :body))
               :let [id (source-field said "message_id")
                     entry (ambient-entry host said (if (= id thread) reply-context-cap room-ambient-line-cap))]
               :when (and id entry (not= id message-id))]
           [id entry])
         true]
        (do (tasks/log (platform :id) ": could not read back thread " thread ": " (r :error))
          [nil false])))))

(defn thread-opening-due?
  "Whether CANDIDATE's ask, typed in a thread whose ROOM has no record, is
  one HOST's platform reads the thread back for."
  [host candidate room]
  (truthy? (and (source-field candidate "thread_id") (source-field candidate "message_id")
                (get-in host [:platform :plan-thread-opening]) (not (session-exists? room)))))

(defn build-ask
  "The ask CANDIDATE opens under LANE-ID. AMBIENT-ROOM names the parent
  channel of an ask in a thread, whose chatter rides in first; OPENING,
  thread-opening's read of a thread the room has no record of (READ true),
  stands in for the thread's own chatter, less the lines the parent's
  already carries."
  [host candidate lane-id continuing &named ambient-room opening read]
  (def platform (host :platform))
  (def room (room-session-id (platform :session-prefix) candidate))
  (def parent (if (and ambient-room (not= ambient-room room)) (drain-ambient (host :book) ambient-room) @[]))
  (def own (drain-ambient (host :book) room))
  (defn line-of [entry] (if (indexed? entry) (entry 0) entry))
  (def ambient
    [;parent
     ;(if read
        (seq [[id entry] :in opening
              :let [tag (string "[m" id " ")]
              :unless (find |(string/find tag (line-of $)) parent)]
          entry)
        own)])
  (def [ask-line line-anchors] (host-speaker-line host candidate :attachments (candidate-attachments candidate)
                                                  :reply-context true :ask true))
  (def [prompt anchors] (compose-prompt ambient (or ask-line "") line-anchors))
  # The agent the ask runs as: the one /agent handed its room to, else the
  # route that takes it, else the channel itself.
  (def [agent-name] (agent-for host room (channel-target candidate) (candidate-source candidate)))
  (def agent (agent-of host agent-name))
  (def soul (read-soul (or (and agent (agent :soul-path) (util/resolve-path (agent :soul-path))) (host :soul-path))))
  @{:room room :lane lane-id :owner-id (source-field candidate "user_id") :agent agent-name
    :message-id (source-field candidate "message_id") :target (channel-target candidate)
    :attachments anchors
    :contract (lane-contract :name (platform :name) :noun (platform :noun) :owner-label (platform :owner-label)
                             :owners (host :owners) :speaks-freely (room-speaks-freely? (host :policy) candidate)
                             :api-primer (platform :api-primer) :seams-primer (platform :seams-primer)
                             :standing (agent-standing agent (platform :noun)))
    :soul soul
    # Where it is, what a thread's peers or a team's board are to it, whose
    # the ask is when it reached other bots, and the room's answer cap.
    :where (ask-where host candidate (peers-where host candidate ((platform :where-text) candidate)))
    :prompt prompt :continue continuing
    :said (candidate-said host candidate)
    # An ask said in a voice message may be answered in one too.
    :voice (when (find recording-attachment? (or (candidate-attachments candidate) [])) :note)})

(defn lane-section-text
  "The harness text a lane runs under: its contract, its persona, where it is."
  [ask]
  (string "\n\n<channel name=\"" (or (ask :contract-section) "channel-room") "\">\n" (ask :contract) "\n</channel>"
          (if (ask :soul) (string "\n\n<soul>\n" (ask :soul) "\n</soul>") "")
          (if (ask :where) (string "\n\nWhere you are: " (ask :where)) "")))

(defn- intern-ask-lane [host ask]
  (or (find-lane host (ask :lane))
      (let [lane @{:session-id (ask :lane) :room (ask :room) :target (ask :target)
                   :trigger-message-id (ask :message-id) :owner-id (ask :owner-id)
                   :last-active-ms (util/now-ms) :prompt (ask :prompt) :active-turn-id nil
                   :digest nil :reactions @{} :ended-turn-ids @[] :where (ask :where)
                   :origin (ask :origin) :voice (ask :voice)}]
        (put (host :lanes) (ask :lane) lane)
        lane)))

(defn- fail-lane
  "The ask could not start: its card or one line says why, its slot goes back."
  [host lane message]
  (def d (or (lane :digest) (make-turn-digest :started-at-ms (util/now-ms) :session-id (lane :session-id))))
  (put lane :digest d)
  (digest-note-terminal d :failed message (util/now-ms))
  (enqueue host (lane :session-id)
           (fn []
             (if (d :status-id) (flush-card host lane)
               (host-post host (lane :target) (string "the ask could not start: " message)
                          :reply-to (lane-reference lane (lane :trigger-message-id)) :what "ask failure notice"))
             (settle-terminal-reactions host lane reaction-failed)
             (promote-next host (lane :owner-id))
             (retire-left-lane host lane))))

(defn admit-ask
  "The gate let ASK through: its lane forks from the room, carries its
  contract, and its turn starts."
  [host ask]
  (def lane (intern-ask-lane host ask))
  (put lane :target (ask :target))
  (put lane :last-active-ms (util/now-ms))
  (put lane :prompt (ask :prompt))
  (put lane :voice (ask :voice))
  (when (ask :message-id) (put lane :trigger-message-id (ask :message-id)))
  (def d (or (and (lane :digest) (= :queued ((lane :digest) :phase)) (lane :digest))
             (let [fresh (make-turn-digest :started-at-ms (util/now-ms) :session-id (lane :session-id))]
               (put lane :digest fresh) fresh)))
  (put d :ask-id (ask :message-id))
  (put d :task (let [s (util/first-line (or (ask :said) ""))] (unless (util/blank? s) (clip-at-word s 80))))
  (digest-note-admitted d (util/now-ms))
  (bind-addresses host lane (ask :target) (if (ask :message-id) [(ask :message-id)] []))
  (schedule-reaction host lane (ask :message-id) reaction-seen)
  (put lane-sections (lane :session-id) (lane-section-text (merge ask {:contract-section (get-in host [:platform :contract-section])})))
  (enqueue host (lane :session-id)
           (fn []
             (try
               (do
                 (def agent (agent-of host (ask :agent)))
                 (ensure-room (ask :room) :cwd (host :cwd))
                 (fork-lane-session (ask :room) (lane :session-id) :cwd (or (and agent (agent :folder)) (host :cwd)))
                 # The lane runs on its room's model and effort: a pin does
                 # not ride a fork, so the lane carries it.
                 (pin-room-model host (lane :session-id) (ask :room) (ask :target) agent)
                 (def [prompt images] (ask-prompt-and-images ask))
                 (def content @[@{"type" "text" "text" prompt} ;images])
                 (def r (turn/submit (lane :session-id) (turn/content-of @{"content" content}) :kind "channel"))
                 (put lane :active-turn-id (r :turn_id))
                 (lane-digest-for lane (r :turn_id)))
               ([e] (fail-lane host lane (string e))))))
  lane)

(defn gate-ask
  "ASK through the concurrency gate: admitted now, or queued with a card
  that says how many wait ahead."
  [host ask]
  (def [admitted position] (claim-slot (host :book) ask (host :max-concurrent-turns)))
  (if admitted
    (admit-ask host ask)
    (let [lane (intern-ask-lane host ask)
          # A line already waiting -- the card an ask taken back across a
          # restart had -- is the one noted.
          d (or (and (lane :digest) (= :queued ((lane :digest) :phase)) (lane :digest))
                (make-turn-digest :started-at-ms (util/now-ms) :session-id (lane :session-id)))]
      (unless (ask :queued-since) (put ask :queued-since (os/time)))
      (put d :ask-id (ask :message-id))
      (put lane :digest d)
      (digest-note-queued d position)
      (bind-addresses host lane (ask :target) (if (ask :message-id) [(ask :message-id)] []))
      (save-queued-asks host)
      lane)))

(defn take-back-ask
  "One waiting ask from take-back-queued's ENTRY, at NOW (Unix seconds):
  back at the gate on the line it had, or, stale, that line saying so.
  Whether it waits again."
  [host entry now]
  (def ask (handoff-ask entry))
  (def status-id (let [v (entry "status")] (when (string? v) v)))
  (def fresh (<= (- now (or (ask :queued-since) now)) queued-horizon))
  (def lane (intern-ask-lane host ask))
  (when (= true (entry "left")) (put lane :left true))
  # The line is the queued digest the gate notes, so the card the stop left
  # is the one edited, and admission keeps it.
  (when status-id (bind-addresses host lane (ask :target) [status-id]))
  (def d (make-turn-digest :started-at-ms (util/now-ms) :session-id (lane :session-id)))
  (put d :status-id status-id)
  (put d :ask-id (ask :message-id))
  (put lane :digest d)
  (if fresh
    (do (digest-note-queued d 0) (gate-ask host ask) true)
    (do (digest-note-terminal d :cancelled stale-detail (util/now-ms))
      (enqueue host (lane :session-id) (fn [] (flush-card host lane)))
      false)))

(defn take-back-queued
  "Starting: the asks a stop or a crash left waiting (save-queued-asks) wait
  again, oldest first, each on the line it had, and run as slots free; one
  that waited past queued-horizon is dropped, its line saying so. How many
  wait again."
  [host]
  (def session (handoff-session host))
  (def json-text (try (store/state-get (organism/store) session queued-key) ([_] nil)))
  (if (not (string? json-text))
    0
    (do
      (store/state-put (organism/store) session queued-key nil)
      (def now (os/time))
      (var n 0)
      (each entry (or (try (json/decode json-text) ([_] nil)) [])
        (try (when (take-back-ask host entry now) (++ n))
          ([e] (tasks/log (host :id) ": an ask a stop left waiting was not taken back: " e))))
      n)))

(defn hold-queued-lines
  "Stopping: every line still waiting says the bot stopped before it ran,
  and the asks are written down as they stand (save-queued-asks)."
  [host]
  (def now (util/now-ms))
  (eachp [sid lane] (host :lanes)
    (def d (lane :digest))
    (when (and d (= :queued (d :phase)))
      (digest-note-terminal d :paused held-detail now)
      (try (flush-card host lane) ([e] (tasks/log (host :id) ": the held line of " sid " was not settled: " e)))))
  (save-queued-asks host))

# ------------------------------------------------------------ a stop in the middle of a turn
# Ported from rooms/nodecode-channel-kit (host.lisp: hand-off-lanes,
# save-running-lanes, take-back-lanes, take-back-lane, lane-handoff,
# running-handoff, reconcile-terminal-digest). The organism resumes a turn
# a stop cut off when it boots again (turn.janet's recovery), but a lane
# lives in the cell: the resumed turn would find no lane, its answer land
# nowhere and its line say working for good. So a stopping host settles
# every live line -- a running one says it is paused and picks up when the
# bot is back -- and writes the running lanes down in the store; the next
# start takes them back, watching the turn, and the resumed turn answers
# where it was asked, on the line it had. A restart of the channels alone
# finds the turns still running and picks them straight up. The beat
# writes them down too, so a death no stop runs under hands them on all
# the same.

(def handoff-key "The state key a stopping host writes its running lanes under." "interrupted-lanes")

(def paused-detail
  "What a running line says while its host is down."
  "the bot stopped; this picks up where it left off when it is back")

(defn lane-handoff
  "What the next start needs of LANE, whose turn DIGEST watches, as JSON."
  [lane digest]
  (def out @{"session" (lane :session-id) "turn" (digest :turn-id) "target" (keyword-json (lane :target))
             "room" (lane :room) "prompt" (or (lane :prompt) "") "calls" (digest :tool-calls)
             # The start on the wall clock, not the time run so far.
             "started_at" (digest :started-at-ms)
             "reactions" (seq [[id emoji] :pairs (lane :reactions)] [id emoji])})
  (each [key value] [["trigger" (lane :trigger-message-id)] ["owner" (lane :owner-id)] ["where" (lane :where)]
                     ["status" (digest :status-id)] ["ask" (digest :ask-id)] ["task" (digest :task)]]
    (when value (put out key value)))
  (when (lane :voice) (put out "voice" (string (lane :voice))))
  (when (lane :origin) (put out "origin" (keyword-json (lane :origin))))
  (when (lane :left) (put out "left" true))
  out)

(defn running-handoff
  "LANE's hand-off when its turn is running, else nil."
  [lane]
  (def d (lane :digest))
  (when (and d (= :running (d :phase)) (lane :active-turn-id) (= (d :turn-id) (lane :active-turn-id)))
    (lane-handoff lane d)))

(defn save-running-lanes
  "Write HOST's running lanes down as a stop does (hand-off-lanes), so a
  death no stop runs under hands them on all the same. PREVIOUS is what the
  last call wrote; the same text is not written twice. The text this call
  stands on, nil for no running lane."
  [host previous]
  (def entries (sort-by |($ "turn") (seq [[_ lane] :pairs (host :lanes) :let [e (running-handoff lane)] :when e] e)))
  (def text (unless (empty? entries) (json/encode entries)))
  (cond (= text previous) previous
        (do (store/state-put (organism/store) (handoff-session host) handoff-key text) text)))

(defn hand-off-lanes
  "Stopping: settle every live line of HOST -- a running one paused, a
  queued one held -- and write down the lanes whose turns run on, and the
  asks still waiting (save-queued-asks)."
  [host]
  (def now (util/now-ms))
  (def entries @[])
  (eachp [sid lane] (host :lanes)
    (def d (lane :digest))
    (when d
      (def phase (d :phase))
      (cond
        (= :running phase)
        (when-let [entry (running-handoff lane)]
          (array/push entries entry)
          (digest-note-terminal d :paused paused-detail now))
        (= :queued phase) (digest-note-terminal d :paused held-detail now))
      (when (index-of phase [:running :queued])
        (try (flush-card host lane) ([e] (tasks/log (host :id) ": the paused line of " sid " was not settled: " e))))))
  (store/state-put (organism/store) (handoff-session host) handoff-key
                   (unless (empty? entries) (json/encode entries)))
  (save-queued-asks host))

(defn take-back-lane
  "One lane from hand-off-lanes' ENTRY: its line, its marks and its slot,
  watching the turn it ran. The beat does the rest: the turn's facts fold
  into the digest as they come, and one that ended while nothing watched is
  found in the log (reconcile-terminal-digest) and answered."
  [host entry]
  (defn text [key] (let [v (entry key)] (when (and (string? v) (not (empty? v))) v)))
  (def turn (text "turn"))
  (def sid (text "session"))
  (when (and turn sid)
    (def target (or (json-keyword (entry "target")) @{}))
    (def lane @{:session-id sid :room (text "room") :target target
                :trigger-message-id (text "trigger") :owner-id (text "owner")
                :last-active-ms (util/now-ms) :prompt (or (text "prompt") "") :active-turn-id turn
                :digest nil :reactions @{} :ended-turn-ids @[] :where (text "where")
                :origin (json-keyword (entry "origin")) :voice (when-let [v (text "voice")] (keyword v))
                # Watched by the beat until its turn's end is folded.
                :taken-back true
                :left (when (= true (entry "left")) true)})
    (each [id emoji] (or (entry "reactions") []) (put (lane :reactions) id emoji))
    (def started (let [v (entry "started_at")] (if (number? v) v (util/now-ms))))
    (def d (make-turn-digest :started-at-ms started :session-id sid :turn-id turn))
    (put d :status-id (text "status"))
    (put d :ask-id (text "ask"))
    (put d :task (text "task"))
    (put d :tool-calls (or (entry "calls") 0))
    (put lane :digest d)
    (put (host :lanes) sid lane)
    (bind-addresses host lane target (filter truthy? [(text "trigger") (text "status")]))
    (take-slot (host :book) @{:owner-id (text "owner")})
    lane))

(defn take-back-lanes
  "Starting: take back the lanes a stop wrote down (hand-off-lanes), each
  watching the turn it ran. How many were taken back."
  [host]
  (def session (handoff-session host))
  (def json-text (try (store/state-get (organism/store) session handoff-key) ([_] nil)))
  (if (not (string? json-text))
    0
    (do
      (store/state-put (organism/store) session handoff-key nil)
      (var n 0)
      (each entry (or (try (json/decode json-text) ([_] nil)) [])
        (try (when (take-back-lane host entry) (++ n))
          ([e] (tasks/log (host :id) ": a lane a stop handed on was not taken back: " e))))
      n)))

(defn turn-terminal-facts
  "The facts SID holds of TURN-ID's end, or nil while it holds none:
  @[LAST-ANSWER TERMINAL] -- the turn's last assistant message, nil when it
  wrote none, then its terminal fact."
  [sid turn-id]
  (def events (try (store/session-events (organism/store) sid) ([_] @[])))
  (def own (filter |(= turn-id ($ "turn_id")) events))
  (when-let [terminal (find |(index-of ($ "type") ["turn.completed" "turn.failed" "turn.cancelled"]) (reverse own))]
    @[(find |(= "turn.assistant_message_completed" ($ "type")) (reverse own)) terminal]))

(defn reconcile-terminal-digest
  "Fold a terminal fact the store's listener never handed this host -- the
  turn of a lane taken back across a stop, ended while nothing watched. A
  turn that has not ended is watched on: the organism resumes it (or runs
  it still), and its facts fold as they come. True when it settled the
  digest."
  [host lane]
  (def d (lane :digest))
  (def turn-id (and d (d :turn-id)))
  (when (and (lane :taken-back) d (= :running (d :phase)) turn-id (= turn-id (lane :active-turn-id)))
    (def sid (lane :session-id))
    (when-let [[said terminal] (turn-terminal-facts sid turn-id)]
      (put lane :taken-back nil)
      # Its answer too, when no live fact brought it: the words it posts.
      (when (and said (nil? (d :answer))) (fold-fact host lane said))
      (fold-fact host lane terminal)
      true)))

(defn- onward-ask
  "ASK, the next turn of LANE -- in a lane of its own when LANE's room was
  handed to another agent, whose folder LANE does not work in."
  [lane ask]
  (when (and (lane :left) (ask :message-id))
    (put ask :lane (lane-id (ask :room) (ask :message-id)))
    (put ask :continue false))
  ask)

(defn continue-lane
  "LANE's next turn from ASK: a steer of the running turn, or a new turn
  through the gate once it settled. HEARD is a line the answer replies to
  besides one ASK's own message is: a peer's, which a heard ask carries no
  message of; the answer goes up as a reply to the line that came last."
  [host lane ask &named heard]
  (def active (lane :active-turn-id))
  (put lane :heard-line heard)
  (if (nil? active)
    (gate-ask host (onward-ask lane ask))
    (do
      (when (ask :message-id) (put lane :trigger-message-id (ask :message-id)))
      (put lane :last-active-ms (util/now-ms))
      (bind-addresses host lane (ask :target) (if (ask :message-id) [(ask :message-id)] []))
      (schedule-reaction host lane (ask :message-id) reaction-seen)
      (enqueue host (lane :session-id)
               (fn []
                 (def [prompt images] (ask-prompt-and-images ask))
                 (def r (turn/steer (lane :session-id) active (turn/content-of @{"content" @[@{"type" "text" "text" prompt} ;images]})))
                 (unless (= "accepted" (r :status))
                   (put lane :active-turn-id nil)
                   (gate-ask host (onward-ask lane ask))
                   (retire-left-lane host lane)))))))

(defn thread-lane
  "HOST's live lane on the surface CANDIDATE was said on: the lane running a
  turn there, else the one active there last; nil when it has none. With
  STAYING, a lane whose room was handed to another agent is passed over."
  [host candidate &named staying]
  (def target (channel-target candidate))
  (var best nil)
  (eachp [_ lane] (host :lanes)
    (when (and (not (and staying (lane :left)))
               (= (get-in lane [:target :channel-id]) (target :channel-id))
               (= (get-in lane [:target :thread-id]) (target :thread-id)))
      (when (or (nil? best)
                (and (lane :active-turn-id) (not (best :active-turn-id)))
                (and (= (truthy? (lane :active-turn-id)) (truthy? (best :active-turn-id)))
                     (> (lane :last-active-ms) (best :last-active-ms))))
        (set best lane))))
  best)

(defn- surface-lane
  "On a surface that is one conversation -- a direct message, a thread the
  bot takes part in, or a peer's line in its thread -- the lane running a
  turn there, else the one active there last. A peer's line that names this
  bot is the same conversation's: it steers the turn running in its thread,
  or is that lane's next turn -- never a fork blind to the work the thread holds."
  [host candidate]
  (when (or (= "direct_message" (source-field candidate "chat_kind")) (candidate-joined? candidate)
            (candidate-peer? candidate))
    (thread-lane host candidate :staying true)))

# ------------------------------------------------------------ commands

(defn slash-line? [text]
  (and (string? text) (> (length text) 1) (= 47 (text 0))
       (let [c (text 1)] (or (<= 65 c 90) (<= 97 c 122)))))

(defn command-allowed?
  "Whether USER-ID may run NAME here: with operators declared, every command
  but /help is theirs."
  [host name user-id]
  (or (empty? (host :owners)) (= name "help") (operator? host user-id)))

(defn stop-room-turn
  "[STOPPED TEXT]: cancel the newest turn running among ROOM's lanes."
  [room]
  (def prefix (string room "-m"))
  (var newest nil)
  (var newest-host nil)
  (eachp [_ host] hosts
    (eachp [sid lane] (host :lanes)
      (when (and (lane :active-turn-id) (string/has-prefix? prefix sid)
                 (or (nil? newest) (> (lane :last-active-ms) (newest :last-active-ms))))
        (set newest lane) (set newest-host host))))
  (cond (nil? newest) [false "no turn is running in this room"]
        (let [r (turn/cancel (newest :session-id) (newest :active-turn-id))]
          (if (= "accepted" (r :status))
            (do (put newest :stop-detail "stopped from the room") [true "stopping the running turn…"])
            [false "the turn already settled"]))))

(var run-room-command
  "(fn [host candidate name args room]) -> the answer text of a slash
  command typed in a room; set by the kit's cell file."
  nil)

(defn- parse-slash [line]
  (def body (string/slice line 1))
  (def sp (string/find " " body))
  (def name (string/ascii-lower (if sp (string/slice body 0 sp) body)))
  # Telegram addresses a command to one bot as /help@bot.
  (def at (string/find "@" name))
  [(if at (string/slice name 0 at) name) (if sp (string/trim (string/slice body (inc sp))) "")])

(defn respond-plan
  "The platform's return path for CANDIDATE carrying TEXT (nil: the hold),
  or nil where it offers none."
  [host candidate text &named private controls]
  (when-let [plan-respond (get-in host [:platform :plan-respond])]
    (plan-respond candidate text :private private :controls controls)))

(defn respond
  "Worker: answer CANDIDATE with what ANSWER, a function of no arguments,
  returns: through the platform's own return path when it offers one for
  this candidate, held open while ANSWER runs -- PRIVATE, seen by the
  person who asked alone -- else as a reply to the message that asked,
  pinging its author. A private answer's later chunks are not sent."
  [host candidate answer &named private controls]
  (def hold (respond-plan host candidate nil :private private))
  (def held (and hold ((execute-plan (host :executor) hold) :ok)))
  # ANSWER returns its words, or [TEXT CONTROLS]: a card.
  (def answered (answer))
  (def [said carried] (if (and (indexed? answered) (not (string? answered)) (not (buffer? answered)))
                        [(get answered 0) (get answered 1)]
                        [answered nil]))
  (def controls (or carried controls))
  (def text (string (or said "")))
  (def chunks (split-text-chunks text (host :text-limit)))
  (def tail (if private @[] (slice chunks 1)))
  (def plan (and held (respond-plan host candidate ((first chunks) :text) :private private
                                    :controls (and (= 1 (length chunks)) controls))))
  (def rest (if plan tail chunks))
  (when (and hold (not held))
    (tasks/log (host :id) ": the command's answer could not be held open; it replies in the room"))
  (when plan
    (def r (execute-plan (host :executor) plan))
    (note-delivery (host :id) (r :ok) (r :error) "command"))
  (unless (empty? rest)
    (def [delivered _ err] (host-post host (channel-target candidate) (string/join (map |($ :text) rest) "\n")
                                      :reply-to (and (nil? plan) (source-field candidate "message_id"))
                                      :ping (nil? plan) :what "command answer" :controls controls))
    (note-delivery (host :id) delivered err "command")))

(defn refuse
  "Worker: TEXT, a refusal, to the person CANDIDATE is -- to them alone
  where the platform can -- and a word to the operator naming who was
  refused WHAT, at most once in ten minutes a person."
  [host candidate text what &named controls]
  (def user (source-field candidate "user_id"))
  (respond host candidate (fn [] text) :private true :controls controls)
  (def key (string (host :id) " " user))
  (def last-told ((host :refusals) key))
  (when (or (nil? last-told) (> (- (util/now-ms) last-told) 600000))
    (put (host :refusals) key (util/now-ms))
    (tell-operator (string (host :id) ": " (or (source-field candidate "user_name") "someone") " (" user ") was refused " what
                           " in " (or (source-field candidate "channel_id") "a direct message"))
                   :level :warning :host host)))

(defn command-message
  "Worker: answer the slash LINE CANDIDATE typed -- run, or refused."
  [host candidate line]
  (def [name args] (parse-slash line))
  (def user (source-field candidate "user_id"))
  (if (command-allowed? host name user)
    # A press answers in place, on a card whose privacy was settled when it
    # was posted; a press on a row that asks for its text asks for it
    # first, and its line runs once it is given.
    (if-let [ask (candidate-ask host candidate)]
      (ask-for-text host candidate ask)
      (let [room (room-session-id (get-in host [:platform :session-prefix]) candidate)]
        (when (source-field candidate "thread_id") (note-took-part room true))
        (respond host candidate
                 (fn [] (def v (try (run-room-command host candidate name args room)
                                 # A refusal naming its command is a sentence of its own.
                                 ([e] (let [t (refusal-text e)]
                                        (if (string/has-prefix? (string "/" name " ") t) t (string "/" name ": " t))))))
                   (def [text controls] (if (and (indexed? v) (not (string? v))) [(get v 0) (get v 1)] [v nil]))
                   [(if (util/blank? text) (string "/" name ": done") text) controls])
                 :private (and (not (get (candidate-source candidate) "pressed"))
                               (truthy? (index-of name private-commands))))))
    (refuse host candidate
            (string "🔒 Only this room's operators can run /" name ". Press Ask for access to send them a request, or send /help to see what you can use.")
            (string "/" name)
            :controls [[["Ask for access" (string "nck:access:" name) :primary]]])))

# ------------------------------------------------------------ a thread per ask
# With channels.<id>.thread_behavior create_per_message (the default where
# the platform opens threads: Discord), an ask typed in a plain channel
# opens a thread hung off its own message, named from its first words, and
# is answered inside it. Every way the thread can fail to appear admits the
# ask flat in the room it was typed in: a question never lands nowhere.

(def thread-title-length
  "Characters the name an ask's thread opens with keeps: Discord allows 100,
  and the margin is for a word that would be cut in half."
  80)

(defn section-thread-behavior
  "SECTION's thread_behavior as :create-per-message (the default),
  :reply-in-place or :disabled."
  [section]
  (keyword (string/replace-all "_" "-" (config-enum section "thread_behavior" "create_per_message"
                                                   ["create_per_message" "reply_in_place" "disabled"]))))

(defn thread-title
  "The name an ask's thread opens with: the ask's first five words, our
  mention stripped, cut to thread-title-length."
  [host candidate]
  (def words (util/words (room-line (candidate-said host candidate))))
  (def name (string/join (slice words 0 (min 5 (length words))) " "))
  (if (empty? name) "a question"
    (string/trimr (if (> (length name) thread-title-length)
                    (string/slice name 0 (do (var i thread-title-length)
                                           (while (and (> i 0) (= 0x80 (band (name i) 0xC0))) (-- i)) i))
                    name)
                  " ")))

(defn thread-candidate?
  "Whether CANDIDATE's ask opens a thread of its own: the host opens them,
  it was typed in a plain channel, and that channel is not one
  flat_channels keeps flat."
  [host candidate]
  (truthy? (and (host :threads) (get-in host [:platform :plan-thread])
                (source-field candidate "message_id")
                (index-of (source-field candidate "chat_kind") ["channel" "group"])
                (source-field candidate "channel_id")
                (not (index-of (source-field candidate "channel_id") (host :flat-channels))))))

(defn candidate-in-thread
  "CANDIDATE as it would read had it arrived inside THREAD-ID, a thread of
  PARENT: one the bot takes part in, since the kit opened it for this ask.
  A copy."
  [candidate thread-id parent]
  (def copy (table/clone candidate))
  (def source (table/clone (candidate-source candidate)))
  (merge-into source @{"chat_kind" "thread" "channel_id" thread-id "parent_channel_id" parent
                       "thread_id" thread-id "joined" (not (candidate-bot? candidate))})
  (put copy "source" source)
  copy)

(defn mark-joined-thread
  "CANDIDATE, marked source.joined when a person typed it inside a thread
  HOST takes part in (took-part); nil stays nil. A bot's line is never
  marked: two bots answering every line of a thread would answer each
  other forever."
  [host candidate]
  (when (and candidate (source-field candidate "thread_id") (not (candidate-bot? candidate))
             (= :yes (took-part (room-session-id (get-in host [:platform :session-prefix]) candidate))))
    (put (candidate-source candidate) "joined" true))
  candidate)

(defn start-threaded-ask
  "Worker: open a thread for CANDIDATE's ask off its own message and admit
  the ask inside it; FLAT-LANE is the lane it opens when no thread
  appears."
  [host candidate flat-lane]
  (def platform (host :platform))
  (def message-id (source-field candidate "message_id"))
  (def typed (source-field candidate "channel_id"))
  (def parent-room (room-session-id (platform :session-prefix) candidate))
  (defer (put (host :claims) message-id nil)
    (def plan ((platform :plan-thread) @{:channel-id typed} (thread-title host candidate) :message-id message-id))
    (def r (and plan (execute-plan (host :executor) plan)))
    (def opened (and r (r :ok) ((platform :thread-id-of) (r :body))))
    # Refused because the message carries a thread already: that one is
    # this ask's too.
    (def taken (and r (not (r :ok)) (platform :thread-of-refusal) ((platform :thread-of-refusal) r message-id)))
    (def thread-id (or opened taken))
    (if (nil? thread-id)
      (do (when r
            (tasks/log (host :id) ": ask " message-id " runs in the channel, no thread opened: "
                       (if (r :ok) "the response named no thread" (r :error))))
        (gate-ask host (build-ask host candidate flat-lane false :ambient-room parent-room)))
      (let [inside (candidate-in-thread candidate thread-id typed)
            # The bots the ask named beside this one are the thread's peers,
            # known before the ask is built: its lane is told who else
            # answers here (peers-where); and the place each holds on its
            # board, in the order the ask named them (team.janet).
            peers (note-thread-peers host thread-id (candidate-mentioned-bots candidate))
            slots (note-thread-slots host thread-id candidate)
            ask (build-ask host inside (lane-id (room-session-id (platform :session-prefix) inside) message-id)
                           false :ambient-room parent-room)]
        (put ask :origin @{:channel-id typed :message-id message-id :thread-id thread-id :room parent-room
                           :taken (truthy? taken)})
        # The thread's room forks the room the ask was typed in.
        (ensure-room (ask :room) :parent parent-room :cwd (host :cwd))
        (note-took-part (ask :room) true)
        (when peers (save-thread-peers host thread-id (ask :room)))
        (when slots (save-thread-slots host thread-id (ask :room)))
        (gate-ask host ask)))))

# ------------------------------------------------------------ inbound

(defn answer-message
  "An ask: a command, a steer or next turn of the lane it replies to, or a
  new lane forked at the room's head."
  [host candidate]
  (def platform (host :platform))
  (def reply-to (source-field candidate "reply_to_message_id"))
  (def message-id (source-field candidate "message_id"))
  (def target (channel-target candidate))
  (def address-of (platform :address-of))
  (def existing (or (and reply-to (lane-for-address host (address-of target reply-to)))
                    (surface-lane host candidate)))
  # A reply to a message asking for a row's text is that row's line.
  (def line (let [said (candidate-said host candidate)] (or (asked-reply host candidate said) said)))
  (cond
    (slash-line? line) (do (enqueue host nil (fn [] (command-message host candidate line))) :answer)
    (and existing message-id (lane-for-address host (address-of target message-id))) nil
    existing (do (continue-lane host existing (build-ask host candidate (existing :session-id) true)) :answer)
    message-id
    (let [lane (lane-id (room-session-id (platform :session-prefix) candidate) message-id)]
      (unless (or (find-lane host lane) (lane-for-address host (address-of target message-id))
                  ((host :claims) message-id))
        (if (thread-candidate? host candidate)
          # Opening a thread is platform I/O: the worker does it. The claim
          # covers the window in which no lane exists yet to catch a
          # redelivery of the same message.
          (do (put (host :claims) message-id true)
            (enqueue host nil (fn [] (start-threaded-ask host candidate lane))))
          # An ask typed inside a thread carries the parent channel's
          # chatter, then the thread's own -- read back from the platform
          # when the room has no record of the thread (thread-opening), on
          # the worker: it is platform I/O.
          (let [parent-room (room-parent-session-id host target)
                room (room-session-id (platform :session-prefix) candidate)]
            (if (and parent-room (thread-opening-due? host candidate room))
              (do (put (host :claims) message-id true)
                (enqueue host nil
                         (fn []
                           (defer (put (host :claims) message-id nil)
                             (def [opening read] (thread-opening host candidate room))
                             (gate-ask host (build-ask host candidate lane false :ambient-room parent-room
                                                       :opening opening :read read))))))
              (gate-ask host (build-ask host candidate lane false :ambient-room parent-room))))))
      :answer)))

(defn reaction-noticed
  "One reaction CANDIDATE -- the emoji its text, the message it was left on
  its reply gesture, source.reaction saying whether it was added or taken
  back -- becomes one line of room chatter, carried into whatever that room
  asks next. It posts nothing and pings nobody, and it opens no turn and
  steers none. Only ever on a message the kit posted and still holds an
  address for. :observe, :reject, or nil for a reaction on nothing of ours."
  [host candidate]
  (def emoji (string/trim (or (get candidate "text") "")))
  (def added (= "add" (source-field candidate "reaction")))
  (def message-id (source-field candidate "reply_to_message_id"))
  (def lane (and (not (empty? emoji)) message-id
                 (lane-for-address host ((get-in host [:platform :address-of]) (channel-target candidate) message-id))))
  (when lane
    (def [action reason] (decide-inbound (host :policy) candidate))
    (if (= action :reject)
      (do (set-channel-status (host :id) :last-rejection reason) :reject)
      (do
        # Somebody acted inside the thread the kit opened for an ask: no
        # silent answer may take that thread back with them in it.
        (note-thread-spoken (source-field candidate "thread_id"))
        (put candidate "text" (string (if added "reacted" "took back") " " emoji))
        (stamp-sent-at candidate)
        (observe-candidate host candidate)
        :observe))))

(defn handle-candidate
  "One normalized inbound CANDIDATE: admitted through the policy, then
  observed as room chatter, answered as an ask, or rejected with its reason
  on the status surface. Returns the action taken, or nil for a message
  carrying neither words nor an attachment."
  [host candidate]
  (def text (string/trim (let [t (get candidate "text")] (if (string? t) t ""))))
  (def attachments (candidate-attachments candidate))
  # Whoever posts it -- a card's empty line too -- showed itself in its
  # thread: what an ask's owner is watched for (defer-to-owner).
  (note-bot-activity host candidate)
  (when (or (not (empty? text)) (candidate-embed-text candidate) (not (empty? attachments)))
    (set-channel-status (host :id) :last-event-at-ms (util/now-ms))
    (stamp-sent-at candidate)
    # A peer's line is marked before the policy reads it, and counted in its
    # thread's run of peer asks after (peer-run).
    (var [action reason] (peer-run host candidate ;(decide-inbound (host :policy) (mark-peer host candidate))))
    # A post on a team's board is kept whatever it asks (team.janet).
    # Typed inside a thread the kit opened for an ask: that thread holds a
    # line of somebody's own now, and no silent answer may take it.
    (unless (= action :reject)
      (note-thread-spoken (source-field candidate "thread_id"))
      (note-board-post host candidate))
    (case action
      :reject (do (set-channel-status (host :id) :last-rejection reason)
                (cond
                  # A candidate with its own return path hears the refusal.
                  (respond-plan host candidate reason)
                  (enqueue host nil (fn [] (refuse host candidate (string "not allowed here: " reason)
                                                   (string (candidate-said host candidate) " (" reason ")"))))
                  (pairing-candidate? host candidate reason)
                  (enqueue host nil (fn [] (offer-pairing host candidate)))))
      # A line said to someone else in a team's thread reaches the turn
      # running there as a note; a settled lane keeps it as context.
      :observe (or (hear-in-running-turn host candidate) (observe-candidate host candidate))
      # An ask another bot owns is the thread's context here, and this bot
      # takes it over only if that bot stays silent (defer-to-owner). A
      # peer's ask wakes the turn it starts knowing how the talk ends.
      :answer (if (defer-to-owner host candidate)
                (do (set action :observe)
                  (or (hear-in-running-turn host candidate) (observe-candidate host candidate)))
                (do (note-asked-peers host candidate)
                  (answer-message host (woken-ask host candidate)))))
    action))

# ------------------------------------------------------------ the beat

(defn typing-tick
  "One typing beat per surface with a live lane, while its work keeps
  showing something."
  [host]
  (def plan-typing (get-in host [:platform :plan-typing]))
  (def refresh (get-in host [:platform :typing-refresh-ms]))
  (def now (util/now-ms))
  (def live @{})
  (eachp [_ lane] (host :lanes)
    (def d (lane :digest))
    (when (and d (index-of (d :phase) [:queued :running]))
      (def target (lane :target))
      (def key (string (target :channel-id) (if (target :thread-id) (string ":" (target :thread-id)) "")))
      (def open (digest-open-step d))
      (def seen (if (and open (< (- now (open :started-ms)) typing-call-cap-ms)) now (digest-seen-ms d)))
      (when (or (nil? (live key)) (> seen ((live key) 1)))
        (put live key [target seen]))))
  (def typing ((host :book) :typing))
  (eachp [key [target seen]] live
    (unless (typing key) (put typing key @{:active false :started 0 :sent 0}))
    (def state (typing key))
    (unless (state :active) (merge-into state {:active true :started now :sent 0}))
    (when (and plan-typing
               (< (- now (max (state :started) seen)) typing-cap-ms)
               (or (zero? (state :sent)) (>= (- now (state :sent)) refresh)))
      (put state :sent now)
      (enqueue host key (fn [] (each p (as-plans (plan-typing target)) (execute-plan (host :executor) p))))))
  (eachp [key state] typing (unless (live key) (put state :active false))))

(defn reap-lanes
  "Drop settled lanes nobody replied to in thirty minutes, and past 256
  settled lanes the idlest."
  [host]
  (def now (util/now-ms))
  (def settled (seq [[sid lane] :pairs (host :lanes)
                     :when (lane-settled? lane)]
                 lane))
  (var doomed (filter |(>= (- now ($ :last-active-ms)) lane-idle-reap-ms) settled))
  (def excess (- (length (host :lanes)) lane-cap))
  (when (and (empty? doomed) (pos? excess))
    (set doomed (array/slice (sort-by |($ :last-active-ms) settled) 0 (min (length settled) excess))))
  (each lane doomed (remove-lane host (lane :session-id)))
  (length doomed))

(defn- budget-tick [host]
  (def minutes (host :turn-budget-minutes))
  (when (pos? minutes)
    (def now (util/now-ms))
    (eachp [_ lane] (host :lanes)
      (def d (lane :digest))
      (when (and d (lane :active-turn-id) (= :running (d :phase)) (> (- now (d :started-at-ms)) (* minutes 60000)))
        (put lane :stop-detail (string "the turn ran past its " minutes "-minute budget (channels." (host :id) ".turn_budget_minutes)"))
        (turn/cancel (lane :session-id) (lane :active-turn-id))))))

(var room-command-catalog
  "(fn []) -> the commands a room may run, [[name description] ...]; set by
  the kit's cell file."
  nil)

(defn sync-commands
  "Publish the room's command catalog as the platform's command menu when
  its shape -- names and descriptions -- differs from the one last
  published: at start, and again when a cell registers a command later.
  The fingerprint is kept whether the call landed or not: a platform that
  refuses the menu costs one warning per shape, never a loop."
  [host]
  (def plan-commands (get-in host [:platform :plan-commands]))
  (when (and plan-commands room-command-catalog (not (host :commands-in-flight)))
    (def entries (seq [[name description] :in (room-command-catalog)] @{:name name :description description}))
    (def fingerprint (string/join (map |(string ($ :name) "=" ($ :description)) entries) "|"))
    (unless (= fingerprint (host :commands-published))
      (when-let [plans (plan-commands entries)]
        (put host :commands-in-flight true)
        (enqueue host nil
                 (fn []
                   (defer (put host :commands-in-flight false)
                     (def [ok _ err] (execute-delivery (as-plans plans) (host :executor)))
                     (unless ok (tasks/log (host :id) ": command menu not published: " err))
                     (put host :commands-published fingerprint))))))))

(defn host-tick [host]
  (typing-tick host)
  (sync-commands host)
  (budget-tick host)
  (eachp [sid lane] (host :lanes)
    (def d (lane :digest))
    (when (and d (index-of (d :phase) [:queued :running]))
      (unless (try (reconcile-terminal-digest host lane)
                ([e] (tasks/log (host :id) " reconcile " sid ": " e) nil))
        (enqueue host sid (fn [] (flush-card host lane))))))
  (def now (util/now-ms))
  (when (>= now (host :reap-at))
    (put host :reap-at (+ now reap-every-ms))
    (reap-lanes host))
  # Once the start took back what the last run left, the running lanes are
  # written down as they stand: what a death would hand on.
  (when (host :taken-back)
    (try (put host :handed (save-running-lanes host (host :handed)))
      ([e] (tasks/log (host :id) ": the running lanes were not written down: " e))))
  (set-channel-status (host :id) :sessions (length (host :lanes))))

# ------------------------------------------------------------ start, stop, run

(defn make-host
    "A host for PLATFORM configured by SECTION: delivery through EXECUTOR,
    admission under POLICY, OWNERS the operators."
    [platform section &named executor policy owners]
    (def id (platform :id))
    (def host
      @{:id id :platform platform :executor executor :policy policy :owners (or owners @[])
        :cwd (config-string section "cwd")
        :status-update-ms (config-integer section "status_update_ms" digest-status-refresh-ms :min 250)
        :max-concurrent-turns (config-integer section "max_concurrent_turns" 4 :min 1)
        :turn-budget-minutes (config-integer section "turn_budget_minutes" 0 :min 0)
        :answer-words (config-integer section "answer_words" 0 :min 0)
        :agents (read-agents id section)
        :room-tokens (config-integer section "room_tokens" room-tokens-default :min 0)
        :reactions (config-boolean section "reactions" false)
        :delivery-workers (config-integer section "delivery_workers" 4 :min 1)
        :text-limit (config-integer section "text_chunk_limit" (platform :text-limit) :min 1)
        :pairing (config-boolean section "pairing" true)
        :stream (config-boolean section "stream" true)
        :soul-path (soul-path section)
        :threads (= :create-per-message (section-thread-behavior section))
        :flat-channels (config-string-list section "flat_channels")
        :voice-replies (if (platform :voice)
                         (config-enum section "voice_replies" "off" (map first voice-replies))
                         "off")
        :claims @{} :commands-published nil :commands-in-flight false
        :lanes @{} :addresses @{} :book (make-room-book) :workers @[] :refusals @{}
        :reap-at (+ (util/now-ms) reap-every-ms)})
    (put host :post (fn [target text &named reply-to ping what] (host-post host target text :reply-to reply-to :ping ping :what what)))
    (put host :enqueue (fn [key thunk] (enqueue host key thunk)))
    (put host :routes (read-routes id section (host :agents)))
    (put host :admit (fn [ask] (admit-ask host ask)))
    host)

(defn start-host
  "Start the delivery pool and the beat, and watch the lanes' facts."
  [host]
  (def id (host :id))
  (def workers (seq [i :range [0 (host :delivery-workers)]] (ev/chan 1024)))
  (put host :workers workers)
  (def fibers
    (seq [ch :in workers]
      (go-quiet id (fn []
               (forever
                 (def thunk (ev/take ch))
                 (when (= thunk :stop) (break))
                 (try (thunk) ([e f] (tasks/log id " delivery: " e) (debug/stacktrace f e ""))))))))
  (put host :running true)
  (def beat (go-quiet id (fn [] (while (host :running)
                            (try (host-tick host) ([e] (tasks/log id " tick: " e)))
                            (ev/sleep tick-seconds)))))
  (def unlisten (store/listen (organism/store)
                              (fn [e] (when-let [lane (find-lane host (e "session_id"))]
                                        (try (fold-fact host lane e) ([err] (tasks/log id " fold: " err)))))))
  (def unlive (organism/on-live
                (fn [frame & _]
                  (when (= "item_delta" (get frame "type"))
                    (when-let [lane (find-lane host (frame "session_id"))]
                      (try (fold-live host lane frame) ([err] (tasks/log id " live fold: " err))))))))
  (put host :fibers [;fibers beat])
  (def unhome (watch-home-notes host))
  (put host :unhook [unlisten unlive unhome])
  (put hosts id host)
  (note-paired id (paired id))
  # The lanes a stop handed on run again, holding their slots; behind them
  # the asks a stop left waiting wait again.
  (try (take-back-lanes host)
    ([e] (tasks/log id ": the lanes a stop handed on were not taken back: " e)))
  (try (take-back-queued host)
    ([e] (tasks/log id ": the asks a stop left waiting were not taken back: " e)))
  (put host :handed :unwritten)
  (put host :taken-back true)
  host)

(defn stop-host [host]
  (put host :running false)
  # Every live line settled -- a running one paused, a waiting one held --
  # and the running lanes and the waiting asks written down for the next start.
  (put host :taken-back false)
  (try (hand-off-lanes host) ([e] (tasks/log (host :id) ": the running lanes were not handed on: " e)))
  (when (= host (hosts (host :id))) (put hosts (host :id) nil))
  (each u (or (host :unhook) []) (try (u) ([_] nil)))
  (each ch (host :workers) (try (ev/give ch :stop) ([_] nil)))
  (each f (or (host :fibers) []) (try (ev/cancel f :stopped) ([_] nil)))
  (eachp [sid _] (host :lanes) (put lane-sections sid nil))
  true)

(defn run-host
  "Run HOST over the transport LAP, (fn [stop?] verdict), under
  start-supervised: the channel reads :starting, ON-START runs, the host
  starts, each raised lap leaves the channel disconnected. Returns the stop
  thunk."
  [host name lap &named on-start on-stop]
  (def id (host :id))
  (set-channel-status id :state :starting :connected false :soul (soul-status (host :soul-path)))
  (when on-start (on-start))
  (start-host host)
  (def stop-lap (start-supervised (string "channel-" id "-" name) lap
                                  :on-degraded (fn [e] (set-channel-status id :connected false :detail (refusal-text e)))))
  (fn []
    (stop-lap)
    (stop-host host)
    (when on-stop (on-stop))
    (set-channel-status id :state :stopped :connected false)
    true))

# ------------------------------------------------------------ what the peers and the team call
# peers.janet and team.janet load before this file, and reach the host's
# functions -- and each other's, peers.janet loading first -- through
# host-calls.

(merge-into host-calls
            @{:build-ask build-ask :continue-lane continue-lane :answer-message answer-message
              :thread-lane thread-lane :enqueue enqueue :host-post host-post :silent-answer? silent-answer?
              :thread-slots thread-slots :note-thread-slots note-thread-slots :save-thread-slots save-thread-slots
              :note-thread-ask note-thread-ask :board-paragraph board-paragraph
              :woken-ask woken-ask :final-answer-ask final-answer-ask})
