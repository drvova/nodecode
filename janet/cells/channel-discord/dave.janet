# channel-discord/dave.janet -- DAVE, Discord's end-to-end encryption for
# voice: the MLS session the voice gateway drives, and the frames it keys.
#
# SPDX-License-Identifier: MIT
#
# Upstream (rooms/nodecode-channel-discord, dave.lisp) binds libdave, the
# library Discord publishes under MIT; this port follows what libdave does
# (cpp/src/mls/session.cpp, encryptor.cpp, decryptor.cpp,
# cryptor_manager.cpp) over the MLS in mls.janet, so the voice lane drives
# the same calls with the same answers:
#
#   - The session waits for the gateway's external sender, then makes a
#     one-member pending group under it (MLS ciphersuite 2: P-256, AES-128-
#     GCM, SHA-256), so proposals have a state to land on. Its key package
#     is a bare KeyPackage, a fresh one every time it is asked for.
#   - Proposals come as one octet saying revoke or not, then MLSMessages to
#     append (PublicMessages from the external sender, add or remove; an add
#     only of a user the lane recognises) or refs to revoke. A batch is
#     worked on a copy, so a refused one leaves the queue as it was. With
#     anything queued it answers a commit -- the queue by reference, no path
#     unless one is needed -- and, when it adds, the bare Welcome with the
#     tree inline; the last sixteen commits stay, with the state each makes,
#     because the gateway may pick any of them.
#   - A commit is checked the way libdave checks it (its group, its epoch,
#     a member's PublicMessage, exactly the queued refs, the committer's
#     credential unchanged) before the new epoch replaces the old; a
#     welcome must name our group, exactly our external sender, and only
#     users we recognise.
#   - A member's media key ratchet is MLS-Exporter("Discord Secure Frames
#     v0", their id as 8 little-endian octets, 16); generation G's key is
#     DeriveTreeSecret(secret, "key", G, 16), the secret moving on by
#     DeriveTreeSecret(secret, "secret", G, 32).
#   - A frame is its ciphertext, an 8-octet AES-128-GCM tag, the 32-bit
#     truncated nonce in ULEB128, the unencrypted ranges (none for Opus), a
#     supplemental size octet and the marker FA FA. The nonce runs from 1
#     in each key domain, its top octet the ratchet generation; the full
#     nonce is eight zeros and the truncated one little-endian. A receiver
#     keeps a replay window (the newest nonce and up to 1000 missing ones),
#     refuses a generation more than 250 ahead, lets an old generation's
#     key go ten seconds after a newer one opens, and keeps the previous
#     epoch's ratchet ten seconds across a transition, newest tried first.
#     The Opus silence frame F8 FF FE passes in either direction as itself.

# ------------------------------------------------------------ constants

(def dave-protocol-version "The DAVE protocol version this lane speaks: 0 is refused with 4017." 1)
(def dave-cipher-suite "MLS ciphersuite DAVE v1 runs on: P-256, AES-128-GCM, SHA-256, ECDSA P-256." 2)
(def dave-media-key-label "The exporter label a member's media key ratchet is drawn with." "Discord Secure Frames v0")
(def dave-retained-commits "Outbound commits kept, each with the state it makes: the gateway may pick any." 16)
(def dave-tag-bytes "The truncated AES-128-GCM tag a frame carries." 8)
(def dave-marker "The two octets every encrypted frame ends in." "\xFA\xFA")
(def dave-generation-shift "The truncated nonce's top octet is the ratchet generation." 24)
(def dave-max-generation-gap "How far past the newest generation a frame may claim." 250)
(def dave-max-missing-nonces "How many skipped nonces the replay window remembers." 1000)
(def dave-cryptor-expiry-ms "How long an older generation's key stays once a newer one opened." 10000)
(def dave-transition-ms "How long the previous epoch's ratchet keeps opening frames after a transition." 10000)
(def dave-max-frames-per-second "The most frames a second a ratchet's lifetime allows: 50 of audio, 2x60 of video." 170)
(def opus-silence-frame "The frame a Discord client sends to say it has stopped; DAVE lets it through as itself." "\xF8\xFF\xFE")

(defn- dave-now [] (util/now-ms))

# ------------------------------------------------------------ ids

(defn dave-user-u64
  "The Discord id in the decimal string ID as an unsigned 64-bit integer."
  [id]
  (int/u64 (string id)))

(defn dave-id-octets
  "The decimal id ID as 8 octets, big-endian (:be) or little-endian (:le)."
  [id order]
  (string (int/to-bytes (dave-user-u64 id) order)))

(defn dave-octets-id
  "Eight big-endian octets as the decimal id they spell, or nil."
  [octets]
  (when (= 8 (length octets))
    (string (reduce (fn [acc b] (+ (* acc (int/u64 256)) b)) (int/u64 0) octets))))

# ------------------------------------------------------------ the session

(defn make-dave-session
  "A DAVE session, its signature key in memory for the life of the session
  (libdave's transient key: no persisted key is asked for)."
  []
  @{:version 0 :group-id nil :self-user-id nil :signature nil :external-sender nil
    :recognized @{} :current nil :pending nil :leaf nil :leaf-priv nil
    :key-package nil :init-priv nil :with-proposals nil :queue @[] :outbound @[] :roster @{}})

(defn- dave-suite [] (mls-suite dave-cipher-suite))

(defn- dave-clear-next-epoch [s]
  (put s :outbound @[])
  (put s :with-proposals nil)
  (put s :queue @[]))

(defn- dave-clear-pending [s]
  (put s :pending nil)
  (put s :init-priv nil)
  (put s :key-package nil)
  (put s :leaf-priv nil)
  (put s :leaf nil)
  (dave-clear-next-epoch s))

(defn dave-reset
  "Session S with no group, pending or joined."
  [s]
  (dave-clear-pending s)
  (put s :current nil)
  (put s :version 0)
  (put s :group-id nil)
  s)

(defn- dave-create-pending-group
  "The one-member group proposals land on before a welcome or our own
  commit makes the real one."
  [s]
  (put s :pending nil)
  (dave-clear-next-epoch s)
  (when (and (s :group-id) (s :external-sender) (s :leaf))
    (put s :pending (mls-new-group (dave-suite) (s :group-id) (s :leaf) (s :leaf-priv) (get-in s [:signature 0])
                                   @[(mls-external-senders-extension [(s :external-sender)])]))))

(defn dave-init
  "Start session S over for protocol VERSION in the group of CHANNEL-ID as
  SELF-USER-ID: a fresh leaf, and the pending group once the external
  sender is known."
  [s version channel-id self-user-id]
  (dave-reset s)
  (def cs (dave-suite))
  (put s :self-user-id (string self-user-id))
  (put s :version version)
  (put s :group-id (dave-id-octets channel-id :be))
  (unless (s :signature) (put s :signature (mls-generate-key-pair cs)))
  (def [leaf-priv leaf-pub] (mls-generate-key-pair cs))
  (put s :leaf-priv leaf-priv)
  (put s :leaf (mls-new-leaf-node cs leaf-pub (get-in s [:signature 1])
                                  (mls-basic-credential (dave-id-octets self-user-id :be)) (get-in s [:signature 0])))
  (when (s :external-sender) (dave-create-pending-group s))
  s)

(defn dave-set-external-sender
  "The voice gateway's external sender, OCTETS a marshalled ExternalSender.
  An error when the group already exists."
  [s octets]
  (when (s :current) (error "dave: the external sender cannot change once the group exists"))
  (def sender (mls-decode-external-sender octets))
  (unless (and (s :pending) (= (mls-encode-external-sender sender) (mls-encode-external-sender (s :external-sender))))
    (put s :external-sender sender)
    (when (s :group-id) (dave-create-pending-group s)))
  s)

(defn dave-recognize
  "USER-ID may be added to the group (the gateway's clients_connect)."
  [s user-id]
  (put (s :recognized) (string user-id) true))

(defn dave-forget
  "USER-ID may no longer be added (the gateway's client_disconnect)."
  [s user-id]
  (put (s :recognized) (string user-id) nil))

(defn dave-key-package
  "A fresh key package for this member, marshalled bare: libdave never
  reuses one."
  [s]
  (unless (s :leaf) (error "dave: no leaf node; the session is not initialized"))
  (def cs (dave-suite))
  (def [init-priv init-pub] (mls-generate-key-pair cs))
  (put s :init-priv init-priv)
  (put s :key-package (mls-new-key-package cs init-pub (s :leaf) (get-in s [:signature 0])))
  (mls-encode-key-package (s :key-package)))

(defn- dave-credential-user [credential]
  (when (= 1 (credential :credential-type)) (dave-octets-id (credential :identity))))

(defn- dave-recognized? [s credential]
  (def user (dave-credential-user credential))
  (and user (or (= user (s :self-user-id)) ((s :recognized) user)) true))

(defn- dave-proposal-valid?
  "Whether the unwrapped proposal AC is one libdave lets onto STATE: a
  PublicMessage from the external sender, in STATE's epoch, adding a user
  the lane recognises or removing a member."
  [s ac state]
  (def fc (ac :content))
  (def p (fc :proposal))
  (and (= mls-wire-public (ac :wire))
       (= (fc :epoch) (state :epoch))
       (= 2 (fc :content-type))
       (= 2 (get-in fc [:sender :type]))
       (cond
         (= mls-proposal-add (p :type)) (and (dave-recognized? s (get-in p [:key-package :leaf-node :credential]))
                                             (mls-key-package-valid? (state :suite) (p :key-package)))
         (= mls-proposal-remove (p :type)) (truthy? (mls-tree-leaf (state :tree) (p :removed)))
         false)))

(defn dave-process-proposals
  "OCTETS, a proposals message, worked on this member's queue: the commit
  (and welcome) to send back, or nil when there is nothing to commit or the
  batch is refused -- the queue then as it was."
  [s octets]
  (def base (or (s :pending) (s :current)))
  (unless base (error "dave: proposals arrived with no group, pending or joined"))
  (def r (mls-reader octets))
  (def revoke (case (mls-read-byte r) 0 false 1 true (error "dave: an invalid revoke flag")))
  (var queue (array/slice (s :queue)))
  (var next nil)
  (if revoke
    (let [refs (mls-read-opaques r)]
      (set next (mls-copy-state base))
      (put next :cache @{})
      (var revoked 0)
      (set queue (filter (fn [q] (if (index-of (q :ref) refs) (do (++ revoked) false)
                                   (do (mls-cache-proposal next (q :ac)) true)))
                         queue))
      (unless (= revoked (length refs)) (error "dave: a revocation of an unknown or repeated proposal")))
    (let [messages (mls-read-messages r)]
      (set next (mls-copy-state (or (s :with-proposals) base)))
      (each m messages
        (def ac (mls-unwrap next m))
        (def ref (mls-proposal-ref (ac :bytes)))
        (when (find |(= ref ($ :ref)) queue) (error "dave: a proposal queued twice"))
        (unless (dave-proposal-valid? s ac next) (error "dave: a proposal libdave refuses"))
        (mls-cache-proposal next ac)
        (array/push queue @{:ac ac :ref ref}))))
  (unless (mls-reader-done? r) (error "dave: trailing octets after the proposals"))
  (unless (all |(dave-proposal-valid? s ($ :ac) next) queue) (error "dave: a queued proposal is no longer valid"))
  (put s :with-proposals next)
  (put s :queue queue)
  (unless (empty? queue)
    (def out (mls-commit next (map |($ :ref) queue)))
    (def message (mls-encode-message (out :message)))
    (when (>= (length (s :outbound)) dave-retained-commits) (array/remove (s :outbound) 0))
    (array/push (s :outbound) @{:message message :state (out :state)})
    (string message (if (out :welcome) (mls-encode-welcome (out :welcome)) ""))))

(defn- dave-replace-state
  "STATE made the session's group: its roster, user id -> signature key,
  checked for a repeated identity. => the users who came or went."
  [s state]
  (def roster @{})
  (each [_ leaf] (mls-roster state)
    (def user (or (dave-credential-user (leaf :credential)) (error "dave: a member without a basic credential")))
    (when (roster user) (error "dave: an identity twice in the roster"))
    (put roster user (leaf :signature-key)))
  (def changed @{})
  (eachp [user key] roster (unless (= key ((s :roster) user)) (put changed user key)))
  (eachp [user _] (s :roster) (unless (roster user) (put changed user "")))
  (put s :roster roster)
  (put s :current state)
  changed)

(defn dave-process-commit
  "OCTETS, an MLSMessage commit the gateway announced: :ignored when there
  is no group to apply it to, else [:ok CHANGED] with the roster's changes,
  or an error naming what failed."
  [s octets]
  (if (nil? (s :with-proposals))
    (if (nil? (s :current)) :ignored (error "dave: a commit with no proposals queued"))
    (do
      (def m (mls-decode-message octets))
      (def message (mls-encode-message m))
      (def outbound (find |(= message ($ :message)) (s :outbound)))
      (when (and (nil? (s :current)) (nil? outbound)) (error "dave: a commit before the welcome"))
      (def state (s :with-proposals))
      (unless (and (= mls-wire-public (m :wire-format)) (= (s :group-id) (get-in m [:public-message :content :group-id])))
        (error "dave: a commit for another group"))
      (def ac (mls-unwrap state m))
      (def fc (ac :content))
      (unless (= (fc :epoch) (state :epoch)) (error "dave: a commit for another epoch"))
      (unless (= 3 (fc :content-type)) (error "dave: not a commit"))
      (unless (= 1 (get-in fc [:sender :type])) (error "dave: a commit not from a member"))
      (def refs (seq [p :in (get-in fc [:commit :proposals])]
                  (or (p :ref) (error "dave: a commit carrying a proposal by value"))))
      (unless (= (length (distinct refs)) (length refs)) (error "dave: a commit naming a proposal twice"))
      (unless (deep= (sorted (map |($ :ref) (s :queue))) (sorted refs)) (error "dave: a commit that does not cover the queued proposals"))
      (unless (all |(dave-proposal-valid? s ($ :ac) state) (s :queue)) (error "dave: a commit of an invalid proposal"))
      (def next (if outbound (outbound :state) (mls-process-commit state ac)))
      (when (next :removed) (error "dave: this member was removed"))
      (def committer (get-in fc [:sender :index]))
      (def before (mls-tree-leaf (state :tree) committer))
      (def after (mls-tree-leaf (next :tree) committer))
      (unless (and before after (deep= (before :credential) (after :credential)))
        (error "dave: a commit that changes its committer's credential"))
      (def changed (dave-replace-state s next))
      (dave-clear-pending s)
      [:ok changed])))

(defn dave-process-welcome
  "OCTETS, a bare Welcome: the group joined, [:ok CHANGED], or an error
  naming why not."
  [s octets]
  (unless (and (s :key-package) (s :init-priv) (s :leaf-priv)) (error "dave: no key package to be welcomed with"))
  (unless (s :external-sender) (error "dave: no external sender"))
  (when (s :current) (error "dave: already in a group"))
  (def state (mls-join (mls-decode-welcome octets) (s :key-package) (s :init-priv) (s :leaf-priv) (get-in s [:signature 0])))
  (unless (= (state :group-id) (s :group-id)) (error "dave: a welcome into another group"))
  (def senders (mls-external-senders (state :extensions)))
  (unless (and (= 1 (length senders))
               (= (mls-encode-external-sender (senders 0)) (mls-encode-external-sender (s :external-sender))))
    (error "dave: a welcome naming another external sender"))
  (each [_ leaf] (mls-roster state)
    (unless (dave-recognized? s (leaf :credential)) (error "dave: a welcome naming a user nobody announced")))
  (def changed (dave-replace-state s state))
  (dave-clear-pending s)
  [:ok changed])

(defn dave-joined?
  "Whether session S is in an established group."
  [s]
  (truthy? (s :current)))

(defn dave-epoch-authenticator
  "The current epoch's authenticator, or nil outside a group."
  [s]
  (when-let [st (s :current)] (mls-epoch-authenticator st)))

# ------------------------------------------------------------ key ratchets

(defn dave-key-ratchet
  "USER-ID's media key ratchet in the current group, or nil outside one."
  [s user-id]
  (when-let [st (s :current)]
    (def base (mls-export-secret st dave-media-key-label (dave-id-octets user-id :le) 16))
    @{:domain base :secret base :next 0 :keys @{}}))

(defn dave-ratchet-key
  "RATCHET's key for GENERATION, or nil for one already let go."
  [ratchet generation]
  (or (get-in ratchet [:keys generation])
      (when (>= generation (ratchet :next))
        (while (<= (ratchet :next) generation)
          (def g (ratchet :next))
          (put-in ratchet [:keys g] (mls-derive-tree-secret (ratchet :secret) "key" g 16))
          (put ratchet :secret (mls-derive-tree-secret (ratchet :secret) "secret" g 32))
          (put ratchet :next (inc g)))
        (get-in ratchet [:keys generation]))))

(defn- dave-ratchet-erase [ratchet generation] (put (ratchet :keys) generation nil))

# ------------------------------------------------------------ the frame

(defn leb128
  "N as unsigned LEB128."
  [n]
  (def b @"")
  (var v n)
  (while (>= v 128)
    (buffer/push-byte b (+ 128 (mod v 128)))
    (set v (math/floor (/ v 128))))
  (buffer/push-byte b v)
  (string b))

(defn- read-leb128
  "[VALUE NEXT] of the LEB128 at AT in S, stopping before END; nil when it
  runs off."
  [s at end]
  (var v 0) (var shift 1) (var i at) (var out nil)
  (while (and (nil? out) (< i end) (< shift (math/pow 2 57)))
    (def b (s i))
    (+= v (* shift (band b 127)))
    (set shift (* shift 128))
    (++ i)
    (when (zero? (band b 128)) (set out [v i])))
  out)

(defn- full-nonce
  "The 12-octet AES-GCM nonce of the truncated nonce N: eight zeros, then N
  little-endian."
  [n]
  (string (string/repeat "\0" 8)
          (string/from-bytes ;(seq [i :range [0 4]] (mod (math/floor (/ n (math/pow 256 i))) 256)))))

(defn- wrapped-generation [oldest generation]
  (def remainder (mod oldest 256))
  (+ (* 256 (+ (div oldest 256) (if (< generation remainder) 1 0))) generation))

(defn dave-parse-frame
  "The parts of an encrypted frame -- {:ciphertext :tag :nonce :ranges
  :authenticated} -- or nil when FRAME is not one."
  [frame]
  (def n (length frame))
  (def least (+ dave-tag-bytes 1 2))
  (when (and (>= n least) (= dave-marker (string/slice frame (- n 2))))
    (def supplemental (frame (- n 3)))
    (when (and (<= least supplemental) (<= supplemental n))
      (def start (- n supplemental))
      (def tag (string/slice frame start (+ start dave-tag-bytes)))
      (def end (- n 3))
      (when-let [[nonce at] (read-leb128 frame (+ start dave-tag-bytes) end)]
        (def ranges @[])
        (var i at)
        (var ok true)
        (while (and ok (< i end))
          (def o (read-leb128 frame i end))
          (def z (and o (read-leb128 frame (o 1) end)))
          (if z (do (array/push ranges [(o 0) (z 0)]) (set i (z 1))) (set ok false)))
        (var last-end 0)
        (each [o z] ranges (if (or (< o last-end) (> (+ o z) start)) (set ok false) (set last-end (+ o z))))
        (when (and ok (< nonce 4294967296))
          (def ciphertext @"")
          (def authenticated @"")
          (var at 0)
          (each [o z] ranges
            (buffer/push ciphertext (string/slice frame at o))
            (buffer/push authenticated (string/slice frame o (+ o z)))
            (set at (+ o z)))
          (buffer/push ciphertext (string/slice frame at start))
          @{:ciphertext (string ciphertext) :tag tag :nonce nonce :ranges ranges
            :authenticated (string authenticated) :size start})))))

(defn- dave-reconstruct
  "The frame PARTS describes, PLAINTEXT in its ciphertext's places."
  [parts plaintext]
  (def out @"")
  (var p 0) (var at 0)
  (each [o z] (parts :ranges)
    (buffer/push out (string/slice plaintext p (+ p (- o at))))
    (+= p (- o at))
    (buffer/push out (string/slice (parts :authenticated-frame) o (+ o z)))
    (set at (+ o z)))
  (buffer/push out (string/slice plaintext p))
  (string out))

# ------------------------------------------------------------ encrypting

(defn make-dave-encryptor
  "An encryptor with no ratchet: it refuses until one is set, and passes
  frames through as they are while PASSTHROUGH."
  []
  @{:ratchet nil :domain nil :nonce 0 :generation 0 :key nil :passthrough true})

(defn dave-encryptor-set-ratchet
  "RATCHET this encryptor's: a new key domain starts the nonce over, the
  same one keeps counting."
  [e ratchet]
  (when (and ratchet (not= (ratchet :domain) (e :domain)))
    (put e :domain (ratchet :domain))
    (put e :generation 0)
    (put e :nonce 0))
  (put e :ratchet ratchet)
  (put e :key nil)
  e)

(defn dave-encryptor-passthrough
  "Frames through E as they are (true), or encrypted (false)."
  [e on]
  (put e :passthrough on)
  e)

(defn dave-encrypt
  "FRAME, an Opus frame, as a DAVE frame -- or nil without a ratchet."
  [e frame]
  (cond
    (e :passthrough) (string frame)
    (nil? (e :ratchet)) nil
    (do
      (def nonce (mod (inc (e :nonce)) 4294967296))
      (put e :nonce nonce)
      (def generation (wrapped-generation (e :generation) (math/floor (/ nonce 16777216))))
      (when (or (not= generation (e :generation)) (nil? (e :key)))
        (put e :generation generation)
        (put e :key (dave-ratchet-key (e :ratchet) generation)))
      (def sealed (sys/aead-seal :aes-128-gcm (e :key) (full-nonce nonce) "" frame dave-tag-bytes))
      (def nonce-octets (leb128 nonce))
      (string sealed nonce-octets (string/from-bytes (+ dave-tag-bytes 1 2 (length nonce-octets))) dave-marker))))

# ------------------------------------------------------------ decrypting

(defn- make-cryptor-manager [ratchet now]
  @{:ratchet ratchet :created now :expiry math/inf :oldest 0 :newest 0 :newest-nonce nil
    :missing @[] :cryptors @{}})

(defn- big-nonce [generation nonce] (+ (* generation 16777216) (mod nonce 16777216)))

(defn- manager-cleanup [m now]
  (eachp [g c] (table/clone (m :cryptors)) (when (< (c :expiry) now) (put (m :cryptors) g nil)))
  (while (and (< (m :oldest) (m :newest)) (nil? ((m :cryptors) (m :oldest))))
    (dave-ratchet-erase (m :ratchet) (m :oldest))
    (put m :oldest (inc (m :oldest)))))

(defn- manager-key [m generation now]
  (manager-cleanup m now)
  (def lifetime-generations (math/floor (/ (* dave-max-frames-per-second (math/floor (/ (- now (m :created)) 1000)))
                                           16777216)))
  (unless (or (< generation (m :oldest)) (> generation (+ (m :newest) dave-max-generation-gap))
              (> generation lifetime-generations))
    (or (get-in m [:cryptors generation :key])
        (when-let [key (dave-ratchet-key (m :ratchet) generation)]
          (put-in m [:cryptors generation] @{:key key :expiry (if (< generation (m :newest)) (+ now dave-cryptor-expiry-ms) math/inf)})
          key))))

(defn- manager-nonce-ok? [m generation nonce]
  (def expected (if (m :newest-nonce) (inc (m :newest-nonce)) 0))
  (def big (big-nonce generation nonce))
  (or (>= big expected) (truthy? (index-of big (m :missing)))))

(defn- manager-success [m generation nonce now]
  (def expected (if (m :newest-nonce) (inc (m :newest-nonce)) 0))
  (def big (big-nonce generation nonce))
  (if (>= big expected)
    (do
      (def skipped (min (- big expected) dave-max-missing-nonces))
      (while (and (not (empty? (m :missing))) (> (+ (length (m :missing)) skipped) dave-max-missing-nonces))
        (array/remove (m :missing) 0))
      (for i (- big skipped) big (array/push (m :missing) i))
      (put m :newest-nonce big))
    (when-let [at (index-of big (m :missing))] (array/remove (m :missing) at)))
  (when (and (> generation (m :newest)) ((m :cryptors) generation))
    (put m :newest generation)
    (eachp [g c] (m :cryptors)
      (when (< g generation) (put c :expiry (min (c :expiry) (+ now dave-cryptor-expiry-ms)))))))

(defn make-dave-decryptor
  "A decryptor with no ratchet yet: frames open only once one is armed."
  []
  @{:managers @[] :passthrough-until 0})

(defn dave-decryptor-transition
  "Arm D with RATCHET: older ratchets keep opening frames for EXPIRY-MS
  (ten seconds by default); a ratchet of a key domain D already holds is
  ignored."
  [d ratchet &opt expiry-ms]
  (def now (dave-now))
  (def managers (d :managers))
  (while (and (not (empty? managers)) (< ((first managers) :expiry) now)) (array/remove managers 0))
  (unless (and ratchet (find |(= (ratchet :domain) (get-in $ [:ratchet :domain])) managers))
    (def until (+ now (or expiry-ms dave-transition-ms)))
    (each m managers (put m :expiry (min (m :expiry) until)))
    (when ratchet (array/push managers (make-cryptor-manager ratchet now))))
  d)

(defn dave-decryptor-passthrough
  "Let unencrypted frames through D for good (true), or for at most
  EXPIRY-MS more (false)."
  [d on &opt expiry-ms]
  (put d :passthrough-until (if on math/inf (min (d :passthrough-until) (+ (dave-now) (or expiry-ms dave-transition-ms)))))
  d)

(defn dave-decrypt
  "FRAME opened: the Opus frame, or nil when it is not ours to open."
  [d frame]
  (def now (dave-now))
  (if (= frame opus-silence-frame)
    frame
    (do
      (def managers (d :managers))
      (while (and (not (empty? managers)) (< ((first managers) :expiry) now)) (array/remove managers 0))
      (def parts (dave-parse-frame frame))
      (cond
        (nil? parts) (when (> (d :passthrough-until) now) (string frame))
        (do
          (put parts :authenticated-frame frame)
          (var out nil)
          (var i (dec (length managers)))
          (while (and (nil? out) (>= i 0))
            (def m (managers i))
            (def generation (wrapped-generation (m :oldest) (math/floor (/ (parts :nonce) 16777216))))
            (when (manager-nonce-ok? m generation (parts :nonce))
              (when-let [key (manager-key m generation now)
                         plain (sys/aead-open :aes-128-gcm key (full-nonce (parts :nonce)) (parts :authenticated)
                                              (string (parts :ciphertext) (parts :tag)) dave-tag-bytes)]
                (manager-success m generation (parts :nonce) now)
                (set out (dave-reconstruct parts (string plain)))))
            (-- i))
          out)))))
