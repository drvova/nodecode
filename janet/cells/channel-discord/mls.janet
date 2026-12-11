# channel-discord/mls.janet -- the part of MLS (RFC 9420) and HPKE (RFC 9180)
# Discord voice's end-to-end encryption (DAVE) runs on.
#
# SPDX-License-Identifier: MIT
#
# Upstream (rooms/nodecode-channel-discord, dave.lisp) binds Discord's
# libdave, a C++ build of mlspp, and fetches it per machine. This port has
# no foreign library to load, so the group key agreement is here, in Janet,
# over the primitives native/ncsys.c takes from OpenSSL (sys/ec-*, sys/hkdf-*,
# sys/aead-*, sys/hmac): the TLS presentation codec, HPKE base mode, the
# ratchet tree with its tree and parent hashes, TreeKEM's update paths, the
# key schedule and transcript hashes, key packages, PublicMessage framing,
# proposals (add, update, remove, group context extensions), commits,
# welcomes and the exporter. What DAVE never sends is not here:
# PrivateMessage and the secret tree (its handshakes are all
# PublicMessage), ReInit, external commits and branch/reinit PSKs are
# refused by name. Pre-shared keys (external and resumption, as RFC 9420
# §8.4 combines them) are here though DAVE uses none: the interoperability
# vectors that exercise commits and welcomes carry them.
# libdave's checks of its own (who may be added, the one external sender)
# are dave.janet's.
#
# Cipher suites 1 (X25519, AES-128-GCM, SHA-256, Ed25519), 2 (P-256,
# AES-128-GCM, SHA-256, P-256 -- the one DAVE v1 uses) and 3 (X25519,
# ChaCha20-Poly1305, SHA-256, Ed25519). test/test-mls.janet checks it all
# against the MLS working group's interoperability vectors.
#
# Values are tables keyed as the RFC names the fields (kebab-case); octet
# strings are Janet strings. Errors are raised as strings beginning "mls: ".

# ------------------------------------------------------------ errors

(defn- mls-fail [& parts] (error (string "mls: " ;parts)))

# ------------------------------------------------------------ the TLS codec (RFC 9420 §2.1)

(defn- mls-push-int [b v width]
  (var i (dec width))
  (while (>= i 0)
    (buffer/push-byte b (mod (math/floor (/ v (math/pow 2 (* 8 i)))) 256))
    (-- i))
  b)

(defn- mls-w8 [b v] (buffer/push-byte b v))
(defn- mls-w16 [b v] (mls-push-int b v 2))
(defn- mls-w32 [b v] (mls-push-int b v 4))
(defn- mls-w64 [b v] (mls-push-int b (math/floor (/ v 4294967296)) 4) (mls-push-int b (mod v 4294967296) 4))

(defn mls-varint
  "N as MLS's variable-length integer (RFC 9420 §2.1.2): 1, 2 or 4 octets."
  [n]
  (cond (< n 64) (string/from-bytes n)
        (< n 16384) (string (mls-push-int @"" (+ n 0x4000) 2))
        (< n 1073741824) (string (mls-push-int @"" (+ n 0x80000000) 4))
        (mls-fail "a length past 2^30")))

(defn- mls-wv
  "Push BYTES on B as opaque<V>."
  [b bytes]
  (buffer/push b (mls-varint (length bytes)) bytes))

(defn- mls-wvec
  "Push ITEMS on B as a vector<V>, each written by (WRITE buf item)."
  [b items write]
  (def inner @"")
  (each item items (write inner item))
  (mls-wv b inner))

(defn- mls-wopt
  "Push X on B as optional<T>, written by (WRITE buf x) when present."
  [b x write]
  (if (nil? x) (mls-w8 b 0) (do (mls-w8 b 1) (write b x))))

(defn mls-reader
  "A cursor over the octets S."
  [s]
  @{:s (string s) :i 0})

(defn- mls-need [r n]
  (when (> (+ (r :i) n) (length (r :s))) (mls-fail "truncated input"))
  (def at (r :i))
  (put r :i (+ at n))
  at)

(defn- mls-r8 [r] (get (r :s) (mls-need r 1)))
(defn- mls-rint [r width]
  (def at (mls-need r width))
  (var v 0)
  (for i 0 width (set v (+ (* v 256) (get (r :s) (+ at i)))))
  v)
(defn- mls-r16 [r] (mls-rint r 2))
(defn- mls-r32 [r] (mls-rint r 4))
(defn- mls-r64 [r] (mls-rint r 8))
(defn- mls-rraw [r n] (def at (mls-need r n)) (string/slice (r :s) at (+ at n)))

(defn- mls-rvarint [r]
  (def first (mls-r8 r))
  (def prefix (brshift first 6))
  (def v (case prefix
           0 first
           1 (+ (* (band first 0x3f) 256) (mls-r8 r))
           2 (let [rest (mls-rint r 3)] (+ (* (band first 0x3f) 16777216) rest))
           (mls-fail "an invalid variable-length integer")))
  # The shortest encoding only (RFC 9420 §2.1.2).
  (when (or (and (= prefix 1) (< v 64)) (and (= prefix 2) (< v 16384)))
    (mls-fail "a variable-length integer not minimally encoded"))
  v)

(defn- mls-rv [r] (mls-rraw r (mls-rvarint r)))

(defn- mls-rvec
  "A vector<V> read item by item with (READ sub-reader)."
  [r read]
  (def sub (mls-reader (mls-rv r)))
  (def out @[])
  (while (< (sub :i) (length (sub :s))) (array/push out (read sub)))
  out)

(defn- mls-ropt [r read]
  (case (mls-r8 r) 0 nil 1 (read r) (mls-fail "an invalid optional")))

(defn- mls-done [r what]
  (unless (= (r :i) (length (r :s))) (mls-fail what " has trailing octets"))
  r)

(defmacro- mls-rec
  "A table of the KEY VALUE pairs, the values evaluated in order: a reader's
  fields come off the wire in sequence (a table literal's order is not
  its source order)."
  [& kvs]
  (def t (gensym))
  ~(let [,t @{}] ,;(map (fn [[k v]] ~(put ,t ,k ,v)) (partition 2 kvs)) ,t))

(defn- mls-bytes-of [write x] (string (write @"" x)))

(defn- mls-u16s [b vs] (mls-wvec b vs mls-w16))
(defn- mls-r-u16s [r] (mls-rvec r mls-r16))

# ------------------------------------------------------------ cipher suites (RFC 9420 §5.1, §17.1)

(def mls-suites
  "The cipher suites this MLS speaks, by id."
  {1 {:id 1 :kem :x25519 :kem-id 0x0020 :npk 32 :nsk 32 :ndh 32 :aead :aes-128-gcm :aead-id 0x0001
      :nk 16 :nn 12 :nh 32 :sig :ed25519}
   2 {:id 2 :kem :p256 :kem-id 0x0010 :npk 65 :nsk 32 :ndh 32 :aead :aes-128-gcm :aead-id 0x0001
      :nk 16 :nn 12 :nh 32 :sig :p256}
   3 {:id 3 :kem :x25519 :kem-id 0x0020 :npk 32 :nsk 32 :ndh 32 :aead :chacha20-poly1305 :aead-id 0x0003
      :nk 32 :nn 12 :nh 32 :sig :ed25519}})

(defn mls-suite
  "The cipher suite with ID, or an error naming it."
  [id]
  (or (mls-suites id) (mls-fail "cipher suite " id " is not supported")))

(defn mls-hash "SHA-256: every suite here hashes with it." [data] (sys/sha256 data))
(defn mls-mac "HMAC-SHA-256." [key data] (sys/hmac :sha256 key data))
(defn- mls-zeros [n] (string/repeat "\0" n))

# ------------------------------------------------------------ HPKE (RFC 9180), base mode, one shot

(defn- mls-i2osp [v n] (string (mls-push-int @"" v n)))

(def- mls-p256-order
  (string/from-bytes 0xff 0xff 0xff 0xff 0x00 0x00 0x00 0x00 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff
                     0xbc 0xe6 0xfa 0xad 0xa7 0x17 0x9e 0x84 0xf3 0xb9 0xca 0xc2 0xfc 0x63 0x25 0x51))

(defn- mls-kem-suite-id [cs] (string "KEM" (mls-i2osp (cs :kem-id) 2)))
(defn- mls-hpke-suite-id [cs] (string "HPKE" (mls-i2osp (cs :kem-id) 2) (mls-i2osp 1 2) (mls-i2osp (cs :aead-id) 2)))

(defn- mls-labeled-extract [sid salt lbl ikm]
  (sys/hkdf-extract :sha256 salt (string "HPKE-v1" sid lbl ikm)))

(defn- mls-labeled-expand [sid prk lbl info len]
  (sys/hkdf-expand :sha256 prk (string (mls-i2osp len 2) "HPKE-v1" sid lbl info) len))

(defn mls-derive-key-pair
  "[PRIVATE PUBLIC]: the KEM key pair IKM derives in suite CS (RFC 9180
  §7.1.3: rejection sampling on P-256, the clamped expansion on X25519)."
  [cs ikm]
  (def sid (mls-kem-suite-id cs))
  (def prk (mls-labeled-extract sid "" "dkp_prk" ikm))
  (if (= :p256 (cs :kem))
    (do
      (var sk nil)
      (var counter 0)
      (while (nil? sk)
        (when (> counter 255) (mls-fail "DeriveKeyPair found no key"))
        (def candidate (string (mls-labeled-expand sid prk "candidate" (string/from-bytes counter) 32)))
        (when (and (not= candidate (mls-zeros 32)) (< candidate mls-p256-order)) (set sk candidate))
        (++ counter))
      [sk (sys/ec-public :p256 sk)])
    (let [sk (string (mls-labeled-expand sid prk "sk" "" 32))]
      [sk (sys/ec-public (cs :kem) sk)])))

(defn mls-generate-key-pair
  "[PRIVATE PUBLIC]: a fresh KEM key pair in suite CS."
  [cs]
  (sys/ec-generate (cs :kem)))

(defn- mls-extract-and-expand [cs mls-dh kem-context]
  (def sid (mls-kem-suite-id cs))
  (mls-labeled-expand sid (mls-labeled-extract sid "" "eae_prk" mls-dh) "shared_secret" kem-context 32))

(defn- mls-dh [cs sk pk]
  (or (sys/ec-dh (cs :kem) sk pk) (mls-fail "a public key that is no point of the suite's curve")))

(defn- mls-key-schedule-base [cs shared info]
  (def sid (mls-hpke-suite-id cs))
  (def ctx (string "\0" (mls-labeled-extract sid "" "psk_id_hash" "") (mls-labeled-extract sid "" "info_hash" info)))
  (def secret (mls-labeled-extract sid shared "secret" ""))
  [(string (mls-labeled-expand sid secret "key" ctx (cs :nk))) (string (mls-labeled-expand sid secret "base_nonce" ctx (cs :nn)))])

(defn mls-seal-base
  "[ENC CIPHERTEXT]: PLAINTEXT sealed to the public key PK under INFO and AAD
  (HPKE SealBase). EPHEMERAL, [sk pk], fixes the encapsulation (tests)."
  [cs pk info aad plaintext &opt ephemeral]
  (def [ske pke] (or ephemeral (mls-generate-key-pair cs)))
  (def shared (mls-extract-and-expand cs (mls-dh cs ske pk) (string pke pk)))
  (def [key nonce] (mls-key-schedule-base cs shared info))
  [pke (string (sys/aead-seal (cs :aead) key nonce aad plaintext))])

(defn mls-open-base
  "The plaintext ENC and CIPHERTEXT seal to the holder of SK, or nil when
  they do not open (HPKE OpenBase)."
  [cs enc sk info aad ciphertext]
  (when-let [secret (sys/ec-dh (cs :kem) sk enc)]
    (def shared (mls-extract-and-expand cs secret (string enc (sys/ec-public (cs :kem) sk))))
    (def [key nonce] (mls-key-schedule-base cs shared info))
    (when-let [pt (sys/aead-open (cs :aead) key nonce aad ciphertext)] (string pt))))

# ------------------------------------------------------------ labeled primitives (RFC 9420 §5, §8)

(defn mls-expand-with-label
  "ExpandWithLabel(SECRET, LABEL, CONTEXT, LENGTH)."
  [secret lbl context len]
  (def info @"")
  (mls-w16 info len)
  (mls-wv info (string "MLS 1.0 " lbl))
  (mls-wv info context)
  (string (sys/hkdf-expand :sha256 secret info len)))

(defn mls-derive-secret "DeriveSecret(SECRET, LABEL)." [cs secret lbl] (mls-expand-with-label secret lbl "" (cs :nh)))

(defn mls-derive-tree-secret
  "DeriveTreeSecret(SECRET, LABEL, GENERATION, LENGTH)."
  [secret lbl generation len]
  (mls-expand-with-label secret lbl (mls-i2osp generation 4) len))

(defn mls-extract "KDF.Extract(SALT, IKM)." [salt ikm] (string (sys/hkdf-extract :sha256 salt ikm)))

(defn mls-ref-hash
  "RefHash(LABEL, VALUE)."
  [lbl value]
  (def b @"")
  (mls-wv b lbl)
  (mls-wv b value)
  (mls-hash b))

(defn- mls-sign-content [lbl content]
  (def b @"")
  (mls-wv b (string "MLS 1.0 " lbl))
  (mls-wv b content)
  b)

(defn mls-sign-with-label "SignWithLabel(KEY, LABEL, CONTENT)." [cs key lbl content]
  (string (sys/ec-sign (cs :sig) key (mls-sign-content lbl content))))

(defn mls-verify-with-label "VerifyWithLabel(PUB, LABEL, CONTENT, SIGNATURE)." [cs pub lbl content signature]
  (sys/ec-verify (cs :sig) pub (mls-sign-content lbl content) signature))

(defn- mls-encrypt-context [lbl context]
  (def b @"")
  (mls-wv b (string "MLS 1.0 " lbl))
  (mls-wv b context)
  (string b))

(defn mls-encrypt-with-label
  "[KEM-OUTPUT CIPHERTEXT]: EncryptWithLabel(PUB, LABEL, CONTEXT, PLAINTEXT)."
  [cs pub lbl context plaintext &opt ephemeral]
  (mls-seal-base cs pub (mls-encrypt-context lbl context) "" plaintext ephemeral))

(defn mls-decrypt-with-label
  "DecryptWithLabel(PRIV, LABEL, CONTEXT, KEM-OUTPUT, CIPHERTEXT), or nil."
  [cs priv lbl context kem-output ciphertext]
  (mls-open-base cs kem-output priv (mls-encrypt-context lbl context) "" ciphertext))

# ------------------------------------------------------------ objects: credentials, leaves, key packages

(def mls-credential-basic 1)
(def mls-ext-ratchet-tree 2)
(def mls-ext-required-capabilities 3)
(def mls-ext-external-senders 5)
(def mls-default-extension-types "Extensions every client supports without listing them (RFC 9420 §7.2)." [1 2 3 4 5])

(defn- mls-w-credential [b c]
  (mls-w16 b (c :credential-type))
  (case (c :credential-type)
    1 (mls-wv b (c :identity))
    2 (mls-wvec b (c :certificates) mls-wv)
    (mls-fail "credential type " (c :credential-type) " is not supported")))

(defn- mls-r-credential [r]
  (def t (mls-r16 r))
  (case t
    1 @{:credential-type 1 :identity (mls-rv r)}
    2 @{:credential-type 2 :certificates (mls-rvec r mls-rv)}
    (mls-fail "credential type " t " is not supported")))

(defn- mls-w-capabilities [b c]
  (mls-u16s b (c :versions)) (mls-u16s b (c :cipher-suites)) (mls-u16s b (c :extensions))
  (mls-u16s b (c :proposals)) (mls-u16s b (c :credentials)))

(defn- mls-r-capabilities [r]
  (mls-rec :versions (mls-r-u16s r) :cipher-suites (mls-r-u16s r) :extensions (mls-r-u16s r)
    :proposals (mls-r-u16s r) :credentials (mls-r-u16s r)))

(defn- mls-w-extension [b [t data]] (mls-w16 b t) (mls-wv b data))
(defn- mls-r-extension [r] [(mls-r16 r) (mls-rv r)])

(defn mls-extension-data
  "The data of the extension of TYPE among EXTENSIONS, or nil."
  [extensions t]
  (when-let [e (find |(= t ($ 0)) (or extensions []))] (e 1)))

(def mls-lifetime-unbounded "Lifetime not_before 0, not_after 2^64-1: what DAVE's gateway asks of a key package." (string (mls-zeros 8) (string/repeat "\xff" 8)))

(defn- mls-w-leaf-body [b leaf]
  (mls-wv b (leaf :encryption-key))
  (mls-wv b (leaf :signature-key))
  (mls-w-credential b (leaf :credential))
  (mls-w-capabilities b (leaf :capabilities))
  (mls-w8 b (leaf :source))
  (case (leaf :source)
    1 (buffer/push b (leaf :lifetime))
    2 nil
    3 (mls-wv b (leaf :parent-hash))
    (mls-fail "leaf node source " (leaf :source)))
  (mls-wvec b (leaf :extensions) mls-w-extension))

(defn mls-w-leaf-node [b leaf] (mls-w-leaf-body b leaf) (mls-wv b (leaf :signature)))

(defn- mls-r-leaf-node [r]
  (def leaf (mls-rec :encryption-key (mls-rv r) :signature-key (mls-rv r) :credential (mls-r-credential r)
              :capabilities (mls-r-capabilities r) :source (mls-r8 r)))
  (case (leaf :source)
    1 (put leaf :lifetime (mls-rraw r 16))
    2 nil
    3 (put leaf :parent-hash (mls-rv r))
    (mls-fail "leaf node source " (leaf :source)))
  (put leaf :extensions (mls-rvec r mls-r-extension))
  (put leaf :signature (mls-rv r))
  leaf)

(defn mls-leaf-node-tbs
  "LeafNodeTBS of LEAF: its body, and for an update or commit leaf the group
  it is in and its index."
  [leaf &opt group-id index]
  (def b (mls-w-leaf-body @"" leaf))
  (when (index-of (leaf :source) [2 3])
    (mls-wv b (or group-id (mls-fail "a commit leaf signs its group id")))
    (mls-w32 b index))
  (string b))

(defn mls-sign-leaf-node
  "LEAF signed with KEY (for an update or commit leaf, in GROUP-ID at INDEX)."
  [cs leaf key &opt group-id index]
  (put leaf :signature (mls-sign-with-label cs key "LeafNodeTBS" (mls-leaf-node-tbs leaf group-id index))))

(defn mls-leaf-node-valid?
  "Whether LEAF's signature verifies and its own capabilities cover it."
  [cs leaf &opt group-id index]
  (and (mls-verify-with-label cs (leaf :signature-key) "LeafNodeTBS" (mls-leaf-node-tbs leaf group-id index) (leaf :signature))
       (index-of (get-in leaf [:credential :credential-type]) (get-in leaf [:capabilities :credentials]))
       (index-of (cs :id) (get-in leaf [:capabilities :cipher-suites]))
       (all |(or (index-of ($ 0) mls-default-extension-types) (index-of ($ 0) (get-in leaf [:capabilities :extensions])))
            (leaf :extensions))))

(defn- mls-w-key-package-body [b kp]
  (mls-w16 b (kp :version)) (mls-w16 b (kp :cipher-suite)) (mls-wv b (kp :init-key))
  (mls-w-leaf-node b (kp :leaf-node)) (mls-wvec b (kp :extensions) mls-w-extension))

(defn mls-w-key-package [b kp] (mls-w-key-package-body b kp) (mls-wv b (kp :signature)))

(defn mls-r-key-package [r]
  (mls-rec :version (mls-r16 r) :cipher-suite (mls-r16 r) :init-key (mls-rv r) :leaf-node (mls-r-leaf-node r)
    :extensions (mls-rvec r mls-r-extension) :signature (mls-rv r)))

(defn mls-encode-key-package "KP's octets." [kp] (mls-bytes-of mls-w-key-package kp))
(defn mls-decode-key-package "The KeyPackage in octets S." [s] (def r (mls-reader s)) (def kp (mls-r-key-package r)) (mls-done r "a key package") kp)

(defn mls-key-package-ref "KeyPackageRef of KP." [kp] (mls-ref-hash "MLS 1.0 KeyPackage Reference" (mls-encode-key-package kp)))

(defn mls-key-package-valid?
  "Whether KP is a well-signed key package for suite CS (RFC 9420 §10.1)."
  [cs kp]
  (and (= 1 (kp :version)) (= (cs :id) (kp :cipher-suite))
       (= 1 (get-in kp [:leaf-node :source]))
       (not= (kp :init-key) (get-in kp [:leaf-node :encryption-key]))
       (mls-leaf-node-valid? cs (kp :leaf-node))
       (mls-verify-with-label cs (get-in kp [:leaf-node :signature-key]) "KeyPackageTBS"
                          (mls-bytes-of mls-w-key-package-body kp) (kp :signature))))

(defn mls-basic-credential "A basic credential naming IDENTITY." [identity] @{:credential-type 1 :identity identity})

(defn mls-new-leaf-node
  "A key_package leaf: ENCRYPTION and SIGNATURE public keys, CREDENTIAL, the
  capabilities DAVE declares (MLS 1.0, CS, basic credentials), an unbounded
  lifetime, no extensions; signed with SIGNATURE-PRIV."
  [cs encryption signature credential signature-priv]
  (def leaf @{:encryption-key encryption :signature-key signature :credential credential
              :capabilities @{:versions @[1] :cipher-suites @[(cs :id)] :extensions @[] :proposals @[]
                              :credentials @[mls-credential-basic]}
              :source 1 :lifetime mls-lifetime-unbounded :extensions @[]})
  (mls-sign-leaf-node cs leaf signature-priv))

(defn mls-new-key-package
  "A KeyPackage for LEAF with the init key INIT-PUB, signed with SIGNATURE-PRIV."
  [cs init-pub leaf signature-priv]
  (def kp @{:version 1 :cipher-suite (cs :id) :init-key init-pub :leaf-node leaf :extensions @[]})
  (put kp :signature (mls-sign-with-label cs signature-priv "KeyPackageTBS" (mls-bytes-of mls-w-key-package-body kp))))

(defn- mls-w-external-sender [b s] (mls-wv b (s :signature-key)) (mls-w-credential b (s :credential)))
(defn- mls-r-external-sender [r] (mls-rec :signature-key (mls-rv r) :credential (mls-r-credential r)))

(defn mls-decode-external-sender "The ExternalSender in octets S." [s]
  (def r (mls-reader s)) (def x (mls-r-external-sender r)) (mls-done r "an external sender") x)
(defn mls-encode-external-sender "S's octets." [s] (mls-bytes-of mls-w-external-sender s))
(defn mls-external-senders-extension "The external_senders extension listing SENDERS." [senders]
  [mls-ext-external-senders (string (mls-wvec @"" senders mls-w-external-sender))])
(defn mls-external-senders
  "The external senders the group context EXTENSIONS lists."
  [extensions]
  (if-let [data (mls-extension-data extensions mls-ext-external-senders)]
    (let [r (mls-reader data) out (mls-rvec r mls-r-external-sender)] (mls-done r "external_senders") out)
    @[]))

# ------------------------------------------------------------ tree math (RFC 9420 Appendix C)

(defn- mls-log2 [x] (var k 0) (while (<= (blshift 1 (inc k)) x) (++ k)) k)
(defn mls-level [x] (var k 0) (while (= 1 (band (brshift x k) 1)) (++ k)) k)
(defn mls-node-width [n] (if (zero? n) 0 (inc (* 2 (dec n)))))
(defn mls-root [n] (dec (blshift 1 (mls-log2 (mls-node-width n)))))
(defn mls-left [x] (def k (mls-level x)) (when (zero? k) (mls-fail "a leaf has no children")) (bxor x (blshift 1 (dec k))))
(defn mls-right [x] (def k (mls-level x)) (when (zero? k) (mls-fail "a leaf has no children")) (bxor x (blshift 3 (dec k))))
(defn mls-parent [x]
  (def k (mls-level x))
  (def b (band (brshift x (inc k)) 1))
  (bxor (bor x (blshift 1 k)) (blshift b (inc k))))
(defn mls-sibling [x] (def p (mls-parent x)) (if (< x p) (mls-right p) (mls-left p)))
(defn mls-direct-path [x n]
  (def r (mls-root n))
  (def out @[])
  (var y x)
  (while (not= y r) (set y (mls-parent y)) (array/push out y))
  out)
(defn mls-copath [x n]
  (if (= x (mls-root n)) @[]
    (let [d (array/insert (mls-direct-path x n) 0 x)]
      (array/pop d)
      (map mls-sibling d))))
(defn- mls-in-subtree? [x of]
  # Whether node X lies in the subtree under node OF.
  (def k (mls-level of))
  (and (>= x (- of (dec (blshift 1 k)))) (<= x (+ of (dec (blshift 1 k))))))

# ------------------------------------------------------------ the ratchet tree

(defn mls-tree-leaves "How many leaves TREE has room for." [tree] (div (inc (length (tree :nodes))) 2))
(defn mls-tree-node "Node X of TREE, or nil when blank." [tree x] (get (tree :nodes) x))
(defn mls-tree-leaf "The LeafNode at leaf index I, or nil." [tree i] (when-let [n (mls-tree-node tree (* 2 i))] (n :leaf)))

(defn- mls-w-parent-node [b p] (mls-wv b (p :encryption-key)) (mls-wv b (p :parent-hash)) (mls-wvec b (p :unmerged-leaves) mls-w32))
(defn- mls-r-parent-node [r] (mls-rec :encryption-key (mls-rv r) :parent-hash (mls-rv r) :unmerged-leaves (mls-rvec r mls-r32)))

(defn- mls-w-node [b node]
  (if (node :leaf) (do (mls-w8 b 1) (mls-w-leaf-node b (node :leaf))) (do (mls-w8 b 2) (mls-w-parent-node b (node :parent)))))
(defn- mls-r-node [r]
  (case (mls-r8 r) 1 @{:leaf (mls-r-leaf-node r)} 2 @{:parent (mls-r-parent-node r)} (mls-fail "an invalid node type")))

(defn mls-encode-tree
  "TREE as a ratchet_tree: trailing blank nodes left off."
  [tree]
  (def nodes (tree :nodes))
  (var last-set (dec (length nodes)))
  (while (and (>= last-set 0) (nil? (nodes last-set))) (-- last-set))
  (string (mls-wvec @"" (slice nodes 0 (inc last-set)) |(mls-wopt $0 $1 mls-w-node))))

(defn mls-decode-tree
  "The ratchet tree in octets S, extended to its full width."
  [s]
  (def r (mls-reader s))
  (def nodes (mls-rvec r |(mls-ropt $ mls-r-node)))
  (mls-done r "a ratchet tree")
  (when (or (empty? nodes) (nil? (last nodes))) (mls-fail "a ratchet tree must end in a non-blank node"))
  (when (even? (length nodes)) (mls-fail "a ratchet tree has an odd number of nodes"))
  (var width 1)
  (while (< width (length nodes)) (set width (inc (* 2 width))))
  (array/concat nodes (array/new-filled (- width (length nodes)) nil))
  (each i (range 0 (length nodes) 2)
    (when-let [n (nodes i)] (unless (n :leaf) (mls-fail "a parent node at leaf position " i))))
  (each i (range 1 (length nodes) 2)
    (when-let [n (nodes i)] (unless (n :parent) (mls-fail "a leaf node at parent position " i))))
  @{:nodes nodes})

(defn mls-copy-tree
  "A deep copy of TREE, private keys included."
  [tree]
  (defn copy-node [n]
    (when n
      (if (n :leaf) @{:leaf (n :leaf)}
        @{:parent @{:encryption-key (get-in n [:parent :encryption-key]) :parent-hash (get-in n [:parent :parent-hash])
                    :unmerged-leaves (array/slice (get-in n [:parent :unmerged-leaves]))}})))
  @{:nodes (map copy-node (tree :nodes))})

(defn- mls-node-public-key [node] (if (node :leaf) (get-in node [:leaf :encryption-key]) (get-in node [:parent :encryption-key])))

(defn mls-resolution
  "The resolution of node X (RFC 9420 §4.1.1): node indices, leaves in
  EXCLUDE (leaf indices) left out."
  [tree x &opt exclude]
  (def exclude (or exclude []))
  (def node (mls-tree-node tree x))
  (cond
    (and node (node :leaf)) (if (index-of (div x 2) exclude) @[] @[x])
    node (array/concat @[x] (seq [l :in (get-in node [:parent :unmerged-leaves]) :unless (index-of l exclude)] (* 2 l)))
    (zero? (mls-level x)) @[]
    (array/concat (mls-resolution tree (mls-left x) exclude) (mls-resolution tree (mls-right x) exclude))))

(defn mls-filtered-direct-path
  "[[NODE COPATH-CHILD] ...]: leaf I's direct path with every node whose
  copath child resolves to nothing left out (RFC 9420 §4.1.2)."
  [tree i]
  (def n (mls-tree-leaves tree))
  (def x (* 2 i))
  (def out @[])
  (each [p c] (map tuple (mls-direct-path x n) (mls-copath x n))
    (unless (empty? (mls-resolution tree c)) (array/push out [p c])))
  out)

(defn- mls-tree-hash-at [tree x exclude]
  (def node (mls-tree-node tree x))
  (def b @"")
  (if (zero? (mls-level x))
    (do (mls-w8 b 1) (mls-w32 b (div x 2))
      (def leaf (when (and node (not (index-of (div x 2) exclude))) (node :leaf)))
      (mls-wopt b leaf mls-w-leaf-node))
    (do (mls-w8 b 2)
      (def p (when node (node :parent)))
      (mls-wopt b (when p (if (empty? exclude) p
                        (merge p {:unmerged-leaves (filter |(not (index-of $ exclude)) (p :unmerged-leaves))})))
            mls-w-parent-node)
      (mls-wv b (mls-tree-hash-at tree (mls-left x) exclude))
      (mls-wv b (mls-tree-hash-at tree (mls-right x) exclude))))
  (mls-hash b))

(defn mls-tree-hash
  "The tree hash of node X (the root by default), leaves in EXCLUDE blanked."
  [tree &opt x exclude]
  (mls-tree-hash-at tree (or x (mls-root (mls-tree-leaves tree))) (or exclude [])))

(defn- mls-parent-hash-of
  "The parent hash of parent node P with copath child S."
  [tree p s]
  (def node ((mls-tree-node tree p) :parent))
  (def b @"")
  (mls-wv b (node :encryption-key))
  (mls-wv b (node :parent-hash))
  (mls-wv b (mls-tree-hash tree s (node :unmerged-leaves)))
  (mls-hash b))

(defn mls-tree-parent-hash-valid?
  "Whether every non-blank parent node of TREE is parent-hash valid
  (RFC 9420 §7.9.2), checked top down: exactly one descendant chains to it."
  [tree]
  (def n (mls-tree-leaves tree))
  (defn valid-from? [p c s]
    # Some D in the resolution of C carries P's parent hash with copath S,
    # and P's unmerged leaves under C are exactly C's resolution without D.
    (def ph (mls-parent-hash-of tree p s))
    (def unmerged (map |(* 2 $) (filter |(mls-in-subtree? (* 2 $) c) (get-in (mls-tree-node tree p) [:parent :unmerged-leaves]))))
    (var count 0)
    (each d (mls-resolution tree c)
      (def node (mls-tree-node tree d))
      (def carried (if (node :leaf) (and (= 3 (get-in node [:leaf :source])) (get-in node [:leaf :parent-hash]))
                     (get-in node [:parent :parent-hash])))
      (when (and (= carried ph)
                 (deep= (sorted unmerged) (sorted (filter |(not= d $) (mls-resolution tree c)))))
        (++ count)))
    count)
  (all (fn [p]
         (or (nil? (mls-tree-node tree p))
             (= 1 (+ (valid-from? p (mls-left p) (mls-right p)) (valid-from? p (mls-right p) (mls-left p))))))
       (range 1 (mls-node-width n) 2)))

(defn mls-tree-valid?
  "Whether TREE is one a joiner may accept in suite CS for GROUP-ID (RFC 9420
  §12.4.3.1): parent hashes, leaves, unmerged leaves, distinct keys."
  [cs tree group-id]
  (def n (mls-tree-leaves tree))
  (def keys @{})
  (var ok true)
  (each x (range (mls-node-width n))
    (when-let [node (mls-tree-node tree x)]
      (def k (mls-node-public-key node))
      (when (keys k) (set ok false))
      (put keys k true)))
  (each i (range n)
    (when-let [leaf (mls-tree-leaf tree i)]
      (unless (mls-leaf-node-valid? cs leaf group-id i) (set ok false))))
  (each p (range 1 (mls-node-width n) 2)
    (when-let [node (mls-tree-node tree p)]
      (each l (get-in node [:parent :unmerged-leaves])
        (unless (and (mls-tree-leaf tree l) (mls-in-subtree? (* 2 l) p)) (set ok false))
        (each q (mls-direct-path (* 2 l) n)
          (when (and (< (mls-level q) (mls-level p)) (mls-tree-node tree q)
                     (not (index-of l (get-in (mls-tree-node tree q) [:parent :unmerged-leaves]))))
            (set ok false))))))
  (and ok (mls-tree-parent-hash-valid? tree)))

(defn- mls-extend-tree [tree]
  (def nodes (tree :nodes))
  (array/concat nodes (array/new-filled (inc (length nodes)) nil)))

(defn mls-add-leaf
  "LEAF placed in TREE's leftmost blank leaf (extending it when full) and
  added to the unmerged leaves of its non-blank ancestors. => its index."
  [tree leaf]
  (var i (find-index |(nil? (mls-tree-leaf tree $)) (range (mls-tree-leaves tree))))
  (when (nil? i) (set i (mls-tree-leaves tree)) (mls-extend-tree tree))
  (put (tree :nodes) (* 2 i) @{:leaf leaf})
  (each p (mls-direct-path (* 2 i) (mls-tree-leaves tree))
    (when-let [node (mls-tree-node tree p)]
      (array/push (get-in node [:parent :unmerged-leaves]) i)))
  i)

(defn- mls-blank-path [tree i]
  (each p (mls-direct-path (* 2 i) (mls-tree-leaves tree)) (put (tree :nodes) p nil)))

(defn mls-remove-leaf
  "Blank leaf I and its direct path, then truncate TREE while its right half
  is all blank."
  [tree i]
  (unless (mls-tree-leaf tree i) (mls-fail "removing a blank leaf " i))
  (put (tree :nodes) (* 2 i) nil)
  (mls-blank-path tree i)
  (while (and (> (mls-tree-leaves tree) 1)
              (all |(nil? (mls-tree-leaf tree $)) (range (div (mls-tree-leaves tree) 2) (mls-tree-leaves tree))))
    (def keep (dec (div (inc (length (tree :nodes))) 2)))
    (array/remove (tree :nodes) keep (- (length (tree :nodes)) keep))))

(defn mls-update-leaf
  "Leaf I replaced by LEAF and its direct path blanked (an Update)."
  [tree i leaf]
  (put (tree :nodes) (* 2 i) @{:leaf leaf})
  (mls-blank-path tree i))

# ------------------------------------------------------------ group context, key schedule (RFC 9420 §8)

(defn mls-w-group-context [b gc]
  (mls-w16 b 1) (mls-w16 b (gc :cipher-suite)) (mls-wv b (gc :group-id)) (mls-w64 b (gc :epoch))
  (mls-wv b (gc :tree-hash)) (mls-wv b (gc :confirmed-transcript-hash)) (mls-wvec b (gc :extensions) mls-w-extension))

(defn- mls-r-group-context [r]
  (unless (= 1 (mls-r16 r)) (mls-fail "a group context of another protocol version"))
  (mls-rec :cipher-suite (mls-r16 r) :group-id (mls-rv r) :epoch (mls-r64 r) :tree-hash (mls-rv r)
    :confirmed-transcript-hash (mls-rv r) :extensions (mls-rvec r mls-r-extension)))

(defn mls-encode-group-context "GC's octets." [gc] (mls-bytes-of mls-w-group-context gc))

(defn mls-epoch-secrets
  "The secrets an epoch derives from EPOCH-SECRET."
  [cs epoch-secret]
  (def out @{:epoch-secret epoch-secret})
  (each [k lbl] [[:sender-data-secret "sender data"] [:encryption-secret "encryption"] [:exporter-secret "exporter"]
                   [:external-secret "external"] [:confirmation-key "confirm"] [:membership-key "membership"]
                   [:resumption-psk "resumption"] [:epoch-authenticator "authentication"] [:init-secret "init"]]
    (put out k (mls-derive-secret cs epoch-secret lbl)))
  out)

(defn mls-key-schedule
  "The epoch's secrets from the previous INIT-SECRET (or, with :joiner, the
  JOINER-SECRET a Welcome carries), COMMIT-SECRET, PSK-SECRET (zeros when
  nil) and the new group context GC: joiner, welcome and the rest."
  [cs gc &named init-secret commit-secret psk-secret joiner-secret]
  (def ctx (mls-encode-group-context gc))
  (def joiner (or joiner-secret
                  (mls-expand-with-label (mls-extract init-secret (or commit-secret (mls-zeros (cs :nh)))) "joiner" ctx (cs :nh))))
  (def member (mls-extract joiner (or psk-secret (mls-zeros (cs :nh)))))
  (def secrets (mls-epoch-secrets cs (mls-expand-with-label member "epoch" ctx (cs :nh))))
  (put secrets :joiner-secret joiner)
  (put secrets :welcome-secret (mls-derive-secret cs member "welcome")))

(defn mls-exporter
  "MLS-Exporter(LABEL, CONTEXT, LENGTH) under EXPORTER-SECRET."
  [cs exporter-secret lbl context len]
  (mls-expand-with-label (mls-derive-secret cs exporter-secret lbl) "exported" (mls-hash context) len))

(defn mls-welcome-key-nonce
  "[KEY NONCE] a welcome secret encrypts the GroupInfo under."
  [cs welcome-secret]
  [(mls-expand-with-label welcome-secret "key" "" (cs :nk)) (mls-expand-with-label welcome-secret "nonce" "" (cs :nn))])

# ------------------------------------------------------------ proposals and commits (RFC 9420 §12)

(def mls-proposal-add 1)
(def mls-proposal-update 2)
(def mls-proposal-remove 3)
(def mls-proposal-psk 4)
(def mls-proposal-gce 7)

(defn- mls-w-psk-id [b id]
  (mls-w8 b (id :psktype))
  (case (id :psktype)
    1 (mls-wv b (id :psk-id))
    2 (do (mls-w8 b (id :usage)) (mls-wv b (id :group-id)) (mls-w64 b (id :epoch)))
    (mls-fail "PSK type " (id :psktype)))
  (mls-wv b (id :nonce)))

(defn- mls-r-psk-id [r]
  (def id @{:psktype (mls-r8 r)})
  (case (id :psktype)
    1 (put id :psk-id (mls-rv r))
    2 (do (put id :usage (mls-r8 r)) (put id :group-id (mls-rv r)) (put id :epoch (mls-r64 r)))
    (mls-fail "PSK type " (id :psktype)))
  (put id :nonce (mls-rv r)))

(defn mls-psk-secret
  "psk_secret for the pre-shared keys IDS (RFC 9420 §8.4): external ones
  looked up in STATE's :external-psks (id -> key), resumption ones in its
  :resumption-psks (epoch -> secret) for its own group. Zeros for none."
  [st ids]
  (def cs (st :suite))
  (var acc (mls-zeros (cs :nh)))
  (eachp [i id] ids
    (def key
      (case (id :psktype)
        1 (or (get-in st [:external-psks (id :psk-id)]) (mls-fail "an external PSK this member does not hold"))
        2 (do (unless (and (= 1 (id :usage)) (= (id :group-id) (st :group-id)))
                (mls-fail "a resumption PSK of a kind this member does not take"))
            (or (get-in st [:resumption-psks (id :epoch)]) (mls-fail "a resumption PSK of an epoch this member never saw")))))
    (unless (= (cs :nh) (length (id :nonce))) (mls-fail "a PSK nonce of the wrong length"))
    (def lbl @"")
    (mls-w-psk-id lbl id) (mls-w16 lbl i) (mls-w16 lbl (length ids))
    (def input (mls-expand-with-label (mls-extract (mls-zeros (cs :nh)) key) "derived psk" lbl (cs :nh)))
    (set acc (mls-extract input acc)))
  acc)

(defn- mls-w-proposal [b p]
  (mls-w16 b (p :type))
  (case (p :type)
    1 (mls-w-key-package b (p :key-package))
    2 (mls-w-leaf-node b (p :leaf-node))
    3 (mls-w32 b (p :removed))
    4 (mls-w-psk-id b (p :psk))
    7 (mls-wvec b (p :extensions) mls-w-extension)
    (mls-fail "proposal type " (p :type) " is not supported")))

(defn- mls-r-proposal [r]
  (def t (mls-r16 r))
  (case t
    1 @{:type 1 :key-package (mls-r-key-package r)}
    2 @{:type 2 :leaf-node (mls-r-leaf-node r)}
    3 @{:type 3 :removed (mls-r32 r)}
    4 @{:type 4 :psk (mls-r-psk-id r)}
    7 @{:type 7 :extensions (mls-rvec r mls-r-extension)}
    (mls-fail "proposal type " t " is not supported")))

(defn- mls-w-hpke-ciphertext [b c] (mls-wv b (c :kem-output)) (mls-wv b (c :ciphertext)))
(defn- mls-r-hpke-ciphertext [r] (mls-rec :kem-output (mls-rv r) :ciphertext (mls-rv r)))

(defn- mls-w-update-path [b up]
  (mls-w-leaf-node b (up :leaf-node))
  (mls-wvec b (up :nodes) (fn [b n] (mls-wv b (n :encryption-key)) (mls-wvec b (n :secrets) mls-w-hpke-ciphertext))))

(defn- mls-r-update-path [r]
  (mls-rec :leaf-node (mls-r-leaf-node r)
    :nodes (mls-rvec r (fn [r] (mls-rec :encryption-key (mls-rv r) :secrets (mls-rvec r mls-r-hpke-ciphertext))))))

(defn mls-encode-update-path "UP's octets." [up] (mls-bytes-of mls-w-update-path up))
(defn mls-decode-update-path "The UpdatePath in octets S." [s] (def r (mls-reader s)) (def up (mls-r-update-path r)) (mls-done r "an update path") up)

(defn- mls-w-commit [b c]
  (mls-wvec b (c :proposals) (fn [b p] (if (p :ref) (do (mls-w8 b 2) (mls-wv b (p :ref))) (do (mls-w8 b 1) (mls-w-proposal b (p :proposal))))))
  (mls-wopt b (c :path) mls-w-update-path))

(defn- mls-r-commit [r]
  (mls-rec :proposals (mls-rvec r (fn [r] (case (mls-r8 r) 1 @{:proposal (mls-r-proposal r)} 2 @{:ref (mls-rv r)} (mls-fail "an invalid ProposalOrRef"))))
    :path (mls-ropt r mls-r-update-path)))

(defn- mls-w-sender [b s]
  (mls-w8 b (s :type))
  (case (s :type) 1 (mls-w32 b (s :index)) 2 (mls-w32 b (s :index)) 3 nil 4 nil (mls-fail "sender type " (s :type))))

(defn- mls-r-sender [r]
  (def t (mls-r8 r))
  (case t 1 @{:type 1 :index (mls-r32 r)} 2 @{:type 2 :index (mls-r32 r)} 3 @{:type 3} 4 @{:type 4} (mls-fail "sender type " t)))

(defn- mls-w-framed-content [b fc]
  (mls-wv b (fc :group-id)) (mls-w64 b (fc :epoch)) (mls-w-sender b (fc :sender)) (mls-wv b (fc :authenticated-data))
  (mls-w8 b (fc :content-type))
  (case (fc :content-type)
    1 (mls-wv b (fc :application-data))
    2 (mls-w-proposal b (fc :proposal))
    3 (mls-w-commit b (fc :commit))
    (mls-fail "content type " (fc :content-type))))

(defn- mls-r-framed-content [r]
  (def fc (mls-rec :group-id (mls-rv r) :epoch (mls-r64 r) :sender (mls-r-sender r) :authenticated-data (mls-rv r) :content-type (mls-r8 r)))
  (case (fc :content-type)
    1 (put fc :application-data (mls-rv r))
    2 (put fc :proposal (mls-r-proposal r))
    3 (put fc :commit (mls-r-commit r))
    (mls-fail "content type " (fc :content-type)))
  fc)

(defn- mls-w-auth [b fc auth]
  (mls-wv b (auth :signature))
  (when (= 3 (fc :content-type)) (mls-wv b (auth :confirmation-tag))))

(defn- mls-r-auth [r fc]
  (def a @{:signature (mls-rv r)})
  (when (= 3 (fc :content-type)) (put a :confirmation-tag (mls-rv r)))
  a)

(def mls-wire-public 1)
(def mls-wire-private 2)
(def mls-wire-welcome 3)
(def mls-wire-group-info 4)
(def mls-wire-key-package 5)

(defn mls-framed-content-tbs
  "FramedContentTBS: FC under wire format WIRE, the group context GC
  covered for a member sender."
  [wire fc gc]
  (def b @"")
  (mls-w16 b 1) (mls-w16 b wire) (mls-w-framed-content b fc)
  (when (index-of (get-in fc [:sender :type]) [1 4]) (mls-w-group-context b gc))
  (string b))

(defn mls-authenticated-content
  "AuthenticatedContent's octets: WIRE, FC and AUTH."
  [wire fc auth]
  (def b @"")
  (mls-w16 b wire) (mls-w-framed-content b fc) (mls-w-auth b fc auth)
  (string b))

(defn mls-decode-authenticated-content
  "{:wire :content :auth :bytes} of the AuthenticatedContent octets S."
  [s]
  (def r (mls-reader s))
  (def wire (mls-r16 r))
  (def fc (mls-r-framed-content r))
  (def auth (mls-r-auth r fc))
  (mls-done r "an authenticated content")
  @{:wire wire :content fc :auth auth :bytes (string s)})

(defn mls-proposal-ref "ProposalRef of the AuthenticatedContent octets AC." [ac] (mls-ref-hash "MLS 1.0 Proposal Reference" ac))

(defn- mls-membership-tag [membership-key wire fc auth gc]
  (def b (buffer (mls-framed-content-tbs wire fc gc)))
  (mls-w-auth b fc auth)
  (mls-mac membership-key b))

(defn- mls-w-group-info-body [b gi]
  (mls-w-group-context b (gi :group-context)) (mls-wvec b (gi :extensions) mls-w-extension)
  (mls-wv b (gi :confirmation-tag)) (mls-w32 b (gi :signer)))

(defn- mls-r-group-info [r]
  (mls-rec :group-context (mls-r-group-context r) :extensions (mls-rvec r mls-r-extension) :confirmation-tag (mls-rv r)
    :signer (mls-r32 r) :signature (mls-rv r)))

(defn- mls-w-welcome [b w]
  (mls-w16 b (w :cipher-suite))
  (mls-wvec b (w :secrets) (fn [b s] (mls-wv b (s :new-member)) (mls-w-hpke-ciphertext b s)))
  (mls-wv b (w :encrypted-group-info)))

(defn- mls-r-welcome [r]
  (mls-rec :cipher-suite (mls-r16 r)
    :secrets (mls-rvec r (fn [r] (def ref (mls-rv r)) (merge @{:new-member ref} (mls-r-hpke-ciphertext r))))
    :encrypted-group-info (mls-rv r)))

(defn mls-encode-welcome "W's octets: a bare Welcome, as DAVE frames it." [w] (mls-bytes-of mls-w-welcome w))
(defn mls-decode-welcome "The bare Welcome in octets S." [s] (def r (mls-reader s)) (def w (mls-r-welcome r)) (mls-done r "a welcome") w)

(defn- mls-w-public-message [b pm]
  (mls-w-framed-content b (pm :content)) (mls-w-auth b (pm :content) (pm :auth))
  (when (= 1 (get-in pm [:content :sender :type])) (mls-wv b (pm :membership-tag))))

(defn- mls-r-public-message [r]
  (def fc (mls-r-framed-content r))
  (def pm @{:content fc :auth (mls-r-auth r fc)})
  (when (= 1 (get-in fc [:sender :type])) (put pm :membership-tag (mls-rv r)))
  pm)

(defn mls-encode-message
  "An MLSMessage's octets: M holds :wire-format and the one value it frames
  (:public-message, :welcome, :group-info or :key-package)."
  [m]
  (def b @"")
  (mls-w16 b 1) (mls-w16 b (m :wire-format))
  (case (m :wire-format)
    1 (mls-w-public-message b (m :public-message))
    3 (mls-w-welcome b (m :welcome))
    4 (do (mls-w-group-info-body b (m :group-info)) (mls-wv b (get-in m [:group-info :signature])))
    5 (mls-w-key-package b (m :key-package))
    (mls-fail "wire format " (m :wire-format) " is not supported"))
  (string b))

(defn mls-read-message
  "The next MLSMessage off reader R."
  [r]
  (unless (= 1 (mls-r16 r)) (mls-fail "a message of another protocol version"))
  (def wire (mls-r16 r))
  (case wire
    1 @{:wire-format 1 :public-message (mls-r-public-message r)}
    3 @{:wire-format 3 :welcome (mls-r-welcome r)}
    4 @{:wire-format 4 :group-info (mls-r-group-info r)}
    5 @{:wire-format 5 :key-package (mls-r-key-package r)}
    (mls-fail "wire format " wire " is not supported")))

(defn mls-decode-message "The MLSMessage in octets S." [s] (def r (mls-reader s)) (def m (mls-read-message r)) (mls-done r "a message") m)

(defn mls-read-messages "A vector<V> of MLSMessages off reader R." [r] (mls-rvec r mls-read-message))
(defn mls-read-opaques "A vector<V> of opaque<V> off reader R." [r] (mls-rvec r mls-rv))
(defn mls-read-welcome "A bare Welcome off reader R." [r] (mls-r-welcome r))
(defn mls-reader-done? "Whether R has nothing left." [r] (= (r :i) (length (r :s))))
(defn mls-read-byte "One octet off R." [r] (mls-r8 r))

# ------------------------------------------------------------ the group state

(defn mls-group-context
  "The group context of STATE."
  [st]
  @{:cipher-suite ((st :suite) :id) :group-id (st :group-id) :epoch (st :epoch)
    :tree-hash (mls-tree-hash (st :tree)) :confirmed-transcript-hash (st :confirmed-transcript-hash)
    :extensions (st :extensions)})

(defn- mls-interim-after [confirmed tag]
  (mls-hash (string confirmed (mls-wv @"" tag))))

(defn- mls-confirmed-after [interim wire fc signature]
  (def b @"")
  (mls-w16 b wire) (mls-w-framed-content b fc) (mls-wv b signature)
  (mls-hash (string interim b)))

(defn mls-new-group
  "A one-member group (RFC 9420 §11): GROUP-ID in suite CS, our LEAF with its
  ENCRYPTION-PRIV, SIGNATURE-PRIV, and the group context EXTENSIONS."
  [cs group-id leaf encryption-priv signature-priv extensions]
  (def tree @{:nodes @[@{:leaf leaf}]})
  (def st @{:suite cs :group-id group-id :epoch 0 :tree tree :extensions extensions
            :confirmed-transcript-hash "" :index 0 :signature-priv signature-priv
            :privates @{0 encryption-priv} :cache @{} :external-psks @{} :resumption-psks @{}})
  (def secrets (mls-epoch-secrets cs (string (sys/random-bytes (cs :nh)))))
  (put st :secrets secrets)
  (put st :interim-transcript-hash
       (mls-interim-after "" (mls-mac (secrets :confirmation-key) ""))))

(defn mls-copy-state
  "STATE with a tree of its own, so a provisional change leaves STATE as it was."
  [st]
  (merge st {:tree (mls-copy-tree (st :tree)) :privates (merge @{} (st :privates)) :extensions (array/slice (st :extensions))
                :cache (merge @{} (or (st :cache) {}))}))

(defn mls-roster
  "[[LEAF-INDEX LEAF] ...] of the members of STATE."
  [st]
  (seq [i :range [0 (mls-tree-leaves (st :tree))] :let [leaf (mls-tree-leaf (st :tree) i)] :when leaf] [i leaf]))

(defn mls-epoch-authenticator "STATE's epoch authenticator." [st] (get-in st [:secrets :epoch-authenticator]))

(defn mls-export-secret "MLS-Exporter(LABEL, CONTEXT, LENGTH) in STATE's epoch." [st lbl context len]
  (mls-exporter (st :suite) (get-in st [:secrets :exporter-secret]) lbl context len))

# ------------------------------------------------------------ framing in and out

(defn- mls-signer-key
  "The signature key FC's sender signs with in STATE."
  [st fc]
  (def sender (fc :sender))
  (case (sender :type)
    1 (or (get (mls-tree-leaf (st :tree) (sender :index)) :signature-key) (mls-fail "a message from a blank leaf"))
    2 (or (get-in (mls-external-senders (st :extensions)) [(sender :index) :signature-key])
          (mls-fail "a message from an unknown external sender"))
    3 (or (get-in fc [:proposal :key-package :leaf-node :signature-key]) (mls-fail "a new member proposal that adds nobody"))
    (mls-fail "sender type " (sender :type) " is not supported")))

(defn mls-unwrap
  "The AuthenticatedContent a PublicMessage MLS message M carries in STATE,
  its membership tag and signature verified: {:wire :content :auth :bytes}."
  [st m]
  (unless (= mls-wire-public (m :wire-format)) (mls-fail "a handshake message that is not a PublicMessage"))
  (def pm (m :public-message))
  (def fc (pm :content))
  (unless (= (fc :group-id) (st :group-id)) (mls-fail "a message for another group"))
  (unless (= (fc :epoch) (st :epoch)) (mls-fail "a message for epoch " (fc :epoch) ", the group is at " (st :epoch)))
  (def gc (mls-group-context st))
  (when (= 1 (get-in fc [:sender :type]))
    (unless (= (pm :membership-tag) (mls-membership-tag (get-in st [:secrets :membership-key]) mls-wire-public fc (pm :auth) gc))
      (mls-fail "a membership tag that does not verify")))
  (unless (mls-verify-with-label (st :suite) (mls-signer-key st fc) "FramedContentTBS"
                             (mls-framed-content-tbs mls-wire-public fc gc) (get-in pm [:auth :signature]))
    (mls-fail "a signature that does not verify"))
  @{:wire mls-wire-public :content fc :auth (pm :auth)
    :bytes (mls-authenticated-content mls-wire-public fc (pm :auth))})

(defn mls-sign-proposal
  "A PublicMessage proposing P in STATE, signed by SIGNATURE-PRIV as SENDER
  ({:type 2 :index n} for an external sender: a delivery service, or tests,
  whose STATE need hold only :suite, :group-id and :epoch)."
  [st p sender signature-priv]
  (def fc @{:group-id (st :group-id) :epoch (st :epoch) :sender sender :authenticated-data ""
            :content-type 2 :proposal p})
  (def gc (when (= 1 (sender :type)) (mls-group-context st)))
  (def auth @{:signature (mls-sign-with-label (st :suite) signature-priv "FramedContentTBS"
                                          (mls-framed-content-tbs mls-wire-public fc gc))})
  (def pm @{:content fc :auth auth})
  (when (= 1 (sender :type))
    (put pm :membership-tag (mls-membership-tag (get-in st [:secrets :membership-key]) mls-wire-public fc auth gc)))
  @{:wire-format mls-wire-public :public-message pm})

# ------------------------------------------------------------ applying proposals

(defn- mls-path-required? [proposals]
  (or (empty? proposals) (some |(index-of ($ :type) [mls-proposal-update mls-proposal-remove mls-proposal-gce]) proposals)))

(defn- mls-apply-proposals
  "PROPOSALS (each {:proposal p :sender s}) applied to the copy NEXT, in the
  RFC's order. => the leaf indices the adds took, with their key packages."
  [next proposals]
  (def cs (next :suite))
  (def tree (next :tree))
  (each {:proposal p} proposals
    (when (= mls-proposal-gce (p :type)) (put next :extensions (p :extensions))))
  (each {:proposal p :sender s} proposals
    (when (= mls-proposal-update (p :type))
      (unless (= 1 (s :type)) (mls-fail "an update not from a member"))
      (def leaf (p :leaf-node))
      (unless (and (= 2 (leaf :source)) (mls-leaf-node-valid? cs leaf (next :group-id) (s :index)))
        (mls-fail "an update whose leaf node does not verify"))
      (mls-update-leaf tree (s :index) leaf)))
  (each {:proposal p} proposals
    (when (= mls-proposal-remove (p :type))
      (unless (mls-tree-leaf tree (p :removed)) (mls-fail "a remove of an empty leaf"))
      (mls-remove-leaf tree (p :removed))))
  (def added @[])
  (each {:proposal p} proposals
    (when (= mls-proposal-add (p :type))
      (def kp (p :key-package))
      (unless (mls-key-package-valid? cs kp) (mls-fail "an add whose key package does not verify"))
      (array/push added [(mls-add-leaf tree (kp :leaf-node)) kp])))
  (each [i _] added
    (each [j leaf] (mls-roster next)
      (when (and (not= i j)
                 (or (= (leaf :signature-key) ((mls-tree-leaf tree i) :signature-key))
                     (= (leaf :encryption-key) ((mls-tree-leaf tree i) :encryption-key))))
        (mls-fail "an add whose keys another member holds"))))
  added)

(defn- mls-resolve-proposals
  "The proposals COMMIT covers: by value with its SENDER, or by reference
  from STATE's cache."
  [st mls-commit committer]
  (seq [por :in (mls-commit :proposals)]
    (if (por :ref)
      (or (get-in st [:cache (por :ref)]) (mls-fail "a commit referencing a proposal this member never saw"))
      @{:proposal (por :proposal) :sender committer :ref nil})))

# ------------------------------------------------------------ TreeKEM: update paths

(defn- mls-node-keys-from-path-secret [cs path-secret]
  (mls-derive-key-pair cs (mls-derive-secret cs path-secret "node")))

(defn- mls-path-parent-hash
  "The parent hash the node just below FDP entry K carries: P = FDP[K]'s node
  with its copath child."
  [tree fdp k]
  (def [p c] (fdp k))
  (mls-parent-hash-of tree p c))

(defn- mls-merge-path
  "Leaf I's filtered direct path FDP set to the PUBLIC keys (root's parent
  hash empty, each below hashing the one above) and the leaf's expected
  parent hash answered."
  [tree i fdp publics]
  (mls-blank-path tree i)
  (each [k [p _]] (map tuple (range (length fdp)) fdp)
    (put (tree :nodes) p @{:parent @{:encryption-key (publics k) :parent-hash "" :unmerged-leaves @[]}}))
  (var k (dec (length fdp)))
  (while (> k 0)
    (put-in tree [:nodes ((fdp (dec k)) 0) :parent :parent-hash] (mls-path-parent-hash tree fdp k))
    (-- k))
  (if (empty? fdp) "" (mls-path-parent-hash tree fdp 0)))

(defn- mls-encrypt-path
  "The UpdatePath nodes for leaf I in NEXT: for each filtered direct path node
  its public key and its path secret sealed to its copath child's
  resolution, new members (leaf indices EXCLUDE) left out."
  [next i fdp path-secrets publics exclude]
  (def cs (next :suite))
  (def ctx (mls-encode-group-context (mls-group-context next)))
  (seq [k :range [0 (length fdp)]]
    (def [_ c] (fdp k))
    @{:encryption-key (publics k)
      :secrets (seq [x :in (mls-resolution (next :tree) c exclude)]
                 (def [kem-output ct] (mls-encrypt-with-label cs (mls-node-public-key (mls-tree-node (next :tree) x))
                                                          "UpdatePathNode" ctx (path-secrets k)))
                 @{:kem-output kem-output :ciphertext ct})}))

(defn mls-apply-update-path
  "The committer SENDER's update PATH merged into the state NEXT (a member
  reading a commit): verified, and our copy of its path secret decrypted
  with our keys under the group context NEXT has once merged, at EPOCH.
  EXCLUDE: leaf indices just added, who get no ciphertext.
  => [COMMIT-SECRET PATH-SECRET], the path secret the one we decrypted."
  [next sender path exclude epoch]
  (def cs (next :suite))
  (def tree (next :tree))
  (def leaf (path :leaf-node))
  (def old ((or (mls-tree-leaf tree sender) (mls-fail "an update path from a blank leaf")) :encryption-key))
  (unless (= 3 (leaf :source)) (mls-fail "an update path whose leaf is not a commit leaf"))
  (when (= old (leaf :encryption-key)) (mls-fail "an update path that keeps the committer's encryption key"))
  (def fdp (mls-filtered-direct-path tree sender))
  (unless (= (length fdp) (length (path :nodes))) (mls-fail "an update path of the wrong length"))
  (def publics (map |($ :encryption-key) (path :nodes)))
  (def replaced (array/concat @[(* 2 sender)] (mls-direct-path (* 2 sender) (mls-tree-leaves tree))))
  (def known @{})
  (each x (range (length (tree :nodes)))
    (when-let [n (mls-tree-node tree x)] (unless (index-of x replaced) (put known (mls-node-public-key n) true))))
  (each k [(leaf :encryption-key) ;publics]
    (when (known k) (mls-fail "an update path reusing a key in the tree"))
    (put known k true))
  # Where our copy of the path secret sits, read against the tree before
  # the path is merged into it.
  (def me (* 2 (next :index)))
  (def at (or (find-index (fn [[_ c]] (mls-in-subtree? me c)) fdp) (mls-fail "an update path that does not reach this member")))
  (def res (mls-resolution tree ((fdp at) 1) exclude))
  (unless (= (length res) (length (get-in path [:nodes at :secrets])))
    (mls-fail "an update path with the wrong number of ciphertexts"))
  (put (tree :nodes) (* 2 sender) @{:leaf leaf})
  (def expected (mls-merge-path tree sender fdp publics))
  (unless (= expected (leaf :parent-hash)) (mls-fail "an update path whose leaf parent hash does not verify"))
  (unless (mls-leaf-node-valid? cs leaf (next :group-id) sender) (mls-fail "an update path whose leaf node does not verify"))
  (def ctx (mls-encode-group-context (merge (mls-group-context next) {:epoch epoch})))
  (def privates (next :privates))
  (def slot (find-index |(privates $) res))
  (unless slot (mls-fail "an update path this member holds no key for"))
  (def ct (get-in path [:nodes at :secrets slot]))
  (def first-secret (or (mls-decrypt-with-label cs (privates (res slot)) "UpdatePathNode" ctx (ct :kem-output) (ct :ciphertext))
                        (mls-fail "an update path secret that does not open")))
  (each p replaced (put privates p nil))
  (var secret first-secret)
  (for k at (length fdp)
    (def [priv pub] (mls-node-keys-from-path-secret cs secret))
    (unless (= pub (publics k)) (mls-fail "an update path whose public keys do not match its secrets"))
    (put privates ((fdp k) 0) priv)
    (set secret (mls-derive-secret cs secret "path")))
  [secret first-secret])

# ------------------------------------------------------------ processing a commit

(defn- mls-proposals-psk [st proposals]
  (mls-psk-secret st (seq [{:proposal p} :in proposals :when (= mls-proposal-psk (p :type))] (p :psk))))

(defn- mls-new-epoch
  "NEXT moved into its next epoch by the commit FC/AUTH: transcript hashes,
  key schedule, the confirmation tag checked (or made, when AUTH has none).
  => NEXT."
  [st next wire fc auth commit-secret psk]
  (def cs (next :suite))
  (put next :epoch (inc (st :epoch)))
  (put next :confirmed-transcript-hash (mls-confirmed-after (st :interim-transcript-hash) wire fc (auth :signature)))
  (def gc (mls-group-context next))
  (def secrets (mls-key-schedule cs gc :init-secret (get-in st [:secrets :init-secret]) :commit-secret commit-secret
                             :psk-secret psk))
  (def tag (mls-mac (secrets :confirmation-key) (next :confirmed-transcript-hash)))
  (if (auth :confirmation-tag)
    (unless (= tag (auth :confirmation-tag)) (mls-fail "a confirmation tag that does not verify"))
    (put auth :confirmation-tag tag))
  (put next :secrets secrets)
  (put next :interim-transcript-hash (mls-interim-after (next :confirmed-transcript-hash) tag))
  (put next :cache @{})
  (put next :resumption-psks (merge (or (st :resumption-psks) @{}) {(next :epoch) (secrets :resumption-psk)}))
  next)

(defn mls-process-commit
  "The state a PublicMessage commit (an unwrapped AuthenticatedContent AC from
  `unwrap`) moves STATE into; STATE is left as it was. An error names what
  failed. Proposals by reference come from STATE's cache (`cache-proposal`)."
  [st ac]
  (def fc (ac :content))
  (unless (= 3 (fc :content-type)) (mls-fail "not a commit"))
  (unless (= 1 (get-in fc [:sender :type])) (mls-fail "a commit not from a member"))
  (def committer (get-in fc [:sender :index]))
  (when (= committer (st :index)) (mls-fail "a commit of our own, which is applied from its cached state"))
  (def mls-commit (fc :commit))
  (def proposals (mls-resolve-proposals st mls-commit (fc :sender)))
  (each {:proposal p} proposals
    (when (and (= mls-proposal-remove (p :type)) (= (p :removed) committer)) (mls-fail "a commit that removes its committer")))
  (when (and (mls-path-required? (map |($ :proposal) proposals)) (nil? (mls-commit :path)))
    (mls-fail "a commit without the update path its proposals need"))
  (def next (mls-copy-state st))
  (def added (mls-apply-proposals next proposals))
  (if (nil? (mls-tree-leaf (next :tree) (next :index)))
    # Removed: the commit's secrets are not ours to know.
    (merge next {:removed true :epoch (inc (st :epoch))})
    (mls-new-epoch st next (ac :wire) fc (ac :auth)
               (if (mls-commit :path)
                 ((mls-apply-update-path next committer (mls-commit :path) (map |($ 0) added) (inc (st :epoch))) 0)
                 (mls-zeros ((st :suite) :nh)))
               (mls-proposals-psk st proposals))))

(defn mls-cache-proposal
  "A proposal (an unwrapped AuthenticatedContent AC) kept in STATE for a
  commit to reference. => its ProposalRef."
  [st ac]
  (def ref (mls-proposal-ref (ac :bytes)))
  (unless (st :cache) (put st :cache @{}))
  (put (st :cache) ref @{:proposal (get-in ac [:content :proposal]) :sender (get-in ac [:content :sender]) :ref ref})
  ref)

# ------------------------------------------------------------ making a commit

(defn- mls-sign-group-info [st gi]
  (put gi :signature (mls-sign-with-label (st :suite) (st :signature-priv) "GroupInfoTBS" (mls-bytes-of mls-w-group-info-body gi))))

(defn mls-commit
  "Commit every proposal STATE has cached (by reference, in REFS order), with
  an update path when one is needed or FORCE-PATH. => {:message MLS-MESSAGE
  :welcome WELCOME-or-nil :state NEXT}. STATE is left as it was."
  [st refs &named force-path]
  (def cs (st :suite))
  (def proposals (map |(or (get-in st [:cache $]) (mls-fail "an unknown proposal reference")) refs))
  (def next (mls-copy-state st))
  (def added (mls-apply-proposals next proposals))
  (def me (st :index))
  (when (nil? (mls-tree-leaf (next :tree) me)) (mls-fail "a commit that removes its committer"))
  (def fc @{:group-id (st :group-id) :epoch (st :epoch) :sender @{:type 1 :index me} :authenticated-data ""
            :content-type 3 :commit @{:proposals (map |@{:ref $} refs) :path nil}})
  (var commit-secret (mls-zeros (cs :nh)))
  (var path-secrets @[])
  (var fdp @[])
  (when (or force-path (mls-path-required? (map |($ :proposal) proposals)))
    (def tree (next :tree))
    (set fdp (mls-filtered-direct-path tree me))
    (def [leaf-priv leaf-pub] (mls-generate-key-pair cs))
    (var secret (string (sys/random-bytes (cs :nh))))
    (def publics @[])
    (each [p _] fdp
      (array/push path-secrets secret)
      (def [priv pub] (mls-node-keys-from-path-secret cs secret))
      (put (next :privates) p priv)
      (array/push publics pub)
      (set secret (mls-derive-secret cs secret "path")))
    (set commit-secret secret)
    (def old (mls-tree-leaf tree me))
    (def leaf (merge old {:encryption-key leaf-pub :source 3 :parent-hash "" :lifetime nil}))
    (put (tree :nodes) (* 2 me) @{:leaf leaf})
    (def ph (mls-merge-path tree me fdp publics))
    (put leaf :parent-hash ph)
    (mls-sign-leaf-node cs leaf (st :signature-priv) (st :group-id) me)
    (put (next :privates) (* 2 me) leaf-priv)
    (put next :epoch (inc (st :epoch)))
    (def nodes (mls-encrypt-path next me fdp path-secrets publics (map |($ 0) added)))
    (put next :epoch (st :epoch))
    (put-in fc [:commit :path] @{:leaf-node leaf :nodes nodes}))
  (def gc (mls-group-context st))
  (def auth @{:signature (mls-sign-with-label cs (st :signature-priv) "FramedContentTBS" (mls-framed-content-tbs mls-wire-public fc gc))})
  (mls-new-epoch st next mls-wire-public fc auth commit-secret (mls-proposals-psk st proposals))
  (def pm @{:content fc :auth auth
            :membership-tag (mls-membership-tag (get-in st [:secrets :membership-key]) mls-wire-public fc auth gc)})
  (def message @{:wire-format mls-wire-public :public-message pm})
  (def welcome
    (unless (empty? added)
      (def gi @{:group-context (mls-group-context next)
                :extensions @[[mls-ext-ratchet-tree (mls-encode-tree (next :tree))]]
                :confirmation-tag (auth :confirmation-tag) :signer me})
      (mls-sign-group-info next gi)
      (def gi-bytes (string (mls-w-group-info-body @"" gi) (mls-wv @"" (gi :signature))))
      (def [key nonce] (mls-welcome-key-nonce cs (get-in next [:secrets :welcome-secret])))
      (def encrypted (string (sys/aead-seal (cs :aead) key nonce "" gi-bytes)))
      @{:cipher-suite (cs :id) :encrypted-group-info encrypted
        :secrets (seq [[i kp] :in added]
                   # The path secret of the lowest node both our paths share.
                   (def shared (when (not (empty? fdp))
                                 (find-index (fn [[p _]] (mls-in-subtree? (* 2 i) p)) fdp)))
                   (def gs @"")
                   (mls-wv gs (get-in next [:secrets :joiner-secret]))
                   (mls-wopt gs (when shared (path-secrets shared)) mls-wv)
                   (mls-wvec gs [] mls-wv)
                   (def [kem-output ct] (mls-encrypt-with-label cs (kp :init-key) "Welcome" encrypted gs))
                   @{:new-member (mls-key-package-ref kp) :kem-output kem-output :ciphertext ct})}))
  @{:message message :welcome welcome :state next})

# ------------------------------------------------------------ joining by welcome

(defn mls-open-welcome
  "{:suite :group-info :joiner-secret :path-secret :secrets}: what WELCOME (decoded)
  carries for our KEY-PACKAGE, opened with its INIT-PRIV; the group info's
  confirmation tag checked against the key schedule. Its signature is not
  checked here: that needs the signer's key (`group-info-signed?`)."
  [welcome key-package init-priv &opt external-psks]
  (def cs (mls-suite (welcome :cipher-suite)))
  (unless (= (cs :id) (key-package :cipher-suite)) (mls-fail "a welcome in another cipher suite"))
  (def ref (mls-key-package-ref key-package))
  (def entry (or (find |(= ref ($ :new-member)) (welcome :secrets)) (mls-fail "a welcome not addressed to this key package")))
  (def gs-bytes (or (mls-decrypt-with-label cs init-priv "Welcome" (welcome :encrypted-group-info)
                                        (entry :kem-output) (entry :ciphertext))
                    (mls-fail "group secrets that do not open")))
  (def gr (mls-reader gs-bytes))
  (def joiner (mls-rv gr))
  (def path-secret (mls-ropt gr mls-rv))
  (def psks (mls-rvec gr mls-r-psk-id))
  (mls-done gr "group secrets")
  (def psk (mls-psk-secret @{:suite cs :external-psks external-psks} psks))
  (def member (mls-extract joiner psk))
  (def [key nonce] (mls-welcome-key-nonce cs (mls-derive-secret cs member "welcome")))
  (def gi-bytes (or (sys/aead-open (cs :aead) key nonce "" (welcome :encrypted-group-info))
                    (mls-fail "a group info that does not open")))
  (def r (mls-reader gi-bytes))
  (def gi (mls-r-group-info r))
  (mls-done r "a group info")
  (def gc (gi :group-context))
  (unless (= (cs :id) (gc :cipher-suite)) (mls-fail "a group info in another cipher suite"))
  (def secrets (mls-key-schedule cs gc :joiner-secret joiner :psk-secret psk))
  (unless (= (gi :confirmation-tag) (mls-mac (secrets :confirmation-key) (gc :confirmed-transcript-hash)))
    (mls-fail "a group info confirmation tag that does not verify"))
  @{:suite cs :group-info gi :joiner-secret joiner :path-secret path-secret :secrets secrets})

(defn mls-group-info-signed?
  "Whether group info GI carries a signature by the key SIGNER-PUB."
  [cs gi signer-pub]
  (mls-verify-with-label cs signer-pub "GroupInfoTBS" (mls-bytes-of mls-w-group-info-body gi) (gi :signature)))

(defn mls-join
  "The state a WELCOME (decoded) puts us in: our KEY-PACKAGE with its
  INIT-PRIV, ENCRYPTION-PRIV and SIGNATURE-PRIV; TREE, the ratchet tree
  when the welcome carries none; EXTERNAL-PSKS, id -> key. An error names
  what failed."
  [welcome key-package init-priv encryption-priv signature-priv &named tree external-psks]
  (def {:suite cs :group-info gi :path-secret path-secret :secrets secrets}
    (mls-open-welcome welcome key-package init-priv external-psks))
  (def gc (gi :group-context))
  (def tree (if-let [data (mls-extension-data (gi :extensions) mls-ext-ratchet-tree)] (mls-decode-tree data)
              (if tree (mls-copy-tree tree) (mls-fail "a welcome without the ratchet tree"))))
  (def signer (or (mls-tree-leaf tree (gi :signer)) (mls-fail "a group info signed by a blank leaf")))
  (unless (mls-group-info-signed? cs gi (signer :signature-key)) (mls-fail "a group info signature that does not verify"))
  (unless (= (gc :tree-hash) (mls-tree-hash tree)) (mls-fail "a ratchet tree whose hash is not the group's"))
  (unless (mls-tree-valid? cs tree (gc :group-id)) (mls-fail "a ratchet tree that does not validate"))
  (def mine (mls-bytes-of mls-w-leaf-node (key-package :leaf-node)))
  (def me (or (find-index |(and (mls-tree-leaf tree $) (= mine (mls-bytes-of mls-w-leaf-node (mls-tree-leaf tree $))))
                          (range (mls-tree-leaves tree)))
              (mls-fail "a ratchet tree without this member's leaf")))
  (def privates @{(* 2 me) encryption-priv})
  (when path-secret
    (def fdp (mls-filtered-direct-path tree (gi :signer)))
    (def at (or (find-index (fn [[p _]] (mls-in-subtree? (* 2 me) p)) fdp) (mls-fail "a path secret for no shared node")))
    (var secret path-secret)
    (for k at (length fdp)
      (def [priv pub] (mls-node-keys-from-path-secret cs secret))
      (def node (mls-tree-node tree ((fdp k) 0)))
      (unless (and node (= pub (mls-node-public-key node))) (mls-fail "a path secret whose keys are not the tree's"))
      (put privates ((fdp k) 0) priv)
      (set secret (mls-derive-secret cs secret "path"))))
  @{:suite cs :group-id (gc :group-id) :epoch (gc :epoch) :tree tree :extensions (gc :extensions)
    :confirmed-transcript-hash (gc :confirmed-transcript-hash) :index me
    :signature-priv signature-priv :privates privates :cache @{} :secrets secrets
    :external-psks (or external-psks @{}) :resumption-psks @{(gc :epoch) (secrets :resumption-psk)}
    :interim-transcript-hash (mls-interim-after (gc :confirmed-transcript-hash) (gi :confirmation-tag))})
