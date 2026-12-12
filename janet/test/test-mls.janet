# test-mls.janet -- the MLS subset voice's DAVE needs (cells/channel-discord/
# mls.janet, RFC 9420) against the MLS working group's interop test vectors
# (github.com/mlswg/mls-implementations, test-vectors/, at commit 66e31c5):
# the crypto basics, the key schedule, tree math, tree validation,
# transcript hashes, a welcome, TreeKEM's update paths, and passive clients
# joining by welcome and following commits epoch by epoch. That repository
# carries no license, so its vectors are not shipped: `janet
# test/fetch-mls-vectors.janet` downloads them into the gitignored
# test/cache/mls-vectors.json (cipher suites 1, 2 and 3, a bounded number of
# cases per file, hash-checked), and these tests run when it is there;
# without it they are skipped with a notice. Our own group always runs: an
# external sender's proposals committed, a welcome joined, a member
# committing with a path, a removal. RFC 9180's HPKE vectors are in
# test-crypto.janet.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/sys)
(import /nodecode/json)
(import /nodecode/cells)

(def env (table/setproto @{} (cells/kit)))
(dofile "cells/channel-discord/mls.janet" :env env)
(defn f [s] ((env (symbol s)) :value))
(defn unhex [h]
  (def b @"")
  (loop [i :range [0 (length h) 2]] (buffer/push-byte b (scan-number (string/slice h i (+ i 2)) 16)))
  (string b))
(def vectors-path "test/cache/mls-vectors.json")
(def vectors (when (os/stat vectors-path) (json/decode (slurp vectors-path))))
(defn suite-of [v] ((f "mls-suites") (v "cipher_suite")))

(if (nil? vectors)
  (eprint "  SKIPPED the MLS interop vectors: " vectors-path " is absent; fetch them with `janet test/fetch-mls-vectors.janet`")
  (do

(deftest "crypto basics: RefHash, ExpandWithLabel, DeriveSecret, DeriveTreeSecret, signatures, EncryptWithLabel"
  (each v (vectors "crypto-basics")
    (def cs (suite-of v))
    (def n (v "cipher_suite"))
    (let [x (v "ref_hash")]
      (check (= (unhex (x "out")) ((f "mls-ref-hash") (x "label") (unhex (x "value")))) (string n ": RefHash")))
    (let [x (v "expand_with_label")]
      (check (= (unhex (x "out")) ((f "mls-expand-with-label") (unhex (x "secret")) (x "label") (unhex (x "context")) (x "length")))
             (string n ": ExpandWithLabel")))
    (let [x (v "derive_secret")]
      (check (= (unhex (x "out")) ((f "mls-derive-secret") cs (unhex (x "secret")) (x "label"))) (string n ": DeriveSecret")))
    (let [x (v "derive_tree_secret")]
      (check (= (unhex (x "out")) ((f "mls-derive-tree-secret") (unhex (x "secret")) (x "label") (x "generation") (x "length")))
             (string n ": DeriveTreeSecret")))
    (let [x (v "sign_with_label")]
      (check ((f "mls-verify-with-label") cs (unhex (x "pub")) (x "label") (unhex (x "content")) (unhex (x "signature")))
             (string n ": VerifyWithLabel"))
      (def sig ((f "mls-sign-with-label") cs (unhex (x "priv")) (x "label") (unhex (x "content"))))
      (check ((f "mls-verify-with-label") cs (unhex (x "pub")) (x "label") (unhex (x "content")) sig) (string n ": SignWithLabel")))
    (let [x (v "encrypt_with_label")]
      (check (= (unhex (x "plaintext"))
                ((f "mls-decrypt-with-label") cs (unhex (x "priv")) (x "label") (unhex (x "context"))
                                              (unhex (x "kem_output")) (unhex (x "ciphertext"))))
             (string n ": DecryptWithLabel")))))

(deftest "the key schedule, epoch after epoch, and the exporter"
  (each v (vectors "key-schedule")
    (def cs (suite-of v))
    (var init (unhex (v "initial_init_secret")))
    (eachp [n e] (v "epochs")
      (def what (string (v "cipher_suite") " epoch " n))
      (def gc @{:cipher-suite (v "cipher_suite") :group-id (unhex (v "group_id")) :epoch n
                :tree-hash (unhex (e "tree_hash")) :confirmed-transcript-hash (unhex (e "confirmed_transcript_hash")) :extensions @[]})
      (check (= (unhex (e "group_context")) ((f "mls-encode-group-context") gc)) (string what ": GroupContext"))
      (def s ((f "mls-key-schedule") cs gc :init-secret init :commit-secret (unhex (e "commit_secret"))
                                     :psk-secret (unhex (e "psk_secret"))))
      (each [k j] [[:joiner-secret "joiner_secret"] [:welcome-secret "welcome_secret"] [:init-secret "init_secret"]
                   [:sender-data-secret "sender_data_secret"] [:encryption-secret "encryption_secret"]
                   [:exporter-secret "exporter_secret"] [:epoch-authenticator "epoch_authenticator"]
                   [:external-secret "external_secret"] [:confirmation-key "confirmation_key"]
                   [:membership-key "membership_key"] [:resumption-psk "resumption_psk"]]
        (check (= (unhex (e j)) (s k)) (string what ": " j)))
      (def ex (e "exporter"))
      (check (= (unhex (ex "secret")) ((f "mls-exporter") cs (s :exporter-secret) (ex "label") (unhex (ex "context")) (ex "length")))
             (string what ": MLS-Exporter"))
      (set init (s :init-secret)))))

(deftest "tree math"
  (each v (vectors "tree-math")
    (def n (v "n_leaves"))
    (check (= (v "n_nodes") ((f "mls-node-width") n)) (string n " leaves: width"))
    (check (= (v "root") ((f "mls-root") n)) (string n " leaves: root"))
    (var wrong 0)
    (for x 0 ((f "mls-node-width") n)
      (defn g [k] (def y ((v k) x)) (if (= y :null) nil y))
      (def leaf (zero? ((f "mls-level") x)))
      (def root (= x ((f "mls-root") n)))
      (unless (and (= (g "left") (if leaf nil ((f "mls-left") x)))
                   (= (g "right") (if leaf nil ((f "mls-right") x)))
                   (= (g "parent") (if root nil ((f "mls-parent") x)))
                   (= (g "sibling") (if root nil ((f "mls-sibling") x))))
        (++ wrong)))
    (check (zero? wrong) (string n " leaves: left, right, parent and sibling of every node"))))

(deftest "tree validation: tree hashes, resolutions, parent hashes, signatures"
  (each v (vectors "tree-validation")
    (def cs (suite-of v))
    (def tree ((f "mls-decode-tree") (unhex (v "tree"))))
    (check (= (unhex (v "tree")) ((f "mls-encode-tree") tree)) "the tree re-encodes as it came")
    (eachp [x h] (v "tree_hashes") (check (= (unhex h) ((f "mls-tree-hash") tree x)) (string "tree hash of node " x)))
    (eachp [x r] (v "resolutions") (check (deep= (array ;r) ((f "mls-resolution") tree x)) (string "resolution of node " x)))
    (check ((f "mls-tree-valid?") cs tree (unhex (v "group_id"))) "the tree is valid")))

(deftest "transcript hashes and the confirmation tag"
  (each v (vectors "transcript-hashes")
    (def ac ((f "mls-decode-authenticated-content") (unhex (v "authenticated_content"))))
    (def c ((f "mls-confirmed-after") (unhex (v "interim_transcript_hash_before")) (ac :wire) (ac :content) (get-in ac [:auth :signature])))
    (check (= c (unhex (v "confirmed_transcript_hash_after"))) "confirmed transcript hash")
    (check (= (get-in ac [:auth :confirmation-tag]) ((f "mls-mac") (unhex (v "confirmation_key")) c)) "confirmation tag")
    (check (= (unhex (v "interim_transcript_hash_after")) ((f "mls-interim-after") c (get-in ac [:auth :confirmation-tag])))
           "interim transcript hash")))

(deftest "a welcome opens, its GroupInfo signed"
  (each v (vectors "welcome")
    (def kp (get ((f "mls-decode-message") (unhex (v "key_package"))) :key-package))
    (def w (get ((f "mls-decode-message") (unhex (v "welcome"))) :welcome))
    (def o ((f "mls-open-welcome") w kp (unhex (v "init_priv"))))
    (check (and o ((f "mls-group-info-signed?") (suite-of v) (o :group-info) (unhex (v "signer_pub"))))
           (string "suite " (v "cipher_suite")))))

(deftest "TreeKEM: path secrets, commit secrets, tree hashes after each update path"
  (each v (vectors "treekem")
    (def cs (suite-of v))
    (def gid (unhex (v "group_id")))
    (def base ((f "mls-decode-tree") (unhex (v "ratchet_tree"))))
    (def privs @{})
    (var keys-wrong 0)
    (each lp (v "leaves_private")
      (def p @{(* 2 (lp "index")) (unhex (lp "encryption_priv"))})
      (each ps (lp "path_secrets")
        (def [priv pub] ((f "mls-node-keys-from-path-secret") cs (unhex (ps "path_secret"))))
        (unless (= pub ((f "mls-node-public-key") ((f "mls-tree-node") base (ps "node")))) (++ keys-wrong))
        (put p (ps "node") priv))
      (put privs (lp "index") p))
    (check (zero? keys-wrong) (string "suite " (v "cipher_suite") ": every path secret derives its node's key"))
    (var wrong 0)
    (var tried 0)
    (each up (v "update_paths")
      (def path ((f "mls-decode-update-path") (unhex (up "update_path"))))
      (eachp [i ps] (up "path_secrets")
        (unless (= ps :null)
          (++ tried)
          (def st @{:suite cs :tree ((f "mls-copy-tree") base) :index i :privates (merge @{} (privs i)) :group-id gid
                    :epoch (v "epoch") :extensions @[] :confirmed-transcript-hash (unhex (v "confirmed_transcript_hash"))})
          (def r (try ((f "mls-apply-update-path") st (up "sender") path [] (v "epoch")) ([e] nil)))
          (unless (and r (= (r 1) (unhex ps)) (= (r 0) (unhex (up "commit_secret")))
                       (= (unhex (up "tree_hash_after")) ((f "mls-tree-hash") (st :tree))))
            (++ wrong)))))
    (check (and (pos? tried) (zero? wrong))
           (string "suite " (v "cipher_suite") ": " wrong " of " tried " receivers got a path wrong"))))

(defn passive [v]
  (def kp (get ((f "mls-decode-message") (unhex (v "key_package"))) :key-package))
  (def w (get ((f "mls-decode-message") (unhex (v "welcome"))) :welcome))
  (def tree (when (string? (v "ratchet_tree")) ((f "mls-decode-tree") (unhex (v "ratchet_tree")))))
  (var st ((f "mls-join") w kp (unhex (v "init_priv")) (unhex (v "encryption_priv")) (unhex (v "signature_priv")) :tree tree
                          :external-psks (tabseq [x :in (v "external_psks")] (unhex (x "psk_id")) (unhex (x "psk")))))
  (assert (= ((f "mls-epoch-authenticator") st) (unhex (v "initial_epoch_authenticator"))) "the joined epoch's authenticator")
  (eachp [n e] (v "epochs")
    (each pm (e "proposals")
      ((f "mls-cache-proposal") st ((f "mls-unwrap") st ((f "mls-decode-message") (unhex pm)))))
    (set st ((f "mls-process-commit") st ((f "mls-unwrap") st ((f "mls-decode-message") (unhex (e "commit"))))))
    (assert (= ((f "mls-epoch-authenticator") st) (unhex (e "epoch_authenticator"))) (string "epoch " n "'s authenticator")))
  true)

(deftest "passive clients: welcome, handling commits, random"
  (each file ["passive-client-welcome" "passive-client-handling-commit" "passive-client-random"]
    (eachp [i v] (vectors file)
      (check (try (passive v) ([e] (eprint "  " file " " i ": " e) false))
             (string file " case " i ", suite " (v "cipher_suite") ", " (length (v "epochs")) " epochs")))))

))

# ------------------------------------------------------------ our own group

(def cs ((f "mls-suite") 2))
(defn member [name]
  (def [sp spub] (sys/ec-generate :p256))
  (def [ep epub] (sys/ec-generate :p256))
  (def [ip ipub] (sys/ec-generate :p256))
  (def leaf ((f "mls-new-leaf-node") cs epub spub ((f "mls-basic-credential") name) sp))
  @{:sp sp :ep ep :ip ip :kp ((f "mls-new-key-package") cs ipub leaf sp)})
(defn wire [m] ((f "mls-decode-message") ((f "mls-encode-message") m)))
(defn export [st] ((f "mls-export-secret") st "label" "context" 16))

(deftest "a group of our own: external proposals, a commit, a welcome, a path, a removal"
  (def [xsp xspub] (sys/ec-generate :p256))
  (def ext ((f "mls-external-senders-extension") [@{:signature-key xspub :credential ((f "mls-basic-credential") "gw")}]))
  (def a (member "a"))
  (var A ((f "mls-new-group") cs "group1" (get-in a [:kp :leaf-node]) (a :ep) (a :sp) @[ext]))
  (defn propose-add [st m] ((f "mls-sign-proposal") st @{:type 1 :key-package (m :kp)} @{:type 2 :index 0} xsp))
  (check ((f "mls-key-package-valid?") cs ((f "mls-decode-key-package") ((f "mls-encode-key-package") (get-in (member "z") [:kp]))))
         "a key package of ours validates")
  # The external sender adds b; a commits it with no path.
  (def b (member "b"))
  (def ref ((f "mls-cache-proposal") A ((f "mls-unwrap") A (wire (propose-add A b)))))
  (def out ((f "mls-commit") A [ref]))
  (set A (out :state))
  (var B ((f "mls-join") ((f "mls-decode-welcome") ((f "mls-encode-welcome") (out :welcome))) (b :kp) (b :ip) (b :ep) (b :sp)))
  (check (= (export A) (export B)) "a and b export the same secret")
  (check (= ((f "mls-epoch-authenticator") A) ((f "mls-epoch-authenticator") B)) "and agree on the epoch")
  # b commits c with a path; a follows the commit.
  (def c (member "c"))
  (def m2 (wire (propose-add B c)))
  ((f "mls-cache-proposal") B ((f "mls-unwrap") B m2))
  (def r2 ((f "mls-cache-proposal") A ((f "mls-unwrap") A m2)))
  (def out2 ((f "mls-commit") B [r2] :force-path true))
  (set B (out2 :state))
  (set A ((f "mls-process-commit") A ((f "mls-unwrap") A (wire (out2 :message)))))
  (var C ((f "mls-join") ((f "mls-decode-welcome") ((f "mls-encode-welcome") (out2 :welcome))) (c :kp) (c :ip) (c :ep) (c :sp)))
  (check (= (export A) (export B) (export C)) "a, b and c export the same secret")
  (check (= 3 (length ((f "mls-roster") A))) "three members")
  # The external sender removes b; c commits, with the path a removal needs.
  (def m3 (wire ((f "mls-sign-proposal") A @{:type 3 :removed 1} @{:type 2 :index 0} xsp)))
  (def r3 ((f "mls-cache-proposal") C ((f "mls-unwrap") C m3)))
  ((f "mls-cache-proposal") A ((f "mls-unwrap") A m3))
  ((f "mls-cache-proposal") B ((f "mls-unwrap") B m3))
  (def out3 ((f "mls-commit") C [r3]))
  (set C (out3 :state))
  (set A ((f "mls-process-commit") A ((f "mls-unwrap") A (wire (out3 :message)))))
  (def gone ((f "mls-process-commit") B ((f "mls-unwrap") B (wire (out3 :message)))))
  (check (gone :removed) "b learns it was removed")
  (check (= (export A) (export C)) "a and c go on together")
  (check (not= (export A) (export B)) "b's old secret is not theirs")
  # A message that was tampered with is refused.
  (def m4 ((f "mls-encode-message") (propose-add A (member "d"))))
  (def bad (buffer m4))
  (put bad (- (length bad) 3) (bxor (bad (- (length bad) 3)) 1))
  (check (not (try ((f "mls-unwrap") A ((f "mls-decode-message") (string bad))) ([_] false))) "a tampered proposal is refused"))

(finish)
