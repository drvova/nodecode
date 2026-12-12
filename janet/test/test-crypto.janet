# test-crypto.janet -- the native crypto bindings voice's DAVE stands on
# (native/ncsys.c, through nodecode/sys), each against the published
# known-answer vectors of the RFC that defines it: HMAC (RFC 4231), HKDF
# (RFC 5869), AES-GCM (the GCM specification's test cases, as NIST SP
# 800-38D cites them), ChaCha20-Poly1305 (RFC 8439), X25519 (RFC 7748),
# Ed25519 (RFC 8032), P-256 ECDH (RFC 5903) and ECDSA (RFC 6979), and HPKE
# base mode (RFC 9180 Appendix A, its first encryption of A.1.1, A.2.1 and
# A.3.1, quoted below as test data) through mls.janet.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/sys)
(import /nodecode/cells)

(defn unhex [h]
  (def h (string/replace-all " " "" h))
  (def b @"")
  (loop [i :range [0 (length h) 2]] (buffer/push-byte b (scan-number (string/slice h i (+ i 2)) 16)))
  (string b))

(defn hex [s] (string/join (map |(string/format "%02x" $) s)))

(deftest "HMAC-SHA256, RFC 4231"
  # Test case 1 and 2.
  (check (= "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
            (hex (sys/hmac :sha256 (string/repeat "\x0b" 20) "Hi There"))) "test case 1")
  (check (= "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
            (hex (sys/hmac :sha256 "Jefe" "what do ya want for nothing?"))) "test case 2")
  (check (= "164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea2505549758bf75c05a994a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737"
            (hex (sys/hmac :sha512 "Jefe" "what do ya want for nothing?"))) "test case 2, SHA-512"))

(deftest "HKDF-SHA256, RFC 5869"
  # Test case 1.
  (def prk (sys/hkdf-extract :sha256 (unhex "000102030405060708090a0b0c") (string/repeat "\x0b" 22)))
  (check (= "077709362c2e32df0ddc3f0dc47bba6390b6c73bb50f9c3122ec844ad7c2b3e5" (hex prk)) "test case 1: PRK")
  (check (= "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865"
            (hex (sys/hkdf-expand :sha256 prk (unhex "f0f1f2f3f4f5f6f7f8f9") 42))) "test case 1: OKM")
  # Test case 3: no salt, no info.
  (def prk3 (sys/hkdf-extract :sha256 "" (string/repeat "\x0b" 22)))
  (check (= "19ef24a32c717b167f33a91d6f648bdf96596776afdb6377ac434c1c293ccb04" (hex prk3)) "test case 3: PRK")
  (check (= "8da4e775a563c18f715f802a063c5a31b8a11f5c5ee1879ec3454e5f3c738d2d9d201395faa4b61a96c8"
            (hex (sys/hkdf-expand :sha256 prk3 "" 42))) "test case 3: OKM"))

(deftest "AES-GCM, the GCM specification's test cases 3, 4 and 16"
  (def k128 (unhex "feffe9928665731c6d6a8f9467308308"))
  (def iv (unhex "cafebabefacedbaddecaf888"))
  (def p (unhex "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255"))
  (def c3 "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091473f5985")
  (check (= (string c3 "4d5c2af327cd64a62cf35abd2ba6fab4") (hex (sys/aead-seal :aes-128-gcm k128 iv "" p))) "test case 3")
  (def aad (unhex "feedfacedeadbeeffeedfacedeadbeefabaddad2"))
  (def p4 (string/slice p 0 60))
  (def sealed4 (sys/aead-seal :aes-128-gcm k128 iv aad p4))
  (check (= (string (string/slice c3 0 120) "5bc94fbc3221a5db94fae95ae7121a47") (hex sealed4)) "test case 4, with AAD")
  (check (= p4 (string (sys/aead-open :aes-128-gcm k128 iv aad sealed4))) "test case 4 opens")
  (check (nil? (sys/aead-open :aes-128-gcm k128 iv "" sealed4)) "the wrong AAD does not open")
  (def tampered (buffer sealed4))
  (put tampered 0 (bxor (tampered 0) 1))
  (check (nil? (sys/aead-open :aes-128-gcm k128 iv aad tampered)) "a flipped bit does not open")
  # Truncated to DAVE's eight tag octets: the tag's first eight.
  (check (= (string (string/slice c3 0 120) "5bc94fbc3221a5db") (hex (sys/aead-seal :aes-128-gcm k128 iv aad p4 8))) "an 8-octet tag")
  (check (= p4 (string (sys/aead-open :aes-128-gcm k128 iv aad (unhex (string (string/slice c3 0 120) "5bc94fbc3221a5db")) 8)))
         "an 8-octet tag opens")
  (def k256 (string k128 k128))
  (check (= (string "522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f662"
                    "76fc6ece0f4e1768cddf8853bb2d551b")
            (hex (sys/aead-seal :aes-256-gcm k256 iv aad p4))) "test case 16, AES-256"))

(deftest "ChaCha20-Poly1305, RFC 8439 2.8.2"
  (def key (unhex "808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f"))
  (def nonce (unhex "070000004041424344454647"))
  (def aad (unhex "50515253c0c1c2c3c4c5c6c7"))
  (def pt "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it.")
  (def sealed (sys/aead-seal :chacha20-poly1305 key nonce aad pt))
  (check (= (string "d31a8d34648e60db7b86afbc53ef7ec2a4aded51296e08fea9e2b5a736ee62d63dbea45e8ca9671282fafb69da92728b"
                    "1a71de0a9e060b2905d6a5b67ecd3b3692ddbd7f2d778b8c9803aee328091b58fab324e4fad675945585808b4831d7bc3f"
                    "f4def08e4b7a9de576d26586cec64b6116" "1ae10b594f09e26a7e902ecbd0600691")
            (hex sealed)) "the ciphertext and tag")
  (check (= pt (string (sys/aead-open :chacha20-poly1305 key nonce aad sealed))) "it opens"))

(deftest "X25519, RFC 7748 6.1"
  (def a (unhex "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"))
  (def b (unhex "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb"))
  (def apub (sys/ec-public :x25519 a))
  (def bpub (sys/ec-public :x25519 b))
  (check (= "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a" (hex apub)) "Alice's public key")
  (check (= "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f" (hex bpub)) "Bob's public key")
  (check (= "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742" (hex (sys/ec-dh :x25519 a bpub))) "Alice's shared secret")
  (check (= "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742" (hex (sys/ec-dh :x25519 b apub))) "Bob's shared secret"))

(deftest "Ed25519, RFC 8032 7.1"
  (def sk (unhex "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"))
  (def pk (sys/ec-public :ed25519 sk))
  (check (= "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a" (hex pk)) "test 1: public key")
  (def sig (sys/ec-sign :ed25519 sk ""))
  (check (= (string "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b")
            (hex sig)) "test 1: signature")
  (check (sys/ec-verify :ed25519 pk "" sig) "test 1 verifies")
  (check (not (sys/ec-verify :ed25519 pk "x" sig)) "another message does not")
  (def sk2 (unhex "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb"))
  (check (= (string "92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302aeeb00d291612bb0c00")
            (hex (sys/ec-sign :ed25519 sk2 "\x72"))) "test 2: signature"))

(deftest "P-256 ECDH, RFC 5903 8.1"
  (def i (unhex "C88F01F510D9AC3F70A292DAA2316DE544E9AAB8AFE84049C62A9C57862D1433"))
  (def r (unhex "C6EF9C5D78AE012A011164ACB397CE2088685D8F06BF9BE0B283AB46476BEE53"))
  (def gi (sys/ec-public :p256 i))
  (def gr (sys/ec-public :p256 r))
  (check (= (string/ascii-lower (string "04" "DAD0B65394221CF9B051E1FECA5787D098DFE637FC90B9EF945D0C3772581180"
                                        "5271A0461CDB8252D61F1C456FA3E59AB1F45B33ACCF5F58389E0577B8990BB3"))
            (hex gi)) "g^i")
  (check (= (string/ascii-lower (string "04" "D12DFB5289C8D4F81208B70270398C342296970A0BCCB74C736FC7554494BF63"
                                        "56FBF3CA366CC23E8157854C13C58D6AAC23F046ADA30F8353E74F33039872AB"))
            (hex gr)) "g^r")
  (check (= "d6840f6b42f6edafd13116e0e12565202fef8e9ece7dce03812464d04b9442de" (hex (sys/ec-dh :p256 i gr))) "g^ir from i")
  (check (= "d6840f6b42f6edafd13116e0e12565202fef8e9ece7dce03812464d04b9442de" (hex (sys/ec-dh :p256 r gi))) "g^ir from r")
  (check (nil? (sys/ec-dh :p256 i (string "\x04" (string/repeat "\x01" 64)))) "a point off the curve is refused"))

(defn der-integer [octets]
  (var o octets)
  (while (and (> (length o) 1) (zero? (o 0)) (< (o 1) 128)) (set o (string/slice o 1)))
  (when (>= (o 0) 128) (set o (string "\0" o)))
  (string "\x02" (string/from-bytes (length o)) o))

(deftest "ECDSA P-256 SHA-256, RFC 6979 A.2.5"
  (def x (unhex "C9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721"))
  (def pub (sys/ec-public :p256 x))
  (check (= (string/ascii-lower (string "04" "60FED4BA255A9D31C961EB74C6356D68C049B8923B61FA6CE669622E60F29FB6"
                                        "7903FE1008B8BC99A41AE9E95628BC64F2F1B20C2D7E9F5177A3C294D4462299"))
            (hex pub)) "the public key")
  (def body (string (der-integer (unhex "EFD48B2AACB6A8FD1140DD9CD45E81D69D2C877B56AAF991C34D0EA84EAF3716"))
                    (der-integer (unhex "F7CB1C942D657C41D436C7A1B6E29F65F3E900DBB9AFF4064DC4AB2F843ACDA8"))))
  (def sig (string "\x30" (string/from-bytes (length body)) body))
  (check (sys/ec-verify :p256 pub "sample" sig) "the published signature of \"sample\" verifies")
  (check (not (sys/ec-verify :p256 pub "test" sig)) "not over another message")
  (def ours (sys/ec-sign :p256 x "sample"))
  (check (sys/ec-verify :p256 pub "sample" ours) "our own signature verifies"))

# HPKE through mls.janet, which is loaded as the cell loads it.
(def env (table/setproto @{} (cells/kit)))
(dofile "cells/channel-discord/mls.janet" :env env)
(defn f [s] ((env (symbol s)) :value))

(def hpke-vectors
  "RFC 9180 Appendix A: A.1.1 DHKEM(X25519, HKDF-SHA256), HKDF-SHA256,
  AES-128-GCM; A.2.1 the same with ChaCha20Poly1305; A.3.1 DHKEM(P-256,
  HKDF-SHA256), HKDF-SHA256, AES-128-GCM. Base mode; sequence number 0."
  [{"kem_id" 0x20 "aead_id" 1 "info" "4f6465206f6e2061204772656369616e2055726e"
    "ikmE" "7268600d403fce431561aef583ee1613527cff655c1343f29812e66706df3234"
    "ikmR" "6db9df30aa07dd42ee5e8181afdb977e538f5e1fec8a06223f33f7013e525037"
    "skEm" "52c4a758a802cd8b936eceea314432798d5baf2d7e9235dc084ab1b9cfa2f736"
    "pkRm" "3948cfe0ad1ddb695d780e59077195da6c56506b027329794ab02bca80815c4d"
    "enc" "37fda3567bdbd628e88668c3c8d7e97d1d1253b6d4ea6d44c150f741f1bf4431"
    "encryptions" [{"aad" "436f756e742d30" "pt" "4265617574792069732074727574682c20747275746820626561757479"
                    "ct" "f938558b5d72f1a23810b4be2ab4f84331acc02fc97babc53a52ae8218a355a96d8770ac83d07bea87e13c512a"}]}
   {"kem_id" 0x20 "aead_id" 3 "info" "4f6465206f6e2061204772656369616e2055726e"
    "ikmE" "909a9b35d3dc4713a5e72a4da274b55d3d3821a37e5d099e74a647db583a904b"
    "ikmR" "1ac01f181fdf9f352797655161c58b75c656a6cc2716dcb66372da835542e1df"
    "skEm" "f4ec9b33b792c372c1d2c2063507b684ef925b8c75a42dbcbf57d63ccd381600"
    "pkRm" "4310ee97d88cc1f088a5576c77ab0cf5c3ac797f3d95139c6c84b5429c59662a"
    "enc" "1afa08d3dec047a643885163f1180476fa7ddb54c6a8029ea33f95796bf2ac4a"
    "encryptions" [{"aad" "436f756e742d30" "pt" "4265617574792069732074727574682c20747275746820626561757479"
                    "ct" "1c5250d8034ec2b784ba2cfd69dbdb8af406cfe3ff938e131f0def8c8b60b4db21993c62ce81883d2dd1b51a28"}]}
   {"kem_id" 0x10 "aead_id" 1 "info" "4f6465206f6e2061204772656369616e2055726e"
    "ikmE" "4270e54ffd08d79d5928020af4686d8f6b7d35dbe470265f1f5aa22816ce860e"
    "ikmR" "668b37171f1072f3cf12ea8a236a45df23fc13b82af3609ad1e354f6ef817550"
    "skEm" "4995788ef4b9d6132b249ce59a77281493eb39af373d236a1fe415cb0c2d7beb"
    "pkRm" (string "04fe8c19ce0905191ebc298a9245792531f26f0cece2460639e8bc39cb7f706a82"
                   "6a779b4cf969b8a0e539c7f62fb3d30ad6aa8f80e30f1d128aafd68a2ce72ea0")
    "enc" (string "04a92719c6195d5085104f469a8b9814d5838ff72b60501e2c4466e5e67b325ac9"
                  "8536d7b61a1af4b78e5b7f951c0900be863c403ce65c9bfcb9382657222d18c4")
    "encryptions" [{"aad" "436f756e742d30" "pt" "4265617574792069732074727574682c20747275746820626561757479"
                    "ct" "5ad590bb8baa577f8619db35a36311226a896e7342a6d836d8b7bcd2f20b6c7f9076ac232e3ab2523f39513434"}]}])

(deftest "HPKE base mode, RFC 9180 A.1.1, A.2.1, A.3.1"
  (each v hpke-vectors
    (def cs (find |(and (= ($ :kem-id) (v "kem_id")) (= ($ :aead-id) (v "aead_id"))) (values (f "mls-suites"))))
    (def what (string/format "kem %04x aead %04x" (v "kem_id") (v "aead_id")))
    (check cs what)
    (def [ske pke] ((f "mls-derive-key-pair") cs (unhex (v "ikmE"))))
    (def [skr pkr] ((f "mls-derive-key-pair") cs (unhex (v "ikmR"))))
    (check (= (v "skEm") (hex ske)) (string what ": DeriveKeyPair, ephemeral"))
    (check (= (v "pkRm") (hex pkr)) (string what ": DeriveKeyPair, recipient"))
    (def e (first (v "encryptions")))
    (def [enc ct] ((f "mls-seal-base") cs pkr (unhex (v "info")) (unhex (e "aad")) (unhex (e "pt")) [ske pke]))
    (check (= (v "enc") (hex enc)) (string what ": enc"))
    (check (= (e "ct") (hex ct)) (string what ": the first ciphertext"))
    (check (= (unhex (e "pt")) ((f "mls-open-base") cs enc skr (unhex (v "info")) (unhex (e "aad")) ct)) (string what ": it opens"))))

(finish)
