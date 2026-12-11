# sys.janet -- the one doorway to the native module (TLS, digests, the
# primitives voice encryption needs, locks).
#
# SPDX-License-Identifier: MIT

(import /build/ncsys :as n)

(def tls-context n/context)
(def tls-client n/client)
(def tls-handshake n/handshake)
(def tls-feed n/feed)
(def tls-eof n/eof)
(def tls-take n/take)
(def tls-write n/write)
(def tls-read n/read)
(def tls-close n/close)
(def tls-peer-facts n/peer-facts)
(def sha1 n/sha1)
(def sha256 n/sha256)
(def random-bytes n/random)
(def openssl-version n/openssl-version)
(def try-lock n/try-lock)
(def unlock n/unlock)
(def lock-held? n/lock-held?)
# Cryptographic primitives Discord voice's DAVE/MLS and transport need (see
# native/ncsys.c): keys are raw octets, digests and ciphers keywords.
(def hmac n/hmac)
(def hkdf-extract n/hkdf-extract)
(def hkdf-expand n/hkdf-expand)
(def aead-seal n/aead-seal)
(def aead-open n/aead-open)
(def ec-generate n/ec-generate)
(def ec-public n/ec-public)
(def ec-dh n/ec-dh)
(def ec-sign n/ec-sign)
(def ec-verify n/ec-verify)
