# ids.janet -- the byte helpers and identities the cursor cell's messages carry.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE).  The protobuf codec and the
# Connect envelope are the kit's own (pb/...); a message here is the
# concatenation of its fields in .proto order, each pb/ writer answering nil
# when proto3 leaves the field out, and a message read back its fields in wire
# order, unknown ones kept, so a checkpoint the server sent goes back whole.

(defn unhex "The bytes the hex TEXT spells." [text]
  (def out @"")
  (for i 0 (div (length text) 2)
    (buffer/push-byte out (scan-number (string/slice text (* 2 i) (+ 2 (* 2 i))) 16)))
  (string out))

(defn hex "BYTES as lowercase hex." [bytes] (util/hex bytes))

# ------------------------------------------------------------ identities

(defn sha256-bytes "The 32-byte SHA-256 digest of BYTES." [bytes] (string (sys/sha256 bytes)))

(defn sha256-hex "The SHA-256 of BYTES as hex." [bytes] (hex (sys/sha256 bytes)))

(def ids
  "Where fresh ids come from (a test stands fixed ones in)."
  @{:uuid signin/uuid})

(defn uuid "A random version-4 UUID (crypto.randomUUID)." [] ((ids :uuid)))

(defn uuid-text "The first 32 HEX digits in the 8-4-4-4-12 layout." [h]
  (string (string/slice h 0 8) "-" (string/slice h 8 12) "-" (string/slice h 12 16) "-"
          (string/slice h 16 20) "-" (string/slice h 20 32)))

(defn deterministic-uuid
  "The leading 128 bits of SEED's SHA-256 as a UUID-shaped string
  (utils/deterministic-id.ts): the same seed always names the same id."
  [seed]
  (uuid-text (sha256-hex seed)))

(defn base64url "BYTES in unpadded base64url." [bytes] (signin/base64url bytes))

(defn unbase64
  "The bytes the base64 or base64url TEXT spells, padding optional, or nil."
  [text]
  (when (string? text)
    (signin/base64url-decode (string/replace-all "=" "" (peg/replace-all '(set " \r\n\t") "" text)))))
