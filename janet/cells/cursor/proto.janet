# proto.janet -- protobuf by hand, the Connect envelope, and the byte helpers.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-cursor in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): catalog/src/discovery/
# protobuf.ts (the wire codec, its google.protobuf.Value writer and reader)
# and ai/src/providers/connect-frame.ts (the Connect streaming envelope).
# Pure transforms, no I/O.
#
# No schema compiler: a message is the concatenation of its fields in the
# order the .proto declares them, each field writer answering nil when
# proto3 leaves the field out, which is exactly what omp's encoder does:
#
#   - a plain scalar (string, bytes, a number, a bool) is left out at its
#     default ("", no bytes, 0, false); an `optional' one is written
#     whenever it is set, its default included (the * writers)
#   - a message field is written whenever it is set, empty included
#   - repeated strings and messages repeat the field
#
# Bytes are Janet strings. A message read back is its fields in wire order,
# each [NUMBER WIRE-TYPE VALUE]: VALUE a number for a varint (an int/u64
# past 2^53), a string for everything else. Fields this cell does not name
# ride along untouched, so a checkpoint the server sent goes back whole.

(defn malformed
  "Refuse bytes that are not the protobuf or Connect frame they claim to be."
  [& parts]
  (error {:malformed-proto (string ;parts)}))

(defn malformed? "Whether failure E is a malformed-proto refusal." [e]
  (and (dictionary? e) (truthy? (e :malformed-proto))))

# ------------------------------------------------------------- bytes

(defn pb
  "PARTS joined into one byte string: each a string or buffer, nil (left
  out), or an indexed collection of parts."
  [& parts]
  (def out @"")
  (defn walk [p]
    (cond (nil? p) nil
          (or (string? p) (buffer? p)) (buffer/push out p)
          (indexed? p) (each x p (walk x))
          (error (string "pb: not bytes: " (type p)))))
  (each p parts (walk p))
  (string out))

(defn unhex "The bytes the hex TEXT spells." [text]
  (def out @"")
  (for i 0 (div (length text) 2)
    (buffer/push-byte out (scan-number (string/slice text (* 2 i) (+ 2 (* 2 i))) 16)))
  (string out))

(defn hex "BYTES as lowercase hex." [bytes] (util/hex bytes))

# ------------------------------------------------------------ writing

(def- two53 9007199254740992)

(defn varint
  "VALUE as a protobuf varint; a negative VALUE as its 64-bit two's
  complement, ten bytes, as int32 and int64 write it."
  [value]
  (def out @"")
  (if (and (number? value) (>= value 0))
    (do
      (var v (math/floor value))
      (while (>= v 128)
        (buffer/push-byte out (bor 0x80 (% v 128)))
        (set v (math/floor (/ v 128))))
      (buffer/push-byte out v))
    (do
      (var v (int/u64 (if (number? value) (int/s64 value) value)))
      (while (compare>= v 128)
        (buffer/push-byte out (bor 0x80 (int/to-number (band v 0x7f))))
        (set v (brushift v 7)))
      (buffer/push-byte out (int/to-number v))))
  (string out))

(defn field-key "The tag of field NUMBER of WIRE-TYPE." [number wire-type]
  (varint (+ (* number 8) wire-type)))

(defn len-field "Field NUMBER as the length-delimited BYTES." [number bytes]
  (pb (field-key number 2) (varint (length bytes)) bytes))

(defn varint-field "Field NUMBER as the varint VALUE." [number value]
  (pb (field-key number 0) (varint value)))

(defn double-bytes "VALUE as an IEEE 754 double, little-endian." [value]
  (string (buffer/push-float64 @"" :le value)))

(defn bytes-double "The double the eight little-endian BYTES hold." [s]
  (def b (seq [i :range [0 8]] (s i)))
  (def sign (if (>= (b 7) 128) -1 1))
  (def e (+ (* (band (b 7) 0x7f) 16) (brshift (b 6) 4)))
  (var m (band (b 6) 0x0f))
  (loop [i :down-to [5 0]] (set m (+ (* m 256) (b i))))
  (cond (= e 0) (* sign m (math/pow 2 -1074))
        (= e 2047) (if (zero? m) (* sign math/inf) math/nan)
        (* sign (+ 1 (/ m (math/pow 2 52))) (math/pow 2 (- e 1023)))))

# The proto3 field writers: nil when the field is left out.

(defn pb-string "A plain string field: left out when empty." [number text]
  (when (and text (pos? (length text))) (len-field number text)))

(defn pb-string* "An optional string field: written whenever TEXT is set." [number text]
  (when text (len-field number text)))

(defn pb-bytes "A plain bytes field: left out when empty." [number bytes]
  (when (and bytes (pos? (length bytes))) (len-field number bytes)))

(defn pb-bytes* "An optional bytes field: written whenever BYTES is set." [number bytes]
  (when bytes (len-field number bytes)))

(defn pb-int "A plain integer field (int32, int64, an enum): left out at 0." [number value]
  (when (and value (not= value 0)) (varint-field number value)))

(defn pb-int* "An optional integer field: written whenever VALUE is set." [number value]
  (when value (varint-field number value)))

(defn pb-bool "A plain bool field: left out when false." [number value]
  (when value (varint-field number 1)))

(defn pb-bool*
  "An optional bool field: nil leaves it out, :false writes false,
  anything else true."
  [number value]
  (cond (nil? value) nil
        (= value :false) (varint-field number 0)
        (varint-field number 1)))

(defn pb-message "A message field: written whenever BYTES is set, empty included." [number bytes]
  (when bytes (len-field number bytes)))

(defn pb-messages "A repeated message (or string) field, LIST already encoded." [number list]
  (map |(len-field number $) list))

(defn pb-bytes-map
  "A map<string, bytes> field from PAIRS [[KEY BYTES] ...] in order; each
  entry leaves out an empty key or value, as omp's encoder does."
  [number pairs]
  (map (fn [[k v]] (len-field number (pb (pb-string 1 k) (pb-bytes 2 v)))) pairs))

# ------------------------------------------------------------ reading

(defn pb-decode
  "The fields of the message BYTES hold, in wire order: [NUMBER WIRE-TYPE
  VALUE], VALUE a number for a varint, else the field's bytes."
  [bytes]
  (def s (or bytes ""))
  (def end (length s))
  (var pos 0)
  (def fields @[])
  (defn byte* []
    (when (>= pos end) (malformed "protobuf ends inside a field"))
    (def b (s pos))
    (++ pos)
    b)
  (defn varint* []
    (var value 0)
    (var big nil)
    (var shift 0)
    (var done false)
    (while (not done)
      (when (> shift 63) (malformed "protobuf varint exceeds 64 bits"))
      (def b (byte*))
      (def low (band b 0x7f))
      (if (< shift 49)
        (+= value (* low (math/pow 2 shift)))
        (do (unless big (set big (int/u64 value)))
          (set big (bor big (blshift (int/u64 low) shift)))))
      (+= shift 7)
      (when (< b 128) (set done true)))
    (cond (nil? big) value
          (compare<= big two53) (int/to-number big)
          big))
  (defn take [n]
    (when (or (not (number? n)) (> (+ pos n) end)) (malformed "protobuf ends inside a field"))
    (def out (string/slice s pos (+ pos n)))
    (+= pos n)
    out)
  (while (< pos end)
    (def tag (varint*))
    (unless (number? tag) (malformed "protobuf field number out of range"))
    (def number (math/floor (/ tag 8)))
    (def wire-type (% tag 8))
    (when (zero? number) (malformed "protobuf field number 0"))
    (array/push fields
                [number wire-type
                 (case wire-type
                   0 (varint*)
                   1 (take 8)
                   2 (take (varint*))
                   5 (take 4)
                   (malformed "unsupported protobuf wire type " wire-type))]))
  fields)

(defn pb-get
  "The value of the last field NUMBER in FIELDS (proto3: the last one wins), or nil."
  [fields number]
  (var out nil)
  (each f (or fields []) (when (= (f 0) number) (set out (f 2))))
  out)

(defn pb-all "Every value of field NUMBER in FIELDS, in order." [fields number]
  (seq [f :in (or fields []) :when (= (f 0) number)] (f 2)))

(defn pb-text "The string field NUMBER of FIELDS, or nil when absent." [fields number]
  (def v (pb-get fields number))
  (when (string? v) v))

(defn pb-text* "The string field NUMBER of FIELDS, \"\" when absent (proto3's default)." [fields number]
  (or (pb-text fields number) ""))

(defn pb-sub "The message field NUMBER of FIELDS decoded, or nil when absent." [fields number]
  (def v (pb-get fields number))
  (when (string? v) (pb-decode v)))

(defn pb-has "Whether FIELDS carries field NUMBER." [fields number]
  (truthy? (find |(= ($ 0) number) (or fields []))))

(defn pb-signed "VALUE, a 64-bit varint, as the signed integer int64 means." [value]
  (cond (nil? value) nil
        (number? value) value
        (let [s (int/s64 value)]
          (if (and (compare>= s (- two53)) (compare<= s two53)) (int/to-number s) s))))

(defn pb-oneof
  "[NUMBER VALUE] of the oneof member of FIELDS among NUMBERS: the last one
  on the wire, as a decoder settles it; nil when none is set."
  [fields numbers]
  (var out nil)
  (each f (or fields []) (when (index-of (f 0) numbers) (set out [(f 0) (f 2)])))
  out)

(defn pb-raw "FIELD, [NUMBER WIRE-TYPE VALUE], written back as it arrived." [[number wire-type value]]
  (case wire-type
    0 (varint-field number value)
    2 (len-field number value)
    (pb (field-key number wire-type) value)))

# -------------------------------------------------- google.protobuf.Value
# MCP tool arguments and input schemas cross the wire as Value messages.
# JSON here is what json/decode makes of it: tables, arrays, strings,
# numbers, booleans; nil or :null is null.

(defn- ordered-keys [d]
  (def order (when (table? d) (get d :json/order)))
  (def ks (filter |(not (nil? (get d $))) (keys d)))
  (if order
    (let [rank (tabseq [[i k] :pairs order] k i)] (sort-by |(get rank $ math/inf) (sort ks)))
    (sort ks)))

(defn json-value-bytes
  "VALUE as a google.protobuf.Value message (writeJsonValue)."
  [value]
  (cond
    (or (nil? value) (= value :null)) (pb (field-key 1 0) (varint 0))
    (= value true) (pb (field-key 4 0) (varint 1))
    (= value false) (pb (field-key 4 0) (varint 0))
    (or (string? value) (buffer? value)) (len-field 3 (string value))
    (number? value) (pb (field-key 2 1) (double-bytes value))
    (dictionary? value)
    (len-field 5 (pb (seq [k :in (ordered-keys value)]
                       (len-field 1 (pb (len-field 1 (string k))
                                        (len-field 2 (json-value-bytes (get value k))))))))
    (indexed? value)
    (len-field 6 (pb (seq [x :in value] (len-field 1 (json-value-bytes x)))))
    (len-field 3 (string value))))

(defn bytes-json-value
  "The JSON value a google.protobuf.Value message BYTES holds
  (readJsonValue): the last member wins, a message with none is :null."
  [bytes]
  (var value :null)
  (each [number wire-type item] (pb-decode bytes)
    (case number
      1 (set value :null)
      2 (when (= wire-type 1) (set value (bytes-double item)))
      3 (when (= wire-type 2) (set value item))
      4 (when (= wire-type 0) (set value (not= item 0)))
      5 (when (= wire-type 2)
          (def object @{})
          (each [n wt entry] (pb-decode item)
            (when (and (= n 1) (= wt 2))
              (def fields (pb-decode entry))
              (def inner (pb-get fields 2))
              (def v (if inner (bytes-json-value inner) :null))
              (put object (pb-text* fields 1) (if (= v :null) nil v))))
          (set value object))
      6 (when (= wire-type 2)
          (set value (seq [[n wt entry] :in (pb-decode item) :when (and (= n 1) (= wt 2))]
                       (bytes-json-value entry))))))
  value)

# ---------------------------------------------------- the Connect envelope
# One message on a Connect stream: a flag byte, the payload's length as four
# big-endian bytes, the payload (connect-frame.ts).

(def connect-compressed "Flag bit: the payload is compressed." 0x01)
(def connect-end-stream "Flag bit: the payload is the end-of-stream JSON trailer." 0x02)

(defn connect-frame "PAYLOAD wrapped as one Connect message." [payload &opt flags]
  (def n (length payload))
  (pb (string/from-bytes (or flags 0) (band (brshift n 24) 0xff) (band (brshift n 16) 0xff)
                         (band (brshift n 8) 0xff) (band n 0xff))
      payload))

(defn- frame-length [s pos]
  (+ (* (s (+ pos 1)) 16777216) (* (s (+ pos 2)) 65536) (* (s (+ pos 3)) 256) (s (+ pos 4))))

(defn connect-frames
  "[FRAMES REST]: the Connect messages BYTES holds whole, each [FLAGS
  PAYLOAD], and the bytes after the last whole one."
  [bytes]
  (var pos 0)
  (def frames @[])
  (var stop false)
  (while (and (not stop) (>= (- (length bytes) pos) 5))
    (def end (+ pos 5 (frame-length bytes pos)))
    (if (> end (length bytes))
      (set stop true)
      (do (array/push frames [(bytes pos) (string/slice bytes (+ pos 5) end)])
        (set pos end))))
  [frames (string/slice bytes pos)])

(defn connect-unary-body
  "The message of a unary answer that came Connect-framed, or nil when BYTES
  is not that (decodeConnectUnaryBody): the first frame that is not the
  end-of-stream trailer, unless a frame is cut short or compressed."
  [bytes]
  (when (>= (length bytes) 5)
    (var pos 0)
    (var out nil)
    (var stop false)
    (while (and (not stop) (<= (+ pos 5) (length bytes)))
      (def flags (bytes pos))
      (def end (+ pos 5 (frame-length bytes pos)))
      (cond (> end (length bytes)) (set stop true)
            (not= 0 (band flags connect-compressed)) (set stop true)
            (= 0 (band flags connect-end-stream)) (do (set out (string/slice bytes (+ pos 5) end)) (set stop true))
            (set pos end)))
    out))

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
