# protobuf.janet -- protobuf by hand, the Connect envelope, and gzip.
#
# One codec for every cell that speaks protobuf (cursor, devin, ...), reached
# from a cell as pb/NAME.  Ported from the two codecs the cells hub's cursor
# and devin cells carried (github.com/nodecode-ai/cells, MIT), themselves
# ported from oh-my-pi's catalog/src/discovery/protobuf.ts and
# ai/src/providers/connect-frame.ts.  Pure transforms, no I/O.
#
# No schema compiler.  A message is the concatenation of its fields in the
# order the .proto declares them (not by number), each field writer answering
# nil when proto3 leaves the field out:
#
#   - a plain scalar (string, bytes, a number, a bool) is left out at its
#     default ("", no bytes, 0, false); an `optional' one is written whenever
#     it is set, its default included (the * writers)
#   - a message field is written whenever it is set, empty included
#   - repeated strings and messages repeat the field; a repeated varint packs
#
#   (pb/cat (pb/str 1 name) (pb/int 2 count) (pb/msg 3 (pb/cat ...)))
#
# Bytes are Janet strings.  A message read back is its fields in wire order,
# each [NUMBER WIRE-TYPE VALUE]: VALUE a number for a varint (an int/u64 past
# 2^53), a string for everything else.  Fields a reader does not name ride
# along untouched (pb/raw writes one back as it came).  The typed readers take
# the last occurrence of a singular field, as proto3 does, and refuse a field
# that arrived on a wire type its type does not use.
#
# Janet's numbers are doubles and its bitwise operators 32-bit: a varint is
# built with arithmetic, a negative one (64-bit two's complement, ten bytes)
# through int/u64.
#
# Every refusal is (error {:proto-error TEXT}); pb/failure? recognizes one.

(import ./image/zlib)

(defn fail "Refuse bytes that are not the protobuf, frame or gzip they claim to be." [& parts]
  (error {:proto-error (string ;parts)}))

(defn failure? "The text of the protobuf refusal E, or nil when E is another failure." [e]
  (when (dictionary? e) (e :proto-error)))

# -------------------------------------------------------------- bytes

(def- two32 4294967296)
(def- two53 9007199254740992)

(defn cat
  "PARTS joined into one byte string: each a string or buffer, nil (left
  out), or an indexed collection of parts."
  [& parts]
  (def out @"")
  (defn walk [p]
    (cond (nil? p) nil
          (or (string? p) (buffer? p)) (buffer/push out p)
          (indexed? p) (each x p (walk x))
          (error (string "pb/cat: not bytes: " (type p)))))
  (each p parts (walk p))
  (string out))

(defn- little-endian [bytes]
  (var v 0)
  (for i 0 (length bytes) (+= v (* (bytes i) (math/pow 256 i))))
  v)

(defn- push-le [out v n]
  (var v v)
  (for _ 0 n (buffer/push-byte out (% v 256)) (set v (math/floor (/ v 256)))))

# ------------------------------------------------------------ writing

(defn varint
  "VALUE (an integer or int/u64/int/s64) as a base-128 varint; a negative one
  as its 64-bit two's complement, ten bytes, as int32 and int64 write it."
  [value]
  (def out @"")
  (if (and (number? value) (>= value 0))
    (do
      (var v (math/floor value))
      (while (>= v 128)
        (buffer/push-byte out (+ 128 (% v 128)))
        (set v (math/floor (/ v 128))))
      (buffer/push-byte out v))
    (do
      (var v (int/u64 (if (number? value) (int/s64 value) value)))
      (while (compare>= v 128)
        (buffer/push-byte out (bor 0x80 (int/to-number (band v 0x7f))))
        (set v (brushift v 7)))
      (buffer/push-byte out (int/to-number v))))
  (string out))

(defn tag "The key of field NUMBER on WIRE-TYPE." [number wire-type]
  (varint (+ (* number 8) wire-type)))

(defn len-field "Field NUMBER as the length-delimited BYTES." [number bytes]
  (cat (tag number 2) (varint (length bytes)) bytes))

(defn varint-field "Field NUMBER as the varint VALUE." [number value]
  (cat (tag number 0) (varint value)))

(defn double-bytes "VALUE as an IEEE 754 double, little-endian." [value]
  (string (buffer/push-float64 @"" :le value)))

(defn- ieee [bytes exp-bits mant-bits]
  # a double's 64 bits exceed a double's integer range: the halves are read apart
  (def lo (little-endian (string/slice bytes 0 (min 4 (length bytes)))))
  (def hi (if (> (length bytes) 4) (little-endian (string/slice bytes 4)) 0))
  (def lo-bits (* 8 (min 4 (length bytes))))
  (def hi-mant (- mant-bits lo-bits))
  (def mant (if (neg? hi-mant)
              (% lo (math/pow 2 mant-bits))
              (+ lo (* (% hi (math/pow 2 hi-mant)) (math/pow 2 lo-bits)))))
  (def top (if (neg? hi-mant) (math/floor (/ lo (math/pow 2 mant-bits)))
             (math/floor (/ hi (math/pow 2 hi-mant)))))
  (def exp-scale (math/pow 2 exp-bits))
  (def e (% top exp-scale))
  (def sign (if (>= top exp-scale) -1 1))
  (def bias (dec (math/pow 2 (dec exp-bits))))
  (def scale (math/pow 2 mant-bits))
  (cond (= e (dec exp-scale)) (if (zero? mant) (* sign math/inf) math/nan)
        (zero? e) (* sign (/ mant scale) (math/pow 2 (- 1 bias)))
        (* sign (+ 1 (/ mant scale)) (math/pow 2 (- e bias)))))

(defn bytes-double "The double the eight little-endian BYTES hold." [bytes] (ieee bytes 11 52))

(defn bytes-float "The float the four little-endian BYTES hold." [bytes] (ieee bytes 8 23))

# The proto3 field writers: nil when the field is left out.

(defn str "A string field: left out when empty or nil." [number text]
  (when (and text (pos? (length text))) (len-field number text)))

(defn str* "An `optional' string field: written whenever TEXT is set." [number text]
  (when text (len-field number text)))

(defn bin "A bytes field: left out when empty or nil." [number bytes] (str number bytes))

(defn bin* "An `optional' bytes field: written whenever BYTES is set." [number bytes]
  (str* number bytes))

(defn int "An integer field (int32, int64, uint, an enum): left out at 0 or nil." [number value]
  (when (and value (not= value 0)) (varint-field number value)))

(defn int* "An `optional' integer field: written whenever VALUE is set." [number value]
  (when value (varint-field number value)))

(defn bool "A bool field: left out when false." [number value]
  (when value (varint-field number 1)))

(defn bool*
  "An `optional' bool field: nil leaves it out, :false writes false, anything
  else true."
  [number value]
  (cond (nil? value) nil
        (= value :false) (varint-field number 0)
        (varint-field number 1)))

(defn double "A double field: left out at 0 or nil." [number value]
  (when (and value (not= value 0)) (cat (tag number 1) (double-bytes value))))

(defn msg "A message field: written whenever BYTES is set, empty included." [number bytes]
  (when bytes (len-field number bytes)))

(defn msgs "A repeated message (or string, or bytes) field, LIST already encoded." [number list]
  (map |(len-field number $) (or list [])))

(defn strs "A repeated string field." [number list] (msgs number list))

(defn packed "A repeated varint field, packed into one entry; left out when empty." [number values]
  (when (and values (not (empty? values)))
    (len-field number (cat (map varint values)))))

(defn bytes-map
  "A map<string, bytes> field from PAIRS [[KEY BYTES] ...] in order; each
  entry leaves out an empty key or value."
  [number pairs]
  (map (fn [[k v]] (len-field number (cat (str 1 k) (bin 2 v)))) pairs))

# ------------------------------------------------------------ reading

(defn read-varint
  "[VALUE NEXT] of the varint at POS in BYTES: a number, or an int/u64 past 2^53."
  [bytes pos]
  (var value 0)
  (var big nil)
  (var shift 0)
  (var p pos)
  (var done false)
  (while (not done)
    (when (>= p (length bytes)) (fail "a varint runs past the end of the message"))
    (when (>= shift 70) (fail "a varint is longer than ten bytes"))
    (def b (bytes p))
    (++ p)
    (def group (band b 0x7f))
    (if (< shift 49)
      (+= value (* group (math/pow 2 shift)))
      (do (unless big (set big (int/u64 value)))
        (set big (bor big (blshift (int/u64 group) shift)))))
    (+= shift 7)
    (when (< b 128) (set done true)))
  [(cond (nil? big) value
         (compare<= big two53) (int/to-number big)
         big)
   p])

(defn decode
  "The fields of the message BYTES holds, in wire order, each [NUMBER
  WIRE-TYPE VALUE]: VALUE a number for a varint, else the field's bytes."
  [bytes]
  (def s (string (or bytes "")))
  (def n (length s))
  (def out @[])
  (var p 0)
  (defn take [number count]
    (when (or (not (number? count)) (> (+ p count) n))
      (fail "field " number " runs past the end of the message"))
    (def v (string/slice s p (+ p count)))
    (+= p count)
    v)
  (while (< p n)
    (def [key next] (read-varint s p))
    (set p next)
    (unless (number? key) (fail "a field number out of range"))
    (def number (math/floor (/ key 8)))
    (def wire-type (% key 8))
    (when (zero? number) (fail "field number 0"))
    (array/push out
      [number wire-type
       (case wire-type
         0 (let [[v nx] (read-varint s p)] (set p nx) v)
         1 (take number 8)
         2 (let [[len nx] (read-varint s p)] (set p nx) (take number len))
         5 (take number 4)
         (fail "unsupported protobuf wire type " wire-type))]))
  out)

(defn raw "FIELD, [NUMBER WIRE-TYPE VALUE], written back as it arrived." [[number wire-type value]]
  (case wire-type
    0 (varint-field number value)
    2 (len-field number value)
    (cat (tag number wire-type) value)))

(defn value "The value of the last field NUMBER in FIELDS, whatever its wire type, or nil." [fields number]
  (var out nil)
  (each f (or fields []) (when (= (f 0) number) (set out (f 2))))
  out)

(defn values "Every value of field NUMBER in FIELDS, in order, whatever its wire type." [fields number]
  (seq [f :in (or fields []) :when (= (f 0) number)] (f 2)))

(defn has "Whether FIELDS carries field NUMBER." [fields number]
  (truthy? (find |(= ($ 0) number) (or fields []))))

(defn oneof
  "[NUMBER VALUE] of the oneof member of FIELDS among NUMBERS: the last one on
  the wire, as a decoder settles it; nil when none is set."
  [fields numbers]
  (var out nil)
  (each f (or fields []) (when (index-of (f 0) numbers) (set out [(f 0) (f 2)])))
  out)

(defn entries
  "Every value of field NUMBER in FIELDS, each checked to have come on WIRE-TYPE."
  [fields number wire-type]
  (seq [[f w v] :in (or fields []) :when (= f number)]
    (if (= w wire-type) v (fail "field " number " arrived as wire type " w ", not " wire-type))))

(defn entry "The last value of the singular field NUMBER on WIRE-TYPE, or nil." [fields number wire-type]
  (last (entries fields number wire-type)))

(defn utf8? "Whether BYTES are well-formed UTF-8." [bytes]
  (def n (length bytes))
  (var i 0)
  (var ok true)
  (while (and ok (< i n))
    (def b (bytes i))
    (def extra (cond (< b 0x80) 0 (= (band b 0xe0) 0xc0) (if (>= b 0xc2) 1 -1)
                     (= (band b 0xf0) 0xe0) 2 (and (= (band b 0xf8) 0xf0) (<= b 0xf4)) 3 -1))
    (if (or (neg? extra) (> (+ i extra 1) n))
      (set ok false)
      (do (for k 1 (inc extra) (unless (= 0x80 (band (bytes (+ i k)) 0xc0)) (set ok false)))
        (+= i (inc extra)))))
  ok)

(defn- text-of [bytes]
  (unless (utf8? bytes) (fail "a string field is not UTF-8"))
  (string bytes))

(defn text "The string field NUMBER of FIELDS, or nil when absent." [fields number]
  (when-let [b (entry fields number 2)] (text-of b)))

(defn text* "The string field NUMBER of FIELDS, \"\" when absent (proto3's default)." [fields number]
  (or (text fields number) ""))

(defn texts "The repeated string field NUMBER of FIELDS." [fields number]
  (map text-of (entries fields number 2)))

(defn bytes-of "The bytes field NUMBER of FIELDS, or nil when absent." [fields number]
  (entry fields number 2))

(defn sub "The message field NUMBER of FIELDS decoded, or nil when absent." [fields number]
  (when-let [b (entry fields number 2)] (decode b)))

(defn subs "The repeated message field NUMBER of FIELDS, each decoded." [fields number]
  (map decode (entries fields number 2)))

(defn uint "The unsigned varint field NUMBER, 0 when absent." [fields number]
  (or (entry fields number 0) 0))

(defn signed "VALUE, a 64-bit varint, as the signed integer int64 means." [value]
  (cond (nil? value) nil
        (number? value) value
        (let [s (int/s64 value)]
          (if (and (compare>= s (- two53)) (compare<= s two53)) (int/to-number s) s))))

(defn int64 "The int64 field NUMBER, signed, 0 when absent." [fields number]
  (signed (uint fields number)))

(defn int32 "The int32 (or enum) field NUMBER, signed, 0 when absent." [fields number]
  (def v (uint fields number))
  (def low (if (number? v) (% v two32) (int/to-number (band v 0xffffffff))))
  (if (>= low 2147483648) (- low two32) low))

(defn flag "The bool field NUMBER." [fields number] (not= 0 (uint fields number)))

(defn double-value "The double field NUMBER, 0 when absent." [fields number]
  (if-let [b (entry fields number 1)] (bytes-double b) 0))

(defn float-value "The float field NUMBER, 0 when absent." [fields number]
  (if-let [b (entry fields number 5)] (bytes-float b) 0))

# -------------------------------------------------- google.protobuf.Value
# JSON as json/decode makes it: tables, arrays, strings, numbers, booleans;
# nil or :null is null.

(defn- ordered-keys [d]
  (def order (when (table? d) (get d :json/order)))
  (def ks (filter |(not (nil? (get d $))) (keys d)))
  (if order
    (let [rank (tabseq [[i k] :pairs order] k i)] (sort-by |(get rank $ math/inf) (sort ks)))
    (sort ks)))

(defn json-value-bytes "VALUE as a google.protobuf.Value message." [value]
  (cond
    (or (nil? value) (= value :null)) (cat (tag 1 0) (varint 0))
    (= value true) (cat (tag 4 0) (varint 1))
    (= value false) (cat (tag 4 0) (varint 0))
    (or (string? value) (buffer? value)) (len-field 3 (string value))
    (number? value) (cat (tag 2 1) (double-bytes value))
    (dictionary? value)
    (len-field 5 (cat (seq [k :in (ordered-keys value)]
                        (len-field 1 (cat (len-field 1 (string k))
                                          (len-field 2 (json-value-bytes (get value k))))))))
    (indexed? value)
    (len-field 6 (cat (seq [x :in value] (len-field 1 (json-value-bytes x)))))
    (len-field 3 (string value))))

(defn bytes-json-value
  "The JSON value the google.protobuf.Value message BYTES holds: the last
  member wins, a message with none is :null."
  [bytes]
  (var out :null)
  (each [number wire-type item] (decode bytes)
    (case number
      1 (set out :null)
      2 (when (= wire-type 1) (set out (bytes-double item)))
      3 (when (= wire-type 2) (set out item))
      4 (when (= wire-type 0) (set out (not= item 0)))
      5 (when (= wire-type 2)
          (def object @{})
          (each [n wt e] (decode item)
            (when (and (= n 1) (= wt 2))
              (def fields (decode e))
              (def inner (value fields 2))
              (def v (if (string? inner) (bytes-json-value inner) :null))
              (put object (text* fields 1) (if (= v :null) nil v))))
          (set out object))
      6 (when (= wire-type 2)
          (set out (seq [[n wt e] :in (decode item) :when (and (= n 1) (= wt 2))]
                     (bytes-json-value e))))))
  out)

# ---------------------------------------------------- the Connect envelope
# One message on a Connect stream: a flag byte (1 compressed, 2 the
# end-of-stream JSON trailer), the payload's length as four big-endian bytes,
# the payload.

(def compressed-flag "Flag bit: the payload is compressed." 1)
(def end-stream-flag "Flag bit: the payload is the end-of-stream JSON trailer." 2)
(def max-frame-payload "The largest payload a frame may announce." (* 16 1024 1024))

(defn frame "PAYLOAD in one Connect envelope." [payload &opt flags]
  (def n (length payload))
  (def out @"")
  (buffer/push-byte out (or flags 0)
                    (% (math/floor (/ n 16777216)) 256) (% (math/floor (/ n 65536)) 256)
                    (% (math/floor (/ n 256)) 256) (% n 256))
  (buffer/push out payload)
  (string out))

(defn- frame-length [s pos]
  (+ (* (s (+ pos 1)) 16777216) (* (s (+ pos 2)) 65536) (* (s (+ pos 3)) 256) (s (+ pos 4))))

(defn frames
  "[FRAMES REST]: the envelopes BYTES holds whole, each [FLAGS PAYLOAD], and
  the bytes after the last whole one."
  [bytes]
  (var pos 0)
  (def out @[])
  (var stop false)
  (while (and (not stop) (>= (- (length bytes) pos) 5))
    (def end (+ pos 5 (frame-length bytes pos)))
    (if (> end (length bytes))
      (set stop true)
      (do (array/push out [(bytes pos) (string/slice bytes (+ pos 5) end)])
        (set pos end))))
  [out (string/slice bytes pos)])

(defn frame-reader
  "A reader of envelopes arriving in pieces: (feed PIECE) adds bytes and
  answers every complete frame as [FLAGS PAYLOAD]; (pending) the count of
  bytes held that make no whole frame yet.  A frame announcing more than
  `max-frame-payload' is refused."
  []
  (def buf @"")
  {:feed (fn [piece]
           (buffer/push buf piece)
           (def out @[])
           (var go true)
           (while (and go (>= (length buf) 5))
             (def len (frame-length buf 0))
             (when (> len max-frame-payload)
               (fail "Connect frame length " len " exceeds " max-frame-payload "-byte cap"))
             (if (< (length buf) (+ 5 len))
               (set go false)
               (do (array/push out [(buf 0) (string/slice buf 5 (+ 5 len))])
                 (def rest (buffer/slice buf (+ 5 len)))
                 (buffer/clear buf)
                 (buffer/push buf rest))))
           out)
   :pending (fn [] (length buf))})

(defn decode-frames
  "Every envelope in BYTES, as [FLAGS PAYLOAD] in order; a stream that ends
  inside one is refused."
  [bytes]
  (def r (frame-reader))
  (def out ((r :feed) bytes))
  (def left ((r :pending)))
  (cond (zero? left) out
        (< left 5) (fail "the stream ended inside a frame header")
        (fail "the stream ended inside a frame")))

(defn unary-body
  "The message of a unary answer that came Connect-framed, or nil when BYTES
  is not that: the first frame that is not the end-of-stream trailer, unless
  a frame is cut short or compressed."
  [bytes]
  (when (>= (length bytes) 5)
    (var pos 0)
    (var out nil)
    (var stop false)
    (while (and (not stop) (<= (+ pos 5) (length bytes)))
      (def flags (bytes pos))
      (def end (+ pos 5 (frame-length bytes pos)))
      (cond (> end (length bytes)) (set stop true)
            (not= 0 (band flags compressed-flag)) (set stop true)
            (= 0 (band flags end-stream-flag)) (do (set out (string/slice bytes (+ pos 5) end)) (set stop true))
            (set pos end)))
    out))

# ------------------------------------------------------------------- gzip

(defn gzip
  "BYTES as one gzip member of stored deflate blocks (RFC 1951 BTYPE 00), as
  oh-my-pi writes a request frame."
  [bytes]
  (def bytes (string bytes))
  (def out @"\x1f\x8b\x08\x00\x00\x00\x00\x00\x00\xff")
  (def total (length bytes))
  (if (zero? total)
    (buffer/push out "\x01\x00\x00\xff\xff")
    (loop [start :range [0 total 0xffff]]
      (def end (min total (+ start 0xffff)))
      (def size (- end start))
      (buffer/push-byte out (if (= end total) 1 0))
      (push-le out size 2)
      (push-le out (- 0xffff size) 2)
      (buffer/push out (string/slice bytes start end))))
  (push-le out (zlib/crc32 bytes) 4)
  (push-le out (% total two32) 4)
  (string out))

(defn gunzip "The bytes the gzip member BYTES holds, whatever its blocks." [bytes]
  (def b (string bytes))
  (def n (length b))
  (unless (and (>= n 18) (= 0x1f (b 0)) (= 0x8b (b 1)) (= 8 (b 2)))
    (fail "not a gzip member"))
  (def flg (b 3))
  (var p 10)
  (defn skip-z [] (while (and (< p n) (not= 0 (b p))) (++ p)) (++ p))
  (when (pos? (band flg 4)) (+= p (+ 2 (b p) (* 256 (b (inc p))))))
  (when (pos? (band flg 8)) (skip-z))
  (when (pos? (band flg 16)) (skip-z))
  (when (pos? (band flg 2)) (+= p 2))
  (def [member past] (try (zlib/inflate-raw b p) ([e] (fail "not a gzip member: " e))))
  (when (> (+ past 8) n) (fail "not a gzip member: its trailer is missing"))
  (unless (= (little-endian (string/slice b past (+ past 4))) (zlib/crc32 member))
    (fail "not a gzip member: its CRC does not match"))
  (string member))
