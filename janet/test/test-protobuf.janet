# test-protobuf.janet -- the kit's protobuf codec (nodecode/protobuf.janet,
# pb/... in a cell): fields written and read back, google.protobuf.Value,
# the Connect envelope and gzip.
#
# The expected bytes are written out by hand (a tag byte is (NUMBER << 3) |
# WIRE-TYPE: 0x0a field 1 bytes, 0x10 field 2 varint, ...), never produced by
# the codec under test.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /nodecode/protobuf :as pb)

(defn b
  "PARTS as one byte string: a number is a byte, a string its bytes, an
  indexed its parts."
  [& parts]
  (def out @"")
  (defn add [p]
    (cond (nil? p) nil
          (number? p) (buffer/push-byte out p)
          (or (string? p) (buffer? p)) (buffer/push out p)
          (indexed? p) (each x p (add x))))
  (each p parts (add p))
  (string out))

(defn len "A length-delimited field: the TAG byte, the length, PARTS." [tag & parts]
  (def body (b ;parts))
  (def n @"")
  (var v (length body))
  (while (>= v 128) (buffer/push-byte n (bor 0x80 (band v 0x7f))) (set v (brshift v 7)))
  (buffer/push-byte n v)
  (b tag n body))

(defn frame [payload &opt flags]
  (def n (length payload))
  (b (or flags 0) (band (brshift n 24) 0xff) (band (brshift n 16) 0xff) (band (brshift n 8) 0xff) (band n 0xff) payload))

(defn refuses [f] (truthy? (try (do (f) false) ([e] (pb/failure? e)))))

(deftest "varints are written as protobuf writes them"
  (check (= (b 0xac 0x02) (pb/varint 300)))
  (check (= (b 0) (pb/varint 0)))
  (check (= (b 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01) (pb/varint -1)) "a negative is ten bytes")
  (check (= (b 0x80 0x80 0x80 0x80 0x10) (pb/varint 4294967296)))
  (def [v next] (pb/read-varint (b 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01) 0))
  (check (= 10 next))
  (check (= -1 (pb/signed v)) "ten bytes read back as int64 -1")
  (check (= -1 (pb/int32 [[5 0 v]] 5)) "and as int32 -1")
  (check (refuses |(pb/read-varint (b 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01) 0))
         "eleven bytes are refused"))

(deftest "proto3 leaves a plain field at its default out, an optional one in"
  (check (= (b 0x0a 2 "hi" 0x10 0x07 0x18 1) (pb/cat (pb/str 1 "hi") (pb/int 2 7) (pb/bool 3 true))))
  (check (= "" (pb/cat (pb/str 1 "") (pb/str 1 nil) (pb/int 2 0) (pb/bool 3 false) (pb/double 4 0)))
         "defaults are left out")
  (check (= (b 0x0a 0 0x10 0 0x18 0) (pb/cat (pb/str* 1 "") (pb/int* 2 0) (pb/bool* 3 :false)))
         "an optional field set to its default is written")
  (check (= (b 0x0a 0) (pb/msg 1 "")) "an empty message is written")
  (check (nil? (pb/msg 1 nil)))
  (check (= (b 0x0a 1 "a" 0x0a 1 "b") (pb/cat (pb/strs 1 ["a" "b"]))) "a repeated field repeats")
  (check (= (b 0x0a 3 1 0xac 0x02) (pb/packed 1 [1 300])) "a repeated varint packs")
  (check (nil? (pb/packed 1 [])))
  (check (= (b 0x0a 6 0x0a 1 "k" 0x12 1 "x") (pb/cat (pb/bytes-map 1 [["k" "x"]])))
         "a map entry")
  (check (= (b 0x0a 3 0x0a 1 "k") (pb/cat (pb/bytes-map 1 [["k" ""]]))) "a map entry leaves an empty value out"))

(deftest "fields read back in wire order, the last of a repeat winning"
  (def fields (pb/decode (b 0x08 0x96 0x01 (len 0x12 "hi") 0x08 0x05)))
  (check (deep= @[1 2 1] (map |($ 0) fields)))
  (check (= 150 ((fields 0) 2)))
  (check (= 5 (pb/value fields 1)) "the last of a repeated scalar wins")
  (check (deep= @[150 5] (pb/values fields 1)))
  (check (= "hi" (pb/text fields 2)))
  (check (nil? (pb/text fields 9)) "an absent string is nil")
  (check (= "" (pb/text* fields 9)) "or proto3's empty string")
  (check (= 5 (pb/uint fields 1)))
  (check (= 0 (pb/uint fields 9)))
  (check (pb/flag fields 1))
  (check (pb/has fields 2))
  (check (not (pb/has fields 3)))
  (check (deep= [2 "hi"] (pb/oneof fields [2 3])))
  (check (refuses |(pb/text fields 1)) "a varint read as a string is refused")
  (check (refuses |(pb/decode (b 0x12 0x05 "hi"))) "a field cut short is refused")
  (check (refuses |(pb/decode (b 0x0b 1))) "a group wire type is refused")
  (check (refuses |(pb/decode (b 0x00 1))) "field number 0 is refused")
  (check (refuses |(pb/text (pb/decode (len 0x0a 0xff 0xfe)) 1)) "a string that is not UTF-8 is refused")
  (check (= (b 0x0a 0x02 "hi" 0x10 0x07 0x1d 1 2 3 4) (pb/cat (pb/raw [1 2 "hi"]) (pb/raw [2 0 7]) (pb/raw [3 5 (b 1 2 3 4)])))
         "a field read goes back as it came")
  (def nested (pb/decode (b (len 0x0a 0x08 1) (len 0x0a 0x08 2))))
  (check (deep= @[@[[1 0 1]] @[[1 0 2]]] (pb/subs nested 1)) "repeated messages decode")
  (check (deep= @[[1 0 2]] (pb/sub nested 1)) "the last one is the singular one"))

(deftest "doubles and floats"
  (check (= (b 0x11 0 0 0 0 0 0 0xf8 0x3f) (pb/double 2 1.5)) "1.5 is the double 0x3ff8000000000000")
  (check (= 0.4 (pb/double-value (pb/decode (b 0x29 0x9a 0x99 0x99 0x99 0x99 0x99 0xd9 0x3f)) 5)))
  (check (= -2.5 (pb/bytes-double (pb/double-bytes -2.5))))
  (check (= 0 (pb/double-value [] 5)))
  (def f @"")
  (buffer/push-float32 f :le 0.5)
  (check (= 0.5 (pb/float-value (pb/decode (b 0x15 f)) 2)))
  (check (= math/inf (pb/bytes-double (pb/double-bytes math/inf))))
  (check (= 5e-324 (pb/bytes-double (pb/double-bytes 5e-324))) "a subnormal"))

(deftest "google.protobuf.Value carries JSON"
  # struct_value 5 { fields 1 { key 1, value 2 } }; string_value 3, bool_value 4
  (check (= (len 0x2a (len 0x0a (len 0x0a "a") (len 0x12 (len 0x1a "x")))
                      (len 0x0a (len 0x0a "b") (len 0x12 0x20 0x01)))
            (pb/json-value-bytes {"a" "x" "b" true})))
  (check (= (b 0x11 0 0 0 0 0 0 0xf8 0x3f) (pb/json-value-bytes 1.5)))
  (check (= (b 0x08 0) (pb/json-value-bytes nil)) "null")
  (def v (pb/bytes-json-value (len 0x2a (len 0x0a (len 0x0a "n")
                                              (len 0x12 (len 0x32 (len 0x0a 0x11 0 0 0 0 0 0 0xf0 0x3f)
                                                             (len 0x0a 0x08 0x00)
                                                             (len 0x0a 0x20 0x01)))))))
  (check (deep= @[1 :null true] (v "n")) (string/format "%j" v))
  (def round @{"list" @[1 "two" false] "object" @{"k" "v"}})
  (check (deep= round (pb/bytes-json-value (pb/json-value-bytes round))) "a round trip"))

(deftest "Connect messages are framed and unframed"
  (check (= (b 0 0 0 0 3 1 2 3) (pb/frame (b 1 2 3))))
  (check (= (b 1 0 0 0 3 1 2 3) (pb/frame (b 1 2 3) pb/compressed-flag)))
  (def [frames rest] (pb/frames (b (frame (b 9)) (frame "{}" 2) 0 0 0)))
  (check (deep= @[0 2] (map |($ 0) frames)))
  (check (= "{}" ((frames 1) 1)))
  (check (= (b 0 0 0) rest) "a frame cut short waits for the rest")
  (check (= (b 7 7) (pb/unary-body (b (frame "{}" 2) (frame (b 7 7))))))
  (check (nil? (pb/unary-body (frame (b 7) 1))) "a compressed frame is not read")
  (def r (pb/frame-reader))
  (def whole (b (frame "ab") (frame "c" 2)))
  (check (empty? ((r :feed) (string/slice whole 0 3))) "a header in pieces")
  (check (deep= @[[0 "ab"]] ((r :feed) (string/slice whole 3 8))))
  (check (= 1 ((r :pending))))
  (check (deep= @[[2 "c"]] ((r :feed) (string/slice whole 8))))
  (check (deep= @[[0 "ab"] [2 "c"]] (pb/decode-frames whole)))
  (check (refuses |(pb/decode-frames (b 0 1 0 0 1))) "a stream ending in a frame refuses")
  (check (refuses |(pb/decode-frames (b 0 0 0 0 5 1 2))) "a payload cut short")
  (check (refuses |(pb/decode-frames (b 0 0))) "a header cut short")
  (check (refuses |(pb/decode-frames (b 0 2 0 0 0))) "a frame past the cap"))

(deftest "gzip round trips, and a real gzip inflates"
  (def big (string/join (seq [i :range [0 70000]] (string/from-bytes (% (* i 7) 251)))))
  (check (= big (pb/gunzip (pb/gzip big))) "stored blocks over two")
  (check (= "" (pb/gunzip (pb/gzip ""))))
  # zlib's gzip -9 of the field {3: "Hello"}
  (check (= (b 0x1a 5 "Hello")
            (pb/gunzip (b 0x1f 0x8b 0x08 0x00 0x00 0x00 0x00 0x00 0x02 0xff 0x93 0x62 0xf5 0x48 0xcd 0xc9
                          0xc9 0x07 0x00 0xd2 0xf3 0xfc 0x3f 0x07 0x00 0x00 0x00))))
  (check (refuses |(pb/gunzip "not gzip")))
  (def g (buffer (pb/gzip "abc")))
  (put g (- (length g) 6) 0)
  (check (refuses |(pb/gunzip g)) "a CRC that does not match"))

(deftest "a string field is UTF-8 whatever it is given; a bytes field is as given"
  (def fields (pb/decode (pb/cat (pb/str 1 "caf\xe9") (pb/bin 2 "\xe9\x00") (pb/str* 3 "漢") ;(pb/strs 4 ["\xe6\x97" "b"]))))
  (check (= "caf\uFFFD" (pb/text fields 1)))
  (check (= "\xe9\x00" (string (pb/value fields 2))))
  (check (= "漢" (pb/text fields 3)))
  (check (deep= @["\uFFFD" "b"] (pb/texts fields 4)) (string/format "%q" (pb/texts fields 4))))

(finish)
