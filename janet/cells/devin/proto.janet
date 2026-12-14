# proto.janet -- protobuf by hand, the Connect envelope, and gzip.
#
# SPDX-License-Identifier: MIT
# Ported from nodecode-devin in the Nodecode cells hub (github.com/nodecode-ai/cells,
# MIT), itself ported from oh-my-pi (see NOTICE): the wire codec of
# catalog/src/discovery/protobuf.ts as far as the Cascade messages reach,
# the field numbers of catalog/src/discovery/devin-proto.ts, and the Connect
# envelope of ai/src/providers/connect-frame.ts. Pure transforms.
#
# Encoding follows omp's codec byte for byte: fields go out in the order the
# descriptor lists them (not by number), a proto3 scalar at its default
# (empty string, zero, false) is left out, a sub-message is written whenever
# it is present, and a repeated enum is packed. Decoding keeps every field
# as it arrived, as [FIELD WIRE-TYPE VALUE]; the readers take the last
# occurrence of a singular field and refuse a wire type the descriptor does
# not name.
#
# Janet's numbers are doubles and its bitwise operators 32-bit: a varint is
# built with arithmetic, a negative one (64-bit two's complement, ten bytes)
# through int/u64, and one past 2^53 is read back as an int/u64.
#
# The Connect envelope is one flag byte (1 compressed, 2 end of stream), a
# 4-byte big-endian length and the payload. A request frame is gzipped as
# omp's is, as one gzip member of stored deflate blocks (as upstream writes
# it); answers are inflated whatever their blocks.

(defn proto-fail
  "Raise a protobuf failure: a table whose :proto-error says what broke."
  [& parts]
  (error {:proto-error (string ;parts)}))

(defn proto-failure? [e] (and (dictionary? e) (e :proto-error)))

# ---------------------------------------------------------------- writer

(def- two-32 4294967296)

(defn put-varint
  "VALUE (an integer) onto buffer OUT as a base-128 varint; a negative one as
  its 64-bit two's complement, ten bytes, as protobuf writes an int32."
  [out value]
  (if (neg? value)
    (do
      (var u (int/u64 (int/s64 value)))
      (for i 0 10
        (def low (int/to-number (band u 0x7f)))
        (set u (brshift u 7))
        (buffer/push-byte out (if (< i 9) (bor low 0x80) low))))
    (do
      (var v value)
      (while (>= v 128)
        (buffer/push-byte out (+ 128 (% v 128)))
        (set v (math/floor (/ v 128))))
      (buffer/push-byte out v)))
  out)

(defn- put-tag [out field wire] (put-varint out (+ (* field 8) wire)))

(defn- put-length-delimited [out field bytes]
  (put-tag out field 2)
  (put-varint out (length bytes))
  (buffer/push out bytes))

(defn pb-string "A string field; empty or nil is the default, left out." [out field v]
  (when (and v (not (empty? v))) (put-length-delimited out field v)))

(defn pb-present-string "An `optional' string field: written whenever V is a string." [out field v]
  (when (or (string? v) (buffer? v)) (put-length-delimited out field v)))

(defn pb-varint "A uint, int or enum field; zero or nil is left out." [out field v]
  (when (and v (not= v 0)) (put-tag out field 0) (put-varint out v)))

(defn pb-bool "A bool field; false is left out." [out field v]
  (when v (put-tag out field 0) (put-varint out 1)))

(defn pb-double "A double field; zero is left out." [out field v]
  (when (and v (not= v 0))
    (put-tag out field 1)
    (buffer/push-float64 out :le v)))

(defn pb-message "A sub-message field, written whenever present (BYTES; nil when absent)." [out field bytes]
  (when bytes (put-length-delimited out field bytes)))

(defn pb-strings "A repeated string field." [out field vs]
  (each v (or vs []) (put-length-delimited out field v)))

(defn pb-messages "A repeated message field: one entry per encoded message." [out field encoded]
  (each m (or encoded []) (put-length-delimited out field m)))

(defn pb-packed "A repeated varint field, packed into one entry." [out field vs]
  (when (and vs (not (empty? vs)))
    (def inner @"")
    (each v vs (put-varint inner v))
    (put-length-delimited out field inner)))

# ---------------------------------------------------------------- reader

(defn read-varint
  "[VALUE NEXT] of the varint at POS in BYTES: a number, or an int/u64 past 2^53."
  [bytes pos]
  (var value 0)
  (var big nil)
  (var shift 0)
  (var p pos)
  (var done false)
  (while (not done)
    (when (>= p (length bytes)) (proto-fail "a varint runs past the end of the message"))
    (when (>= shift 70) (proto-fail "a varint is longer than ten bytes"))
    (def b (bytes p))
    (++ p)
    (def group (band b 0x7f))
    (if (< shift 49)
      (+= value (* group (math/pow 2 shift)))
      (do (unless big (set big (int/u64 value)))
        (set big (bor big (blshift (int/u64 group) shift)))))
    (+= shift 7)
    (when (zero? (band b 0x80)) (set done true)))
  (if big
    (let [hi (int/to-number (brshift big 32)) lo (int/to-number (band big 0xffffffff))]
      [(if (< hi 2097152) (+ (* hi two-32) lo) big) p])
    [value p]))

(defn- little-endian [bytes]
  (var v 0)
  (for i 0 (length bytes) (+= v (* (bytes i) (math/pow 256 i))))
  v)

(defn decode-fields
  "Every field BYTES carries, in order, as [FIELD WIRE VALUE]: VALUE a number
  for a varint or fixed field (the raw bytes of a fixed one are kept as
  [:fixed BYTES]), a string for a length-delimited one."
  [bytes]
  (def bytes (string bytes))
  (def n (length bytes))
  (def out @[])
  (var p 0)
  (defn take [field count]
    (when (> (+ p count) n) (proto-fail "field " field " runs past the end of the message"))
    (def s (string/slice bytes p (+ p count)))
    (+= p count)
    s)
  (while (< p n)
    (def [tag next] (read-varint bytes p))
    (set p next)
    (def field (if (number? tag) (math/floor (/ tag 8)) (int/to-number (brshift tag 3))))
    (def wire (if (number? tag) (% tag 8) (int/to-number (band tag 7))))
    (when (zero? field) (proto-fail "field number 0"))
    (array/push out
      [field wire
       (case wire
         0 (let [[v nx] (read-varint bytes p)] (set p nx) v)
         1 (take field 8)
         2 (let [[len nx] (read-varint bytes p)] (set p nx) (take field len))
         5 (take field 4)
         (proto-fail "unsupported protobuf wire type " wire))]))
  out)

(defn field-entries
  "The values of FIELD in the decoded MESSAGE, each checked to ride WIRE."
  [message field wire]
  (seq [[f w v] :in (or message []) :when (= f field)]
    (if (= w wire) v (proto-fail "field " field " arrived as wire type " w ", not " wire))))

(defn field-last "The last value of the singular FIELD, or nil." [message field wire]
  (last (field-entries message field wire)))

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
  (unless (utf8? bytes) (proto-fail "a string field is not UTF-8"))
  (string bytes))

(defn pb-text "The string FIELD, \"\" when absent." [m field]
  (if-let [b (field-last m field 2)] (text-of b) ""))

(defn pb-present-text "The `optional' string FIELD, or nil." [m field]
  (when-let [b (field-last m field 2)] (text-of b)))

(defn pb-texts "The repeated string FIELD." [m field] (map text-of (field-entries m field 2)))

(defn pb-uint "The unsigned varint FIELD, 0 when absent." [m field] (or (field-last m field 0) 0))

(defn pb-int32 "The int32 (or enum) FIELD, signed, 0 when absent." [m field]
  (def v (pb-uint m field))
  (def low (if (number? v) (% v two-32) (int/to-number (band v 0xffffffff))))
  (if (>= low 2147483648) (- low two-32) low))

(defn pb-flag "The bool FIELD." [m field] (not= 0 (pb-uint m field)))

(defn- ieee [bytes exp-bits mant-bits]
  (def bits (little-endian bytes))
  (def mant-scale (math/pow 2 mant-bits))
  (def mant (% bits mant-scale))
  (def rest (math/floor (/ bits mant-scale)))
  (def exp-scale (math/pow 2 exp-bits))
  (def e (% rest exp-scale))
  (def sign (if (>= rest exp-scale) -1 1))
  (def bias (dec (math/pow 2 (dec exp-bits))))
  (cond
    (= e (dec exp-scale)) (if (zero? mant) (* sign math/inf) math/nan)
    (zero? e) (* sign (/ mant mant-scale) (math/pow 2 (- 1 bias)))
    (* sign (+ 1 (/ mant mant-scale)) (math/pow 2 (- e bias)))))

(defn- double-bytes-value [b]
  # a double's 64 bits exceed a double's integer range: halves read apart
  (def lo (little-endian (string/slice b 0 4)))
  (def hi (little-endian (string/slice b 4 8)))
  (def mant (+ lo (* (% hi 1048576) two-32)))
  (def e (% (math/floor (/ hi 1048576)) 2048))
  (def sign (if (>= hi 2147483648) -1 1))
  (def scale (math/pow 2 52))
  (cond
    (= e 2047) (if (zero? mant) (* sign math/inf) math/nan)
    (zero? e) (* sign (/ mant scale) (math/pow 2 -1022))
    (* sign (+ 1 (/ mant scale)) (math/pow 2 (- e 1023)))))

(defn pb-double-value "The double FIELD, 0 when absent." [m field]
  (if-let [b (field-last m field 1)] (double-bytes-value b) 0))

(defn pb-float-value "The float FIELD as a number, 0 when absent." [m field]
  (if-let [b (field-last m field 5)] (ieee b 8 23) 0))

(defn pb-sub "The sub-message FIELD decoded, or nil." [m field]
  (when-let [b (field-last m field 2)] (decode-fields b)))

(defn pb-subs "The repeated message FIELD, each decoded." [m field]
  (map decode-fields (field-entries m field 2)))

# ------------------------------------------------------- Connect envelope

(def compressed-flag "Flag bit: the payload is gzipped." 1)
(def end-stream-flag "Flag bit: the payload is the end-of-stream JSON trailer." 2)
(def max-frame-payload
  "The largest payload a frame may announce (omp's MAX_CONNECT_FRAME_PAYLOAD)."
  (* 16 1024 1024))

(defn connect-frame "PAYLOAD in one Connect envelope." [payload &opt flags]
  (def n (length payload))
  (def out @"")
  (buffer/push-byte out (or flags 0))
  (buffer/push-byte out (% (math/floor (/ n 16777216)) 256) (% (math/floor (/ n 65536)) 256)
                    (% (math/floor (/ n 256)) 256) (% n 256))
  (buffer/push out payload)
  out)

(defn frame-reader
  "A reader of Connect envelopes from pieces: (feed PIECE) adds bytes and
  answers every complete frame as [FLAGS PAYLOAD]; (pending) the bytes held
  that make no whole frame yet."
  []
  (def buf @"")
  {:feed (fn [piece]
           (buffer/push buf piece)
           (def frames @[])
           (var go true)
           (while (and go (>= (length buf) 5))
             (def len (+ (* (buf 1) 16777216) (* (buf 2) 65536) (* (buf 3) 256) (buf 4)))
             (when (> len max-frame-payload)
               (proto-fail "Devin Connect frame length " len " exceeds " max-frame-payload "-byte cap"))
             (if (< (length buf) (+ 5 len))
               (set go false)
               (do (array/push frames [(buf 0) (string/slice buf 5 (+ 5 len))])
                 (def rest (buffer/slice buf (+ 5 len)))
                 (buffer/clear buf)
                 (buffer/push buf rest))))
           frames)
   :pending (fn [] (length buf))})

(defn decode-connect-frames
  "Every envelope in BYTES, as [FLAGS PAYLOAD] in order; a stream that ends
  inside one refuses."
  [bytes]
  (def r (frame-reader))
  (def frames ((r :feed) bytes))
  (def left ((r :pending)))
  (cond (zero? left) frames
        (< left 5) (proto-fail "the stream ended inside a frame header")
        (proto-fail "the stream ended inside a frame")))

# ------------------------------------------------------------------- gzip

(defn- push-u16 [out v] (buffer/push-byte out (% v 256) (% (math/floor (/ v 256)) 256)))
(defn- push-u32 [out v]
  (buffer/push-byte out (% v 256) (% (math/floor (/ v 256)) 256)
                    (% (math/floor (/ v 65536)) 256) (% (math/floor (/ v 16777216)) 256)))

(defn gzip
  "BYTES as one gzip member of stored deflate blocks (RFC 1951 BTYPE 00)."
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
      (push-u16 out size)
      (push-u16 out (- 0xffff size))
      (buffer/push out (string/slice bytes start end))))
  (push-u32 out (zlib/crc32 bytes))
  (push-u32 out (% total two-32))
  out)

(defn gunzip
  "The bytes the gzip member BYTES holds, whatever its blocks."
  [bytes]
  (def b (string bytes))
  (def n (length b))
  (unless (and (>= n 18) (= 0x1f (b 0)) (= 0x8b (b 1)) (= 8 (b 2)))
    (proto-fail "not a gzip member"))
  (def flg (b 3))
  (var p 10)
  (defn skip-z [] (while (and (< p n) (not= 0 (b p))) (++ p)) (++ p))
  (when (pos? (band flg 4)) (+= p (+ 2 (b p) (* 256 (b (inc p))))))
  (when (pos? (band flg 8)) (skip-z))
  (when (pos? (band flg 16)) (skip-z))
  (when (pos? (band flg 2)) (+= p 2))
  (def [member past] (try (zlib/inflate-raw b p) ([e] (proto-fail "not a gzip member: " e))))
  (when (> (+ past 8) n) (proto-fail "not a gzip member: its trailer is missing"))
  (unless (= (little-endian (string/slice b past (+ past 4))) (zlib/crc32 member))
    (proto-fail "not a gzip member: its CRC does not match"))
  (string member))

# ------------------------------------------------------ Cascade messages
# Field numbers and descriptor order from devin-proto.ts; only the fields
# omp sets or reads are carried.

(def chat-source-user "ChatMessageSource.USER" 1)
(def chat-source-system "ChatMessageSource.SYSTEM: the assistant's turn" 2)
(def chat-source-tool "ChatMessageSource.TOOL" 4)
(def request-type-cascade "ChatMessageRequestType.CASCADE" 5)
(def planner-mode-default "ConversationalPlannerMode.DEFAULT" 1)
(def cache-control-ephemeral "CacheControlType.EPHEMERAL" 1)
(def stop-reason-max-tokens "StopReason.MAX_TOKENS" 3)

(defn encode-metadata
  "exa.codeium_common_pb.Metadata."
  [&named ide-name ide-version ide-type extension-name extension-version
   api-key locale os user-jwt supported-model-displays]
  (def out @"")
  (pb-string out 1 ide-name)
  (pb-string out 7 ide-version)
  (pb-string out 28 ide-type)
  (pb-string out 12 extension-name)
  (pb-string out 2 extension-version)
  (pb-string out 3 api-key)
  (pb-string out 4 locale)
  (pb-string out 5 os)
  (pb-string out 21 user-jwt)
  (pb-packed out 30 supported-model-displays)
  out)

(defn encode-image "exa.codeium_common_pb.ImageData." [base64 mime-type]
  (def out @"")
  (pb-string out 1 base64)
  (pb-string out 2 mime-type)
  out)

(defn encode-tool-call "exa.codeium_common_pb.ChatToolCall." [id name arguments]
  (def out @"")
  (pb-string out 1 id)
  (pb-string out 2 name)
  (pb-string out 3 arguments)
  out)

(defn encode-chat-prompt
  "exa.chat_pb.ChatMessagePrompt: TOOL-CALLS and IMAGES are encoded messages."
  [&named message-id source prompt-text tool-calls tool-call-id tool-result-is-error images thinking signature]
  (def out @"")
  (pb-string out 1 message-id)
  (pb-varint out 2 source)
  (pb-string out 3 prompt-text)
  (pb-messages out 6 tool-calls)
  (pb-string out 7 tool-call-id)
  (pb-bool out 9 tool-result-is-error)
  (pb-messages out 10 images)
  (pb-string out 11 thinking)
  (pb-string out 12 signature)
  out)

(defn encode-tool-definition "exa.chat_pb.ChatToolDefinition." [name description schema-json &opt strict]
  (def out @"")
  (pb-string out 1 name)
  (pb-string out 2 description)
  (pb-string out 3 schema-json)
  (pb-bool out 12 strict)
  out)

(defn encode-tool-choice "exa.chat_pb.ChatToolChoice, its oneof on option_name." [option-name]
  (def out @"")
  (pb-present-string out 1 option-name)
  out)

(defn encode-cache-options "exa.chat_pb.PromptCacheOptions." [type]
  (def out @"")
  (pb-varint out 1 type)
  out)

(defn encode-completion-configuration
  "exa.codeium_common_pb.CompletionConfiguration."
  [&named completions max-tokens max-newlines temperature first-temperature top-k top-p
   stop-patterns fim-eot-threshold]
  (def out @"")
  (pb-varint out 1 (or completions 1))
  (pb-varint out 2 max-tokens)
  (pb-varint out 3 max-newlines)
  (pb-double out 5 temperature)
  (pb-double out 6 first-temperature)
  (pb-varint out 7 top-k)
  (pb-double out 8 top-p)
  (pb-strings out 9 stop-patterns)
  (pb-double out 11 fim-eot-threshold)
  out)

(defn encode-chat-request
  "exa.api_server_pb.GetChatMessageRequest: METADATA, CONFIGURATION,
  TOOL-CHOICE and SYSTEM-CACHE-OPTIONS encoded messages, PROMPTS and TOOLS
  lists of them."
  [&named metadata prompt-text prompts chat-model-uid request-type configuration tools
   disable-parallel-tool-calls tool-choice system-cache-options cascade-id planner-mode
   execution-id model-assignment-jwt]
  (def out @"")
  (pb-message out 1 metadata)
  (pb-string out 2 prompt-text)
  (pb-messages out 3 prompts)
  (pb-string out 21 chat-model-uid)
  (pb-varint out 7 request-type)
  (pb-message out 8 configuration)
  (pb-messages out 10 tools)
  (pb-bool out 11 disable-parallel-tool-calls)
  (pb-message out 12 tool-choice)
  (pb-message out 13 system-cache-options)
  (pb-string out 16 cascade-id)
  (pb-varint out 20 planner-mode)
  (pb-string out 22 execution-id)
  (pb-present-string out 26 model-assignment-jwt)
  out)

(defn encode-metadata-request
  "exa.auth_pb.GetUserJwtRequest and exa.api_server_pb.GetCliModelConfigsRequest:
  the metadata alone, as field 1."
  [metadata]
  (def out @"")
  (pb-message out 1 metadata)
  out)

(defn encode-assign-model-request
  "exa.api_server_pb.AssignModelRequest: PROMPT an encoded ChatMessagePrompt or nil."
  [&named metadata router-uid cascade-id prompt-text]
  (def out @"")
  (pb-message out 1 metadata)
  (pb-string out 2 router-uid)
  (pb-string out 3 cascade-id)
  (pb-message out 5 prompt-text)
  out)

(defn decode-tool-call "exa.codeium_common_pb.ChatToolCall." [m]
  @{:id (pb-text m 1) :name (pb-text m 2) :arguments (pb-text m 3)})

(defn decode-chat-response
  "exa.api_server_pb.GetChatMessageResponse, the fields omp folds."
  [bytes]
  (def m (decode-fields bytes))
  (def usage (pb-sub m 7))
  @{:message-id (pb-text m 1)
    :delta-text (pb-text m 3)
    :stop-reason (pb-int32 m 5)
    :tool-calls (map decode-tool-call (pb-subs m 6))
    # exa.codeium_common_pb.ModelUsageStats
    :usage (when usage @{:input (pb-uint usage 2) :output (pb-uint usage 3)
                         :cache-write (pb-uint usage 4) :cache-read (pb-uint usage 5)})
    :delta-thinking (pb-text m 9)
    :delta-signature (pb-text m 10)
    :credit-cost (pb-int32 m 14)
    :committed-credit-cost (pb-int32 m 18)
    :committed-acu-cost (pb-double-value m 22)
    :actual-model-uid (pb-present-text m 23)})

(defn decode-user-jwt-response
  "exa.auth_pb.GetUserJwtResponse: [USER-JWT CUSTOM-API-SERVER-URL]."
  [bytes]
  (def m (decode-fields bytes))
  [(pb-text m 1) (pb-text m 2)])

(defn decode-assign-model-response
  "exa.api_server_pb.AssignModelResponse: [ASSIGNMENT-JWT MODEL-UID], nil
  when it carries no assignment."
  [bytes]
  (when-let [a (pb-sub (decode-fields bytes) 1)]
    [(pb-text a 1) (pb-text a 2)]))

(defn decode-model-config
  "exa.codeium_common_pb.ClientModelConfig, the fields omp's discovery reads."
  [m]
  (def info (pb-sub m 23))
  (def family (pb-sub m 30))
  @{:label (pb-text m 1)
    :model-uid (pb-text m 22)
    :disabled (pb-flag m 4)
    :supports-images (pb-flag m 5)
    :max-tokens (pb-int32 m 18)
    :description (pb-present-text m 27)
    :is-default-in-family (pb-flag m 31)
    # exa.codeium_common_pb.ModelInfo
    :info (when info
            (def features (pb-sub info 6))
            @{:max-output-tokens (pb-int32 info 13)
              :harness-uids (pb-texts info 20)
              :display-option (pb-int32 info 22)
              :model-router (pb-flag info 25)
              # exa.codeium_common_pb.ModelFeatures, nil when absent
              :features (when features
                          @{:images (pb-flag features 11)
                            :tool-calls (pb-flag features 12)
                            :parallel-tool-calls (pb-flag features 21)
                            :thinking (pb-flag features 15)})})
    # exa.codeium_common_pb.ModelFamilyMetadata
    :family (when family
              @{:label (pb-text family 1)
                :entries (seq [e :in (pb-subs family 2)]
                           (def v (pb-sub e 2))
                           @{:key (pb-text e 1)
                             :value (when v @{:order (pb-int32 v 1) :name (pb-text v 2)})})
                :is-default (pb-flag family 3)})
    # exa.codeium_common_pb.ModelDimension
    :dimensions (seq [d :in (pb-subs m 32)]
                  @{:label (pb-text d 1) :value (pb-float-value d 2)
                    :denominator (pb-text d 3) :kind (pb-int32 d 6)})})

(defn decode-model-configs-response
  "exa.api_server_pb.GetCliModelConfigsResponse: its client model configs."
  [bytes]
  (map decode-model-config (pb-subs (decode-fields bytes) 1)))
