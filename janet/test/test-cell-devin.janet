# test-cell-devin.janet -- the devin cell end to end: its protobuf codec,
# the browser sign-in (the loopback redirect driven here by an HTTP GET, and
# the pasted address), the key a round sends, and full rounds through
# provider/stream-once against a local server standing in for Devin and
# Cascade, answering Connect-framed protobuf. Every protobuf the stand-in
# answers is spelled here byte by byte from the .proto field numbers, never
# through the cell's own encoder. Nothing reaches the network.
#
# SPDX-License-Identifier: MIT

(use /test/harness)
(import /test/stub-http)
(import /nodecode/util)
(import /nodecode/json)
(import /nodecode/http)
(import /nodecode/sys)
(import /nodecode/store)
(import /nodecode/cells)
(import /nodecode/boot)
(import /nodecode/config)
(import /nodecode/provider)
(import /nodecode/signin)

(def home (scratch-home "cell-devin"))
(write-config home {"general" {"default_model" {"provider" "none" "model" "none"}}})
(def store-path (util/path-join home "history.jsonl"))
(store/try-own store-path)
(boot/start store-path)
(set signin/open-browser-enabled false)
(os/setenv "DEVIN_API_KEY" nil)
(os/setenv "OPENAI_API_KEY" "openai-key-never-sent")
(os/setenv "ANTHROPIC_API_KEY" "anthropic-key-never-sent")

# ------------------------------------------------------------ bytes by hand

(defn varint-bytes [v]
  (def out @"")
  (var x v)
  (while (>= x 128) (buffer/push-byte out (+ 128 (% x 128))) (set x (math/floor (/ x 128))))
  (buffer/push-byte out x)
  out)

(defn dv-bytes "Bytes from PARTS: a number one byte, a string its bytes." [& parts]
  (def out @"")
  (each p parts (if (number? p) (buffer/push-byte out p) (buffer/push out p)))
  (string out))

(defn dv-len "Field FIELD, wire type 2, holding the bytes of PARTS." [field & parts]
  (def body (dv-bytes ;parts))
  (dv-bytes (varint-bytes (+ (* field 8) 2)) (varint-bytes (length body)) body))

(defn dv-varint [field v] (dv-bytes (varint-bytes (* field 8)) (varint-bytes v)))

(defn dv-float [field v]
  (def b @"")
  (buffer/push-float32 b :le v)
  (dv-bytes (varint-bytes (+ (* field 8) 5)) b))

(defn dv-frame [flags payload]
  (def n (length payload))
  (dv-bytes flags (band (brshift n 24) 255) (band (brshift n 16) 255) (band (brshift n 8) 255) (band n 255) payload))

(def gzipped-hello
  "zlib's gzip -9 of GetChatMessageResponse {delta_text: \"Hello\"}: a really compressed frame."
  (dv-bytes 0x1f 0x8b 0x08 0x00 0x00 0x00 0x00 0x00 0x02 0xff 0x93 0x62 0xf5 0x48 0xcd 0xc9
            0xc9 0x07 0x00 0xd2 0xf3 0xfc 0x3f 0x07 0x00 0x00 0x00))

(def gzipped-unavailable
  "zlib's gzip of {\"error\":{\"code\":\"unavailable\",\"message\":\"try later\"}}."
  (dv-bytes 0x1f 0x8b 0x08 0x00 0x00 0x00 0x00 0x00 0x02 0xff 0xab 0x56 0x4a 0x2d 0x2a 0xca
            0x2f 0x52 0xb2 0xaa 0x56 0x4a 0xce 0x4f 0x49 0x55 0xb2 0x52 0x2a 0xcd 0x4b 0x2c
            0x4b 0xcc 0xcc 0x49 0x4c 0xca 0x49 0x55 0xd2 0x51 0xca 0x4d 0x2d 0x2e 0x4e 0x4c
            0x07 0x89 0x97 0x14 0x55 0x2a 0xe4 0x24 0x96 0xa4 0x16 0x29 0xd5 0xd6 0x02 0x00
            0x1f 0x88 0x9e 0x85 0x36 0x00 0x00 0x00))

(defn tool-round-frames
  "A GetChatMessage answer: a thought and its signature, text in a gzipped
  frame, a tool call whose arguments arrive in two deltas, the stop reason
  and usage, the end-of-stream trailer."
  []
  (dv-bytes
    # message_id 1, delta_thinking 9, delta_signature 10
    (dv-frame 0 (dv-bytes 0x0a 2 "m1" 0x4a 5 "think" 0x52 3 "sig"))
    (dv-frame 1 gzipped-hello)
    # delta_tool_calls 6: ChatToolCall {id 1, name 2, arguments_json 3}
    (dv-frame 0 (dv-bytes 0x32 24 0x0a 6 "call_1" 0x12 4 "eval" 0x1a 8 "{\"form\":"))
    # the next delta names no id: it continues the active call
    (dv-frame 0 (dv-bytes 0x32 12 0x1a 10 "\"(+ 1 2)\"}"))
    # stop_reason 5 = FUNCTION_CALL, usage 7: input 12, output 7, cache_read 3
    (dv-frame 0 (dv-bytes 0x28 10 0x3a 6 0x10 12 0x18 7 0x28 3))
    (dv-frame 2 "{}")))

(defn answer-frames [text]
  (dv-bytes (dv-frame 0 (dv-bytes (dv-len 1 "m2") (dv-len 3 text)))
            (dv-frame 0 (dv-bytes (dv-varint 5 1) (dv-len 7 (dv-varint 2 40) (dv-varint 3 5))))
            (dv-frame 2 "{}")))

(defn dv-config
  "A ClientModelConfig by hand: label 1, model_uid 22, disabled 4, max_tokens
  18, model_info 23 {model_features 6 {supports_tool_calls 12,
  supports_thinking 15}, display_option 22}, model_family_metadata 30,
  is_default_model_in_family 31, model_dimensions 32."
  [uid lbl &named family effort dflt thinking router display disabled input output]
  (dv-len 1
          (dv-len 1 lbl)
          (dv-len 22 uid)
          (if disabled (dv-varint 4 1) "")
          (dv-varint 18 300000)
          (dv-len 23
                  (if router "" (dv-len 6 (dv-varint 12 1) (if thinking (dv-varint 15 1) "")))
                  (if display (dv-varint 22 display) ""))
          (if family (dv-len 30 (dv-len 1 family) (dv-len 2 (dv-len 1 "Effort") (dv-len 2 (dv-len 2 effort)))) "")
          (if dflt (dv-varint 31 1) "")
          (if input (dv-len 32 (dv-len 1 "Input") (dv-float 2 input) (dv-len 3 "1M tokens") (dv-varint 6 1)) "")
          (if output (dv-len 32 (dv-len 1 "Output") (dv-float 2 output) (dv-len 3 "1M tokens") (dv-varint 6 1)) "")))

(defn dv-roster []
  (dv-bytes (dv-config "claude-opus-5-low" "Claude Opus 5 Low" :family "Claude Opus 5" :effort "Low" :thinking true)
            (dv-config "claude-opus-5-high" "Claude Opus 5 High" :family "Claude Opus 5" :effort "High"
                       :thinking true :dflt true)
            (dv-config "swe-1-7" "SWE-1.7" :input 0.5 :output 2.5)
            (dv-config "adaptive" "Adaptive" :router true :display 3)
            (dv-config "quick-review" "Quick Review" :display 4)
            (dv-config "retired" "Retired" :disabled true)))

(defn b64url [text] (string/trimr (string/replace-all "/" "_" (string/replace-all "+" "-" (util/base64-encode text))) "="))
(defn dv-jwt [claims] (string "eyJhbGciOiJub25lIn0." (b64url claims) ".sig"))

# ------------------------------------------------------------ the stand-in

(def chat-answers "What GetChatMessage answers next, oldest first: {:status :body}." @[])
(def unary-answers "Per path fragment, an answer that replaces the usual one once." @{})
(var token-answer (dv-jwt `{"sub":"u1","exp":4102444800}`))
(var refuse-models false)

(var server nil)
(set server
  (stub-http/start
    (fn [req]
      (def p (req :path))
      (def once (some (fn [[k v]] (when (string/find k p) (put unary-answers k nil) v)) (pairs unary-answers)))
      (cond
        once once
        (= p "/auth/cli/token") {:status 200 :body (json/encode {"token" token-answer})}
        (string/find "GetUserJwt" p)
        {:status 200 :body (dv-bytes (dv-len 1 "user-jwt-1") (dv-len 2 (string (server :url) "/chat/")))}
        (string/find "GetChatMessage" p)
        (let [a (or (when (not (empty? chat-answers)) (let [x (first chat-answers)] (array/remove chat-answers 0) x))
                    {:status 200 :body (answer-frames "nothing scripted")})]
          (merge {:headers {"content-type" "application/connect+proto"}} a))
        (string/find "GetCliModelConfigs" p)
        (if refuse-models
          {:status 401 :body `{"code":"unauthenticated","message":"invalid api key"}`}
          {:status 200 :body (dv-roster)})
        (string/find "AssignModel" p)
        {:status 200 :body (dv-len 1 (dv-len 1 "assign-jwt") (dv-len 2 "claude-opus-5-high"))}
        {:status 404 :body "no"}))))

(def cell (cells/install "devin"))
(defn env [] (get-in cells/state [:cells "devin" :env]))
(defn cell-fn [name] (in (get (env) (symbol name)) :value))
(defn start []
  (config/set-in! ["devin"] nil)
  (config/set-in! ["devin"] {"base_url" (server :url)})
  (cells/reload-cell "devin")
  (def ep (cell-fn "endpoints"))
  (put ep :authorize "https://app.devin.ai/auth/cli/continue")
  (put ep :token (string (server :url) "/auth/cli/token"))
  # a free port: 59653 may be in use on the machine running the tests
  (put ep :callback-port nil)
  (put ep :callback-seconds 10)
  (get-in cells/state [:cells "devin" :status]))

(defn run [line] (cells/command-answer "devin" line nil))
(defn requests-to [fragment] (filter |(string/find fragment ($ :path)) (server :requests)))
(defn fields [bytes] ((cell-fn "decode-fields") bytes))
(defn pb-text [m f] ((cell-fn "pb-text") m f))
(defn pb-uint [m f] ((cell-fn "pb-uint") m f))
(defn pb-sub [m f] ((cell-fn "pb-sub") m f))
(defn pb-subs [m f] ((cell-fn "pb-subs") m f))
(defn chat-request-of [req]
  (def frames ((cell-fn "decode-connect-frames") (req :body)))
  [(fields ((cell-fn "gunzip") (get-in frames [0 1]))) (get-in frames [0 0]) (length frames)])
(defn signed-in [&opt token expires]
  (signin/save "devin" @{"access_token" (or token "tok-devin") "refresh_token" (or token "tok-devin")
                         "expires_at" (or expires 4000000000)}))

(deftest "the cell installs and registers devin, its dialect and its seeds"
  (check (= :loaded (start)) (get-in cells/state [:cells "devin" :error]))
  (def spec (get (provider/providers) "devin"))
  (check spec "devin is a provider")
  (check (= "devin-agent" (spec "sdk")))
  (check (get provider/dialects "devin-agent") "the dialect is registered")
  (check (= (server :url) (spec "base_url")) "base_url follows the section")
  (check (deep= @["swe-1-6" "swe-1-6-fast"] (map |($ "id") (spec "models"))))
  (check (= "devin-agent" (get-in spec ["models" 0 "sdk"])))
  (check (not (index-of "devin" (provider/connected-provider-ids))) "not connected before a sign-in"))

# --------------------------------------------------------------- the codec

(deftest "the CLI metadata encodes byte for byte"
  (def os ((cell-fn "devin-os")))
  (check (= (dv-bytes 0x0a 9 "devin-cli" 0x3a 9 "3000.11.3" 0xe2 0x01 6 "chisel" 0x62 6 "chisel"
                      0x12 9 "3000.11.3" 0x1a 23 "devin-session-token$tok" 0x22 2 "en"
                      0x2a (length os) os 0xaa 0x01 1 "j")
            (string ((cell-fn "cli-metadata") "tok" "j"))))
  (check (= (dv-bytes 0x0a 6 "chisel" 0x3a 9 "0.0.0-dev" 0x62 6 "chisel" 0x12 9 "0.0.0-dev"
                      0x1a 21 "devin-session-token$k" 0x22 2 "en" 0x2a (length os) os
                      0xf2 0x01 5 3 4 6 7 8)
            (string ((cell-fn "discovery-metadata") "k")))
         "the display slots packed"))

(deftest "scalars encode as protobuf does"
  (check (= (dv-bytes 0x08 1 0x10 0xac 0x02 0x18 0xc8 0x01
                      0x29 0x9a 0x99 0x99 0x99 0x99 0x99 0xd9 0x3f
                      0x31 0x9a 0x99 0x99 0x99 0x99 0x99 0xd9 0x3f
                      0x38 50 0x41 0 0 0 0 0 0 0xf0 0x3f 0x4a 8 "<|user|>" 0x59 0 0 0 0 0 0 0xf0 0x3f)
            (string ((cell-fn "encode-completion-configuration")
                     :max-tokens 300 :max-newlines 200 :temperature 0.4 :first-temperature 0.4
                     :top-k 50 :top-p 1 :stop-patterns ["<|user|>"] :fim-eot-threshold 1))))
  (def ep (cell-fn "encode-chat-prompt"))
  (check (= (dv-bytes 0x0a 1 "b" 0x10 2 0x32 14 0x0a 2 "c1" 0x12 4 "eval" 0x1a 2 "{}" 0x5a 1 "t" 0x62 1 "s")
            (string (ep :message-id "b" :source 2 :thinking "t" :signature "s"
                        :tool-calls [((cell-fn "encode-tool-call") "c1" "eval" "{}")]))))
  (check (= (dv-bytes 0x0a 1 "m" 0x10 4 0x1a 2 "ok" 0x3a 2 "c1")
            (string (ep :message-id "m" :source 4 :prompt-text "ok" :tool-call-id "c1" :tool-result-is-error false)))
         "false and empty fields are left out")
  (check (= (dv-bytes 0x0a 1 "m" 0x10 4 0x3a 2 "c1" 0x48 1)
            (string (ep :message-id "m" :source 4 :tool-call-id "c1" :tool-result-is-error true)))
         "a failed tool's result is marked")
  (check (= (dv-bytes 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01)
            (string ((cell-fn "put-varint") @"" -1))) "a negative int as ten bytes")
  (check (= (dv-bytes 0x80 0x80 0x80 0x80 0x10) (string ((cell-fn "put-varint") @"" 4294967296))))
  (def [v] ((cell-fn "read-varint") (dv-bytes 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0xff 0x01) 0))
  (check (= -1 ((cell-fn "pb-int32") [[5 0 v]] 5)) "read back as int32 -1"))

(deftest "a scripted stream decodes"
  (def frames ((cell-fn "decode-connect-frames") (tool-round-frames)))
  (check (deep= @[0 1 0 0 0 2] (map first frames)) "six envelopes, one gzipped, one the trailer")
  (def decode (cell-fn "decode-chat-response"))
  (def first-one (decode (get-in frames [0 1])))
  (check (= "m1" (first-one :message-id)))
  (check (= "think" (first-one :delta-thinking)))
  (check (= "sig" (first-one :delta-signature)))
  (check (= "Hello" ((decode ((cell-fn "gunzip") (get-in frames [1 1]))) :delta-text)) "a zlib-compressed frame inflates")
  (def call (first ((decode (get-in frames [2 1])) :tool-calls)))
  (check (and (= "call_1" (call :id)) (= "eval" (call :name)) (= "{\"form\":" (call :arguments))))
  (def end (decode (get-in frames [4 1])))
  (check (= 10 (end :stop-reason)))
  (check (deep= @{:input 12 :output 7 :cache-write 0 :cache-read 3} (end :usage)))
  (def dims ((cell-fn "decode-model-configs-response") (dv-config "x" "X" :input 0.5)))
  (check (= 0.5 (get-in dims [0 :dimensions 0 :value])) "a float dimension")
  (check (= 0.4 ((cell-fn "pb-double-value") (fields (dv-bytes 0x29 0x9a 0x99 0x99 0x99 0x99 0x99 0xd9 0x3f)) 5))
         "a double reads back"))

(deftest "a broken envelope, a group wire type and gzip round trips"
  (check (= (dv-bytes 1 0 0 0 3 1 2 3) (string ((cell-fn "connect-frame") (dv-bytes 1 2 3) 1))))
  (defn refuses [f] (try (do (f) false) ([e] (truthy? (and (dictionary? e) (e :proto-error))))))
  (check (refuses |((cell-fn "decode-connect-frames") (dv-bytes 0 1 0 0 1))) "a header cut short")
  (check (refuses |((cell-fn "decode-connect-frames") (dv-bytes 0 0 0 0 5 1 2))) "a payload cut short")
  (check (refuses |(fields (dv-bytes 0x0b 1))) "a group wire type is refused")
  (check (refuses |((cell-fn "decode-connect-frames") (dv-bytes 0 2 0 0 0))) "a frame past the cap")
  (def big (string/join (seq [i :range [0 70000]] (string/from-bytes (% (* i 7) 251)))))
  (check (= big ((cell-fn "gunzip") ((cell-fn "gzip") big))) "stored blocks over two")
  (check (= "" ((cell-fn "gunzip") ((cell-fn "gzip") "")))))

(deftest "the Connect trailer is read"
  (def te (cell-fn "trailer-error"))
  (check (= "Devin stream error invalid_argument: bad [details: t: v]"
            ((te `{"error":{"code":"invalid_argument","message":"bad","details":[{"type":"t","value":"v"}]}}`) :formatted)))
  (check (nil? (te "{}")) "a clean end carries no error")
  (check (nil? (te "not json"))))

(deftest "a Gemini schema is normalized"
  (def g ((cell-fn "google-schema") {"type" "object" "$defs" {"N" {"type" ["integer" "null"] "minimum" 1}}
                                     "properties" {"n" {"$ref" "#/$defs/N"} "k" {"const" "x"}}
                                     "required" ["n" "gone"] "additionalProperties" false}))
  (check (= "integer" (get-in g ["properties" "n" "type"])))
  (check (= true (get-in g ["properties" "n" "nullable"])))
  (check (= "{minimum: 1}" (get-in g ["properties" "n" "description"])))
  (check (deep= @["x"] (get-in g ["properties" "k" "enum"])))
  (check (deep= @["n"] (g "required")))
  (check (nil? (g "additionalProperties"))))

# --------------------------------------------------------------- the key

(deftest "with no sign-in and no key a round is sent no other vendor's key"
  (def spec (get (provider/providers) "devin"))
  (check (= "public" (provider/credential "devin" spec)))
  (os/setenv "DEVIN_API_KEY" "dk-env")
  (check (= "dk-env" (provider/credential "devin" spec)) "DEVIN_API_KEY answers without a sign-in")
  (check (index-of "devin" (provider/connected-provider-ids)) "and connects it")
  (os/setenv "DEVIN_API_KEY" nil))

# ------------------------------------------------------------- the sign-in

(defn found [pattern text] (when-let [m (peg/match ~(any (+ (* ,pattern) 1)) text)] (first m)))

(deftest "/devin login signs in through the loopback redirect"
  (def a ((run "login") :text))
  (check (string/find "https://app.devin.ai/auth/cli/continue?response_type=code&" a) a)
  (check (string/find "&code_challenge_method=S256&" a))
  (check (string/find "&prompt=select_account" a) "the rule's own parameter, last")
  (check (not (string/find "client_id" a)) "the rule names no client")
  (def redirect (found ~(* "listens at " (<- (* "http://127.0.0.1:" :d+ "/callback"))) a))
  (def state (found ~(* "&state=" (<- (some (set "0123456789abcdef-")))) a))
  (def challenge (found ~(* "&code_challenge=" (<- (some (+ :w (set "-_"))))) a))
  (check redirect "the answer names where it listens")
  (check (and state (peg/match ~(* (4 :h) (4 :h) "-" (4 :h) "-4" (3 :h) "-" (set "89ab") (3 :h) "-" (12 :h) -1) state)) state)
  (check (= "devin: a sign-in is in progress" ((run "status") :text)))
  # the browser's redirect, as Devin sends it
  (def r (http/request {:method "GET" :url (string redirect "?code=dv-code&state=" state) :timeout 5}))
  (check (= 200 (r :status)) (r :body))
  (check (wait-until |(signin/entry "devin") 5) "the token is kept")
  (def ex (last (requests-to "/auth/cli/token")))
  (check (string/has-prefix? `{"code":"dv-code","code_verifier":"` (ex :body)) (ex :body))
  (def body (json/decode (ex :body)))
  (check (= challenge (signin/base64url (sys/sha256 (body "code_verifier")))) "the verifier answers the challenge")
  (check (= 128 (length (body "code_verifier"))) "96 random bytes")
  (check (= "application/json" (get-in ex [:headers "accept"])))
  (check (= "application/json" (get-in ex [:headers "content-type"])))
  (def e (signin/entry "devin"))
  (check (= token-answer (e "access_token")))
  (check (= token-answer (e "refresh_token")) "the token is its own refresh token")
  (check (= (- 4102444800 300) (e "expires_at")) "its exp less five minutes")
  (check (= "https://api.devin.ai" (e "api_endpoint")))
  (check (= "https://app.devin.ai" (e "enterprise_url")))
  (check (index-of "devin" (provider/connected-provider-ids)) "connected once signed in")
  (check (string/find "signed in until 2099-12-31 23:55:00 UTC" ((run "status") :text)) ((run "status") :text))
  (check (= token-answer (provider/credential "devin" (get (provider/providers) "devin")))))

(deftest "a pasted address finishes the sign-in"
  (signin/save "devin" nil)
  (set token-answer "opaque-token")
  (def a ((run "login") :text))
  (def state (found ~(* "&state=" (<- (some (set "0123456789abcdef-")))) a))
  (check (string/find "not for the sign-in"
                      ((run "code http://127.0.0.1:1/callback?code=x&state=other") :text)))
  (check (string/find "carries no authorization code" ((run (string "code http://127.0.0.1:1/callback?state=" state)) :text)))
  (check (string/find "code received" ((run (string "code dv-pasted#" state)) :text)))
  (check (wait-until |(signin/entry "devin") 5))
  (check (= "dv-pasted" ((json/decode ((last (requests-to "/auth/cli/token")) :body)) "code")))
  (check (< (math/abs (- ((signin/entry "devin") "expires_at") (+ (signin/now) (* 365 86400)))) 60)
         "a token naming no exp is kept a year")
  (check (string/find "no sign-in is waiting" ((run "code abc") :text))))

(deftest "a callback address is read, authCode too"
  (def ca (cell-fn "callback-answer"))
  (check (deep= ["c" "s" nil] (ca "/callback?code=c&state=s")))
  (check (deep= ["a" "s" nil] (ca "/callback?authCode=a&state=s")))
  (check (deep= [nil nil "denied by user"] (ca "/callback?error=access_denied&error_description=denied%20by%20user"))))

(deftest "/devin logout forgets the sign-in; alone it answers its panel"
  (check (string/find "signed out" ((run "logout") :text)))
  (check (nil? (signin/entry "devin")))
  (check (string/find "not signed in" ((run "status") :text)))
  (def p (run ""))
  (check (p :dialog) "a panel")
  (def rows (get-in p [:dialog "rows"] (get-in p [:dialog :rows])))
  (check (string/find "/devin code" (string/format "%j" (p :dialog))) "a row asks for the address")
  (check (string/find "not one of its choices" ((run "frobnicate") :text))))

(deftest "an expired sign-in is refused with what to do, and a key answers instead"
  (signed-in "tok-old" (- (signin/now) 10))
  (def spec (get (provider/providers) "devin"))
  (def r (try (provider/credential "devin" spec) ([e] e)))
  (check (and (dictionary? r) (string/find "/devin" (r :provider-error))) (string/format "%j" r))
  (check (string/find "expired at" ((run "status") :text)))
  (os/setenv "DEVIN_API_KEY" "dk-env")
  (check (= "dk-env" (provider/credential "devin" spec)))
  (os/setenv "DEVIN_API_KEY" nil)
  (signin/save "devin" nil))

# ------------------------------------------------------------------ rounds

(defn devin-target [model &opt effort]
  (def t (provider/target {"provider" "devin" "model" model "effort" (or effort "medium")}))
  (put t "key" (provider/credential "devin" (t "spec")))
  (put t "session" "s-devin-1")
  t)

(def tools [{"name" "eval" "description" "Evaluate a form." "input_schema" {"type" "object" "properties" {"form" {"type" "string"}}}}])

(var first-result nil)
(var first-cascade nil)

(deftest "a round through stream-once: text, thinking and a tool call"
  (signed-in)
  (array/clear (server :requests))
  (array/push chat-answers {:status 200 :body (tool-round-frames)})
  (def t (devin-target "swe-1-6"))
  (check (= "tok-devin" (t "key")))
  (def deltas @[])
  (def r (provider/stream-once t "You are terse." [@{"role" "user" "content" [@{"type" "text" "text" "add one and two"}]}]
                               tools |(array/push deltas $)))
  (set first-result r)
  (def auth (first (requests-to "GetUserJwt")))
  (check (= "/exa.auth_pb.AuthService/GetUserJwt" (auth :path)))
  (check (= "application/proto" (get-in auth [:headers "content-type"])))
  (check (= "devin-session-token$tok-devin" (pb-text (pb-sub (fields (auth :body)) 1) 3)))
  (def chat (first (requests-to "GetChatMessage")))
  (check (= "/chat/exa.api_server_pb.ApiServerService/GetChatMessage" (chat :path)) "the account's own chat host")
  (check (= "application/connect+proto" (get-in chat [:headers "content-type"])))
  (check (= "gzip" (get-in chat [:headers "connect-content-encoding"])))
  (check (= "connect-go/1.18.1 (go1.26.3)" (get-in chat [:headers "user-agent"])))
  (check (nil? (get-in chat [:headers "authorization"])) "the key rides the body, no header")
  (def [f flags n] (chat-request-of chat))
  (check (and (= 1 flags) (= 1 n)) "one gzipped frame")
  (check (= "You are terse." (pb-text f 2)))
  (check (= "swe-1-6" (pb-text f 21)) "chat_model_uid")
  (check (= 5 (pb-uint f 7)) "request_type CASCADE")
  (check (= 1 (pb-uint f 20)) "planner_mode DEFAULT")
  (check (= 0 (pb-uint f 11)) "the seed takes parallel tool calls")
  (def md (pb-sub f 1))
  (check (= "user-jwt-1" (pb-text md 21)))
  (check (= "devin-session-token$tok-devin" (pb-text md 3)))
  (check (= "chisel" (pb-text md 28)))
  (def prompts (pb-subs f 3))
  (check (= 1 (length prompts)))
  (check (= "add one and two" (pb-text (last prompts) 3)))
  (check (= 1 (pb-uint (last prompts) 2)) "the user's turn is USER")
  (def tool (first (pb-subs f 10)))
  (check (= "eval" (pb-text tool 1)))
  (check (= "Evaluate a form." (pb-text tool 2)))
  (check (= "string" (get-in (json/decode (pb-text tool 3)) ["properties" "form" "type"])))
  (check (= "auto" (pb-text (pb-sub f 12) 1)) "tool_choice auto")
  (check (= 1 (pb-uint (pb-sub f 13) 1)) "the system prompt cached, ephemeral")
  (def conf (pb-sub f 8))
  (check (= 200 (pb-uint conf 3)))
  (check (= 0.4 ((cell-fn "pb-double-value") conf 5)))
  (check (= 50 (pb-uint conf 7)))
  (check (deep= @["<|user|>" "<|bot|>" "<|context_request|>" "<|endoftext|>" "<|end_of_turn|>"] ((cell-fn "pb-texts") conf 9)))
  (set first-cascade (pb-text f 16))
  (check (= 36 (length first-cascade)) "a cascade id")
  (check (= 36 (length (pb-text f 22))) "an execution id")
  # the folded message
  (def c (r "content"))
  (check (= "thinking" (get-in c [0 "type"])))
  (check (= "think" (get-in c [0 "text"])))
  (check (nil? (get-in c [0 "signature"])) "no other wire is handed Cascade's signature")
  (check (deep= @{"type" "text" "text" "Hello"} (c 1)))
  (check (= "tool_call" (get-in c [2 "type"])))
  (check (= "call_1" (get-in c [2 "id"])))
  (check (= "eval" (get-in c [2 "name"])))
  (check (deep= @{"form" "(+ 1 2)"} (get-in c [2 "input"])))
  (check (deep= @{"model" "swe-1-6" "message_id" "m1" "signature" "sig"} (get-in c [3 "item"])) "who wrote it rides the message")
  (check (= "devin-agent" (get-in c [3 "dialect"])))
  (check (= "tool_calls" (r "stop_reason")))
  (check (deep= {"input_tokens" 12 "output_tokens" 7 "cache_read" 3 "cache_write" 0} (table/to-struct (r "usage"))))
  (check (= "devin-agent" (r :dialect)))
  (def kept (get-in r [:request :body]))
  (check (and (string? kept) (not (string/find "tok-devin" kept)) (not (string/find "user-jwt-1" kept)))
         "the kept request carries neither the key nor the JWT")
  (def kinds (map |($ "kind") deltas))
  (check (deep= @["thinking" "text" "tool_call" "tool_input" "tool_input"] kinds) (string/format "%j" kinds))
  (check (deep= @["{\"form\":" "\"(+ 1 2)\"}"] (map |($ "text") (filter |(= "tool_input" ($ "kind")) deltas)))))

(deftest "the tool result's round replays this model's thinking and the result"
  (array/clear (server :requests))
  (array/push chat-answers {:status 200 :body (answer-frames "It is 3.")})
  (def t (devin-target "swe-1-6"))
  (def history [@{"role" "user" "content" [@{"type" "text" "text" "add one and two"}]}
                @{"role" "assistant" "content" (first-result "content")}
                @{"role" "tool" "content" [@{"type" "tool_result" "id" "call_1" "name" "eval" "text" "3" "is_error" false}]}])
  (def r (provider/stream-once t "You are terse." history tools (fn [_])))
  (def [f] (chat-request-of (first (requests-to "GetChatMessage"))))
  (check (= first-cascade (pb-text f 16)) "every round of a session shares its cascade")
  (def prompts (pb-subs f 3))
  (check (= 3 (length prompts)))
  (def mine (prompts 1))
  (check (= "m1" (pb-text mine 1)) "this model's answer replays under the id Cascade gave it")
  (check (= 2 (pb-uint mine 2)) "the assistant's turn is SYSTEM")
  (check (= "Hello" (pb-text mine 3)))
  (check (= "think" (pb-text mine 11)))
  (check (= "sig" (pb-text mine 12)))
  (def call (first (pb-subs mine 6)))
  (check (and (= "call_1" (pb-text call 1)) (= "eval" (pb-text call 2))
              (deep= @{"form" "(+ 1 2)"} (json/decode (pb-text call 3)))))
  (def result (prompts 2))
  (check (= 4 (pb-uint result 2)) "the result is TOOL")
  (check (= "call_1" (pb-text result 7)))
  (check (= "3" (pb-text result 3)))
  (check (= 0 (pb-uint result 9)) "not failed")
  (check (deep= @{"type" "text" "text" "It is 3."} (get-in r ["content" 0])) (string/format "%j" (r "content")))
  (check (deep= @{"model" "swe-1-6" "message_id" "m2" "signature" ""} (get-in r ["content" 1 "item"])) "an answer with no thinking still names its author")
  (check (= "stop" (r "stop_reason")))
  (check (= 40 (get-in r ["usage" "input_tokens"]))))

(deftest "another model's thinking is demoted to text"
  (array/clear (server :requests))
  (def t (devin-target "swe-1-6-fast"))
  (provider/stream-once t "s" [@{"role" "user" "content" [@{"type" "text" "text" "first"}]}
                               @{"role" "assistant" "content" (first-result "content")}
                               @{"role" "tool" "content" [@{"type" "tool_result" "id" "call_1" "text" "boom" "is_error" true}]}]
                        [] (fn [_]))
  (def [f] (chat-request-of (first (requests-to "GetChatMessage"))))
  (def prompts (pb-subs f 3))
  (def theirs (prompts 1))
  (check (= "think\nHello" (pb-text theirs 3)) "its thinking demoted ahead of the answer")
  (check (= "" (pb-text theirs 11)))
  (check (= "" (pb-text theirs 12)))
  (check (string/has-prefix? "bot-" (pb-text theirs 1)))
  (check (= 1 (pb-uint (prompts 2) 9)) "a failed tool's result says so"))

(deftest "a trailer error fails the round with Connect's status"
  (array/push chat-answers {:status 200 :body (dv-frame 3 gzipped-unavailable)})
  (def r (try (provider/stream-once (devin-target "swe-1-6") "s" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_]))
           ([e] e)))
  (check (= 503 (r :status)) (string/format "%j" r))
  (check (= true (r :retryable)) "unavailable is retried")
  (check (string/find "Devin stream error unavailable: try later" (r :provider-error))))

(deftest "an HTTP refusal is said in Devin's words"
  (array/push chat-answers {:status 403 :body `{"error":{"message":"model not allowed"}}`})
  (def r (try (provider/stream-once (devin-target "swe-1-6") "s" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_]))
           ([e] e)))
  (check (= 403 (r :status)) (string/format "%j" r))
  (check (= "Devin API error 403: model not allowed" (r :provider-error))))

(deftest "auth is retried once with the bare key"
  (array/clear (server :requests))
  (put unary-answers "GetUserJwt" {:status 401 :body `{"code":"unauthenticated"}`})
  (def r (provider/stream-once (devin-target "swe-1-6") "s" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_])))
  (def auths (requests-to "GetUserJwt"))
  (check (= 2 (length auths)))
  (check (= "tok-devin" (pb-text (pb-sub (fields ((auths 1) :body)) 1) 3)))
  (def [f] (chat-request-of (first (requests-to "GetChatMessage"))))
  (check (= "tok-devin" (pb-text (pb-sub f 1) 3)) "the key that worked rides the chat")
  (check (= "nothing scripted" (get-in r ["content" 0 "text"]))))

(deftest "a round with no sign-in asks for one, and dials nothing"
  (signin/save "devin" nil)
  (array/clear (server :requests))
  (def r (try (provider/stream-once (devin-target "swe-1-6") "s" [@{"role" "user" "content" [@{"type" "text" "text" "hi"}]}] [] (fn [_]))
           ([e] e)))
  (check (= 401 (r :status)) (string/format "%j" r))
  (check (string/find "/devin" (r :provider-error)))
  (check (empty? (server :requests)))
  (signed-in))

# -------------------------------------------------------------- the roster

(deftest "/models lists the account's roster, folded by family"
  (array/clear (server :requests))
  (def [rows err] (provider/list-provider-models "devin"))
  (check (nil? err) err)
  (check (deep= @["adaptive" "claude-opus-5" "swe-1-7"] (map |($ "id") rows)) (string/format "%j" rows))
  (check (= "Claude Opus 5" (get-in rows [1 "display"])))
  (def req (first (requests-to "GetCliModelConfigs")))
  (check (= "chisel" (pb-text (pb-sub (fields (req :body)) 1) 1)) "the discovery identity")
  (def models (get-in (provider/providers) ["devin" "models"]))
  (def opus (find |(= "claude-opus-5" ($ "id")) models))
  (check (nil? (find |(= "swe-1-6" ($ "id")) models)) "the roster replaces the seeds")
  (check (deep= @["low" "high"] (get-in opus ["reasoning_options" 0 "values"])) "its effort ladder")
  (check (= 300000 (opus "context_window")))
  (def swe (find |(= "swe-1-7" ($ "id")) models))
  (check (= 0.5 (get-in swe ["cost" "input"])) "per million, from its dimensions")
  (check (= 2.5 (get-in swe ["cost" "output"])))
  (def ms (cell-fn "model-spec"))
  (def wu (cell-fn "wire-uid"))
  (check (= "claude-opus-5-high" (wu (ms "claude-opus-5") "claude-opus-5" "high")))
  (check (= "claude-opus-5-low" (wu (ms "claude-opus-5") "claude-opus-5" "medium")))
  (check (= "claude-opus-5-high" (wu (ms "claude-opus-5") "claude-opus-5" nil)))
  (check ((ms "adaptive") :router) "the router is marked"))

(deftest "a key under check is asked alone, and its roster not kept"
  (set refuse-models true)
  (array/clear (server :requests))
  (def [rows reason] (provider/list-provider-models "devin" :key "bad"))
  (check (nil? rows))
  (check (string/has-prefix? "HTTP 401 unauthenticated" (or reason "")) reason)
  (check (= "devin-session-token$bad" (pb-text (pb-sub (fields ((first (requests-to "GetCliModelConfigs")) :body)) 1) 3)))
  (check (= 2 (length (requests-to "GetCliModelConfigs"))) "the chisel identity, then the legacy one")
  (check (not (some |(string/find "tok-devin" ($ :body)) (server :requests))) "never with the kept sign-in")
  (check (find |(= "claude-opus-5" ($ "id")) (get-in (provider/providers) ["devin" "models"])) "the kept roster stands")
  (set refuse-models false))

(deftest "omp's reviewed families route before discovery"
  (def ms (cell-fn "model-spec"))
  (def wu (cell-fn "wire-uid"))
  (check (= "gpt-5-5-xhigh" (wu (ms "gpt-5-5") "gpt-5-5" "xhigh")))
  (check (= "gpt-5-5-none" (wu (ms "gpt-5-5") "gpt-5-5" "off")) "off routes to the none uid")
  (check (= "MODEL_PRIVATE_11" (wu (ms "claude-haiku-4-5") "claude-haiku-4-5" nil)))
  (check (= "claude-opus-5" ((ms "opus") :id)) "an alias names its family"))

(deftest "a router model is assigned before the chat"
  (array/clear (server :requests))
  (provider/stream-once (devin-target "adaptive") "s" [@{"role" "user" "content" [@{"type" "text" "text" "route me"}]}] [] (fn [_]))
  (def assign (fields ((first (requests-to "AssignModel")) :body)))
  (check (= "adaptive" (pb-text assign 2)) "the router uid")
  (check (= "route me" (pb-text (pb-sub assign 5) 3)) "the newest user turn")
  (def [f] (chat-request-of (first (requests-to "GetChatMessage"))))
  (check (= (pb-text f 16) (pb-text assign 3)) "the same cascade")
  (check (= "claude-opus-5-high" (pb-text f 21)) "the assigned uid, never the router's")
  (check (= "assign-jwt" (pb-text f 26)) "with the assignment JWT"))

(deftest "stopping the cell takes the provider and its dialect back"
  (cells/unload-cell "devin")
  (check (nil? (get provider/registered-providers "devin")))
  (check (nil? (get provider/dialects "devin-agent"))))

((server :stop))
(finish)
