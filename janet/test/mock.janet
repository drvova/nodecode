# mock.janet -- a scripted model provider speaking all four wire dialects
# over real HTTP and server-sent events, for tests and benchmarks.
#
# SPDX-License-Identifier: MIT
#
# A script is a queue of replies; each request pops one:
#   {:text "..."}                         an answer
#   {:tools [{:name "eval" :input {...}}]} tool calls (optionally with :text)
#   {:status 529 :body "..."}             an HTTP error
#   {:fn (fn [req] reply)}                computed from the request
#   :stop "length"                        the stop reason a reply ends on
#                                         (:none: the end is said, no reason given)
#   :reasoning "..."                      reasoning_content first (chat completions);
#                                         a signed thinking block (anthropic, :signature)
# :chunk-delay (seconds) spaces the stream's chunks; :hang-after N sends
# only the first N events (with :hang, a stream cut off mid-answer).

(import /nodecode/json)
(import /nodecode/util)

(defn- pieces [s n]
  (def s (string s))
  (if (<= (length s) n) [s]
    (seq [i :range [0 (length s) n]] (string/slice s i (min (length s) (+ i n))))))

(defn- dialect-of [path]
  (cond (string/find "/messages" path) "anthropic"
        (string/find "/chat/completions" path) "openai-completions"
        (string/find "/responses" path) "openai-responses"
        (string/find "streamGenerateContent" path) "google"
        "unknown"))

(defn events
  "The [event-name data] pairs that stream REPLY in DIALECT."
  [dialect reply]
  (def text (reply :text))
  (def calls (map (fn [c] {:id (or (c :id) (util/random-id "toolu_" 10)) :name (c :name) :input (json/encode (c :input))})
                  (or (reply :tools) [])))
  (def usage-in (or (reply :input-tokens) 100))
  (def usage-out (or (reply :output-tokens) 20))
  (case dialect
    "anthropic"
    (let [out @[]]
      (array/push out ["message_start" {"type" "message_start" "message" {"usage" {"input_tokens" usage-in "cache_read_input_tokens" 0}}}])
      (var i 0)
      (when-let [r (reply :reasoning)]
        (array/push out ["content_block_start" {"type" "content_block_start" "index" i "content_block" {"type" "thinking" "thinking" ""}}])
        (each p (pieces r 7) (array/push out ["content_block_delta" {"type" "content_block_delta" "index" i "delta" {"type" "thinking_delta" "thinking" p}}]))
        (array/push out ["content_block_delta" {"type" "content_block_delta" "index" i "delta" {"type" "signature_delta" "signature" (or (reply :signature) "sig")}}])
        (array/push out ["content_block_stop" {"type" "content_block_stop" "index" i}])
        (++ i))
      (when text
        (array/push out ["content_block_start" {"type" "content_block_start" "index" i "content_block" {"type" "text" "text" ""}}])
        (each p (pieces text 7) (array/push out ["content_block_delta" {"type" "content_block_delta" "index" i "delta" {"type" "text_delta" "text" p}}]))
        (array/push out ["content_block_stop" {"type" "content_block_stop" "index" i}])
        (++ i))
      (each c calls
        (array/push out ["content_block_start" {"type" "content_block_start" "index" i "content_block" {"type" "tool_use" "id" (c :id) "name" (c :name)}}])
        (each p (pieces (c :input) 9) (array/push out ["content_block_delta" {"type" "content_block_delta" "index" i "delta" {"type" "input_json_delta" "partial_json" p}}]))
        (array/push out ["content_block_stop" {"type" "content_block_stop" "index" i}])
        (++ i))
      (array/push out ["message_delta" {"type" "message_delta" "delta" {"stop_reason" (or (reply :stop) (if (empty? calls) "end_turn" "tool_use"))} "usage" {"output_tokens" usage-out}}])
      (when (= :none (reply :stop)) (array/pop out))
      (array/push out ["message_stop" {"type" "message_stop"}])
      out)
    "openai-completions"
    (let [out @[]]
      (when-let [r (reply :reasoning)]
        (each p (pieces r 7) (array/push out [nil {"choices" [{"index" 0 "delta" {"reasoning_content" p}}]}])))
      (when text (each p (pieces text 7) (array/push out [nil {"choices" [{"index" 0 "delta" {"content" p}}]}])))
      (eachp [i c] calls
        (array/push out [nil {"choices" [{"index" 0 "delta" {"tool_calls" [{"index" i "id" (c :id) "type" "function" "function" {"name" (c :name) "arguments" ""}}]}}]}])
        (each p (pieces (c :input) 9)
          (array/push out [nil {"choices" [{"index" 0 "delta" {"tool_calls" [{"index" i "function" {"arguments" p}}]}}]}])))
      (array/push out [nil {"choices" [{"index" 0 "delta" {} "finish_reason" (or (reply :stop) (if (empty? calls) "stop" "tool_calls"))}]}])
      (when (= :none (reply :stop)) (array/pop out))
      (array/push out [nil {"choices" [] "usage" {"prompt_tokens" usage-in "completion_tokens" usage-out}}])
      (array/push out [nil "[DONE]"])
      out)
    "openai-responses"
    (let [out @[] items @[]]
      (var oi 0)
      (when text
        (each p (pieces text 7) (array/push out ["response.output_text.delta" {"type" "response.output_text.delta" "item_id" "msg_1" "output_index" oi "delta" p}]))
        (array/push out ["response.output_item.done" {"type" "response.output_item.done" "output_index" oi
                                                      "item" {"type" "message" "id" "msg_1" "role" "assistant" "content" [{"type" "output_text" "text" text}]}}])
        (++ oi))
      (each c calls
        (array/push out ["response.output_item.added" {"type" "response.output_item.added" "output_index" oi "item" {"type" "function_call" "call_id" (c :id) "name" (c :name)}}])
        (each p (pieces (c :input) 9) (array/push out ["response.function_call_arguments.delta" {"type" "response.function_call_arguments.delta" "output_index" oi "delta" p}]))
        (array/push out ["response.output_item.done" {"type" "response.output_item.done" "output_index" oi
                                                      "item" {"type" "function_call" "call_id" (c :id) "name" (c :name) "arguments" (c :input)}}])
        (++ oi))
      (array/push out ["response.completed" {"type" "response.completed" "response" {"status" "completed" "usage" {"input_tokens" usage-in "output_tokens" usage-out}}}])
      out)
    "google"
    (let [out @[]]
      (when text (each p (pieces text 7) (array/push out [nil {"candidates" [{"content" {"role" "model" "parts" [{"text" p}]}}]}])))
      (each c calls
        (array/push out [nil {"candidates" [{"content" {"role" "model" "parts" [{"functionCall" {"name" (c :name) "args" (json/decode (c :input))}}]}}]}]))
      (array/push out [nil {"candidates" [{"content" {"role" "model" "parts" []} "finishReason" "STOP"}]
                            "usageMetadata" {"promptTokenCount" usage-in "candidatesTokenCount" usage-out}}])
      out)
    @[]))

(defn- write-chunk [stream data]
  # One write per chunk, sent at once, as a real provider's stream arrives;
  # a client that hung up (a cut attempt) is no error of the mock's.
  (try (do (net/write stream (string (string/format "%x\r\n" (length data)) data "\r\n"))
         (net/flush stream))
    ([_] nil)))

(defn- read-request [stream]
  (def buf @"")
  (var idx nil)
  (while (nil? (set idx (string/find "\r\n\r\n" buf)))
    (unless (net/read stream 65536 buf) (break)))
  (when idx
    (def head (string/slice buf 0 idx))
    (def lines (string/split "\r\n" head))
    (def [method path] (string/split " " (first lines)))
    (def headers @{})
    (each l (slice lines 1)
      (when-let [i (string/find ":" l)]
        (put headers (string/ascii-lower (string/trim (string/slice l 0 i))) (string/trim (string/slice l (inc i))))))
    (def len (or (scan-number (or (headers "content-length") "0")) 0))
    (def body (buffer/slice buf (+ idx 4)))
    (while (< (length body) len) (unless (net/read stream 65536 body) (break)))
    {:method method :path path :headers headers :body (string body)}))

(defn start
  "Start a mock provider on 127.0.0.1. Returns {:port :script :requests :close}."
  [&opt script]
  (def script (or script @[]))
  (def requests @[])
  # The side call a boot makes for its note (restart.janet's say-note) is
  # answered apart: it consumes no scripted reply and is kept in :notes, so
  # a test's script and requests are its turns' alone.
  (def notes @[])
  (def titles @[])
  (def title-state @{})
  (defn script-title [] (title-state :title))
  (def server (net/listen "127.0.0.1" 0))
  (def [_ port] (net/localname server))
  (def handler
    (fn [stream]
      (defer (net/close stream)
        (when-let [req (read-request stream)]
          (def dialect (dialect-of (req :path)))
          (def parsed (try (json/decode (req :body)) ([_] nil)))
          (def note? (truthy? (string/find "a note your own runtime wrote about you" (req :body))))
          # So is the side call that names a session (turn/name-session):
          # kept in :titles, answered with a title of its own.
          (def title? (truthy? (string/find "You name conversations." (req :body))))
          (array/push (cond note? notes title? titles requests) (merge req {:dialect dialect :json parsed}))
          (var reply (cond
                           # as every provider does: a round is a POST, a GET with a body is refused
                           (and (not= dialect "unknown") (not= "POST" (req :method))) {:status 405 :body (json/encode {"error" {"message" (string (req :method) " is not allowed: a round is a POST")}})}
                           note? {:text "Back on my feet, none the worse for the nap."}
                           title? {:text (or (script-title) "Mock conversation title")}
                           (empty? script) {:text "(script exhausted)"}
                           (first script)))
          (unless (or note? title? (empty? script)) (array/remove script 0))
          (when (reply :fn) (set reply ((reply :fn) (merge req {:dialect dialect :json parsed}))))
          (if-let [status (reply :status)]
            (let [body (or (reply :body) (json/encode {"error" {"message" (string "mock error " status)}}))]
              (net/write stream (string "HTTP/1.1 " status " Error\r\ncontent-type: application/json\r\ncontent-length: "
                                        (length body) "\r\nconnection: close\r\n"
                                        (if (reply :retry-after) (string "retry-after: " (reply :retry-after) "\r\n") "")
                                        "\r\n" body)))
            (do
              (net/write stream "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\ntransfer-encoding: chunked\r\nconnection: close\r\n\r\n")
              (each [name data] (let [all (events dialect reply)]
                                  (if-let [n (reply :hang-after)] (array/slice all 0 (min n (length all))) all))
                (when (reply :chunk-delay) (ev/sleep (reply :chunk-delay)))
                (write-chunk stream (string (if name (string "event: " name "\n") "")
                                            "data: " (if (string? data) data (json/encode data)) "\n\n")))
              (when (reply :hang) (ev/sleep (reply :hang)))
              (net/write stream "0\r\n\r\n")))))))
  (def server-fiber (ev/go (fn [] (net/accept-loop server handler))))
  @{:port port :script script :requests requests :notes notes :titles titles :title-state title-state
    :url (string "http://127.0.0.1:" port)
    :close (fn [] (net/close server))})

(defn serve-forever
  "Run a mock provider as its own process: the script is read from a JDN file."
  [script-path port-file]
  (def script (parse (slurp script-path)))
  (def m (start (array ;script)))
  (spit port-file (string (m :port)))
  (forever (ev/sleep 60)))
