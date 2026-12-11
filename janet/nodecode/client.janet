# client.janet -- attaching to the organism that serves a home: find it
# from the store's .owner file, or start one (`nodecode serve`) and wait for
# it; then the challenge, the operator token, and a frame stream.
#
# SPDX-License-Identifier: MIT

(import ./util)
(import ./json)
(import ./paths)
(import ./store)

(var self-argv
  "The argv that starts this program again: the binary, or janet and main.janet."
  nil)

(defn self [] (or self-argv [(or (dyn :executable) "nodecode")]))

(defn- owner-port [store-path]
  (when (store/owned-elsewhere? store-path)
    (get (store/read-owner store-path) "port")))

(defn spawn-organism
  "Start `nodecode serve` for STORE-PATH in the background, detached from
  this terminal, its output in the home's log."
  [store-path &opt extra-env]
  (def log (paths/log-path))
  (util/mkdirp (util/dirname log))
  (def out (file/open log :ab))
  (def env (merge (os/environ) {"NODECODE_HOME" (paths/home)} (or extra-env {})))
  (def proc (os/spawn [;(self) "serve" "--store" store-path] :pe
                      (merge env {:in :pipe :out out :err out})))
  (file/close out)
  proc)

(defn find-or-start
  "The port of the organism serving STORE-PATH, starting one when none runs.
  Returns [port started-proc-or-nil]."
  [store-path &named seconds no-start extra-env]
  (var port (owner-port store-path))
  (var proc nil)
  (when (and (nil? port) (not no-start) (not (store/owned-elsewhere? store-path)))
    (set proc (spawn-organism store-path extra-env)))
  (def deadline (+ (util/monotonic) (or seconds 30)))
  (while (and (nil? port) (< (util/monotonic) deadline))
    (ev/sleep 0.05)
    (set port (owner-port store-path)))
  (unless port
    (when proc (try (os/proc-kill proc) ([_] nil)))
    (error (string "no organism serves " store-path)))
  [port proc])

(defn connect
  "Connect to the gateway on PORT and authenticate. Returns a connection:
  {:send (fn [obj]) :recv (fn [] obj-or-nil) :close (fn []) :ack ack}."
  [port &named token scopes client-id]
  (def stream (util/connect "127.0.0.1" port))
  (def buf @"")
  (defn recv []
    (var line nil)
    (var eof false)
    (while (and (nil? line) (not eof))
      (if-let [i (string/find "\n" buf)]
        (do (set line (string (buffer/slice buf 0 i)))
          (def rest (buffer/slice buf (inc i)))
          (buffer/clear buf) (buffer/push buf rest))
        (unless (net/read stream 65536 buf) (set eof true))))
    (when line
      (try (json/decode line)
        ([e] (error (string e " in a frame of " (length line) " bytes: " (util/truncate line 400)))))))
  (defn send [obj] (net/write stream (string (json/encode obj) "\n")) (net/flush stream))
  (def challenge (recv))
  (unless (and challenge (= "gateway_connect_challenge" (challenge "type")))
    (error "the gateway sent no challenge"))
  (send {"type" "gateway_connect" "challenge_nonce" (challenge "challenge_nonce")
         "client" {"id" (or client-id "nodecode-cli") "version" "1" "mode" "cli"
                   "platform" (string (os/which)) "instance_id" (util/token 6)}
         "auth" {"operator_token" (or token (util/trim (or (util/slurp-or (paths/token-path)) "")))}
         "requested_scopes" (or scopes ["sync.read" "sync.write"])})
  (def ack (recv))
  (unless (and ack (= "gateway_connect_ack" (ack "type")))
    (net/close stream)
    (error (string "the gateway refused the connection: " (get ack "reason" "no answer"))))
  @{:send send :recv recv :close (fn [] (try (net/close stream) ([_] nil))) :ack ack :stream stream})

(defn command
  "Send COMMAND (a table with \"type\") and return the result frame for it;
  other frames that arrive first go to ON-FRAME."
  [conn cmd &opt on-frame]
  (def id (or (cmd "command_id") (util/random-id "c-" 10)))
  (def full (merge cmd {"command_id" id "correlation_id" id}))
  ((conn :send) {"type" "client_command" "command" full})
  (var result nil)
  (while (nil? result)
    (def f ((conn :recv)))
    (when (nil? f) (error "the gateway closed the connection"))
    (if (and (= "gateway_turn_command_result" (get-in f ["payload" "type"]))
             (= id (get-in f ["payload" "result" "command_id"])))
      (set result (get-in f ["payload" "result"]))
      (when on-frame (on-frame f))))
  result)

(defn http-get
  "GET PATH from the gateway on PORT with the operator's Bearer token.
  Returns [status decoded-json-body]."
  [port path &named token]
  (def token (or token (util/trim (or (util/slurp-or (paths/token-path)) ""))))
  (def stream (util/connect "127.0.0.1" port))
  (defer (try (net/close stream) ([_] nil))
    (net/write stream (string "GET " path " HTTP/1.1\r\nHost: 127.0.0.1\r\nAuthorization: Bearer " token
                              "\r\nConnection: close\r\n\r\n"))
    (net/flush stream)
    (def buf @"")
    (while (net/read stream 65536 buf))
    (def text (string buf))
    (def split (or (string/find "\r\n\r\n" text) (length text)))
    (def status (scan-number (get (string/split " " (string/slice text 0 (or (string/find "\r\n" text) split))) 1 "0")))
    [status (try (json/decode (string/slice text (min (length text) (+ 4 split)))) ([_] nil))]))
