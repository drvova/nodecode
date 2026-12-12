# route.janet -- POST /api/import: the setup walk's import methods, in the
# organism that serves the store; and whether the imported target answers.
#
# SPDX-License-Identifier: MIT
#
# Upstream `import/api.lisp` (RUN-METHOD, STREAM-IMPORT, IMPORT-ROUTE,
# VERIFY-TARGET, REDACT-SECRETS).  {method, source, only, without,
# overwrite, keep_running, stream}: `plan' previews, `apply' writes, `scan'
# answers the same plan with nothing written, each as the plan's JSON
# (plan/plan-json); with stream true the three answer as server-sent events,
# an `item' event per item applied and a closing `result', a `: working'
# comment every ten seconds between.  `verify' asks whether the default
# target answers: one tiny completion, no fallback, under a deadline, a
# refusal in the provider's own words with the key taken out.

(import ../util)
(import ../json)
(import ../gateway)
(import ../provider)
(import ../organism)
(import ../slot)
(import ./text)

# The walk itself is wanted only when an import runs: the built executable
# carries it packed (slot.janet, entry.janet), unpacked then.
(def- walk (slot/declare "./entry" ['help 'settings 'run-import 'request-of 'admin-op 'command
                                    'sources 'remove-source 'plan-json 'item-json
                                    'run-slash 'import-dialog]))

(defn entry
  "The import walk's entry point SYM (entry.janet's), the walk loaded the
  first time one is asked for."
  [sym]
  (slot/resolve walk sym))

(def stream-ping-seconds
  "How often a streamed import says it is still working."
  10)

(defn redact-secrets
  "TEXT cut to LIMIT with each of SECRETS taken out of it, whole and in part:
  every run of eight or more key characters that is a piece of one replaced."
  [text secrets &opt limit]
  (var out (string text))
  (each s secrets (set out (string/replace-all s "[redacted]" out)))
  (set out (peg/replace-all ~(some (+ (range "az" "AZ" "09") (set "_.~+/=-")))
                            (fn [run] (if (and (>= (length run) 8) (some |(string/find run $) secrets)) "[redacted]" run))
                            out))
  (def one (string/join (filter |(not (empty? $)) (string/split "\n" out)) " "))
  (def limit (or limit 160))
  (if (> (length one) limit) (string (string/slice one 0 (- limit 1)) "…") one))

(defn- target-secrets [t]
  (def k (t "key"))
  (if (and (string? k) (>= (length k) 8)) [k] []))

(var verify-target
  "(fn [] -> {ok reason code status provider model}): one tiny completion on
  this organism's default target; a test stands in."
  (fn []
    (def t (provider/target))
    (if (t "unconfigured")
      @{"ok" false "provider" (or (t "provider") :null) "model" (or (t "model") :null)
        "reason" "no default model is set" "code" :null "status" :null}
      (do
        (put t "key" (provider/credential (t "provider") (t "spec")))
        (def secrets (target-secrets t))
        (def [ok e] (try [true (provider/stream-once t "Answer with the single word ok."
                                                     [{"role" "user" "content" [{"type" "text" "text" "ok"}]}]
                                                     [] (fn [&] nil) :total-seconds 30 :idle-seconds 30)]
                      ([e] [false (provider/normalize-error e)])))
        @{"ok" ok "provider" (t "provider") "model" (t "model")
          "reason" (if ok :null (redact-secrets (get e :provider-error (string e)) secrets))
          "code" (if (or ok (get e :status)) :null "connection_refused")
          "status" (if ok :null (or (get e :status) :null))}))))

(defn run-method
  "METHOD (plan, apply or scan) over the request PARAMS, PROGRESS given each
  item an apply runs: the plan's JSON."
  [method params &opt progress]
  (def src (let [s (params "source")] (if (indexed? s) (array ;s) s)))
  (def p ((entry 'run-import) :src src :only (params "only") :without (params "without")
                         :overwrite (= true (params "overwrite"))
                         :keep-running (= true (params "keep_running"))
                         :apply (= method "apply") :store (organism/state :store) :progress progress))
  ((entry 'plan-json) p))

(defn- event-text [object] (string "data: " (json/encode object) "\n\n"))

(defn stream-import
  "RUN, a function of a progress function answering the result, as
  server-sent events written by WRITE: an `item' event per item, the
  closing `result', a comment every `stream-ping-seconds` while it works."
  [write run]
  (var open true)
  (def pinger (ev/spawn (forever (ev/sleep stream-ping-seconds) (when open (write ": working\n\n")))))
  (defer (do (set open false) (ev/cancel pinger :done))
    (def result (run (fn [phase item]
                       (when open (write (event-text {"type" "item" "phase" phase "item" ((entry 'item-json) item)}))))))
    (write (event-text {"type" "result" "result" result}))))

(gateway/route "/api/import"
               (fn [req]
                 (unless (= "POST" (req :method)) (gateway/refuse 405 "method_not_allowed" "import is a POST"))
                 (def params (gateway/request-json req))
                 (def method (params "method"))
                 (cond
                   (= method "verify")
                   (try (verify-target)
                     ([e] @{"ok" false "reason" (redact-secrets (string e) [])}))
                   (index-of method ["plan" "apply" "scan"])
                   (let [run (fn [&opt progress]
                               (try (run-method method params progress)
                                 ([e] @{"status_text" (string "import: " (text/error-text e))
                                        "error" (text/error-text e)})))]
                     (if (= true (params "stream"))
                       (gateway/stream-response 200 (fn [write] (stream-import write run))
                                                @{"content-type" "text/event-stream" "cache-control" "no-cache"})
                       (run)))
                   (gateway/refuse 400 "invalid_request"
                                   (string "no method " (string/format "%j" method) "; plan, apply, scan or verify")))))
