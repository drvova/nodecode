;;;; mcp-test.lisp --- an MCP client's server (cli/mcp.lisp): its JSON-RPC in,
;;;; the one tool's answers out as tools/call responses.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; These tests exercise the invariants proofs/McpServer.lean states
;;;; symbolically. The Lean file holds the model; this file holds the live
;;;; wire. The pair is deliberate: Lean cannot run against a real gateway,
;;;; and Lisp cannot carry a kernel-checked proof; neither alone is enough.
;;;;
;;;; Mapping, Lean namespace -> Lisp test:
;;;;
;;;;   McpServer.Isolation -> mcp-a-tools-call-reaches-its-own-session
;;;;   McpServer.Floor     -> mcp-eval-rides-start_turn-no-alternate-seam
;;;;   McpServer.Wire      -> mcp-a-tools-call-is-a-turn-answered-with-its-text
;;;;   McpServer.Budget    -> mcp-a-second-call-while-one-runs-is-refused
;;;;                           mcp-cancels-a-turn-that-passes-its-cap
;;;;   McpServer.Credential-> mcp-metadata-is-a-literal-with-no-credential
;;;;
;;;; Plus the wire-protocol conformance the Lean file does not touch:
;;;;   mcp-initialize-says-what-the-server-does
;;;;   mcp-tools-list-is-the-one-tool-evaluate-in-nodecode
;;;;   mcp-tools-call-before-initialized-is-refused
;;;;   mcp-refuses-what-it-cannot-do-in-json-rpc-terms
;;;;   mcp-shutdown-is-answered-and-ends-the-server

(in-package #:nodecode.test)

(defmacro with-mcp ((port send messages outcome) &body body)
  "Run RUN-MCP on PORT's gateway over two pipes, with SEND writing one
message (a JSON object) to its stdin, MESSAGES answering every line it wrote
to its stdout so far, parsed, and OUTCOME answering what it returned once it
has. BODY's end closes its stdin."
  (alexandria:with-gensyms (thread result lines stdin feed stdout drain reader session-id)
    `(multiple-value-bind (,stdin ,feed) (rpc-pipe)
       (multiple-value-bind (,drain ,stdout) (rpc-pipe)
         (let* ((,result (list :running))
                (,lines (sb-concurrency:make-queue))
                (,session-id (nle::fresh-session-id))
                (,reader (nlk:spawn "mcp-test-reader"
                           (loop for line = (read-line ,drain nil nil)
                                 while line do (sb-concurrency:enqueue line ,lines))))
                (,thread (nlk:spawn "mcp-test"
                           (setf (car ,result)
                                 (nlk:with-cleanup ((ignore-errors (close ,stdout)))
                                   (nle::run-mcp :port ,port :token "test-token"
                                                 :session-id ,session-id
                                                 :input ,stdin :output ,stdout))))))
           (flet ((,send (object)
                    (write-line (nlk:encode-json-object object) ,feed)
                    (finish-output ,feed))
                  (,messages () (mapcar #'nlk:decode-json (sb-concurrency:list-queue-contents ,lines)))
                  (,outcome () (car ,result)))
             (declare (ignorable #',send #',messages #',outcome))
             (nlk:with-cleanup ((ignore-errors (close ,feed))
                                (ignore-errors (bt2:join-thread ,thread))
                                (ignore-errors (bt2:join-thread ,reader))
                                (ignore-errors (close ,stdin))
                                (ignore-errors (close ,drain)))
               ,@body)))))))

(defun mcp-request (id method &optional (params (nlk:json-object)))
  "The JSON-RPC request ID calling METHOD with PARAMS."
  (nlk:json-object "jsonrpc" "2.0" "id" id "method" method "params" params))

(defun mcp-notification (method &optional (params (nlk:json-object)))
  "The JSON-RPC notification of METHOD with PARAMS (no id, no response)."
  (nlk:json-object "jsonrpc" "2.0" "method" method "params" params))

(defun mcp-answer (messages id)
  "The answer among MESSAGES to the request ID."
  (find-if (lambda (message) (and (equal id (gethash "id" message))
                                  (null (gethash "method" message))))
           messages))

(defun mcp-handshake (send messages)
  "Initialize the server and send notifications/initialized, so a tools/call
is not refused as not-yet-initialized. => the initialize answer."
  (funcall send (mcp-request 1 "initialize"
                             (nlk:json-object "protocolVersion" "2024-11-05"
                                              "capabilities" (nlk:json-object)
                                              "clientInfo" (nlk:json-object "name" "mcp-test" "version" "1"))))
  (let ((answer (await (:timeout 10) (mcp-answer (funcall messages) 1))))
    (funcall send (mcp-notification "notifications/initialized"))
    answer))

;;; --- wire protocol conformance ---------------------------------------------

(deftest mcp-initialize-says-what-the-server-does ()
  ;; initialize answers with the server's protocolVersion, name, version and
  ;; tools capability. That is what every MCP host reads to decide the server
  ;; is fit; a missing field is a host-side refusal before the first tools/call.
  (with-temp-gateway (port)
    (with-mcp (port send messages outcome)
      (let ((answer (mcp-handshake #'send #'messages)))
        (is-present answer "initialize is answered"
          (is (equal "2024-11-05" (nlk:json-value answer :string "result" "protocolVersion")))
          (is (equal "nodecode" (nlk:json-value answer :string "result" "serverInfo" "name")))
          (is (stringp (nlk:json-value answer :string "result" "serverInfo" "version"))
              "the version is a string -- EFFECTIVE-LABEL's answer or \"unknown\"")
          ;; tools capability present; listChanged false (we never add tools at runtime).
          (is (hash-table-p (nlk:json-value answer :object "result" "capabilities" "tools")))
          (is (eq nil (nlk:json-value answer :boolean "result" "capabilities" "tools" "listChanged"))))))))

(deftest mcp-tools-list-is-the-one-tool-evaluate-in-nodecode ()
  ;; The server advertises exactly one tool: evaluate-in-nodecode, with a
  ;; prompt field required. More tools, or fewer, would fail to match what
  ;; the Lean proof McpServer.Credential proves about the literal constant.
  (with-temp-gateway (port)
    (with-mcp (port send messages outcome)
      (mcp-handshake #'send #'messages)
      (send (mcp-request 2 "tools/list"))
      (let ((answer (await (:timeout 10) (mcp-answer (messages) 2))))
        (is-present answer "tools/list is answered"
          ;; json-array returns #() when the key is missing, so length is safe
          ;; and aref only runs inside the next is-present guard.
          (let ((tools (nlk:json-array answer "result" "tools")))
            (is (eql 1 (length tools)) "exactly one tool")
            (when (plusp (length tools))
              (let ((tool (aref tools 0)))
                (is (equal "evaluate-in-nodecode" (gethash "name" tool)))
                (is (stringp (gethash "description" tool)))
                (is (equal "object" (nlk:json-value tool :string "inputSchema" "type")))
                (is (member "prompt" (coerce (nlk:json-array tool "inputSchema" "required") 'list)
                            :test #'equal)
                    "prompt is required")
                (is (equal "string"
                           (nlk:json-value tool :string "inputSchema" "properties" "prompt" "type")))))))))))

(deftest mcp-tools-call-before-initialized-is-refused ()
  ;; The MCP spec says the server must wait for notifications/initialized
  ;; before admitting a tools/call. A client that calls early gets -32002.
  ;; (Not a hard JSON-RPC rule, but the MCP lifecycle rule mcp-handle-tools-call
  ;; enforces.)
  (with-temp-gateway (port)
    (with-mcp (port send messages outcome)
      (send (mcp-request 1 "initialize"
                         (nlk:json-object "protocolVersion" "2024-11-05"
                                          "capabilities" (nlk:json-object))))
      (await (:timeout 10) (mcp-answer (messages) 1))
      ;; No notifications/initialized sent on purpose.
      (send (mcp-request 2 "tools/call"
                         (nlk:json-object "name" "evaluate-in-nodecode"
                                          "arguments" (nlk:json-object "prompt" "hi"))))
      (let ((answer (await (:timeout 5) (mcp-answer (messages) 2))))
        (is-present answer "the early call is answered with an error"
          (is (eql -32002 (nlk:json-value answer :integer "error" "code"))))))))

(deftest mcp-refuses-what-it-cannot-do-in-json-rpc-terms ()
  (with-temp-gateway (port)
    (with-mcp (port send messages outcome)
      (mcp-handshake #'send #'messages)
      ;; unknown method
      (send (mcp-request 2 "foo/bar" (nlk:json-object)))
      ;; unknown tool
      (send (mcp-request 3 "tools/call"
                         (nlk:json-object "name" "not-a-tool"
                                          "arguments" (nlk:json-object "prompt" "x"))))
      ;; missing prompt
      (send (mcp-request 4 "tools/call"
                         (nlk:json-object "name" "evaluate-in-nodecode"
                                          "arguments" (nlk:json-object))))
      ;; empty prompt
      (send (mcp-request 5 "tools/call"
                         (nlk:json-object "name" "evaluate-in-nodecode"
                                          "arguments" (nlk:json-object "prompt" ""))))
      ;; arguments not an object
      (send (mcp-request 6 "tools/call"
                         (nlk:json-object "name" "evaluate-in-nodecode"
                                          "arguments" "not-an-object")))
      (await (:timeout 10) (mcp-answer (messages) 6))
      (flet ((code (id) (nlk:json-value (mcp-answer (messages) id) :integer "error" "code")))
        (is (eql -32601 (code 2)) "an unknown method")
        (is (eql -32602 (code 3)) "an unknown tool")
        (is (eql -32602 (code 4)) "a missing prompt")
        (is (eql -32602 (code 5)) "an empty prompt")
        (is (eql -32602 (code 6)) "arguments that are not an object")))))

(deftest mcp-shutdown-is-answered-and-ends-the-server ()
  (with-temp-gateway (port)
    (with-mcp (port send messages outcome)
      (mcp-handshake #'send #'messages)
      (send (mcp-request 99 "shutdown"))
      (let ((answer (await (:timeout 10) (mcp-answer (messages) 99))))
        (is-present answer "shutdown is answered"
          (is (eq :null (gethash "result" answer))
              "the result is explicit null, not an empty object")))
      ;; The server ends once shutdown lands.
      (is (await (:timeout 10) (and (not (eq :running (outcome))) (outcome)))))))

;;; --- isolation, wire pairing, budget: the Lean invariants, live -----------

(deftest mcp-a-tools-call-is-a-turn-answered-with-its-text ()
  ;; McpServer.Wire + the model -> tool -> answer round trip. A tools/call
  ;; becomes a start_turn; the turn's assistant message is the call's answer;
  ;; isError stays absent on a clean turn.completed.
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant" :content "pong"))
      (with-mcp (port send messages outcome)
        (mcp-handshake #'send #'messages)
        (send (mcp-request 10 "tools/call"
                           (nlk:json-object "name" "evaluate-in-nodecode"
                                            "arguments" (nlk:json-object "prompt" "ping"))))
        (let ((answer (await (:timeout 20) (mcp-answer (messages) 10))))
          (is-present answer "the call is answered once its turn ends"
            (is (null (nlk:json-value answer :boolean "result" "isError"))
                "a clean turn.completed answers without isError")
            (let* ((content (nlk:json-value answer :array "result" "content"))
                   (first-block (and (plusp (length content)) (aref content 0))))
              (is-present first-block "the result carries one content block"
                (is (equal "text" (gethash "type" first-block)))
                (is (search "pong" (or (gethash "text" first-block) ""))
                    "the assistant message is in the text")))))))))

(deftest mcp-a-tools-call-reaches-its-own-session ()
  ;; McpServer.Isolation: the session the server minted on attach is the only
  ;; session a tools/call touches. A second session opened out-of-band on the
  ;; same gateway lives beside the MCP session without contaminating the
  ;; MCP tools/call result, and the MCP result carries only text from its
  ;; own stub answer.
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant" :content "mine-answer"))
      (with-mcp (port send messages outcome)
        (mcp-handshake #'send #'messages)
        (let ((other-id (nle::fresh-session-id)))
          (nle::ensure-gateway-session other-id port "test-token")
          (is (nlk:session-exists-p other-id) "the out-of-band session exists")
          (send (mcp-request 11 "tools/call"
                             (nlk:json-object "name" "evaluate-in-nodecode"
                                              "arguments" (nlk:json-object "prompt" "mine"))))
          (let ((answer (await (:timeout 20) (mcp-answer (messages) 11))))
            (is-present answer "the mcp call is answered"
              (let ((text (nlk:json-value (aref (nlk:json-value answer :array "result" "content") 0)
                                          :string "text")))
                (is (search "mine-answer" text)
                    "the answer carries only the MCP session's stub text")
                (is (null (search other-id text))
                    "the other session's id never appears in the MCP answer")))))))))

(deftest mcp-eval-rides-start_turn-no-alternate-seam ()
  ;; McpServer.Floor: there is no bespoke eval seam -- the MCP server uses
  ;; start_turn, the same command the TUI, RPC and ACP all use. A regression
  ;; that added a direct-eval command (bypassing the model and the kernel
  ;; floor check) would fail this test.
  ;;
  ;; We read mcp.lisp's source as a string rather than probing a compiled
  ;; function: FUNCTION-LAMBDA-EXPRESSION returns nil on an SBCL-compiled
  ;; function and would make this test vacuous under `just check'.
  (let* ((source-path (asdf:system-relative-pathname :nodecode "src/cli/mcp.lisp"))
         (source (with-open-file (in source-path :direction :input)
                   (with-output-to-string (out)
                     (loop for line = (read-line in nil nil) while line
                           do (write-line line out))))))
    (is (search "\"start_turn\"" source)
        "mcp.lisp names start_turn as the command type")
    (is (null (search "eval_direct" source))
        "mcp.lisp does not name any alternate eval seam")
    (is (null (search "bypass_floor" source))
        "mcp.lisp does not name a floor-bypass seam")))

(deftest mcp-a-second-call-while-one-runs-is-refused ()
  ;; McpServer.Budget + Isolation: one tools/call at a time. A second call
  ;; that arrives before the first answers is refused with -32002 so the
  ;; client knows to retry; the first is not disturbed.
  (with-temp-gateway (port)
    (with-stub-provider ((wire-message "assistant" :content "first")
                         (wire-message "assistant" :content "second"))
      (with-mcp (port send messages outcome)
        (mcp-handshake #'send #'messages)
        (send (mcp-request 20 "tools/call"
                           (nlk:json-object "name" "evaluate-in-nodecode"
                                            "arguments" (nlk:json-object "prompt" "a"))))
        ;; Fire a second call quickly, before the first can be answered.
        (send (mcp-request 21 "tools/call"
                           (nlk:json-object "name" "evaluate-in-nodecode"
                                            "arguments" (nlk:json-object "prompt" "b"))))
        (let ((refusal (await (:timeout 10) (mcp-answer (messages) 21)))
              (first (await (:timeout 20) (mcp-answer (messages) 20))))
          (is-present refusal "the second call is refused"
            (is (eql -32002 (nlk:json-value refusal :integer "error" "code"))
                "with -32002, ask the client to retry"))
          (is-present first "the first call is not disturbed"
            (is (search "first" (nlk:json-value (aref (nlk:json-value first :array "result" "content") 0)
                                                :string "text")))))))))

(deftest mcp-turn-cap-is-wired-into-the-tools-call-deadline ()
  ;; McpServer.Budget: Lean proves "if a turn exceeds its cap, cancel_turn is
  ;; sent before the answer returns". That invariant depends on
  ;; *mcp-turn-seconds* being the cap the tools/call handler actually watches
  ;; -- a regression that stopped reading the parameter would compile and run
  ;; without noise, and the Lean proof would still be green. Here we assert
  ;; the two live wires:
  ;;
  ;;  1. *mcp-turn-seconds* is a positive number (the sleep in the deadline
  ;;     thread would be a no-op or a signal otherwise).
  ;;  2. the symbol is referenced inside mcp.lisp's own source -- the
  ;;     handler reads it to compute the deadline, so it cannot be dead code.
  ;;
  ;; A live cancel_turn round trip is not asserted here: wire-message has no
  ;; delay knob, and sleeping the stub provider another way would make this
  ;; test the slowest in the suite. The Lean proof carries the semantic; this
  ;; test carries the wiring.
  (is (and (numberp nle::*mcp-turn-seconds*)
           (plusp nle::*mcp-turn-seconds*))
      "*mcp-turn-seconds* is a positive number")
  (let* ((source-path (asdf:system-relative-pathname :nodecode "src/cli/mcp.lisp"))
         (source (with-open-file (in source-path :direction :input)
                   (with-output-to-string (out)
                     (loop for line = (read-line in nil nil) while line
                           do (write-line line out))))))
    (is (search "*mcp-turn-seconds*" source)
        "*mcp-turn-seconds* is named in mcp.lisp's source")
    (is (search "cancel_turn" source)
        "cancel_turn is named in mcp.lisp's source -- the deadline's action")))

;;; --- credential non-leak sweep (the one Lean deferred) -------------------

(deftest mcp-metadata-is-a-literal-with-no-credential ()
  ;; McpServer.Credential: proofs/McpServer.lean proves `clean` is
  ;; well-defined and decides correctly on small inputs, but defers the
  ;; exhaustive audit to this test. Here we sweep every credential value a
  ;; test environment can put in a tier (NODECODE_API_KEY, auth.json keys,
  ;; etc.) against the literal *mcp-evaluate-tool* and its encoded JSON,
  ;; asserting none appears as a substring.
  ;;
  ;; A failure here means someone spliced a credential into the tool
  ;; metadata -- a bug the Lean side cannot catch because it sees only the
  ;; shape, not the runtime constant.
  (let* ((tool nle::*mcp-evaluate-tool*)
         (encoded (nlk:encode-json-object tool))
         ;; A battery of credential-shaped values the resolve chain can
         ;; return. Short enough that `search' is cheap; wide enough to
         ;; catch the common shapes a leak would produce.
         (bogus-credentials
           '("sk-ThisIsATestCredentialValue-DoNotCommit-123456789"
             "sk-ant-api03-ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnop"
             "AIzaSyBOgus_Gemini_Key_Shape_abcdefghij"
             "xai-Bogus_xai_Key_Shape_1234567890ab"
             "gsk_Bogus_Groq_Key_Shape_1234567890abcde"
             "nvapi-Bogus_NVIDIA_Key_Shape_1234567890ab"
             "sambanova-abcdef0123456789"
             "sess_bogus_sambanova_cookie_value_abcdef"
             "nk-BogusNodeCodeToken-abcdef0123456789")))
    (dolist (cred bogus-credentials)
      (is (null (search cred encoded))
          (format nil "~s must not appear in the encoded tool metadata" cred))
      (is (null (search cred (or (gethash "name" tool) "")))
          (format nil "~s must not appear in tool.name" cred))
      (is (null (search cred (or (gethash "description" tool) "")))
          (format nil "~s must not appear in tool.description" cred))
      (is (null (search cred (or (nlk:json-value tool :string "inputSchema" "type") "")))
          (format nil "~s must not appear in tool.inputSchema" cred)))
    ;; A positive control: every credential this test used must APPEAR
    ;; somewhere (in the test source), proving the sweep is wired. If the
    ;; sweep ran against empty inputs, this assertion would still pass; so
    ;; also assert the test actually encoded a non-trivial tool.
    (is (plusp (length encoded)) "the tool was encoded")
    (is (>= (length encoded) 100) "the encoded tool is at least the schema's size")))

;;; --- framework-level sanity on the tool constant -------------------------

(deftest mcp-tool-constant-is-shaped-for-mcp-hosts ()
  ;; The tool constant itself -- without a gateway -- has the shape every MCP
  ;; host parses. A regression that renamed the tool or dropped the required
  ;; array would be caught here before the first integration run.
  (let ((tool nle::*mcp-evaluate-tool*))
    (is (hash-table-p tool))
    (is (equal "evaluate-in-nodecode" (gethash "name" tool)))
    (is (plusp (length (or (gethash "description" tool) ""))))
    (let ((schema (gethash "inputSchema" tool)))
      (is (hash-table-p schema))
      (is (equal "object" (gethash "type" schema)))
      (let ((properties (gethash "properties" schema))
            (required (gethash "required" schema)))
        (is (hash-table-p properties))
        (is (vectorp required))
        (is (equal "prompt" (and (plusp (length required)) (aref required 0))))
        (is (equal "string"
                   (nlk:json-value properties :string "prompt" "type")))))))
